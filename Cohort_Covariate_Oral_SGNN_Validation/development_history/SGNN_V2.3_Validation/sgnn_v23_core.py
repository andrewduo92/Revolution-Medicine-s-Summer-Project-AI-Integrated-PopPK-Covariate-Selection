"""SGNN V2.3 core: V2.2 fixed-pruning training plus hierarchical binary interactions.

V2.3 changes only the model representation relative to V2.2:
- original main-feature soft gates are retained;
- a prespecified binary-feature interaction branch is added;
- each interaction is multiplied by both parent main gates and its own soft gate;
- predictor learning still occurs with gates frozen mostly open;
- every fit still receives the same fixed pruning budget.

Main feature gate scores remain the primary feature-selection quantities.  The
interaction branch is intended to let a feature remain useful through a joint
relationship even when it has little marginal signal (for example XOR).
"""

from __future__ import annotations

import math
import random
from dataclasses import asdict, dataclass
from itertools import combinations
from typing import Any, Iterable, Sequence

import numpy as np
import pandas as pd
import torch
from sklearn.metrics import mean_absolute_error, mean_squared_error, r2_score
from sklearn.model_selection import train_test_split
from sklearn.preprocessing import StandardScaler
from torch import nn, optim


DEFAULT_INTERACTION_FEATURES = (
    "SEX_MALE",
    "PRIOR_IO",
    "PRIOR_DOCETAXEL",
    "SMOKING_HISTORY",
    "LIVER_METS",
    "NULL_BINARY_1",
)


@dataclass
class SGNNV23Config:
    hidden_dim: int = 24
    dropout: float = 0.20
    gate_noise_sd: float = 0.20
    gate_init_probability: float = 0.88
    interaction_gate_init_probability: float = 0.88
    interaction_penalty_weight: float = 1.0
    learning_rate: float = 0.005
    predictor_max_epochs: int = 1200
    predictor_patience: int = 120
    min_delta: float = 1e-6
    inner_validation_fraction: float = 0.20
    pruning_ramp_epochs: int = 100
    pruning_constant_epochs: int = 400
    interaction_features: tuple[str, ...] = DEFAULT_INTERACTION_FEATURES

    def validate(self) -> None:
        if self.hidden_dim < 1:
            raise ValueError("hidden_dim must be positive.")
        if not 0 <= self.dropout < 1:
            raise ValueError("dropout must be in [0, 1).")
        if self.gate_noise_sd < 0:
            raise ValueError("gate_noise_sd must be nonnegative.")
        if not 0 < self.gate_init_probability < 1:
            raise ValueError("gate_init_probability must be between 0 and 1.")
        if not 0 < self.interaction_gate_init_probability < 1:
            raise ValueError(
                "interaction_gate_init_probability must be between 0 and 1."
            )
        if self.interaction_penalty_weight < 0:
            raise ValueError("interaction_penalty_weight must be nonnegative.")
        if self.learning_rate <= 0:
            raise ValueError("learning_rate must be positive.")
        if self.predictor_max_epochs < 1:
            raise ValueError("predictor_max_epochs must be positive.")
        if self.predictor_patience < 1:
            raise ValueError("predictor_patience must be positive.")
        if not 0 < self.inner_validation_fraction < 0.5:
            raise ValueError("inner_validation_fraction must be in (0, 0.5).")
        if self.pruning_ramp_epochs < 0:
            raise ValueError("pruning_ramp_epochs must be nonnegative.")
        if self.pruning_constant_epochs < 1:
            raise ValueError("pruning_constant_epochs must be positive.")
        if len(set(self.interaction_features)) != len(self.interaction_features):
            raise ValueError("interaction_features must not contain duplicates.")

    @property
    def total_pruning_epochs(self) -> int:
        return int(self.pruning_ramp_epochs + self.pruning_constant_epochs)

    def to_dict(self) -> dict[str, Any]:
        result = asdict(self)
        result["interaction_features"] = list(self.interaction_features)
        result["total_pruning_epochs"] = self.total_pruning_epochs
        return result


def _logit(probability: float) -> float:
    return math.log(probability / (1.0 - probability))


def _interaction_name(left: str, right: str) -> str:
    return f"{left}__X__{right}"


class StochasticGateNNV23(nn.Module):
    """Soft main gates plus hierarchical pairwise interaction gates."""

    def __init__(
        self,
        feature_names: Sequence[str],
        interaction_feature_names: Sequence[str],
        hidden_dim: int = 24,
        dropout: float = 0.20,
        gate_noise_sd: float = 0.20,
        gate_init_probability: float = 0.88,
        interaction_gate_init_probability: float = 0.88,
    ) -> None:
        super().__init__()
        self.feature_names = tuple(feature_names)
        if not self.feature_names:
            raise ValueError("feature_names cannot be empty.")
        if len(set(self.feature_names)) != len(self.feature_names):
            raise ValueError("feature_names must be unique.")

        name_to_index = {name: idx for idx, name in enumerate(self.feature_names)}
        eligible = [
            name for name in interaction_feature_names if name in name_to_index
        ]
        self.interaction_pairs = tuple(combinations(eligible, 2))
        self.interaction_names = tuple(
            _interaction_name(left, right)
            for left, right in self.interaction_pairs
        )
        self.interaction_indices = tuple(
            (name_to_index[left], name_to_index[right])
            for left, right in self.interaction_pairs
        )

        main_init_logit = _logit(gate_init_probability)
        interaction_init_logit = _logit(interaction_gate_init_probability)
        self.gate_logits = nn.Parameter(
            torch.full(
                (len(self.feature_names),),
                float(main_init_logit),
                dtype=torch.float32,
            )
        )
        self.interaction_gate_logits = nn.Parameter(
            torch.full(
                (len(self.interaction_pairs),),
                float(interaction_init_logit),
                dtype=torch.float32,
            )
        )
        self.gate_noise_sd = float(gate_noise_sd)

        transformed_dim = len(self.feature_names) + len(self.interaction_pairs)
        self.network = nn.Sequential(
            nn.Linear(transformed_dim, hidden_dim),
            nn.ReLU(),
            nn.Dropout(dropout),
            nn.Linear(hidden_dim, hidden_dim),
            nn.ReLU(),
            nn.Dropout(dropout),
            nn.Linear(hidden_dim, 1),
        )

    def gate_scores(self) -> torch.Tensor:
        return torch.sigmoid(self.gate_logits)

    def raw_interaction_gate_scores(self) -> torch.Tensor:
        return torch.sigmoid(self.interaction_gate_logits)

    def effective_interaction_gate_scores(self) -> torch.Tensor:
        if not self.interaction_indices:
            return torch.empty(
                0,
                dtype=self.gate_logits.dtype,
                device=self.gate_logits.device,
            )
        main = self.gate_scores()
        interaction = self.raw_interaction_gate_scores()
        parents = torch.stack(
            [main[left] * main[right] for left, right in self.interaction_indices]
        )
        return interaction * parents

    def set_gate_trainable(self, trainable: bool) -> None:
        self.gate_logits.requires_grad_(trainable)
        self.interaction_gate_logits.requires_grad_(trainable)

    def _sample_gates(
        self,
        stochastic: bool,
    ) -> tuple[torch.Tensor, torch.Tensor]:
        main_logits = self.gate_logits
        interaction_logits = self.interaction_gate_logits
        if stochastic and self.training and self.gate_noise_sd > 0:
            main_logits = main_logits + torch.randn_like(main_logits) * self.gate_noise_sd
            if interaction_logits.numel():
                interaction_logits = (
                    interaction_logits
                    + torch.randn_like(interaction_logits) * self.gate_noise_sd
                )
        return torch.sigmoid(main_logits), torch.sigmoid(interaction_logits)

    def forward(
        self,
        x: torch.Tensor,
        stochastic: bool = True,
    ) -> tuple[torch.Tensor, torch.Tensor]:
        main_gates, interaction_gates = self._sample_gates(stochastic)
        main_input = x * main_gates

        if self.interaction_indices:
            interaction_columns = []
            for pair_index, (left, right) in enumerate(self.interaction_indices):
                # Strong hierarchy: an interaction can contribute only through
                # both parent gates AND its own interaction gate.
                effective_gate = (
                    interaction_gates[pair_index]
                    * main_gates[left]
                    * main_gates[right]
                )
                interaction_columns.append(
                    (x[:, left] * x[:, right] * effective_gate).unsqueeze(1)
                )
            interaction_input = torch.cat(interaction_columns, dim=1)
            transformed = torch.cat([main_input, interaction_input], dim=1)
        else:
            transformed = main_input

        return self.network(transformed), main_gates


def set_seed(seed: int) -> None:
    random.seed(seed)
    np.random.seed(seed)
    torch.manual_seed(seed)
    if torch.cuda.is_available():
        torch.cuda.manual_seed_all(seed)


def regression_metrics(
    y_true: Sequence[float],
    y_pred: Sequence[float],
) -> dict[str, float]:
    y_true_array = np.asarray(y_true, dtype=float)
    y_pred_array = np.asarray(y_pred, dtype=float)
    return {
        "RMSE": float(np.sqrt(mean_squared_error(y_true_array, y_pred_array))),
        "MAE": float(mean_absolute_error(y_true_array, y_pred_array)),
        "R2": float(r2_score(y_true_array, y_pred_array)),
    }


def pruning_lambda_at_epoch(
    epoch_zero_based: int,
    lambda_gate: float,
    ramp_epochs: int,
) -> float:
    if ramp_epochs <= 0:
        return float(lambda_gate)
    progress = (epoch_zero_based + 1) / ramp_epochs
    return float(lambda_gate) * float(np.clip(progress, 0.0, 1.0))


def _fit_scaler(
    X_train: pd.DataFrame,
    continuous_columns: Iterable[str],
) -> StandardScaler:
    columns = [column for column in continuous_columns if column in X_train.columns]
    scaler = StandardScaler()
    if columns:
        scaler.fit(X_train[columns])
    scaler.feature_names_in_v23_ = columns
    return scaler


def _apply_scaler(X: pd.DataFrame, scaler: StandardScaler) -> pd.DataFrame:
    result = X.copy().astype(float)
    columns = list(getattr(scaler, "feature_names_in_v23_", []))
    if columns:
        result[columns] = scaler.transform(result[columns])
    return result


def _to_tensor(
    values: pd.DataFrame | pd.Series | np.ndarray,
    device: torch.device,
    column_vector: bool = False,
) -> torch.Tensor:
    array = np.asarray(values, dtype=np.float32)
    if column_vector:
        array = array.reshape(-1, 1)
    return torch.tensor(array, dtype=torch.float32, device=device)


def _make_model(
    feature_names: Sequence[str],
    config: SGNNV23Config,
    device: torch.device,
) -> StochasticGateNNV23:
    return StochasticGateNNV23(
        feature_names=feature_names,
        interaction_feature_names=config.interaction_features,
        hidden_dim=config.hidden_dim,
        dropout=config.dropout,
        gate_noise_sd=config.gate_noise_sd,
        gate_init_probability=config.gate_init_probability,
        interaction_gate_init_probability=config.interaction_gate_init_probability,
    ).to(device)


def _train_predictor_with_validation(
    X_train: pd.DataFrame,
    y_train: pd.Series,
    X_validation: pd.DataFrame,
    y_validation: pd.Series,
    seed: int,
    config: SGNNV23Config,
    device: torch.device,
) -> dict[str, Any]:
    """Select predictor epochs with both main and interaction gates frozen."""
    set_seed(seed)
    model = _make_model(X_train.columns, config, device)
    model.set_gate_trainable(False)
    optimizer = optim.Adam(
        [parameter for parameter in model.parameters() if parameter.requires_grad],
        lr=config.learning_rate,
    )
    mse = nn.MSELoss()

    X_train_tensor = _to_tensor(X_train, device)
    y_train_tensor = _to_tensor(y_train, device, column_vector=True)
    X_validation_tensor = _to_tensor(X_validation, device)
    y_validation_tensor = _to_tensor(y_validation, device, column_vector=True)

    best_validation_mse = np.inf
    best_epoch = 0
    epochs_without_improvement = 0
    history_rows: list[dict[str, float | int]] = []

    for epoch in range(config.predictor_max_epochs):
        model.train()
        optimizer.zero_grad()
        train_prediction, _ = model(X_train_tensor, stochastic=False)
        prediction_loss = mse(train_prediction, y_train_tensor)
        if not torch.isfinite(prediction_loss):
            raise FloatingPointError("Non-finite V2.3 predictor loss encountered.")
        prediction_loss.backward()
        optimizer.step()

        model.eval()
        with torch.no_grad():
            validation_prediction, _ = model(
                X_validation_tensor,
                stochastic=False,
            )
            validation_mse = float(
                mse(validation_prediction, y_validation_tensor).detach().cpu()
            )

        history_rows.append(
            {
                "EPOCH": epoch + 1,
                "TRAIN_PREDICTION_MSE": float(prediction_loss.detach().cpu()),
                "INNER_VALIDATION_MSE": validation_mse,
                "FIXED_MAIN_GATE_MEAN": float(
                    model.gate_scores().mean().detach().cpu()
                ),
                "FIXED_EFFECTIVE_INTERACTION_GATE_MEAN": float(
                    model.effective_interaction_gate_scores().mean().detach().cpu()
                    if model.interaction_names
                    else np.nan
                ),
            }
        )

        if validation_mse < best_validation_mse - config.min_delta:
            best_validation_mse = validation_mse
            best_epoch = epoch + 1
            epochs_without_improvement = 0
        else:
            epochs_without_improvement += 1

        if epochs_without_improvement >= config.predictor_patience:
            break

    if best_epoch < 1:
        raise RuntimeError("No valid V2.3 predictor epoch was selected.")

    return {
        "best_epoch": int(best_epoch),
        "best_validation_mse": float(best_validation_mse),
        "epochs_examined": int(epoch + 1),
        "history": pd.DataFrame(history_rows),
    }


def _refit_predictor(
    X_train: pd.DataFrame,
    y_train: pd.Series,
    seed: int,
    epochs: int,
    config: SGNNV23Config,
    device: torch.device,
) -> StochasticGateNNV23:
    set_seed(seed)
    model = _make_model(X_train.columns, config, device)
    model.set_gate_trainable(False)
    optimizer = optim.Adam(
        [parameter for parameter in model.parameters() if parameter.requires_grad],
        lr=config.learning_rate,
    )
    mse = nn.MSELoss()

    X_train_tensor = _to_tensor(X_train, device)
    y_train_tensor = _to_tensor(y_train, device, column_vector=True)

    for _ in range(int(epochs)):
        model.train()
        optimizer.zero_grad()
        prediction, _ = model(X_train_tensor, stochastic=False)
        prediction_loss = mse(prediction, y_train_tensor)
        if not torch.isfinite(prediction_loss):
            raise FloatingPointError("Non-finite V2.3 predictor-refit loss encountered.")
        prediction_loss.backward()
        optimizer.step()

    return model


def _fixed_pruning_phase(
    model: StochasticGateNNV23,
    X_train: pd.DataFrame,
    y_train: pd.Series,
    seed: int,
    lambda_gate: float,
    config: SGNNV23Config,
    device: torch.device,
) -> pd.DataFrame:
    """Fixed V2.2 pruning schedule extended to main + interaction gates."""
    set_seed(seed + 1_000_003)
    model.set_gate_trainable(True)
    optimizer = optim.Adam(model.parameters(), lr=config.learning_rate)
    mse = nn.MSELoss()

    X_train_tensor = _to_tensor(X_train, device)
    y_train_tensor = _to_tensor(y_train, device, column_vector=True)
    history_rows: list[dict[str, float | int]] = []

    for epoch in range(config.total_pruning_epochs):
        model.train()
        optimizer.zero_grad()
        prediction, main_gates = model(X_train_tensor, stochastic=True)
        prediction_loss = mse(prediction, y_train_tensor)
        effective_lambda = pruning_lambda_at_epoch(
            epoch,
            lambda_gate,
            config.pruning_ramp_epochs,
        )

        raw_interaction_gates = model.raw_interaction_gate_scores()
        main_penalty = main_gates.mean()
        interaction_penalty = (
            raw_interaction_gates.mean()
            if raw_interaction_gates.numel()
            else torch.tensor(0.0, device=device)
        )
        objective = prediction_loss + effective_lambda * (
            main_penalty
            + config.interaction_penalty_weight * interaction_penalty
        )
        if not torch.isfinite(objective):
            raise FloatingPointError("Non-finite V2.3 pruning objective encountered.")
        objective.backward()
        optimizer.step()

        effective_interactions = model.effective_interaction_gate_scores()
        history_rows.append(
            {
                "PRUNING_EPOCH": epoch + 1,
                "TRAIN_PREDICTION_MSE": float(prediction_loss.detach().cpu()),
                "TRAIN_OBJECTIVE": float(objective.detach().cpu()),
                "EFFECTIVE_LAMBDA": float(effective_lambda),
                "MEAN_MAIN_GATE_SCORE": float(
                    model.gate_scores().mean().detach().cpu()
                ),
                "MEAN_RAW_INTERACTION_GATE_SCORE": float(
                    model.raw_interaction_gate_scores().mean().detach().cpu()
                    if model.interaction_names
                    else np.nan
                ),
                "MEAN_EFFECTIVE_INTERACTION_GATE_SCORE": float(
                    effective_interactions.mean().detach().cpu()
                    if model.interaction_names
                    else np.nan
                ),
            }
        )

    return pd.DataFrame(history_rows)


def train_sgnn_v23(
    X_outer_train: pd.DataFrame,
    y_outer_train: pd.Series,
    X_outer_test: pd.DataFrame,
    y_outer_test: pd.Series,
    continuous_columns: Iterable[str],
    seed: int,
    lambda_gate: float,
    config: SGNNV23Config,
    device: torch.device | str | None = None,
) -> dict[str, Any]:
    """Fit one outer-fold V2.3 model and evaluate the untouched test fold."""
    config.validate()
    if lambda_gate < 0:
        raise ValueError("lambda_gate must be nonnegative.")
    if list(X_outer_train.columns) != list(X_outer_test.columns):
        raise ValueError("Outer train and test feature columns must match in order.")
    if len(X_outer_train) != len(y_outer_train):
        raise ValueError("Outer-training X and y lengths differ.")
    if len(X_outer_test) != len(y_outer_test):
        raise ValueError("Outer-test X and y lengths differ.")

    resolved_device = torch.device(
        device if device is not None else (
            "cuda" if torch.cuda.is_available() else "cpu"
        )
    )

    row_indices = np.arange(len(X_outer_train))
    inner_train_indices, inner_validation_indices = train_test_split(
        row_indices,
        test_size=config.inner_validation_fraction,
        random_state=seed,
        shuffle=True,
    )

    X_inner_train_raw = X_outer_train.iloc[inner_train_indices].copy()
    X_inner_validation_raw = X_outer_train.iloc[inner_validation_indices].copy()
    y_inner_train = y_outer_train.iloc[inner_train_indices].copy()
    y_inner_validation = y_outer_train.iloc[inner_validation_indices].copy()

    inner_scaler = _fit_scaler(X_inner_train_raw, continuous_columns)
    X_inner_train = _apply_scaler(X_inner_train_raw, inner_scaler)
    X_inner_validation = _apply_scaler(X_inner_validation_raw, inner_scaler)

    selection_fit = _train_predictor_with_validation(
        X_inner_train,
        y_inner_train,
        X_inner_validation,
        y_inner_validation,
        seed=seed,
        config=config,
        device=resolved_device,
    )
    selected_predictor_epoch = int(selection_fit["best_epoch"])

    outer_scaler = _fit_scaler(X_outer_train, continuous_columns)
    X_refit_train = _apply_scaler(X_outer_train, outer_scaler)
    X_test_scaled = _apply_scaler(X_outer_test, outer_scaler)

    final_model = _refit_predictor(
        X_refit_train,
        y_outer_train,
        seed=seed,
        epochs=selected_predictor_epoch,
        config=config,
        device=resolved_device,
    )
    pruning_history = _fixed_pruning_phase(
        final_model,
        X_refit_train,
        y_outer_train,
        seed=seed,
        lambda_gate=lambda_gate,
        config=config,
        device=resolved_device,
    )

    final_model.eval()
    X_test_tensor = _to_tensor(X_test_scaled, resolved_device)
    with torch.no_grad():
        test_prediction_tensor, _ = final_model(X_test_tensor, stochastic=False)
        gate_scores = final_model.gate_scores().detach().cpu().numpy()
        raw_interaction_scores = (
            final_model.raw_interaction_gate_scores().detach().cpu().numpy()
        )
        effective_interaction_scores = (
            final_model.effective_interaction_gate_scores().detach().cpu().numpy()
        )

    test_predictions = test_prediction_tensor.detach().cpu().numpy().reshape(-1)

    return {
        "metrics": regression_metrics(y_outer_test, test_predictions),
        "predictions": test_predictions,
        "gate_scores": gate_scores,
        "interaction_names": list(final_model.interaction_names),
        "raw_interaction_gate_scores": raw_interaction_scores,
        "interaction_gate_scores": effective_interaction_scores,
        "predictor_selected_epoch": selected_predictor_epoch,
        "predictor_epochs_examined": int(selection_fit["epochs_examined"]),
        "predictor_refit_epochs": selected_predictor_epoch,
        "pruning_ramp_epochs": int(config.pruning_ramp_epochs),
        "pruning_constant_epochs": int(config.pruning_constant_epochs),
        "total_pruning_epochs": int(config.total_pruning_epochs),
        "inner_best_validation_mse": float(selection_fit["best_validation_mse"]),
        "final_effective_lambda": float(lambda_gate),
        "n_inner_train": int(len(inner_train_indices)),
        "n_inner_validation": int(len(inner_validation_indices)),
        "predictor_history": selection_fit["history"],
        "pruning_history": pruning_history,
        "config": config.to_dict(),
    }
