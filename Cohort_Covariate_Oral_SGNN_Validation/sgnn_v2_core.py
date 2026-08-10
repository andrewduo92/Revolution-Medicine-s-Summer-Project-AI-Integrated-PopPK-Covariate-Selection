"""Shared SGNN V2.1 training utilities.

V2.1 preserves the soft sigmoid gate architecture used by the Oral and Oracle
notebooks, while correcting the model-selection procedure:

1. Gates start mostly open rather than at 0.5.
2. A predictor warm-up period is run with no sparsity penalty.
3. The gate penalty is ramped gradually to its requested value.
4. Early stopping uses deterministic inner-validation MSE.
5. The selected epoch is refit on the full outer-training fold before the
   untouched outer-test fold is evaluated.

The module intentionally does not change the downstream V1 feature-selection
thresholds. It is a training-method comparison, not post-hoc threshold tuning.
"""

from __future__ import annotations

from dataclasses import asdict, dataclass
import math
import random
from typing import Any, Iterable, Sequence

import numpy as np
import pandas as pd
import torch
import torch.nn as nn
import torch.optim as optim
from sklearn.metrics import mean_absolute_error, mean_squared_error, r2_score
from sklearn.model_selection import train_test_split
from sklearn.preprocessing import StandardScaler


@dataclass(frozen=True)
class SGNNV2Config:
    """Configuration for one SGNN V2.1 fit."""

    hidden_dim: int = 24
    dropout: float = 0.20
    gate_noise_sd: float = 0.20
    gate_init_probability: float = 0.88
    learning_rate: float = 0.005
    max_epochs: int = 1600
    patience: int = 180
    min_delta: float = 1e-6
    inner_validation_fraction: float = 0.20
    warmup_epochs: int = 250
    lambda_ramp_epochs: int = 300
    refit_on_full_outer_train: bool = True

    def validate(self) -> None:
        if self.hidden_dim < 1:
            raise ValueError("hidden_dim must be positive.")
        if not 0 <= self.dropout < 1:
            raise ValueError("dropout must be in [0, 1).")
        if self.gate_noise_sd < 0:
            raise ValueError("gate_noise_sd must be nonnegative.")
        if not 0 < self.gate_init_probability < 1:
            raise ValueError("gate_init_probability must be between 0 and 1.")
        if self.learning_rate <= 0:
            raise ValueError("learning_rate must be positive.")
        if self.max_epochs < 1:
            raise ValueError("max_epochs must be positive.")
        if self.patience < 1:
            raise ValueError("patience must be positive.")
        if not 0 < self.inner_validation_fraction < 0.5:
            raise ValueError("inner_validation_fraction must be in (0, 0.5).")
        if self.warmup_epochs < 0 or self.lambda_ramp_epochs < 0:
            raise ValueError("warmup_epochs and lambda_ramp_epochs must be nonnegative.")

    def to_dict(self) -> dict[str, Any]:
        return asdict(self)


class StochasticGateNNV2(nn.Module):
    """Soft-gate SGNN with configurable open-gate initialization."""

    def __init__(
        self,
        input_dim: int,
        hidden_dim: int = 24,
        dropout: float = 0.20,
        gate_noise_sd: float = 0.20,
        gate_init_probability: float = 0.88,
    ) -> None:
        super().__init__()
        if input_dim < 1:
            raise ValueError("input_dim must be positive.")
        if not 0 < gate_init_probability < 1:
            raise ValueError("gate_init_probability must be between 0 and 1.")

        initial_logit = math.log(
            gate_init_probability / (1.0 - gate_init_probability)
        )
        self.gate_logits = nn.Parameter(
            torch.full((input_dim,), float(initial_logit), dtype=torch.float32)
        )
        self.gate_noise_sd = float(gate_noise_sd)

        self.network = nn.Sequential(
            nn.Linear(input_dim, hidden_dim),
            nn.ReLU(),
            nn.Dropout(dropout),
            nn.Linear(hidden_dim, hidden_dim),
            nn.ReLU(),
            nn.Dropout(dropout),
            nn.Linear(hidden_dim, 1),
        )

    def gate_scores(self) -> torch.Tensor:
        return torch.sigmoid(self.gate_logits)

    def forward(
        self,
        x: torch.Tensor,
        stochastic: bool = True,
    ) -> tuple[torch.Tensor, torch.Tensor]:
        logits = self.gate_logits
        if stochastic and self.training and self.gate_noise_sd > 0:
            logits = logits + torch.randn_like(logits) * self.gate_noise_sd
        gates = torch.sigmoid(logits)
        return self.network(x * gates), gates


def set_seed(seed: int) -> None:
    random.seed(seed)
    np.random.seed(seed)
    torch.manual_seed(seed)
    if torch.cuda.is_available():
        torch.cuda.manual_seed_all(seed)


def regression_metrics(y_true: Sequence[float], y_pred: Sequence[float]) -> dict[str, float]:
    y_true_array = np.asarray(y_true, dtype=float)
    y_pred_array = np.asarray(y_pred, dtype=float)
    return {
        "RMSE": float(np.sqrt(mean_squared_error(y_true_array, y_pred_array))),
        "MAE": float(mean_absolute_error(y_true_array, y_pred_array)),
        "R2": float(r2_score(y_true_array, y_pred_array)),
    }


def effective_lambda_at_epoch(
    epoch_zero_based: int,
    lambda_gate: float,
    warmup_epochs: int,
    lambda_ramp_epochs: int,
) -> float:
    """Return the sparsity penalty applied at the current epoch."""
    if epoch_zero_based < warmup_epochs:
        return 0.0
    if lambda_ramp_epochs <= 0:
        return float(lambda_gate)
    progress = (epoch_zero_based - warmup_epochs + 1) / lambda_ramp_epochs
    return float(lambda_gate) * float(np.clip(progress, 0.0, 1.0))


def _fit_scaler(
    X_train: pd.DataFrame,
    continuous_columns: Iterable[str],
) -> StandardScaler:
    columns = [column for column in continuous_columns if column in X_train.columns]
    scaler = StandardScaler()
    if columns:
        scaler.fit(X_train[columns])
    scaler.feature_names_in_v2_ = columns
    return scaler


def _apply_scaler(
    X: pd.DataFrame,
    scaler: StandardScaler,
) -> pd.DataFrame:
    result = X.copy().astype(float)
    columns = list(getattr(scaler, "feature_names_in_v2_", []))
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
    input_dim: int,
    config: SGNNV2Config,
    device: torch.device,
) -> StochasticGateNNV2:
    return StochasticGateNNV2(
        input_dim=input_dim,
        hidden_dim=config.hidden_dim,
        dropout=config.dropout,
        gate_noise_sd=config.gate_noise_sd,
        gate_init_probability=config.gate_init_probability,
    ).to(device)


def _train_with_validation(
    X_train: pd.DataFrame,
    y_train: pd.Series,
    X_validation: pd.DataFrame,
    y_validation: pd.Series,
    seed: int,
    lambda_gate: float,
    config: SGNNV2Config,
    device: torch.device,
) -> dict[str, Any]:
    """Select an epoch using deterministic inner-validation MSE."""
    set_seed(seed)
    model = _make_model(X_train.shape[1], config, device)
    optimizer = optim.Adam(model.parameters(), lr=config.learning_rate)
    mse = nn.MSELoss()

    X_train_tensor = _to_tensor(X_train, device)
    y_train_tensor = _to_tensor(y_train, device, column_vector=True)
    X_validation_tensor = _to_tensor(X_validation, device)
    y_validation_tensor = _to_tensor(y_validation, device, column_vector=True)

    best_validation_mse = np.inf
    best_state: dict[str, torch.Tensor] | None = None
    best_epoch = 0
    epochs_without_improvement = 0
    history_rows: list[dict[str, float | int]] = []

    for epoch in range(config.max_epochs):
        model.train()
        optimizer.zero_grad()
        train_prediction, gates = model(X_train_tensor, stochastic=True)
        prediction_loss = mse(train_prediction, y_train_tensor)
        effective_lambda = effective_lambda_at_epoch(
            epoch,
            lambda_gate,
            config.warmup_epochs,
            config.lambda_ramp_epochs,
        )
        objective = prediction_loss + effective_lambda * gates.mean()
        if not torch.isfinite(objective):
            raise FloatingPointError("Non-finite V2 training objective encountered.")
        objective.backward()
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
            deterministic_gate_mean = float(model.gate_scores().mean().detach().cpu())

        history_rows.append(
            {
                "EPOCH": epoch + 1,
                "TRAIN_PREDICTION_MSE": float(prediction_loss.detach().cpu()),
                "TRAIN_OBJECTIVE": float(objective.detach().cpu()),
                "INNER_VALIDATION_MSE": validation_mse,
                "EFFECTIVE_LAMBDA": effective_lambda,
                "MEAN_GATE_SCORE": deterministic_gate_mean,
            }
        )

        # Model selection begins only after the requested gate penalty has had
        # time to reach its full value. Otherwise an early unpenalized state can
        # win on validation MSE and produce an effectively ungated refit.
        selection_start_epoch = min(
            config.max_epochs,
            max(1, config.warmup_epochs + config.lambda_ramp_epochs),
        )
        if epoch + 1 >= selection_start_epoch:
            if validation_mse < best_validation_mse - config.min_delta:
                best_validation_mse = validation_mse
                best_epoch = epoch + 1
                best_state = {
                    key: value.detach().cpu().clone()
                    for key, value in model.state_dict().items()
                }
                epochs_without_improvement = 0
            else:
                epochs_without_improvement += 1

            if epochs_without_improvement >= config.patience:
                break

    if best_state is None or best_epoch < 1:
        raise RuntimeError("No valid V2 model state was selected.")

    return {
        "best_state": best_state,
        "best_epoch": int(best_epoch),
        "best_validation_mse": float(best_validation_mse),
        "epochs_examined": int(epoch + 1),
        "history": pd.DataFrame(history_rows),
    }


def _refit_for_epochs(
    X_train: pd.DataFrame,
    y_train: pd.Series,
    seed: int,
    lambda_gate: float,
    epochs: int,
    config: SGNNV2Config,
    device: torch.device,
) -> StochasticGateNNV2:
    """Refit on the complete outer-training fold for the selected epoch count."""
    set_seed(seed)
    model = _make_model(X_train.shape[1], config, device)
    optimizer = optim.Adam(model.parameters(), lr=config.learning_rate)
    mse = nn.MSELoss()

    X_train_tensor = _to_tensor(X_train, device)
    y_train_tensor = _to_tensor(y_train, device, column_vector=True)

    for epoch in range(int(epochs)):
        model.train()
        optimizer.zero_grad()
        prediction, gates = model(X_train_tensor, stochastic=True)
        prediction_loss = mse(prediction, y_train_tensor)
        effective_lambda = effective_lambda_at_epoch(
            epoch,
            lambda_gate,
            config.warmup_epochs,
            config.lambda_ramp_epochs,
        )
        objective = prediction_loss + effective_lambda * gates.mean()
        if not torch.isfinite(objective):
            raise FloatingPointError("Non-finite V2 refit objective encountered.")
        objective.backward()
        optimizer.step()

    return model


def train_sgnn_v2(
    X_outer_train: pd.DataFrame,
    y_outer_train: pd.Series,
    X_outer_test: pd.DataFrame,
    y_outer_test: pd.Series,
    continuous_columns: Iterable[str],
    seed: int,
    lambda_gate: float,
    config: SGNNV2Config,
    device: torch.device | str | None = None,
) -> dict[str, Any]:
    """Fit one outer-fold SGNN V2.1 model and evaluate the untouched test fold."""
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
        device if device is not None else ("cuda" if torch.cuda.is_available() else "cpu")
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

    selection_fit = _train_with_validation(
        X_inner_train,
        y_inner_train,
        X_inner_validation,
        y_inner_validation,
        seed=seed,
        lambda_gate=lambda_gate,
        config=config,
        device=resolved_device,
    )

    selected_epoch = int(selection_fit["best_epoch"])

    if config.refit_on_full_outer_train:
        outer_scaler = _fit_scaler(X_outer_train, continuous_columns)
        X_refit_train = _apply_scaler(X_outer_train, outer_scaler)
        X_test_scaled = _apply_scaler(X_outer_test, outer_scaler)
        final_model = _refit_for_epochs(
            X_refit_train,
            y_outer_train,
            seed=seed,
            lambda_gate=lambda_gate,
            epochs=selected_epoch,
            config=config,
            device=resolved_device,
        )
        refit_epochs = selected_epoch
    else:
        outer_scaler = inner_scaler
        X_test_scaled = _apply_scaler(X_outer_test, outer_scaler)
        final_model = _make_model(X_outer_train.shape[1], config, resolved_device)
        final_model.load_state_dict(selection_fit["best_state"])
        refit_epochs = 0

    final_model.eval()
    X_test_tensor = _to_tensor(X_test_scaled, resolved_device)
    with torch.no_grad():
        test_prediction_tensor, _ = final_model(X_test_tensor, stochastic=False)
        gate_scores = final_model.gate_scores().detach().cpu().numpy()

    test_predictions = test_prediction_tensor.detach().cpu().numpy().reshape(-1)
    final_effective_lambda = effective_lambda_at_epoch(
        max(0, selected_epoch - 1),
        lambda_gate,
        config.warmup_epochs,
        config.lambda_ramp_epochs,
    )

    return {
        "metrics": regression_metrics(y_outer_test, test_predictions),
        "predictions": test_predictions,
        "gate_scores": gate_scores,
        "selected_epoch": selected_epoch,
        "epochs_examined": int(selection_fit["epochs_examined"]),
        "refit_epochs": int(refit_epochs),
        "inner_best_validation_mse": float(selection_fit["best_validation_mse"]),
        "final_effective_lambda": float(final_effective_lambda),
        "n_inner_train": int(len(inner_train_indices)),
        "n_inner_validation": int(len(inner_validation_indices)),
        "history": selection_fit["history"],
        "config": config.to_dict(),
    }
