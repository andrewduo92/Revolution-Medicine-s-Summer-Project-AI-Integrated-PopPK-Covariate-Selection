# ============================================================
# Custom Synthetic Cohort Builder v2
# Section 2: truth relationships and rxode2 simulation
# ============================================================

.ccb_apply_truth_v2 <- function(
    pop,
    KA,
    CL,
    VC,
    Q,
    VP,
    effects,
    stress = "none") {

  n <- nrow(pop)

  pars <- data.frame(
    KA = rep(KA, n),
    CL = rep(CL, n),
    VC = rep(VC, n),
    Q = rep(Q, n),
    VP = rep(VP, n),
    stringsAsFactors = FALSE
  )

  if (!nrow(effects)) return(pars)

  for (i in seq_len(nrow(effects))) {
    e <- effects[i, , drop = FALSE]
    covariate <- as.character(e$covariate)
    parameter <- as.character(e$parameter)
    form <- as.character(e$form)

    if (!covariate %in% names(pop)) next
    if (!parameter %in% names(pars)) next

    if (
      identical(stress, "nonlinear_xor") &&
      identical(parameter, "CL") &&
      covariate %in% c("SMOKING_HISTORY", "LIVER_METS")
    ) {
      next
    }

    x <- pop[[covariate]]
    multiplier <- rep(1, n)

    if (identical(form, "power")) {
      ref <- as.numeric(e$reference)
      exponent <- as.numeric(e$effect)
      xnum <- as.numeric(x)
      if (!is.finite(ref) || ref <= 0 || any(!is.finite(xnum)) || any(xnum <= 0)) {
        stop("Power relationships require positive numeric covariates and reference values.")
      }
      multiplier <- (xnum / ref)^exponent
    } else if (identical(form, "binary_multiplier")) {
      active <- as.character(e$reference)
      effect <- as.numeric(e$effect)
      multiplier[as.character(x) == active] <- effect
    } else if (identical(form, "exp_linear")) {
      ref <- as.numeric(e$reference)
      beta <- as.numeric(e$effect)
      xnum <- as.numeric(x)
      if (!is.finite(ref) || any(!is.finite(xnum))) {
        stop("Exponential-linear relationships require numeric covariates and reference values.")
      }
      multiplier <- exp(beta * (xnum - ref))
    } else {
      stop("Unknown truth relationship form: ", form)
    }

    pars[[parameter]] <- pars[[parameter]] * multiplier
  }

  if (identical(stress, "nonlinear_xor")) {
    xor_positive <- pop$SMOKING_HISTORY != pop$LIVER_METS
    pars$CL[xor_positive] <- pars$CL[xor_positive] * 1.30
  }

  pars
}

.ccb_model <- function() {
  if (!requireNamespace("rxode2", quietly = TRUE)) {
    stop("Package rxode2 is required for custom cohort generation.")
  }

  rxode2::rxode2({
    d/dt(depot) = -KA * depot

    d/dt(central) =
      KA * depot -
      (CL / VC) * central -
      (Q / VC) * central +
      (Q / VP) * peripheral

    d/dt(peripheral) =
      (Q / VC) * central -
      (Q / VP) * peripheral

    CP = central / VC
  })
}

.ccb_simulate_v2 <- function(
    pop,
    seed,
    stress,
    KA,
    CL,
    VC,
    Q,
    VP,
    iiv_cl,
    iiv_vc,
    prop_sd,
    dose,
    n_doses,
    tau,
    sample_times,
    effects) {

  set.seed(seed + 1000L)
  n <- nrow(pop)

  if (identical(stress, "high_iiv")) {
    iiv_cl <- max(iiv_cl, 0.944456)
  }

  if (n_doses > 1 && any(abs(sample_times - tau) < 1e-10)) {
    warning(
      "A sampling time equals the dosing interval. Coincident dose/sample times are handled using the solved event sequence; review TAD and interpretation for repeated-dose designs."
    )
  }

  cov_pars <- .ccb_apply_truth_v2(
    pop = pop,
    KA = KA,
    CL = CL,
    VC = VC,
    Q = Q,
    VP = VP,
    effects = effects,
    stress = stress
  )

  eta_cl <- stats::rnorm(n, 0, iiv_cl)
  eta_vc <- stats::rnorm(n, 0, iiv_vc)

  truth <- pop
  truth$ETA_CL_TRUE <- eta_cl
  truth$ETA_VC_TRUE <- eta_vc
  truth$KA_TRUE <- cov_pars$KA
  truth$CL_TRUE <- cov_pars$CL * exp(eta_cl)
  truth$VC_TRUE <- cov_pars$VC * exp(eta_vc)
  truth$Q_TRUE <- cov_pars$Q
  truth$VP_TRUE <- cov_pars$VP

  dose_times <- seq(0, by = tau, length.out = n_doses)
  obs_times <- sort(unique(as.vector(outer(dose_times, sample_times, "+"))))

  model <- .ccb_model()
  event_list <- vector("list", n)
  truth_list <- vector("list", n)
  cov_names <- setdiff(names(pop), "ID")

  for (i in seq_len(n)) {
    pars <- c(
      KA = truth$KA_TRUE[i],
      CL = truth$CL_TRUE[i],
      VC = truth$VC_TRUE[i],
      Q = truth$Q_TRUE[i],
      VP = truth$VP_TRUE[i]
    )

    ev <- rxode2::et(amountUnits = "mg", timeUnits = "hours")

    for (tt in dose_times) {
      ev <- rxode2::et(ev, amt = dose, time = tt, cmt = 1)
    }

    ev <- rxode2::et(ev, time = obs_times)

    sol <- as.data.frame(rxode2::rxSolve(model, pars, ev))
    cp_name <- intersect(c("CP", "cp"), names(sol))
    if (!length(cp_name)) stop("CP was not returned by rxode2.")

    sol_time <- as.numeric(sol$time)

    idx <- vapply(
      obs_times,
      function(tt) {
        hit <- which(abs(sol_time - tt) < 1e-8)
        if (!length(hit)) return(NA_integer_)
        tail(hit, 1)
      },
      integer(1)
    )

    if (anyNA(idx)) stop("Could not recover all requested observation times.")

    ipred <- as.numeric(sol[idx, cp_name[1]])
    if (any(!is.finite(ipred))) stop("Non-finite simulated prediction.")

    eps <- stats::rnorm(length(ipred))
    dv <- ipred * (1 + prop_sd * eps)

    dose_index <- findInterval(obs_times, dose_times)
    dose_index[dose_index < 1] <- 1
    tad <- obs_times - dose_times[dose_index]

    cov_one <- pop[i, cov_names, drop = FALSE]
    dose_cov <- cov_one[rep(1, length(dose_times)), , drop = FALSE]
    obs_cov <- cov_one[rep(1, length(obs_times)), , drop = FALSE]

    dose_df <- data.frame(
      STUDYID = "CUSTOM_SIM",
      USUBJID = sprintf("CUSTOM-%04d", pop$ID[i]),
      ID = pop$ID[i],
      TIME = dose_times,
      TAD = 0,
      DOSESEQ = seq_along(dose_times),
      DV = NA_real_,
      AMT = dose,
      EVID = 1,
      CMT = 1,
      MDV = 1,
      ROUTE = "ORAL",
      SOURCE = "CUSTOM_COHORT",
      stringsAsFactors = FALSE
    )
    dose_df <- cbind(dose_df, dose_cov)

    obs_df <- data.frame(
      STUDYID = "CUSTOM_SIM",
      USUBJID = sprintf("CUSTOM-%04d", pop$ID[i]),
      ID = pop$ID[i],
      TIME = obs_times,
      TAD = tad,
      DOSESEQ = dose_index,
      DV = dv,
      AMT = 0,
      EVID = 0,
      CMT = 2,
      MDV = 0,
      ROUTE = "ORAL",
      SOURCE = "CUSTOM_COHORT",
      stringsAsFactors = FALSE
    )
    obs_df <- cbind(obs_df, obs_cov)

    event_list[[i]] <- rbind(dose_df, obs_df)
    truth_list[[i]] <- data.frame(
      ID = pop$ID[i],
      TIME = obs_times,
      IPRED_TRUE = ipred,
      EPS_PROP = eps,
      DV_SIM = dv,
      stringsAsFactors = FALSE
    )
  }

  event_data <- do.call(rbind, event_list)
  event_data <- event_data[
    order(event_data$ID, event_data$TIME, -event_data$EVID),
    ,
    drop = FALSE
  ]
  rownames(event_data) <- NULL

  record_truth <- do.call(rbind, truth_list)
  rownames(record_truth) <- NULL

  list(
    poppk_dataset = event_data,
    subject_truth = truth,
    record_truth = record_truth,
    dose_times = dose_times,
    observation_times = obs_times,
    iiv_cl_used = iiv_cl,
    iiv_vc_used = iiv_vc
  )
}
