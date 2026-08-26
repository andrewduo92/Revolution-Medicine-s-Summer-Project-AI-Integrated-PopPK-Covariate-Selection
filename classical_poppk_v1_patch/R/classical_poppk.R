# ============================================================
# Classical PopPK v1 integration module
# Validated oral 2CMT workflow adapter for Model_Validation_App_v0_5
#
# Design:
#   Stage 01 fits the FOCEI candidate grid from Model Setup.
#   Stage 02 DOES NOT refit; it formalizes the lowest-BIC valid
#   Stage 01 candidate and copies the selected fit downstream.
#
# This mirrors the validated standalone Oral_2CMT backbone.
# ============================================================

.cp_safe_project_name <- function(x) {
  x <- trimws(as.character(x %||% "project"))
  if (!nzchar(x)) x <- "project"
  x <- gsub("[^A-Za-z0-9._-]+", "_", x)
  x <- gsub("_+", "_", x)
  x
}

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
}

.cp_read_csv_safe <- function(path) {
  if (!file.exists(path)) return(NULL)
  tryCatch(
    utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE),
    error = function(e) NULL
  )
}

.cp_latest_file <- function(paths) {
  paths <- paths[file.exists(paths)]
  if (!length(paths)) return(NULL)
  info <- file.info(paths)
  paths[order(info$mtime, decreasing = TRUE)][1]
}

.cp_find_latest_model_setup <- function(app_root, project_name) {
  project_name <- .cp_safe_project_name(project_name)
  root <- file.path(app_root, "projects", project_name, "model_setup")
  if (!dir.exists(root)) return(NULL)
  files <- list.files(root, pattern = "model_setup\\.yml$", recursive = TRUE, full.names = TRUE)
  .cp_latest_file(files)
}

.cp_default_model_setup <- function() {
  list(
    initial = list(KA = 1, CL = 5, VC = 20, Q = 3, VP = 30),
    iiv_candidates = c("CL_Vc", "CL_Vc_Q_Vp", "CL_Vc_Q_Vp_KA"),
    ruv_candidates = c("proportional", "additive", "combined"),
    selection_criterion = "BIC",
    estimator = "focei"
  )
}

.cp_first_named <- function(x, names_try, default = NULL) {
  if (is.null(x) || !is.list(x)) return(default)
  for (nm in names_try) {
    if (!is.null(x[[nm]])) return(x[[nm]])
  }
  default
}

.cp_load_model_setup <- function(app_root, project_name) {
  out <- .cp_default_model_setup()
  path <- .cp_find_latest_model_setup(app_root, project_name)
  if (is.null(path) || !requireNamespace("yaml", quietly = TRUE)) {
    out$source_path <- NA_character_
    return(out)
  }

  y <- tryCatch(yaml::read_yaml(path), error = function(e) NULL)
  if (is.null(y)) {
    out$source_path <- path
    return(out)
  }

  init <- .cp_first_named(y, c("initial", "initial_estimates", "typical_parameters", "typical"), list())
  for (p in c("KA", "CL", "VC", "Q", "VP")) {
    candidates <- c(p, if (p == "VC") "Vc" else character(), if (p == "VP") "Vp" else character())
    val <- NULL
    for (nm in candidates) {
      if (!is.null(init[[nm]])) {
        val <- suppressWarnings(as.numeric(init[[nm]]))
        break
      }
    }
    if (!is.null(val) && is.finite(val) && val > 0) out$initial[[p]] <- val
  }

  iiv <- .cp_first_named(y, c("iiv_candidates", "IIV_candidates"), NULL)
  if (!is.null(iiv)) {
    iiv <- unlist(iiv, use.names = FALSE)
    iiv <- intersect(as.character(iiv), c("CL_Vc", "CL_Vc_Q_Vp", "CL_Vc_Q_Vp_KA"))
    if (length(iiv)) out$iiv_candidates <- iiv
  }

  ruv <- .cp_first_named(y, c("ruv_candidates", "RUV_candidates"), NULL)
  if (!is.null(ruv)) {
    ruv <- tolower(unlist(ruv, use.names = FALSE))
    ruv <- intersect(as.character(ruv), c("proportional", "additive", "combined"))
    if (length(ruv)) out$ruv_candidates <- ruv
  }

  criterion <- .cp_first_named(y, c("selection_criterion", "criterion"), NULL)
  if (is.null(criterion) && is.list(y$selection)) criterion <- y$selection$criterion
  if (!is.null(criterion) && toupper(as.character(criterion)[1]) %in% c("AIC", "BIC")) {
    out$selection_criterion <- toupper(as.character(criterion)[1])
  }

  out$source_path <- path
  out
}

.cp_prepare_pk_data <- function(data) {
  if (is.null(data) || !is.data.frame(data) || !nrow(data)) {
    stop("No active PopPK dataset is available. Load or check out a cohort first.")
  }

  x <- data
  names(x) <- toupper(names(x))

  required <- c("ID", "TIME", "DV", "AMT", "EVID")
  missing <- setdiff(required, names(x))
  if (length(missing)) {
    stop("Classical PopPK requires columns: ", paste(required, collapse = ", "),
         ". Missing: ", paste(missing, collapse = ", "))
  }

  if (!"CMT" %in% names(x)) x$CMT <- ifelse(as.numeric(x$EVID) == 1, 1, 2)
  if (!"MDV" %in% names(x)) x$MDV <- ifelse(as.numeric(x$EVID) == 1 | is.na(x$DV), 1, 0)

  id_original <- x$ID
  id_num <- suppressWarnings(as.integer(as.character(id_original)))
  if (anyNA(id_num)) id_num <- as.integer(factor(id_original, levels = unique(id_original)))

  out <- data.frame(
    ID = id_num,
    TIME = suppressWarnings(as.numeric(x$TIME)),
    DV = suppressWarnings(as.numeric(x$DV)),
    AMT = suppressWarnings(as.numeric(x$AMT)),
    EVID = suppressWarnings(as.integer(x$EVID)),
    CMT = suppressWarnings(as.integer(x$CMT)),
    MDV = suppressWarnings(as.integer(x$MDV)),
    stringsAsFactors = FALSE
  )

  bad_core <- !is.finite(out$ID) | !is.finite(out$TIME) | !is.finite(out$EVID) |
    !is.finite(out$CMT) | !is.finite(out$MDV)
  if (any(bad_core)) stop("Non-finite values were found in required structural columns.")

  dose_bad <- out$EVID == 1 & !is.finite(out$AMT)
  if (any(dose_bad)) stop("One or more dose records have missing/non-finite AMT.")

  obs_bad <- out$EVID == 0 & out$MDV == 0 & !is.finite(out$DV)
  if (any(obs_bad)) stop("One or more modeled observation records have missing/non-finite DV.")

  out <- out[order(out$ID, out$TIME, -out$EVID), , drop = FALSE]
  rownames(out) <- NULL
  out
}

.cp_readiness <- function(data) {
  if (is.null(data) || !is.data.frame(data) || !nrow(data)) {
    return(data.frame(check = "Active dataset", status = "MISSING", detail = "Load a cohort first."))
  }
  nms <- toupper(names(data))
  rows <- lapply(c("ID", "TIME", "DV", "AMT", "EVID"), function(nm) {
    data.frame(check = paste(nm, "column"), status = if (nm %in% nms) "PASS" else "FAIL",
               detail = if (nm %in% nms) "Detected" else "Missing", stringsAsFactors = FALSE)
  })
  if ("ROUTE" %in% nms) {
    route <- unique(toupper(as.character(data[[which(nms == "ROUTE")[1]]])))
    route <- route[!is.na(route) & nzchar(route)]
    ok <- !length(route) || all(route %in% c("ORAL", "PO"))
    rows[[length(rows) + 1]] <- data.frame(
      check = "Validated route",
      status = if (ok) "PASS" else "REVIEW",
      detail = if (!length(route)) "Route not populated" else paste(route, collapse = ", "),
      stringsAsFactors = FALSE
    )
  }
  eta_leak <- any(grepl("^ETA", nms))
  rows[[length(rows) + 1]] <- data.frame(
    check = "ETA leakage",
    status = if (!eta_leak) "PASS" else "FAIL",
    detail = if (!eta_leak) "No ETA columns detected" else "ETA-like columns detected",
    stringsAsFactors = FALSE
  )
  do.call(rbind, rows)
}

.cp_build_oral_model <- function(initial, iiv_structure, residual_error) {
  iiv_structure <- match.arg(iiv_structure, c("CL_Vc", "CL_Vc_Q_Vp", "CL_Vc_Q_Vp_KA"))
  residual_error <- match.arg(residual_error, c("proportional", "additive", "combined"))

  has_eta_ka <- iiv_structure == "CL_Vc_Q_Vp_KA"
  has_eta_cl <- TRUE
  has_eta_vc <- TRUE
  has_eta_q <- iiv_structure %in% c("CL_Vc_Q_Vp", "CL_Vc_Q_Vp_KA")
  has_eta_vp <- has_eta_q

  ini_lines <- c(
    sprintf("tka <- %.15g", log(initial$KA)),
    sprintf("tcl <- %.15g", log(initial$CL)),
    sprintf("tvc <- %.15g", log(initial$VC)),
    sprintf("tq <- %.15g", log(initial$Q)),
    sprintf("tvp <- %.15g", log(initial$VP))
  )
  omega <- character()
  if (has_eta_ka) omega <- c(omega, "eta_ka ~ 0.05")
  if (has_eta_cl) omega <- c(omega, "eta_cl ~ 0.10")
  if (has_eta_vc) omega <- c(omega, "eta_vc ~ 0.10")
  if (has_eta_q) omega <- c(omega, "eta_q ~ 0.10")
  if (has_eta_vp) omega <- c(omega, "eta_vp ~ 0.10")

  residual_ini <- switch(
    residual_error,
    proportional = "prop.sd <- 0.15",
    additive = "add.sd <- 0.1",
    combined = c("prop.sd <- 0.15", "add.sd <- 0.1")
  )

  model_lines <- c(
    if (has_eta_ka) "KA <- exp(tka + eta_ka)" else "KA <- exp(tka)",
    "CL <- exp(tcl + eta_cl)",
    "Vc <- exp(tvc + eta_vc)",
    if (has_eta_q) "Q <- exp(tq + eta_q)" else "Q <- exp(tq)",
    if (has_eta_vp) "Vp <- exp(tvp + eta_vp)" else "Vp <- exp(tvp)",
    "k10 <- CL / Vc",
    "k12 <- Q / Vc",
    "k21 <- Q / Vp",
    "d/dt(depot) = -KA * depot",
    "d/dt(centr) = KA * depot - k10 * centr - k12 * centr + k21 * peri",
    "d/dt(peri) = k12 * centr - k21 * peri",
    "cp = centr / Vc",
    switch(
      residual_error,
      proportional = "cp ~ prop(prop.sd)",
      additive = "cp ~ add(add.sd)",
      combined = "cp ~ add(add.sd) + prop(prop.sd)"
    )
  )

  txt <- paste0(
    "function() {\n  ini({\n",
    paste0("    ", c(ini_lines, omega, residual_ini), collapse = "\n"),
    "\n  })\n  model({\n",
    paste0("    ", model_lines, collapse = "\n"),
    "\n  })\n}"
  )
  eval(parse(text = txt))
}

.cp_extract_fixed <- function(fit) {
  fx <- tryCatch(nlmixr2est::fixef(fit), error = function(e) NULL)
  get <- function(nm, exponentiate = FALSE) {
    if (is.null(fx) || !nm %in% names(fx) || !is.finite(fx[[nm]])) return(NA_real_)
    z <- as.numeric(fx[[nm]])
    if (exponentiate) exp(z) else z
  }
  data.frame(
    KA_est = get("tka", TRUE), CL_est = get("tcl", TRUE), VC_est = get("tvc", TRUE),
    Q_est = get("tq", TRUE), VP_est = get("tvp", TRUE),
    prop_sd_est = get("prop.sd"), add_sd_est = get("add.sd"),
    stringsAsFactors = FALSE
  )
}

.cp_fit_stat <- function(fit, stat) {
  tryCatch({
    if (stat == "OBJF") {
      z <- fit$objf %||% fit$objective
      as.numeric(z)[1]
    } else if (stat == "AIC") {
      as.numeric(stats::AIC(fit))[1]
    } else {
      as.numeric(stats::BIC(fit))[1]
    }
  }, error = function(e) NA_real_)
}

.cp_validity <- function(param_row) {
  checks <- c(
    is.finite(param_row$KA_est) && param_row$KA_est > 0.1 && param_row$KA_est < 5,
    is.finite(param_row$CL_est) && param_row$CL_est > 0.5 && param_row$CL_est < 20,
    is.finite(param_row$VC_est) && param_row$VC_est > 2 && param_row$VC_est < 100,
    is.finite(param_row$Q_est) && param_row$Q_est > 0.1 && param_row$Q_est < 20,
    is.finite(param_row$VP_est) && param_row$VP_est > 2 && param_row$VP_est < 150
  )
  all(checks)
}

.cp_fit_candidate <- function(pk_data, initial, iiv_structure, residual_error, candidate_id, fit_file) {
  if (!requireNamespace("nlmixr2est", quietly = TRUE)) stop("Package nlmixr2est is required.")
  if (!requireNamespace("rxode2", quietly = TRUE)) stop("Package rxode2 is required.")

  model_fun <- .cp_build_oral_model(initial, iiv_structure, residual_error)
  ctrl <- nlmixr2est::foceiControl(
    print = 0,
    maxOuterIterations = 5000,
    maxInnerIterations = 1000,
    seed = 20260706
  )
  started <- Sys.time()
  err <- NA_character_
  fit <- tryCatch(
    nlmixr2est::nlmixr2(model_fun, data = pk_data, est = "focei", control = ctrl),
    error = function(e) {
      err <<- conditionMessage(e)
      NULL
    }
  )
  runtime <- as.numeric(difftime(Sys.time(), started, units = "mins"))
  if (!is.null(fit)) saveRDS(fit, fit_file)

  params <- if (is.null(fit)) {
    data.frame(KA_est = NA_real_, CL_est = NA_real_, VC_est = NA_real_, Q_est = NA_real_,
               VP_est = NA_real_, prop_sd_est = NA_real_, add_sd_est = NA_real_)
  } else .cp_extract_fixed(fit)
  valid <- !is.null(fit) && .cp_validity(params)

  cbind(
    data.frame(
      candidate_id = candidate_id,
      estimator = "focei",
      iiv_structure = iiv_structure,
      residual_error = residual_error,
      fit_success = !is.null(fit),
      fit_valid = valid,
      error_message = err,
      OBJF = if (is.null(fit)) NA_real_ else .cp_fit_stat(fit, "OBJF"),
      AIC = if (is.null(fit)) NA_real_ else .cp_fit_stat(fit, "AIC"),
      BIC = if (is.null(fit)) NA_real_ else .cp_fit_stat(fit, "BIC"),
      runtime_min = runtime,
      fit_file = if (!is.null(fit)) fit_file else NA_character_,
      stringsAsFactors = FALSE
    ),
    params
  )
}

.cp_run_stage01 <- function(app_root, project_name, data, setup, iiv_candidates, ruv_candidates) {
  pk_data <- .cp_prepare_pk_data(data)
  project <- .cp_safe_project_name(project_name)
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  run_root <- file.path(app_root, "projects", project, "classical_poppk",
                        "01_Base_Model_Development", paste0("run_", stamp))
  fits_dir <- file.path(run_root, "Results", "Fits")
  tables_dir <- file.path(run_root, "Results", "Tables")
  dir.create(fits_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)

  utils::write.csv(pk_data, file.path(tables_dir, "oral_2cmt_nlmixr2_dataset.csv"), row.names = FALSE, na = "")
  utils::write.csv(data.frame(
    n_subjects = length(unique(pk_data$ID)),
    n_rows = nrow(pk_data),
    n_dose_records = sum(pk_data$EVID == 1),
    n_observation_records = sum(pk_data$EVID == 0),
    stringsAsFactors = FALSE
  ), file.path(tables_dir, "oral_2cmt_nlmixr2_dataset_check.csv"), row.names = FALSE)

  plan <- expand.grid(
    residual_error = ruv_candidates,
    iiv_structure = iiv_candidates,
    stringsAsFactors = FALSE
  )
  plan$candidate_id <- paste("FOCEi", plan$residual_error, plan$iiv_structure, sep = "__")
  utils::write.csv(plan, file.path(tables_dir, "oral_2cmt_base_model_candidate_plan.csv"), row.names = FALSE)

  results <- vector("list", nrow(plan))
  for (i in seq_len(nrow(plan))) {
    safe_id <- gsub("[^A-Za-z0-9_]+", "_", plan$candidate_id[i])
    results[[i]] <- .cp_fit_candidate(
      pk_data = pk_data,
      initial = setup$initial,
      iiv_structure = plan$iiv_structure[i],
      residual_error = plan$residual_error[i],
      candidate_id = plan$candidate_id[i],
      fit_file = file.path(fits_dir, paste0(safe_id, ".rds"))
    )
  }
  comparison <- do.call(rbind, results)
  comparison <- comparison[order(comparison$BIC, comparison$AIC, na.last = TRUE), , drop = FALSE]
  utils::write.csv(comparison,
                   file.path(tables_dir, "focei_base_model_comparison_oral_2cmt.csv"),
                   row.names = FALSE, na = "")

  valid <- comparison[comparison$fit_success & comparison$fit_valid & is.finite(comparison$BIC), , drop = FALSE]
  if (nrow(valid)) {
    selected <- valid[order(valid$BIC, valid$AIC), , drop = FALSE][1, , drop = FALSE]
    selected$selection_rule <- "Lowest BIC among valid FOCEi candidates"
    selected_fit <- readRDS(selected$fit_file[1])
    selected_path <- file.path(fits_dir, "selected_focei_base_model_oral_2cmt.rds")
    saveRDS(selected_fit, selected_path)
    selected$selected_fit_file <- selected_path
  } else {
    selected <- data.frame(
      candidate_id = NA_character_, selection_rule = "No valid FOCEi candidate",
      selected_fit_file = NA_character_, stringsAsFactors = FALSE
    )
  }
  utils::write.csv(selected,
                   file.path(tables_dir, "selected_focei_base_model_summary_oral_2cmt.csv"),
                   row.names = FALSE, na = "")

  list(run_root = run_root, comparison = comparison, selected = selected,
       pk_data = pk_data, tables_dir = tables_dir, fits_dir = fits_dir)
}

.cp_finalize_stage02 <- function(app_root, project_name, stage01) {
  if (is.null(stage01) || is.null(stage01$comparison)) stop("Run Stage 01 first.")
  comparison <- stage01$comparison
  valid <- comparison[comparison$fit_success & comparison$fit_valid & is.finite(comparison$BIC), , drop = FALSE]
  if (!nrow(valid)) stop("Stage 01 contains no valid FOCEI candidate for Stage 02 selection.")
  valid <- valid[order(valid$BIC, valid$AIC), , drop = FALSE]
  selected <- valid[1, , drop = FALSE]

  project <- .cp_safe_project_name(project_name)
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  root <- file.path(app_root, "projects", project, "classical_poppk",
                    "02_IIV_RUV_FOCEI", paste0("run_", stamp))
  fits <- file.path(root, "Fits")
  tables <- file.path(root, "Tables")
  dir.create(fits, recursive = TRUE, showWarnings = FALSE)
  dir.create(tables, recursive = TRUE, showWarnings = FALSE)

  selected_dest <- file.path(fits, "oral_2cmt_iiv_ruv_focei_selected_fit.rds")
  if (!is.na(selected$fit_file[1]) && file.exists(selected$fit_file[1])) {
    file.copy(selected$fit_file[1], selected_dest, overwrite = TRUE)
  }

  selected$selected_fit_source <- selected$fit_file
  selected$selected_fit_destination <- selected_dest
  selected$selection_rule <- "Lowest BIC among valid FOCEi candidates"
  selected$selection_consistency <- "selected_candidate_matches_lowest_BIC_valid_FOCEi_candidate"
  selected$stage_status <- "COMPLETE"

  iiv <- do.call(rbind, lapply(split(valid, valid$iiv_structure), function(z) {
    z <- z[order(z$BIC, z$AIC), , drop = FALSE]
    data.frame(
      iiv_structure = z$iiv_structure[1],
      best_candidate_id = z$candidate_id[1],
      best_residual_error = z$residual_error[1],
      best_OBJF = z$OBJF[1], best_AIC = z$AIC[1], best_BIC = z$BIC[1],
      stringsAsFactors = FALSE
    )
  }))
  iiv <- iiv[order(iiv$best_BIC), , drop = FALSE]
  iiv$delta_BIC <- iiv$best_BIC - min(iiv$best_BIC)
  iiv$decision <- ifelse(iiv$iiv_structure == selected$iiv_structure[1], "Selected", "Not selected")

  ruv <- do.call(rbind, lapply(split(valid, valid$residual_error), function(z) {
    z <- z[order(z$BIC, z$AIC), , drop = FALSE]
    data.frame(
      residual_error = z$residual_error[1],
      best_candidate_id = z$candidate_id[1],
      best_iiv_structure = z$iiv_structure[1],
      best_OBJF = z$OBJF[1], best_AIC = z$AIC[1], best_BIC = z$BIC[1],
      stringsAsFactors = FALSE
    )
  }))
  ruv <- ruv[order(ruv$best_BIC), , drop = FALSE]
  ruv$delta_BIC <- ruv$best_BIC - min(ruv$best_BIC)
  ruv$decision <- ifelse(ruv$residual_error == selected$residual_error[1], "Selected", "Not selected")

  utils::write.csv(selected, file.path(tables, "final_iiv_ruv_selection.csv"), row.names = FALSE, na = "")
  utils::write.csv(iiv, file.path(tables, "iiv_model_comparison.csv"), row.names = FALSE, na = "")
  utils::write.csv(ruv, file.path(tables, "ruv_model_comparison.csv"), row.names = FALSE, na = "")
  utils::write.csv(comparison, file.path(tables, "candidate_model_summary.csv"), row.names = FALSE, na = "")

  interp <- data.frame(
    stage_status = "COMPLETE",
    selected_candidate_id = selected$candidate_id[1],
    selected_iiv_structure = selected$iiv_structure[1],
    selected_ruv_structure = selected$residual_error[1],
    estimator = selected$estimator[1],
    selection_rule = selected$selection_rule[1],
    selection_consistency = selected$selection_consistency[1],
    recommended_downstream_action = "Use selected artifact for downstream classical validation.",
    stringsAsFactors = FALSE
  )
  utils::write.csv(interp, file.path(tables, "final_iiv_ruv_focei_interpretation.csv"), row.names = FALSE)

  list(run_root = root, selected = selected, iiv = iiv, ruv = ruv, tables_dir = tables)
}

.cp_backbone_status <- function(app_root) {
  repo <- dirname(app_root)
  root <- file.path(repo, "Model_Validation", "Oral_2CMT")
  data.frame(
    stage = c(
      "01 Base Model", "02 IIV / RUV / FOCEI", "03 Parameter Uncertainty",
      "04 GOF", "05 ETA / Shrinkage", "06 VPC", "07 Bootstrap", "08 NPDE",
      "09 SCM", "10 Qualification / ETA Export"
    ),
    backbone = c(
      "01_Base_Model_Development", "02_IIV_RUV_FOCEI", "03_Parameter_Uncertainty",
      "04_GOF", "07_Final_Model_Qualification", "05_VPC", "07_Final_Model_Qualification",
      "08_Classical_NPDE", "06_SCM", "07_Final_Model_Qualification"
    ),
    available = c(
      dir.exists(file.path(root, "01_Base_Model_Development")),
      dir.exists(file.path(root, "02_IIV_RUV_FOCEI")),
      dir.exists(file.path(root, "03_Parameter_Uncertainty")),
      dir.exists(file.path(root, "04_GOF")),
      dir.exists(file.path(root, "07_Final_Model_Qualification")),
      dir.exists(file.path(root, "05_VPC")),
      dir.exists(file.path(root, "07_Final_Model_Qualification")),
      dir.exists(file.path(root, "08_Classical_NPDE")),
      dir.exists(file.path(root, "06_SCM")),
      dir.exists(file.path(root, "07_Final_Model_Qualification"))
    ),
    stringsAsFactors = FALSE
  )
}

classical_poppk_ui <- function(id) {
  ns <- shiny::NS(id)
  stage_names <- c(
    "01 Base Model", "02 IIV / RUV / FOCEI", "03 Parameter Uncertainty", "04 GOF",
    "05 ETA / Shrinkage", "06 VPC", "07 Bootstrap", "08 NPDE", "09 SCM",
    "10 Qualification / ETA Export"
  )

  shiny::tagList(
    shiny::div(
      class = "section-card",
      shiny::h4("Classical PopPK workflow"),
      shiny::p(class = "subtle",
        "Project runs use the active cohort and saved Model Setup. The validated Oral_2CMT backbone remains read-only provenance."),
      shiny::div(
        style = "display:flex;gap:8px;flex-wrap:wrap;",
        lapply(seq_along(stage_names), function(i) {
          shiny::actionLink(ns(paste0("goto_", i)), stage_names[i], class = "step classical-step-nav")
        })
      )
    ),

    shiny::tabsetPanel(
      id = ns("stage_tabs"),
      selected = "01 Base Model",

      shiny::tabPanel(
        "01 Base Model",
        shiny::br(),
        shiny::fluidRow(
          shiny::column(4, shiny::div(class = "section-card", shiny::h4("Model input"), shiny::verbatimTextOutput(ns("input_summary")))),
          shiny::column(4, shiny::div(class = "section-card", shiny::h4("Readiness"), DT::DTOutput(ns("readiness_table")))),
          shiny::column(4, shiny::div(class = "section-card", shiny::h4("Model Setup"), shiny::verbatimTextOutput(ns("setup_summary"))))
        ),
        shiny::div(
          class = "section-card",
          shiny::h4("FOCEI candidate grid"),
          shiny::checkboxGroupInput(ns("iiv_candidates"), "IIV structures",
            choices = c("CL + Vc" = "CL_Vc", "CL + Vc + Q + Vp" = "CL_Vc_Q_Vp",
                        "CL + Vc + Q + Vp + KA" = "CL_Vc_Q_Vp_KA"),
            selected = c("CL_Vc", "CL_Vc_Q_Vp", "CL_Vc_Q_Vp_KA")),
          shiny::checkboxGroupInput(ns("ruv_candidates"), "RUV structures",
            choices = c("Proportional" = "proportional", "Additive" = "additive", "Combined" = "combined"),
            selected = c("proportional", "additive", "combined")),
          shiny::p(class = "subtle", "This may take several minutes because each checked combination is a separate FOCEI fit."),
          shiny::actionButton(ns("run_stage01"), "Run Base Model Candidate Grid", class = "btn-primary"),
          shiny::br(), shiny::br(),
          shiny::verbatimTextOutput(ns("stage01_status")),
          DT::DTOutput(ns("stage01_table")),
          shiny::plotOutput(ns("stage01_bic_plot"), height = "340px")
        )
      ),

      shiny::tabPanel(
        "02 IIV / RUV / FOCEI",
        shiny::br(),
        shiny::div(
          class = "section-card",
          shiny::h4("Formalize Stage 01 selection"),
          shiny::p("This stage does not refit the model. It summarizes the valid Stage 01 candidates, selects the lowest-BIC candidate, and copies the selected fit artifact downstream."),
          shiny::actionButton(ns("finalize_stage02"), "Finalize IIV / RUV / FOCEI", class = "btn-primary"),
          shiny::br(), shiny::br(),
          shiny::verbatimTextOutput(ns("stage02_status"))
        ),
        shiny::fluidRow(
          shiny::column(6, shiny::div(class = "section-card", shiny::h4("Best model by IIV structure"), DT::DTOutput(ns("iiv_table")))),
          shiny::column(6, shiny::div(class = "section-card", shiny::h4("Best model by RUV structure"), DT::DTOutput(ns("ruv_table"))))
        ),
        shiny::div(class = "section-card", shiny::h4("Selected model"), DT::DTOutput(ns("selected_table")))
      ),

      shiny::tabPanel("03 Parameter Uncertainty", shiny::br(), shiny::div(class = "section-card", shiny::h4("03 Parameter Uncertainty"), shiny::p("Next integration stage. Existing validated backend will be reused."))),
      shiny::tabPanel("04 GOF", shiny::br(), shiny::div(class = "section-card", shiny::h4("04 GOF"), shiny::p("Next integration stage. Existing validated backend will be reused."))),
      shiny::tabPanel("05 ETA / Shrinkage", shiny::br(), shiny::div(class = "section-card", shiny::h4("05 ETA / Shrinkage"), shiny::p("Next integration stage. This stage will also create the subject-level ETA export for AI."))),
      shiny::tabPanel("06 VPC", shiny::br(), shiny::div(class = "section-card", shiny::h4("06 VPC"), shiny::p("Existing validated VPC backend will be reused."))),
      shiny::tabPanel("07 Bootstrap", shiny::br(), shiny::div(class = "section-card", shiny::h4("07 Bootstrap"), shiny::p("Existing final-bootstrap backend will be reused with configurable replicate count."))),
      shiny::tabPanel("08 NPDE", shiny::br(), shiny::div(class = "section-card", shiny::h4("08 NPDE"), shiny::p("Existing validated classical NPDE workflow will be reused."))),
      shiny::tabPanel("09 SCM", shiny::br(), shiny::div(class = "section-card", shiny::h4("09 SCM"), shiny::p("Existing robust classical SCM backend will be reused."))),
      shiny::tabPanel("10 Qualification / ETA Export", shiny::br(), shiny::div(class = "section-card", shiny::h4("10 Qualification / ETA Export"), shiny::p("Final classical qualification and AI handoff will be integrated here."))),
      shiny::tabPanel("Backbone Status", shiny::br(), shiny::div(class = "section-card", shiny::h4("Validated backbone availability"), DT::DTOutput(ns("backbone_table"))))
    )
  )
}

classical_poppk_server <- function(id, app_root, data_reactive, project_name_reactive) {
  shiny::moduleServer(id, function(input, output, session) {
    stage01 <- shiny::reactiveVal(NULL)
    stage02 <- shiny::reactiveVal(NULL)
    stage01_status <- shiny::reactiveVal("Not run for this project session.")
    stage02_status <- shiny::reactiveVal("Not finalized for this project session.")

    setup <- shiny::reactive({
      .cp_load_model_setup(app_root, project_name_reactive())
    })

    for (i in 1:10) {
      local({
        ii <- i
        shiny::observeEvent(input[[paste0("goto_", ii)]], {
          target <- c(
            "01 Base Model", "02 IIV / RUV / FOCEI", "03 Parameter Uncertainty", "04 GOF",
            "05 ETA / Shrinkage", "06 VPC", "07 Bootstrap", "08 NPDE", "09 SCM",
            "10 Qualification / ETA Export"
          )[ii]
          shiny::updateTabsetPanel(session, "stage_tabs", selected = target)
        })
      })
    }

    shiny::observe({
      s <- setup()
      shiny::updateCheckboxGroupInput(session, "iiv_candidates", selected = s$iiv_candidates)
      shiny::updateCheckboxGroupInput(session, "ruv_candidates", selected = s$ruv_candidates)
    })

    output$input_summary <- shiny::renderText({
      d <- data_reactive()
      if (is.null(d) || !is.data.frame(d) || !nrow(d)) return("No active dataset.")
      nms <- toupper(names(d))
      id_col <- if ("ID" %in% nms) which(nms == "ID")[1] else NA_integer_
      evid_col <- if ("EVID" %in% nms) which(nms == "EVID")[1] else NA_integer_
      nsub <- if (is.finite(id_col)) length(unique(d[[id_col]])) else NA_integer_
      ndose <- if (is.finite(evid_col)) sum(suppressWarnings(as.numeric(d[[evid_col]])) == 1, na.rm = TRUE) else NA_integer_
      nobs <- if (is.finite(evid_col)) sum(suppressWarnings(as.numeric(d[[evid_col]])) == 0, na.rm = TRUE) else NA_integer_
      paste0(
        "Project: ", .cp_safe_project_name(project_name_reactive()), "\n",
        "Subjects: ", nsub, "\n",
        "Rows: ", nrow(d), "\n",
        "Dose records: ", ndose, "\n",
        "Observation records: ", nobs
      )
    })

    output$readiness_table <- DT::renderDT({
      DT::datatable(.cp_readiness(data_reactive()), rownames = FALSE,
                    options = list(dom = "t", paging = FALSE))
    })

    output$setup_summary <- shiny::renderText({
      s <- setup()
      paste0(
        "Source: ", s$source_path %||% "validated defaults", "\n\n",
        "Initial values\n",
        "KA = ", s$initial$KA, "\nCL = ", s$initial$CL, "\nVc = ", s$initial$VC,
        "\nQ = ", s$initial$Q, "\nVp = ", s$initial$VP, "\n\n",
        "IIV: ", paste(s$iiv_candidates, collapse = ", "), "\n",
        "RUV: ", paste(s$ruv_candidates, collapse = ", "), "\n",
        "Selection: ", s$selection_criterion
      )
    })

    output$backbone_table <- DT::renderDT({
      DT::datatable(.cp_backbone_status(app_root), rownames = FALSE,
                    options = list(dom = "t", paging = FALSE))
    })

    shiny::observeEvent(input$run_stage01, {
      shiny::req(length(input$iiv_candidates) > 0, length(input$ruv_candidates) > 0)
      stage01_status("Running FOCEI candidate grid...")
      stage02(NULL)
      stage02_status("Stage 01 changed; Stage 02 must be finalized again.")

      ans <- tryCatch(
        shiny::withProgress(message = "Classical PopPK Stage 01", value = 0.1, {
          out <- .cp_run_stage01(
            app_root = app_root,
            project_name = project_name_reactive(),
            data = data_reactive(),
            setup = setup(),
            iiv_candidates = input$iiv_candidates,
            ruv_candidates = input$ruv_candidates
          )
          shiny::incProgress(0.9)
          out
        }),
        error = function(e) e
      )

      if (inherits(ans, "error")) {
        stage01(NULL)
        stage01_status(paste0("ERROR: ", conditionMessage(ans)))
        shiny::showNotification(conditionMessage(ans), type = "error", duration = NULL)
      } else {
        stage01(ans)
        selected <- ans$selected
        msg <- paste0(
          "COMPLETE\nSaved: ", ans$run_root,
          if (!is.null(selected$candidate_id) && !is.na(selected$candidate_id[1]))
            paste0("\nSelected provisional candidate: ", selected$candidate_id[1]) else "\nNo valid candidate selected."
        )
        stage01_status(msg)
        shiny::showNotification("Base model candidate grid complete.", type = "message")
      }
    })

    output$stage01_status <- shiny::renderText(stage01_status())
    output$stage01_table <- DT::renderDT({
      x <- stage01()
      if (is.null(x)) return(NULL)
      DT::datatable(x$comparison, rownames = FALSE, filter = "top", options = list(scrollX = TRUE, pageLength = 10))
    })
    output$stage01_bic_plot <- shiny::renderPlot({
      x <- stage01()
      shiny::req(!is.null(x), nrow(x$comparison) > 0)
      z <- x$comparison
      ok <- is.finite(z$BIC)
      shiny::req(any(ok))
      z <- z[ok, , drop = FALSE]
      ord <- order(z$BIC, decreasing = TRUE)
      graphics::par(mar = c(8, 4, 2, 1))
      graphics::barplot(z$BIC[ord], names.arg = z$candidate_id[ord], las = 2,
                        ylab = "BIC", main = "FOCEI candidate comparison")
    })

    shiny::observeEvent(input$finalize_stage02, {
      x <- stage01()
      if (is.null(x)) {
        shiny::showNotification("Run 01 Base Model first.", type = "warning")
        return()
      }
      ans <- tryCatch(
        .cp_finalize_stage02(app_root, project_name_reactive(), x),
        error = function(e) e
      )
      if (inherits(ans, "error")) {
        stage02(NULL)
        stage02_status(paste0("ERROR: ", conditionMessage(ans)))
      } else {
        stage02(ans)
        stage02_status(paste0(
          "COMPLETE\nSaved: ", ans$run_root,
          "\nSelected: ", ans$selected$candidate_id[1],
          "\nIIV: ", ans$selected$iiv_structure[1],
          "\nRUV: ", ans$selected$residual_error[1],
          "\nBIC: ", signif(ans$selected$BIC[1], 6)
        ))
        shiny::showNotification("IIV / RUV / FOCEI selection finalized.", type = "message")
      }
    })

    output$stage02_status <- shiny::renderText(stage02_status())
    output$iiv_table <- DT::renderDT({
      x <- stage02(); if (is.null(x)) return(NULL)
      DT::datatable(x$iiv, rownames = FALSE, options = list(dom = "t", paging = FALSE))
    })
    output$ruv_table <- DT::renderDT({
      x <- stage02(); if (is.null(x)) return(NULL)
      DT::datatable(x$ruv, rownames = FALSE, options = list(dom = "t", paging = FALSE))
    })
    output$selected_table <- DT::renderDT({
      x <- stage02(); if (is.null(x)) return(NULL)
      DT::datatable(x$selected, rownames = FALSE, options = list(scrollX = TRUE, dom = "t", paging = FALSE))
    })

    list(stage01 = stage01, stage02 = stage02)
  })
}

classical_poppk_backend_smoke <- function() {
  d <- data.frame(
    ID = rep(1:4, each = 3),
    TIME = rep(c(0, 1, 4), 4),
    DV = rep(c(NA, 1.2, 0.5), 4),
    AMT = rep(c(100, 0, 0), 4),
    EVID = rep(c(1, 0, 0), 4),
    CMT = rep(c(1, 2, 2), 4),
    MDV = rep(c(1, 0, 0), 4),
    ROUTE = "ORAL"
  )
  x <- .cp_prepare_pk_data(d)
  r <- .cp_readiness(d)
  out <- data.frame(
    subjects = length(unique(x$ID)),
    records = nrow(x),
    dose_records = sum(x$EVID == 1),
    observation_records = sum(x$EVID == 0),
    readiness_fail = sum(r$status == "FAIL"),
    stringsAsFactors = FALSE
  )
  out$PASS <- out$subjects == 4 && out$records == 12 && out$dose_records == 4 &&
    out$observation_records == 8 && out$readiness_fail == 0
  out
}
