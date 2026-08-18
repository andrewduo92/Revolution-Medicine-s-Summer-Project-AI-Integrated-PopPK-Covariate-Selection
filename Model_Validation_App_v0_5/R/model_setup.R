# ============================================================
# Model Validation App v0.5
# 03 Model Setup v1
#
# Validated workflow target:
#   Oral two-compartment model, first-order absorption,
#   linear elimination, nlmixr2 / FOCEI.
#
# NONMEM export is an interoperability template only. The active
# validated execution engine in this application remains nlmixr2.
# ============================================================

.ms_or <- function(x, y) {
  if (is.null(x) || !length(x)) y else x
}

.ms_safe_name <- function(x) {
  x <- trimws(.ms_or(x, ""))
  if (!nzchar(x)) return("")
  x <- gsub("[^A-Za-z0-9._-]+", "_", x)
  gsub("^_+|_+$", "", x)
}

.ms_id_column <- function(data) {
  hit <- intersect(c("ID", "USUBJID", "SUBJID"), names(data))
  if (!length(hit)) return(NA_character_)
  hit[[1]]
}

.ms_observations <- function(data) {
  if (is.null(data) || !nrow(data)) return(data.frame())
  keep <- rep(TRUE, nrow(data))
  if ("EVID" %in% names(data)) {
    keep <- keep & (is.na(data$EVID) | data$EVID == 0)
  }
  if ("MDV" %in% names(data)) {
    keep <- keep & (is.na(data$MDV) | data$MDV == 0)
  }
  if ("DV" %in% names(data)) {
    keep <- keep & is.finite(suppressWarnings(as.numeric(data$DV)))
  }
  data[keep, , drop = FALSE]
}

.ms_dataset_summary <- function(data, dataset_name = "") {
  if (is.null(data) || !nrow(data)) {
    return(data.frame(
      metric = c("Dataset", "Subjects", "Total records", "Dose records", "Observations", "Time range", "Route", "Dose levels"),
      value = c(.ms_or(dataset_name, "No active dataset"), "0", "0", "0", "0", "-", "-", "-"),
      stringsAsFactors = FALSE
    ))
  }

  id_col <- .ms_id_column(data)
  n_subj <- if (is.na(id_col)) NA_integer_ else length(unique(data[[id_col]]))
  n_dose <- if ("EVID" %in% names(data)) sum(data$EVID == 1, na.rm = TRUE) else if ("AMT" %in% names(data)) sum(suppressWarnings(as.numeric(data$AMT)) > 0, na.rm = TRUE) else NA_integer_
  obs <- .ms_observations(data)
  n_obs <- nrow(obs)

  time_range <- "-"
  if ("TIME" %in% names(data)) {
    tt <- suppressWarnings(as.numeric(data$TIME))
    tt <- tt[is.finite(tt)]
    if (length(tt)) time_range <- paste0(format(min(tt), trim = TRUE), " - ", format(max(tt), trim = TRUE), " h")
  }

  route <- "-"
  if ("ROUTE" %in% names(data)) {
    z <- unique(as.character(data$ROUTE[!is.na(data$ROUTE)]))
    z <- z[nzchar(z)]
    if (length(z)) route <- paste(head(z, 4), collapse = ", ")
  }

  dose_levels <- "-"
  if ("DOSE_LEVEL" %in% names(data)) {
    z <- unique(data$DOSE_LEVEL[!is.na(data$DOSE_LEVEL)])
    if (length(z)) dose_levels <- paste(head(z, 8), collapse = ", ")
  } else if ("AMT" %in% names(data)) {
    z <- unique(suppressWarnings(as.numeric(data$AMT)))
    z <- z[is.finite(z) & z > 0]
    if (length(z)) dose_levels <- paste(head(sort(z), 8), collapse = ", ")
  }

  data.frame(
    metric = c("Dataset", "Subjects", "Total records", "Dose records", "Observations", "Time range", "Route", "Dose levels"),
    value = c(
      if (nzchar(.ms_or(dataset_name, ""))) dataset_name else "Active analysis dataset",
      as.character(n_subj), as.character(nrow(data)), as.character(n_dose), as.character(n_obs),
      time_range, route, dose_levels
    ),
    stringsAsFactors = FALSE
  )
}

.ms_readiness <- function(data) {
  if (is.null(data) || !nrow(data)) {
    return(data.frame(
      check = "Active analysis dataset",
      status = "FAIL",
      detail = "Load or generate a PopPK dataset first.",
      stringsAsFactors = FALSE
    ))
  }

  req <- c("TIME", "DV", "AMT", "EVID", "CMT")
  id_col <- .ms_id_column(data)
  rows <- list()
  k <- 0L

  add <- function(check, ok, detail_ok, detail_fail, warn = FALSE) {
    k <<- k + 1L
    rows[[k]] <<- data.frame(
      check = check,
      status = if (ok) "PASS" else if (warn) "REVIEW" else "FAIL",
      detail = if (ok) detail_ok else detail_fail,
      stringsAsFactors = FALSE
    )
  }

  add("Subject identifier", !is.na(id_col), if (!is.na(id_col)) paste("Detected", id_col) else "", "Requires ID, USUBJID, or SUBJID")
  for (nm in req) {
    add(paste(nm, "column"), nm %in% names(data), "Detected", paste("Missing", nm))
  }

  if ("ROUTE" %in% names(data)) {
    routes <- toupper(trimws(as.character(data$ROUTE)))
    routes <- unique(routes[!is.na(routes) & nzchar(routes)])
    oral_ok <- length(routes) > 0 && all(routes %in% c("ORAL", "PO"))
    add("Validated route", oral_ok, "Oral route detected", paste("Observed route(s):", paste(routes, collapse = ", ")), warn = TRUE)
  } else {
    add("Validated route", FALSE, "", "ROUTE not available; confirm oral dosing manually", warn = TRUE)
  }

  if ("TIME" %in% names(data)) {
    tt <- suppressWarnings(as.numeric(data$TIME))
    tt <- tt[is.finite(tt)]
    max_t <- if (length(tt)) max(tt) else NA_real_
    design_ok <- is.finite(max_t) && max_t >= 24
    add("24 h design coverage", design_ok, paste("Time extends to", format(max_t, trim = TRUE), "h"), "Dataset does not extend to 24 h; review against the validated design", warn = TRUE)
  }

  eta_cols <- grep("^ETA", names(data), value = TRUE, ignore.case = TRUE)
  add("No ETA leakage", !length(eta_cols), "No ETA columns in fitting dataset", paste("Review ETA-like columns:", paste(eta_cols, collapse = ", ")), warn = TRUE)

  if (all(c("EVID", "AMT") %in% names(data))) {
    evid <- suppressWarnings(as.numeric(data$EVID))
    amt <- suppressWarnings(as.numeric(data$AMT))
    dose_ok <- any(evid == 1 & is.finite(amt) & amt > 0, na.rm = TRUE)
    add("Dose records", dose_ok, "Dose events detected", "No EVID=1 record with AMT > 0")
  }

  do.call(rbind, rows)
}

.ms_group_candidates <- function(data) {
  if (is.null(data) || !nrow(data)) return("None")
  preferred <- c("ARM", "DOSE_LEVEL", "SEX", "SITEID", "STUDYID", "ROUTE", "SOURCE", "ECOG")
  preferred <- preferred[preferred %in% names(data)]
  extra <- names(data)[vapply(data, function(x) {
    z <- unique(x[!is.na(x)])
    length(z) >= 2 && length(z) <= 8
  }, logical(1))]
  unique(c("None", preferred, extra))
}

.ms_covariate_candidates <- function(data) {
  if (is.null(data) || !nrow(data)) return(character())
  core <- c("STUDYID", "SITEID", "SUBJID", "USUBJID", "ARM", "ID", "DAY", "NOMTIME", "TIME", "TAD", "DOSESEQ", "DV", "AMT", "EVID", "CMT", "MDV", "ROUTE", "DOSE_LEVEL", "SOURCE")
  out <- setdiff(names(data), core)
  if (!length(out)) out <- setdiff(names(data), c("DV", "AMT", "EVID", "CMT", "MDV"))
  out
}

.ms_subject_covariates <- function(data, id_value) {
  if (is.null(data) || !nrow(data)) return(data.frame())
  id_col <- .ms_id_column(data)
  if (is.na(id_col)) return(data.frame())
  d <- data[as.character(data[[id_col]]) == as.character(id_value), , drop = FALSE]
  if (!nrow(d)) return(data.frame())

  exclude <- c("TIME", "TAD", "NOMTIME", "DAY", "DV", "AMT", "EVID", "CMT", "MDV", "DOSESEQ")
  nms <- setdiff(names(d), exclude)
  rows <- lapply(nms, function(nm) {
    z <- d[[nm]]
    z <- z[!is.na(z)]
    val <- if (length(z)) as.character(z[[1]]) else NA_character_
    data.frame(variable = nm, value = val, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

.ms_iiv_parameters <- function(candidate) {
  switch(
    candidate,
    CL_VC = c("CL", "VC"),
    CL_VC_Q_VP = c("CL", "VC", "Q", "VP"),
    CL_VC_Q_VP_KA = c("CL", "VC", "Q", "VP", "KA"),
    c("CL", "VC")
  )
}

.ms_nonmem_data <- function(data) {
  if (is.null(data) || !nrow(data)) stop("No active dataset available for NONMEM export.")
  id_col <- .ms_id_column(data)
  if (is.na(id_col)) stop("NONMEM export requires ID, USUBJID, or SUBJID.")
  if (!"TIME" %in% names(data)) stop("NONMEM export requires TIME.")

  raw_id <- data[[id_col]]
  id_num <- suppressWarnings(as.numeric(as.character(raw_id)))
  if (any(!is.finite(id_num))) id_num <- match(as.character(raw_id), unique(as.character(raw_id)))

  time <- suppressWarnings(as.numeric(data$TIME))
  if (any(!is.finite(time))) stop("TIME contains non-numeric or missing values.")

  amt <- if ("AMT" %in% names(data)) suppressWarnings(as.numeric(data$AMT)) else rep(0, nrow(data))
  amt[!is.finite(amt)] <- 0

  evid <- if ("EVID" %in% names(data)) suppressWarnings(as.numeric(data$EVID)) else ifelse(amt > 0, 1, 0)
  evid[!is.finite(evid)] <- ifelse(amt[!is.finite(evid)] > 0, 1, 0)

  dv <- if ("DV" %in% names(data)) suppressWarnings(as.numeric(data$DV)) else rep(NA_real_, nrow(data))

  cmt <- if ("CMT" %in% names(data)) suppressWarnings(as.numeric(data$CMT)) else ifelse(evid == 1, 1, 2)
  cmt[!is.finite(cmt)] <- ifelse(evid[!is.finite(cmt)] == 1, 1, 2)

  mdv <- if ("MDV" %in% names(data)) suppressWarnings(as.numeric(data$MDV)) else ifelse(evid == 1 | !is.finite(dv), 1, 0)
  mdv[!is.finite(mdv)] <- ifelse(evid[!is.finite(mdv)] == 1 | !is.finite(dv[!is.finite(mdv)]), 1, 0)
  mdv[evid == 1] <- 1
  dv[!is.finite(dv)] <- 0

  tad <- if ("TAD" %in% names(data)) suppressWarnings(as.numeric(data$TAD)) else rep(0, nrow(data))
  tad[!is.finite(tad)] <- 0
  doseseq <- if ("DOSESEQ" %in% names(data)) suppressWarnings(as.numeric(data$DOSESEQ)) else rep(0, nrow(data))
  doseseq[!is.finite(doseseq)] <- 0

  data.frame(
    ID = as.integer(id_num),
    TIME = time,
    DV = dv,
    AMT = amt,
    EVID = as.integer(evid),
    CMT = as.integer(cmt),
    MDV = as.integer(mdv),
    TAD = tad,
    DOSESEQ = doseseq,
    stringsAsFactors = FALSE
  )
}

.ms_write_nonmem_data <- function(data, path) {
  x <- .ms_nonmem_data(data)
  con <- file(path, open = "wt")
  on.exit(close(con), add = TRUE)
  writeLines(paste0("@", paste(names(x), collapse = ",")), con)
  utils::write.table(x, con, sep = ",", row.names = FALSE, col.names = FALSE, quote = FALSE, na = "0")
  invisible(path)
}

.ms_nonmem_control_stream <- function(
    problem = "Oral 2CMT model",
    ka = 1,
    cl = 5,
    vc = 20,
    q = 3,
    vp = 30,
    iiv_candidate = "CL_VC",
    ruv = "proportional",
    omega_sd = 0.20,
    prop_sd = 0.15,
    add_sd = 0.10) {

  iiv <- .ms_iiv_parameters(iiv_candidate)
  eta_index <- setNames(seq_along(iiv), iiv)

  eta_expr <- function(param, tv) {
    if (param %in% iiv) {
      paste0(tv, "*EXP(ETA(", eta_index[[param]], "))")
    } else {
      tv
    }
  }

  omega_lines <- if (length(iiv)) {
    paste0(format(omega_sd^2, scientific = FALSE, trim = TRUE), " ; IIV ", iiv)
  } else {
    "0 FIX ; no IIV"
  }

  if (ruv == "proportional") {
    error_lines <- c("IPRED=F", "Y=IPRED*(1+EPS(1))")
    sigma_lines <- paste0(format(prop_sd^2, scientific = FALSE, trim = TRUE), " ; proportional error variance")
  } else if (ruv == "additive") {
    error_lines <- c("IPRED=F", "Y=IPRED+EPS(1)")
    sigma_lines <- paste0(format(add_sd^2, scientific = FALSE, trim = TRUE), " ; additive error variance")
  } else {
    error_lines <- c("IPRED=F", "Y=IPRED*(1+EPS(1))+EPS(2)")
    sigma_lines <- c(
      paste0(format(prop_sd^2, scientific = FALSE, trim = TRUE), " ; proportional error variance"),
      paste0(format(add_sd^2, scientific = FALSE, trim = TRUE), " ; additive error variance")
    )
  }

  lines <- c(
    "; Generated by Model Validation App v0.5 - Model Setup",
    "; NONMEM interoperability template. Review before production use.",
    paste0("$PROBLEM ", problem),
    "$INPUT ID TIME DV AMT EVID CMT MDV TAD DOSESEQ",
    "$DATA nonmem_data.csv IGNORE=@",
    "$SUBROUTINES ADVAN4 TRANS4",
    "$PK",
    paste0("TVKA=THETA(1)"),
    paste0("TVCL=THETA(2)"),
    paste0("TVVC=THETA(3)"),
    paste0("TVQ=THETA(4)"),
    paste0("TVVP=THETA(5)"),
    paste0("KA=", eta_expr("KA", "TVKA")),
    paste0("CL=", eta_expr("CL", "TVCL")),
    paste0("V2=", eta_expr("VC", "TVVC")),
    paste0("Q=", eta_expr("Q", "TVQ")),
    paste0("V3=", eta_expr("VP", "TVVP")),
    "S2=V2",
    "$ERROR",
    error_lines,
    "$THETA",
    paste0("(0, ", ka, ") ; 1 KA (/h)"),
    paste0("(0, ", cl, ") ; 2 CL (L/h)"),
    paste0("(0, ", vc, ") ; 3 Vc (L)"),
    paste0("(0, ", q, ") ; 4 Q (L/h)"),
    paste0("(0, ", vp, ") ; 5 Vp (L)"),
    "$OMEGA",
    omega_lines,
    "$SIGMA",
    sigma_lines,
    "$ESTIMATION METHOD=1 INTERACTION MAXEVAL=9999 PRINT=5 SIGDIGITS=3",
    "$COVARIANCE PRINT=E",
    "$TABLE ID TIME DV PRED IPRED CWRES NOPRINT ONEHEADER FILE=sdtab001"
  )

  paste(lines, collapse = "\n")
}

.ms_setup_summary_text <- function(data, dataset_name, input_values) {
  s <- .ms_dataset_summary(data, dataset_name)
  val <- function(metric) {
    z <- s$value[s$metric == metric]
    if (length(z)) z[[1]] else "-"
  }

  iiv_labels <- c(
    CL_VC = "CL + Vc",
    CL_VC_Q_VP = "CL + Vc + Q + Vp",
    CL_VC_Q_VP_KA = "CL + Vc + Q + Vp + KA"
  )
  ruv_labels <- c(proportional = "Proportional", additive = "Additive", combined = "Combined")
  iiv <- input_values$iiv_candidates
  ruv <- input_values$ruv_candidates

  paste(c(
    paste0("$PROBLEM ", .ms_or(input_values$project_name, "Oral 2CMT model setup")),
    paste0("$DATASET ", val("Dataset")),
    paste0("; Subjects: ", val("Subjects"), " | Observations: ", val("Observations"), " | Time: ", val("Time range")),
    "",
    "$STRUCTURE",
    "ADVAN4 TRANS4 ; Oral 2-compartment, first-order absorption",
    "ENGINE=nlmixr2 ; validated execution engine",
    "METHOD=FOCEI",
    "",
    "$THETA_INITIAL",
    paste0("KA = ", input_values$ka, " /h"),
    paste0("CL = ", input_values$cl, " L/h"),
    paste0("Vc = ", input_values$vc, " L"),
    paste0("Q  = ", input_values$q, " L/h"),
    paste0("Vp = ", input_values$vp, " L"),
    "",
    "$IIV_CANDIDATES",
    if (length(iiv)) paste0("- ", unname(iiv_labels[iiv])) else "- none selected",
    "",
    "$RUV_CANDIDATES",
    if (length(ruv)) paste0("- ", unname(ruv_labels[ruv])) else "- none selected",
    "",
    paste0("$SELECTION ", input_values$criterion),
    "$ESTIMATION FOCEI"
  ), collapse = "\n")
}

.ms_spec <- function(data, dataset_name, source_path, project_name, input) {
  list(
    project_name = .ms_or(project_name, ""),
    generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    dataset = list(
      name = .ms_or(dataset_name, ""),
      source_path = .ms_or(source_path, ""),
      summary = stats::setNames(as.list(.ms_dataset_summary(data, dataset_name)$value), .ms_dataset_summary(data, dataset_name)$metric)
    ),
    model = list(
      structure = "oral_2cmt_first_order",
      route = "oral",
      absorption = "first_order",
      elimination = "linear",
      active_engine = "nlmixr2",
      estimation = "FOCEI",
      nonmem_interoperability = list(advan = 4, trans = 4)
    ),
    initial = list(KA = input$ka, CL = input$cl, VC = input$vc, Q = input$q, VP = input$vp),
    iiv_candidates = as.list(input$iiv_candidates),
    ruv_candidates = as.list(input$ruv_candidates),
    candidate_initials = list(omega_sd = input$omega_sd, proportional_ruv_sd = input$prop_sd, additive_ruv_sd = input$add_sd),
    selection = list(criterion = input$criterion),
    nonmem_template = list(iiv_candidate = input$nonmem_iiv, ruv = input$nonmem_ruv)
  )
}

model_setup_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tabPanel(
    "03 Model Setup",
    shiny::br(),

    shiny::fluidRow(
      shiny::column(
        5,
        shiny::div(
          class = "section-card",
          shiny::h4("Model input"),
          shiny::p(class = "subtle", "Automatically uses the currently active inspected or checked-out analysis dataset."),
          DT::DTOutput(ns("dataset_summary"))
        )
      ),
      shiny::column(
        7,
        shiny::div(
          class = "section-card",
          shiny::h4("Model readiness"),
          shiny::p(class = "subtle", "Hard failures block model setup; REVIEW flags identify departures from the validated oral 24 h design that should be assessed."),
          DT::DTOutput(ns("readiness"))
        )
      )
    ),

    shiny::fluidRow(
      shiny::column(
        7,
        shiny::div(
          class = "section-card",
          shiny::h4("Concentration vs time"),
          shiny::fluidRow(
            shiny::column(4, shiny::selectInput(ns("pk_view"), "View", c("Population summary" = "population", "Individual profiles" = "individual", "Both" = "both"))),
            shiny::column(4, shiny::selectInput(ns("pk_scale"), "Y-axis", c("Linear" = "linear", "Log" = "log"))),
            shiny::column(4, shiny::selectInput(ns("pk_group"), "Group by", choices = "None"))
          ),
          shiny::plotOutput(ns("population_pk_plot"), height = "390px")
        )
      ),
      shiny::column(
        5,
        shiny::div(
          class = "section-card",
          shiny::h4("Population distribution"),
          shiny::selectInput(ns("covariate_view"), "Covariate", choices = character()),
          shiny::verbatimTextOutput(ns("covariate_summary")),
          shiny::plotOutput(ns("covariate_plot"), height = "280px")
        )
      )
    ),

    shiny::div(
      class = "section-card",
      shiny::h4("Subject explorer"),
      shiny::fluidRow(
        shiny::column(3, shiny::selectInput(ns("subject_id"), "Subject", choices = character())),
        shiny::column(9, shiny::plotOutput(ns("subject_plot"), height = "260px"))
      ),
      shiny::fluidRow(
        shiny::column(4, shiny::h5("Subject covariates"), DT::DTOutput(ns("subject_covariates"))),
        shiny::column(8, shiny::h5("Subject PK records"), DT::DTOutput(ns("subject_records")))
      )
    ),

    shiny::fluidRow(
      shiny::column(
        5,
        shiny::div(
          class = "section-card",
          shiny::h4("Structural model"),
          shiny::p(shiny::strong("Validated structure: Oral Two-Compartment, First-Order Absorption")),
          shiny::tags$pre("Depot --KA--> Central <----Q----> Peripheral\n                 |\n                 CL"),
          shiny::tableOutput(ns("structure_table")),
          shiny::p(class = "subtle", "The structural family is intentionally locked in v0.5. Additional structures can be added after the validated workflow is stable.")
        )
      ),
      shiny::column(
        7,
        shiny::div(
          class = "section-card",
          shiny::h4("Initial parameter estimates"),
          shiny::fluidRow(
            shiny::column(4, shiny::numericInput(ns("ka"), "KA (/h)", 1.0, min = 0.0001)),
            shiny::column(4, shiny::numericInput(ns("cl"), "CL (L/h)", 5.0, min = 0.0001)),
            shiny::column(4, shiny::numericInput(ns("vc"), "Vc (L)", 20.0, min = 0.0001))
          ),
          shiny::fluidRow(
            shiny::column(4, shiny::numericInput(ns("q"), "Q (L/h)", 3.0, min = 0.0001)),
            shiny::column(4, shiny::numericInput(ns("vp"), "Vp (L)", 30.0, min = 0.0001)),
            shiny::column(4, shiny::actionButton(ns("restore_defaults"), "Restore validated defaults"))
          )
        )
      )
    ),

    shiny::fluidRow(
      shiny::column(
        6,
        shiny::div(
          class = "section-card",
          shiny::h4("IIV candidate plan"),
          shiny::checkboxGroupInput(
            ns("iiv_candidates"),
            "Candidates to evaluate during Classical PopPK",
            choices = c(
              "CL + Vc" = "CL_VC",
              "CL + Vc + Q + Vp" = "CL_VC_Q_VP",
              "CL + Vc + Q + Vp + KA" = "CL_VC_Q_VP_KA"
            ),
            selected = c("CL_VC", "CL_VC_Q_VP", "CL_VC_Q_VP_KA")
          ),
          shiny::numericInput(ns("omega_sd"), "Initial ETA SD for interoperability template", 0.20, min = 0, step = 0.05),
          shiny::p(class = "subtle", "Model Setup defines candidates. Stage 02 IIV / RUV / FOCEI performs the formal comparison and selection.")
        )
      ),
      shiny::column(
        6,
        shiny::div(
          class = "section-card",
          shiny::h4("RUV candidate plan"),
          shiny::checkboxGroupInput(
            ns("ruv_candidates"),
            "Residual error candidates",
            choices = c("Proportional" = "proportional", "Additive" = "additive", "Combined" = "combined"),
            selected = c("proportional", "additive", "combined")
          ),
          shiny::fluidRow(
            shiny::column(4, shiny::numericInput(ns("prop_sd"), "Prop. SD", 0.15, min = 0, step = 0.01)),
            shiny::column(4, shiny::numericInput(ns("add_sd"), "Additive SD", 0.10, min = 0, step = 0.01)),
            shiny::column(4, shiny::selectInput(ns("criterion"), "Selection", c("BIC", "AIC"), selected = "BIC"))
          )
        )
      )
    ),

    shiny::div(
      class = "section-card",
      shiny::h4("Model Setup Summary - NONMEM-style"),
      shiny::p(class = "subtle", "This summary intentionally resembles a control-stream specification while remaining engine-neutral enough for the active nlmixr2 workflow."),
      shiny::verbatimTextOutput(ns("setup_summary"))
    ),

    shiny::div(
      class = "section-card",
      shiny::h4("NONMEM interoperability export"),
      shiny::p(
        "Generate a base-model NONMEM control-stream template and a matching numeric NONMEM dataset for use in a separate NONMEM installation. ",
        shiny::strong("This export does not run or validate NONMEM inside this application.")
      ),
      shiny::fluidRow(
        shiny::column(
          4,
          shiny::selectInput(
            ns("nonmem_iiv"),
            "IIV template",
            choices = c("CL + Vc" = "CL_VC", "CL + Vc + Q + Vp" = "CL_VC_Q_VP", "CL + Vc + Q + Vp + KA" = "CL_VC_Q_VP_KA"),
            selected = "CL_VC"
          )
        ),
        shiny::column(
          4,
          shiny::selectInput(ns("nonmem_ruv"), "RUV template", c("Proportional" = "proportional", "Additive" = "additive", "Combined" = "combined"), selected = "proportional")
        ),
        shiny::column(
          4,
          shiny::br(),
          shiny::tags$button(
            type = "button",
            class = "btn btn-default",
            onclick = sprintf(
              "(function(){var el=document.getElementById('%s');var t=el?el.innerText:'';if(navigator.clipboard){navigator.clipboard.writeText(t);}else{var a=document.createElement('textarea');a.value=t;document.body.appendChild(a);a.select();document.execCommand('copy');document.body.removeChild(a);}})();",
              ns("nonmem_preview")
            ),
            "Copy control stream"
          )
        )
      ),
      shiny::verbatimTextOutput(ns("nonmem_preview")),
      shiny::downloadButton(ns("download_nonmem_ctl"), "Download NONMEM .ctl"),
      shiny::downloadButton(ns("download_nonmem_data"), "Download NONMEM data (.csv)")
    ),

    shiny::div(
      class = "section-card",
      shiny::h4("Save Model Setup"),
      shiny::p("Save the configuration, dataset summary, NONMEM-style summary, and interoperability files under the working project."),
      shiny::actionButton(ns("save_setup"), "Save Model Setup", class = "btn-primary"),

      shiny::actionButton(
        ns("continue_classical_poppk"),
        "Continue to 2 Classical PopPK ↑",
        class = "btn-success",
        onclick = "
          var links = Array.from(
            document.querySelectorAll('a')
          );

          var target = links.find(
            function(a) {
              return a.textContent.trim() ===
                '2 Classical PopPK';
            }
          );

          if (target) {
            target.click();
          }

          setTimeout(
            function() {
              window.scrollTo({
                top: 0,
                behavior: 'smooth'
              });
            },
            150
          );
        "
      ),
      shiny::br(), shiny::br(),
      shiny::verbatimTextOutput(ns("save_status"))
    )
  )
}

model_setup_server <- function(id, source_data, dataset_name, source_path, project_name, app_root) {
  shiny::moduleServer(
    id,
    function(input, output, session) {

      saved_result <- shiny::reactiveVal(NULL)
      save_status <- shiny::reactiveVal("Not saved yet.")

      active_data <- shiny::reactive({
        x <- source_data()
        if (is.null(x)) return(NULL)
        as.data.frame(x)
      })

      shiny::observe({
        d <- active_data()
        if (is.null(d) || !nrow(d)) return()
        shiny::updateSelectInput(session, "pk_group", choices = .ms_group_candidates(d), selected = "None")
        covs <- .ms_covariate_candidates(d)
        shiny::updateSelectInput(session, "covariate_view", choices = covs, selected = if (length(covs)) covs[[1]] else character())
        id_col <- .ms_id_column(d)
        if (!is.na(id_col)) {
          ids <- unique(as.character(d[[id_col]]))
          shiny::updateSelectInput(session, "subject_id", choices = ids, selected = if (length(ids)) ids[[1]] else character())
        }
      })

      shiny::observeEvent(input$restore_defaults, {
        shiny::updateNumericInput(session, "ka", value = 1.0)
        shiny::updateNumericInput(session, "cl", value = 5.0)
        shiny::updateNumericInput(session, "vc", value = 20.0)
        shiny::updateNumericInput(session, "q", value = 3.0)
        shiny::updateNumericInput(session, "vp", value = 30.0)
      })

      output$dataset_summary <- DT::renderDT({
        DT::datatable(
          .ms_dataset_summary(active_data(), .ms_or(dataset_name(), "")),
          rownames = FALSE,
          options = list(dom = "t", paging = FALSE, ordering = FALSE),
          class = "compact stripe"
        )
      })

      output$readiness <- DT::renderDT({
        x <- .ms_readiness(active_data())
        DT::datatable(x, rownames = FALSE, options = list(dom = "t", paging = FALSE, ordering = FALSE), class = "compact stripe")
      })

      output$structure_table <- shiny::renderTable({
        data.frame(
          Item = c("Route", "Compartments", "Absorption", "Elimination", "Active engine", "Estimation", "NONMEM analogue"),
          Setting = c("Oral", "2", "First-order", "Linear", "nlmixr2", "FOCEI", "ADVAN4 TRANS4"),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      }, striped = TRUE, bordered = TRUE, spacing = "s")

      output$population_pk_plot <- shiny::renderPlot({
        d <- active_data()
        shiny::validate(shiny::need(!is.null(d) && nrow(d), "No active dataset."))
        shiny::validate(shiny::need(all(c("TIME", "DV") %in% names(d)), "TIME and DV are required."))
        obs <- .ms_observations(d)
        shiny::validate(shiny::need(nrow(obs), "No modelable observations found."))

        x <- suppressWarnings(as.numeric(obs$TIME))
        y <- suppressWarnings(as.numeric(obs$DV))
        keep <- is.finite(x) & is.finite(y)
        if (identical(input$pk_scale, "log")) keep <- keep & y > 0
        obs <- obs[keep, , drop = FALSE]
        x <- x[keep]
        y <- y[keep]
        shiny::validate(shiny::need(length(y), "No observations available for the selected scale."))

        log_arg <- if (identical(input$pk_scale, "log")) "y" else ""
        group_var <- .ms_or(input$pk_group, "None")

        if (!identical(group_var, "None") && group_var %in% names(obs)) {
          g <- as.factor(obs[[group_var]])
          lev <- levels(g)
          plot(range(x), range(y), type = "n", xlab = "Time (h)", ylab = "Concentration", log = log_arg, main = paste("Concentration vs Time by", group_var))
          cols <- seq_along(lev)
          for (j in seq_along(lev)) {
            idx <- which(g == lev[j])
            points(x[idx], y[idx], pch = 16, cex = 0.65, col = cols[j])
            ux <- sort(unique(x[idx]))
            med <- vapply(ux, function(tt) stats::median(y[idx][x[idx] == tt], na.rm = TRUE), numeric(1))
            lines(ux, med, lwd = 2, col = cols[j])
          }
          legend("topright", legend = lev, col = cols, lty = 1, pch = 16, bty = "n", cex = 0.8)
          return(invisible())
        }

        id_col <- .ms_id_column(obs)
        view <- .ms_or(input$pk_view, "population")

        plot(range(x), range(y), type = "n", xlab = "Time (h)", ylab = "Concentration", log = log_arg, main = "Concentration vs Time")

        if (view %in% c("individual", "both") && !is.na(id_col)) {
          ids <- unique(obs[[id_col]])
          for (id in ids) {
            ii <- which(obs[[id_col]] == id)
            ord <- order(x[ii])
            lines(x[ii][ord], y[ii][ord], col = "grey75")
            points(x[ii], y[ii], pch = 16, cex = 0.45, col = "grey55")
          }
        }

        if (view %in% c("population", "both")) {
          ux <- sort(unique(x))
          med <- vapply(ux, function(tt) stats::median(y[x == tt], na.rm = TRUE), numeric(1))
          lo <- vapply(ux, function(tt) stats::quantile(y[x == tt], 0.10, na.rm = TRUE, names = FALSE), numeric(1))
          hi <- vapply(ux, function(tt) stats::quantile(y[x == tt], 0.90, na.rm = TRUE, names = FALSE), numeric(1))
          polygon(c(ux, rev(ux)), c(lo, rev(hi)), border = NA, col = "grey90")
          lines(ux, med, lwd = 3)
          points(ux, med, pch = 16)
        }
      })

      output$covariate_summary <- shiny::renderText({
        d <- active_data()
        nm <- input$covariate_view
        if (is.null(d) || !nrow(d) || is.null(nm) || !nm %in% names(d)) return("Select a covariate.")
        x <- d[[nm]]
        if (is.numeric(x)) {
          z <- x[is.finite(x)]
          if (!length(z)) return("No finite values.")
          paste0("N = ", length(z), "\nMean = ", signif(mean(z), 5), "\nMedian = ", signif(stats::median(z), 5), "\nSD = ", signif(stats::sd(z), 5), "\nMin = ", signif(min(z), 5), "\nMax = ", signif(max(z), 5))
        } else {
          tab <- sort(table(x, useNA = "ifany"), decreasing = TRUE)
          paste(paste0(names(tab), ": ", as.integer(tab), " (", round(100 * as.integer(tab) / sum(tab), 1), "%)"), collapse = "\n")
        }
      })

      output$covariate_plot <- shiny::renderPlot({
        d <- active_data()
        nm <- input$covariate_view
        shiny::validate(shiny::need(!is.null(d) && nrow(d) && !is.null(nm) && nm %in% names(d), "Select a covariate."))
        x <- d[[nm]]
        if (is.numeric(x)) {
          z <- x[is.finite(x)]
          shiny::validate(shiny::need(length(z), "No finite values."))
          hist(z, breaks = "FD", main = nm, xlab = nm, border = "white")
          if (length(z) > 2 && stats::sd(z) > 0) {
            den <- stats::density(z)
            par(new = TRUE)
            plot(den, axes = FALSE, xlab = "", ylab = "", main = "", lwd = 2)
          }
        } else {
          tab <- table(x, useNA = "ifany")
          barplot(tab, main = nm, ylab = "Records", las = 2)
        }
      })

      output$subject_plot <- shiny::renderPlot({
        d <- active_data()
        id <- input$subject_id
        shiny::validate(shiny::need(!is.null(d) && nrow(d) && !is.null(id), "Select a subject."))
        id_col <- .ms_id_column(d)
        shiny::validate(shiny::need(!is.na(id_col), "No subject identifier."))
        z <- d[as.character(d[[id_col]]) == as.character(id), , drop = FALSE]
        z <- .ms_observations(z)
        shiny::validate(shiny::need(nrow(z) && all(c("TIME", "DV") %in% names(z)), "No PK observations for this subject."))
        x <- suppressWarnings(as.numeric(z$TIME)); y <- suppressWarnings(as.numeric(z$DV))
        keep <- is.finite(x) & is.finite(y)
        x <- x[keep]; y <- y[keep]
        ord <- order(x)
        plot(x[ord], y[ord], type = "b", pch = 16, xlab = "Time (h)", ylab = "Concentration", main = paste("Subject", id))
      })

      output$subject_covariates <- DT::renderDT({
        DT::datatable(.ms_subject_covariates(active_data(), input$subject_id), rownames = FALSE, options = list(pageLength = 8, scrollX = TRUE), class = "compact stripe")
      })

      output$subject_records <- DT::renderDT({
        d <- active_data(); id <- input$subject_id
        if (is.null(d) || !nrow(d) || is.null(id)) return(DT::datatable(data.frame()))
        id_col <- .ms_id_column(d)
        if (is.na(id_col)) return(DT::datatable(data.frame()))
        z <- d[as.character(d[[id_col]]) == as.character(id), , drop = FALSE]
        preferred <- c("STUDYID", "SITEID", "SUBJID", "USUBJID", "ARM", "ID", "DAY", "NOMTIME", "TIME", "TAD", "DOSESEQ", "DV", "AMT", "EVID", "CMT", "MDV", "ROUTE", "DOSE_LEVEL", "SOURCE")
        cols <- c(intersect(preferred, names(z)), setdiff(names(z), preferred))
        DT::datatable(z[, cols, drop = FALSE], rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE), class = "compact stripe")
      })

      input_values <- shiny::reactive({
        list(
          project_name = .ms_or(project_name(), ""),
          ka = .ms_or(input$ka, 1), cl = .ms_or(input$cl, 5), vc = .ms_or(input$vc, 20), q = .ms_or(input$q, 3), vp = .ms_or(input$vp, 30),
          iiv_candidates = .ms_or(input$iiv_candidates, character()),
          ruv_candidates = .ms_or(input$ruv_candidates, character()),
          criterion = .ms_or(input$criterion, "BIC")
        )
      })

      output$setup_summary <- shiny::renderText({
        .ms_setup_summary_text(active_data(), .ms_or(dataset_name(), ""), input_values())
      })

      nonmem_text <- shiny::reactive({
        .ms_nonmem_control_stream(
          problem = paste(.ms_or(project_name(), "Oral 2CMT"), "base model"),
          ka = .ms_or(input$ka, 1), cl = .ms_or(input$cl, 5), vc = .ms_or(input$vc, 20), q = .ms_or(input$q, 3), vp = .ms_or(input$vp, 30),
          iiv_candidate = .ms_or(input$nonmem_iiv, "CL_VC"),
          ruv = .ms_or(input$nonmem_ruv, "proportional"),
          omega_sd = .ms_or(input$omega_sd, 0.20),
          prop_sd = .ms_or(input$prop_sd, 0.15),
          add_sd = .ms_or(input$add_sd, 0.10)
        )
      })

      output$nonmem_preview <- shiny::renderText(nonmem_text())

      output$download_nonmem_ctl <- shiny::downloadHandler(
        filename = function() paste0(.ms_safe_name(.ms_or(project_name(), "oral_2cmt")), "_base_model.ctl"),
        content = function(file) writeLines(nonmem_text(), file)
      )

      output$download_nonmem_data <- shiny::downloadHandler(
        filename = function() "nonmem_data.csv",
        content = function(file) .ms_write_nonmem_data(active_data(), file)
      )

      output$save_status <- shiny::renderText(save_status())

      shiny::observeEvent(input$save_setup, {
        tryCatch({
          d <- active_data()
          shiny::req(!is.null(d), nrow(d))
          pname <- .ms_safe_name(project_name())
          if (!nzchar(pname)) stop("Enter a Working project name before saving Model Setup.")

          readiness <- .ms_readiness(d)
          if (any(readiness$status == "FAIL")) {
            bad <- readiness$check[readiness$status == "FAIL"]
            stop("Model readiness has unresolved FAIL checks: ", paste(bad, collapse = ", "))
          }

          run_id <- paste0("model_setup_", format(Sys.time(), "%Y%m%d_%H%M%S"))
          out_dir <- file.path(app_root, "projects", pname, "model_setup", run_id)
          dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

          spec_path <- file.path(out_dir, "model_setup.yml")
          summary_path <- file.path(out_dir, "dataset_summary.csv")
          readiness_path <- file.path(out_dir, "model_readiness.csv")
          text_summary_path <- file.path(out_dir, "model_setup_summary.txt")
          ctl_path <- file.path(out_dir, "nonmem_base_model.ctl")
          nmdata_path <- file.path(out_dir, "nonmem_data.csv")
          manifest_path <- file.path(out_dir, "model_setup_manifest.csv")

          yaml::write_yaml(.ms_spec(d, dataset_name(), source_path(), project_name(), input), spec_path)
          utils::write.csv(.ms_dataset_summary(d, dataset_name()), summary_path, row.names = FALSE)
          utils::write.csv(readiness, readiness_path, row.names = FALSE)
          writeLines(.ms_setup_summary_text(d, dataset_name(), input_values()), text_summary_path)
          writeLines(nonmem_text(), ctl_path)
          .ms_write_nonmem_data(d, nmdata_path)

          manifest <- data.frame(
            file = basename(c(spec_path, summary_path, readiness_path, text_summary_path, ctl_path, nmdata_path)),
            role = c("Model setup specification", "Dataset summary", "Model readiness checks", "NONMEM-style setup summary", "NONMEM control-stream template", "NONMEM numeric input data"),
            stringsAsFactors = FALSE
          )
          utils::write.csv(manifest, manifest_path, row.names = FALSE)

          saved_result(list(output_dir = normalizePath(out_dir, winslash = "/"), spec_path = normalizePath(spec_path, winslash = "/"), nonmem_ctl = normalizePath(ctl_path, winslash = "/"), nonmem_data = normalizePath(nmdata_path, winslash = "/")))
          save_status(paste0("MODEL SETUP SAVED\nProject: ", pname, "\nLocation: ", normalizePath(out_dir, winslash = "/"), "\n\nNONMEM template: ", basename(ctl_path), "\nNONMEM data: ", basename(nmdata_path)))
          shiny::showNotification("Model Setup saved to the working project.", type = "message", duration = 7)
        }, error = function(e) {
          save_status(paste0("ERROR: ", conditionMessage(e)))
          shiny::showNotification(conditionMessage(e), type = "error", duration = NULL)
        })
      })

      saved_result
    }
  )
}

model_setup_backend_smoke <- function() {
  ids <- rep(1:4, each = 4)
  times <- rep(c(0, 1, 4, 24), 4)
  evid <- rep(c(1, 0, 0, 0), 4)
  dv <- c(NA, 2.2, 1.3, 0.2, NA, 2.4, 1.4, 0.25, NA, 1.9, 1.1, 0.18, NA, 2.6, 1.5, 0.3)
  x <- data.frame(
    ID = ids,
    TIME = times,
    DV = dv,
    AMT = ifelse(evid == 1, 100, 0),
    EVID = evid,
    CMT = ifelse(evid == 1, 1, 2),
    MDV = ifelse(evid == 1, 1, 0),
    ROUTE = "ORAL",
    WT = rep(c(60, 70, 80, 90), each = 4),
    SEX = rep(c(0, 1, 1, 0), each = 4),
    stringsAsFactors = FALSE
  )

  ready <- .ms_readiness(x)
  nm <- .ms_nonmem_data(x)
  ctl <- .ms_nonmem_control_stream(iiv_candidate = "CL_VC", ruv = "proportional")

  out <- data.frame(
    subjects = length(unique(x$ID)),
    observations = nrow(.ms_observations(x)),
    readiness_fail = sum(ready$status == "FAIL"),
    nonmem_rows = nrow(nm),
    nonmem_numeric = all(vapply(nm, is.numeric, logical(1))),
    advan4 = grepl("\\$SUBROUTINES ADVAN4 TRANS4", ctl),
    focei = grepl("\\$ESTIMATION METHOD=1 INTERACTION", ctl),
    stringsAsFactors = FALSE
  )
  out$PASS <- out$subjects == 4 && out$observations == 12 && out$readiness_fail == 0 && out$nonmem_rows == 16 && out$nonmem_numeric && out$advan4 && out$focei
  out
}
