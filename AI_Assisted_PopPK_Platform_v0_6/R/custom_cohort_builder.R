# ============================================================
# Custom Synthetic Cohort Builder v2
# Section 1: defaults, covariate editors, population generation
# ============================================================

.ccb_or <- function(x, y) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
}

.ccb_numvec <- function(x) {
  z <- trimws(unlist(strsplit(x, ",", fixed = TRUE)))
  z <- as.numeric(z)
  if (!length(z) || any(!is.finite(z))) {
    stop("Expected a comma-separated numeric vector.")
  }
  z
}

.ccb_continuous_defaults <- function() {
  data.frame(
    covariate = c(
      "AGE", "WT", "CRCL", "ALB", "ALT", "AST", "HGB",
      "TARGET_LESION_SUM"
    ),
    unit = c("years", "kg", "mL/min", "g/dL", "U/L", "U/L", "g/dL", "mm"),
    mean = c(60, 70, 95, 3.8, 25, 28, 12.5, 50),
    sd = c(12, 12, 25, 0.5, 10, 10, 1.5, 20),
    minimum = c(18, 40, 30, 2.0, 5, 5, 7, 5),
    maximum = c(90, 120, 180, 5.5, 100, 120, 18, 150),
    distribution = rep("normal", 8),
    mean_shift_sd = rep(0, 8),
    sd_multiplier = rep(1, 8),
    stringsAsFactors = FALSE
  )
}

.ccb_categorical_defaults <- function() {
  data.frame(
    covariate = c(
      "SEX", "ECOG", "PRIOR_IO", "PRIOR_DOCETAXEL",
      "SMOKING_HISTORY", "LIVER_METS"
    ),
    type = c("binary", "ordinal", "binary", "binary", "binary", "binary"),
    level0 = c(
      "Female", "Fully active", "No", "No", "No", "No"
    ),
    level1 = c(
      "Male", "Restricted but ambulatory", "Yes", "Yes", "Yes", "Yes"
    ),
    level2 = c(
      "", "Ambulatory; unable to work", "", "", "", ""
    ),
    p0 = c(0.50, 0.20, 0.50, 0.70, 0.75, 0.80),
    p1 = c(0.50, 0.60, 0.50, 0.30, 0.25, 0.20),
    p2 = c(0, 0.20, 0, 0, 0, 0),
    ordinal_shift = rep(0, 6),
    stringsAsFactors = FALSE
  )
}

.ccb_truth_defaults <- function() {
  data.frame(
    covariate = c("WT", "CRCL", "SMOKING_HISTORY", "LIVER_METS"),
    parameter = c("CL", "CL", "CL", "CL"),
    form = c("power", "power", "binary_multiplier", "binary_multiplier"),
    reference = c(70, 90, 1, 1),
    effect = c(0.75, 0.50, 1.20, 1.30),
    stringsAsFactors = FALSE
  )
}

.ccb_generate_continuous <- function(n, row) {
  mu <- row$mean + row$mean_shift_sd * row$sd
  sigma <- row$sd * row$sd_multiplier

  if (!is.finite(sigma) || sigma <= 0) {
    stop("Continuous covariate spread must be positive.")
  }

  distribution <- row$distribution

  if (identical(distribution, "normal")) {
    x <- stats::rnorm(n, mu, sigma)
  } else if (identical(distribution, "right_skew")) {
    z <- stats::rlnorm(n, meanlog = 0, sdlog = 0.55)
    z <- (z - mean(z)) / stats::sd(z)
    x <- mu + sigma * z
  } else if (identical(distribution, "left_skew")) {
    z <- stats::rlnorm(n, meanlog = 0, sdlog = 0.55)
    z <- -(z - mean(z)) / stats::sd(z)
    x <- mu + sigma * z
  } else if (identical(distribution, "bimodal")) {
    group <- stats::rbinom(n, 1, 0.5)
    x <- stats::rnorm(
      n,
      mean = mu + ifelse(group == 1, 0.75 * sigma, -0.75 * sigma),
      sd = 0.65 * sigma
    )
  } else {
    stop("Unknown continuous distribution: ", distribution)
  }

  x <- pmax(x, row$minimum)
  x <- pmin(x, row$maximum)
  x
}

.ccb_ordinal_probabilities <- function(shift) {
  shift <- max(-1, min(1, as.numeric(shift)))
  base <- c(0.20, 0.60, 0.20)
  scores <- c(-1, 0, 1)
  weights <- base * exp(1.5 * shift * scores)
  weights / sum(weights)
}

.ccb_population_v2 <- function(
    n,
    seed,
    continuous_settings,
    categorical_settings,
    stress = "none") {

  if (identical(stress, "reduced_n50")) {
    n <- 50L
  }

  set.seed(seed)
  pop <- data.frame(ID = seq_len(n), stringsAsFactors = FALSE)

  for (i in seq_len(nrow(continuous_settings))) {
    row <- continuous_settings[i, , drop = FALSE]
    pop[[row$covariate]] <- .ccb_generate_continuous(n, row)
  }

  for (i in seq_len(nrow(categorical_settings))) {
    row <- categorical_settings[i, , drop = FALSE]

    if (identical(row$type, "binary")) {
      pop[[row$covariate]] <- stats::rbinom(n, 1, row$p1)
    } else {
      pop[[row$covariate]] <- sample(
        c(0, 1, 2),
        n,
        replace = TRUE,
        prob = c(row$p0, row$p1, row$p2)
      )
    }
  }

  if (stress %in% c("low_frequency", "nonlinear_xor", "linear_dependence")) {
    needed <- c("SMOKING_HISTORY", "LIVER_METS")
    if (!all(needed %in% names(pop))) {
      stop("Selected stress profile requires SMOKING_HISTORY and LIVER_METS.")
    }
  }

  if (identical(stress, "low_frequency")) {
    k <- max(1L, round(0.05 * n))
    if (2 * k > n) stop("Sample size is too small for disjoint rare groups.")
    idx <- sample(seq_len(n), n, replace = FALSE)
    pop$SMOKING_HISTORY <- 0
    pop$LIVER_METS <- 0
    pop$SMOKING_HISTORY[idx[seq_len(k)]] <- 1
    pop$LIVER_METS[idx[(k + 1):(2 * k)]] <- 1
  }

  if (identical(stress, "nonlinear_xor")) {
    patterns <- matrix(
      c(0, 0,
        0, 1,
        1, 0,
        1, 1),
      byrow = TRUE,
      ncol = 2
    )
    grp <- rep(1:4, length.out = n)
    grp <- sample(grp, n, replace = FALSE)
    pop$SMOKING_HISTORY <- patterns[grp, 1]
    pop$LIVER_METS <- patterns[grp, 2]
  }

  if (identical(stress, "linear_dependence")) {
    pop$DEPENDENT_GROUP <- pop$SMOKING_HISTORY + pop$LIVER_METS
  }

  pop
}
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
# ============================================================
# Custom Synthetic Cohort Builder v2
# Section 3: interactive Shiny UI/server and smoke test
# ============================================================

custom_cohort_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tabPanel(
    "Create Custom Cohort",
    br(),

    shiny::fluidRow(
      shiny::column(
        4,
        shiny::div(
          class = "section-card",
          shiny::h4("Population"),
          shiny::numericInput(ns("n"), "Subjects", 100, min = 10, step = 10),
          shiny::numericInput(ns("seed"), "Random seed", 20260817, min = 1),
          shiny::selectInput(
            ns("stress"),
            "Optional stress profile",
            choices = c(
              "None" = "none",
              "High IIV" = "high_iiv",
              "Linear dependence" = "linear_dependence",
              "Low-frequency categorical" = "low_frequency",
              "Nonlinear XOR" = "nonlinear_xor",
              "Reduced N = 50" = "reduced_n50"
            ),
            selected = "none"
          ),
          shiny::p(
            class = "subtle",
            paste(
              "Custom cohorts are new synthetic datasets and do not modify",
              "the six frozen validation scenarios."
            )
          )
        )
      ),

      shiny::column(
        4,
        shiny::div(
          class = "section-card",
          shiny::h4("Typical PK"),
          shiny::numericInput(ns("ka"), "KA (/h)", 1, min = 0.001),
          shiny::numericInput(ns("cl"), "CL (L/h)", 5, min = 0.001),
          shiny::numericInput(ns("vc"), "Vc (L)", 20, min = 0.001),
          shiny::numericInput(ns("q"), "Q (L/h)", 3, min = 0.001),
          shiny::numericInput(ns("vp"), "Vp (L)", 30, min = 0.001)
        )
      ),

      shiny::column(
        4,
        shiny::div(
          class = "section-card",
          shiny::h4("Variability"),
          shiny::numericInput(
            ns("iiv_cl"), "IIV CL - log SD", 0.20,
            min = 0, step = 0.05
          ),
          shiny::numericInput(
            ns("iiv_vc"), "IIV Vc - log SD", 0.20,
            min = 0, step = 0.05
          ),
          shiny::numericInput(
            ns("ruv"), "Proportional RUV SD", 0.15,
            min = 0, step = 0.01
          )
        )
      )
    ),

    shiny::fluidRow(
      shiny::column(
        4,
        shiny::div(
          class = "section-card",
          shiny::h4("Dose & sampling"),
          shiny::numericInput(ns("dose"), "Dose (mg)", 100, min = 0.001),
          shiny::numericInput(ns("n_doses"), "Number of doses", 1, min = 1, step = 1),
          shiny::numericInput(ns("tau"), "Dose interval (h)", 24, min = 0.1),
          shiny::textInput(
            ns("sample_times"),
            "Sampling times after each dose (h)",
            "0.5,1,2,4,8,12,24"
          ),
          shiny::p(
            class = "subtle",
            paste(
              "The current validated generator uses an oral two-compartment",
              "model with first-order absorption and proportional residual error."
            )
          )
        )
      ),

      shiny::column(
        8,
        shiny::div(
          class = "section-card",
          shiny::h4("Continuous covariates"),
          shiny::fluidRow(
            shiny::column(
              4,
              shiny::selectInput(
                ns("continuous_covariate"),
                "Covariate",
                choices = .ccb_continuous_defaults()$covariate
              ),
              shiny::selectInput(
                ns("continuous_distribution"),
                "Distribution",
                choices = c(
                  "Normal" = "normal",
                  "Right-skewed" = "right_skew",
                  "Left-skewed" = "left_skew",
                  "Bimodal" = "bimodal"
                ),
                selected = "normal"
              ),
              shiny::sliderInput(
                ns("continuous_shift"),
                "Center shift (SD units)",
                min = -2, max = 2, value = 0, step = 0.25
              ),
              shiny::sliderInput(
                ns("continuous_sd_mult"),
                "Spread multiplier",
                min = 0.5, max = 2, value = 1, step = 0.1
              ),
              shiny::actionButton(ns("apply_continuous"), "Add / replace covariate", class = "btn-primary"),
              shiny::actionButton(ns("remove_continuous"), "Remove selected"),
              br(), br(),
              shiny::uiOutput(ns("continuous_range"))
            ),
            shiny::column(
              8,
              shiny::plotOutput(ns("continuous_plot"), height = "250px")
            )
          ),
          DT::DTOutput(ns("continuous_table"))
        )
      )
    ),

    shiny::fluidRow(
      shiny::column(
        6,
        shiny::div(
          class = "section-card",
          shiny::h4("Categorical covariates"),
          shiny::selectInput(
            ns("categorical_covariate"),
            "Covariate",
            choices = .ccb_categorical_defaults()$covariate
          ),
          shiny::uiOutput(ns("categorical_editor")),
          shiny::actionButton(ns("apply_categorical"), "Add / replace covariate", class = "btn-primary"),
          shiny::actionButton(ns("remove_categorical"), "Remove selected"),
          shiny::plotOutput(ns("categorical_plot"), height = "220px"),
          DT::DTOutput(ns("categorical_table")),
          shiny::p(
            class = "subtle",
            paste(
              "Binary coding: SEX 0 = Female, 1 = Male;",
              "PRIOR_IO / PRIOR_DOCETAXEL / SMOKING_HISTORY / LIVER_METS",
              "use 0 = No and 1 = Yes. ECOG remains ordinal (0 / 1 / 2)."
            )
          )
        )
      ),

      shiny::column(
        6,
        shiny::div(
          class = "section-card",
          shiny::h4("Known synthetic truth"),
          shiny::p(
            class = "subtle",
            paste(
              "Add simulated covariate relationships to KA, CL, Vc, Q, or Vp.",
              "These relationships are truth used for simulation only and are",
              "not written into the PopPK fitting dataset."
            )
          ),
          shiny::fluidRow(
            shiny::column(
              6,
              shiny::selectInput(
                ns("truth_covariate"),
                "Covariate",
                choices = c(
                  .ccb_continuous_defaults()$covariate,
                  .ccb_categorical_defaults()$covariate
                )
              ),
              shiny::selectInput(
                ns("truth_parameter"),
                "PK parameter",
                choices = c("KA", "CL", "VC", "Q", "VP"),
                selected = "CL"
              ),
              shiny::selectInput(
                ns("truth_form"),
                "Functional form",
                choices = c(
                  "Power" = "power",
                  "Binary multiplier" = "binary_multiplier",
                  "Exponential-linear" = "exp_linear"
                ),
                selected = "power"
              )
            ),
            shiny::column(
              6,
              shiny::numericInput(ns("truth_reference"), "Reference / active level", 70),
              shiny::numericInput(ns("truth_effect"), "Effect", 0.75),
              shiny::actionButton(ns("add_truth"), "Add / replace relationship", class = "btn-primary"),
              shiny::actionButton(ns("new_truth"), "New relationship"),
              shiny::actionButton(ns("remove_truth"), "Remove selected")
            )
          ),
          br(),
          DT::DTOutput(ns("truth_table"))
        )
      )
    ),

    shiny::div(
      class = "section-card",
      shiny::actionButton(ns("preview"), "Preview population"),
      shiny::actionButton(ns("generate"), "Generate cohort + inspect", class = "btn-primary"),
      br(), br(),
      shiny::verbatimTextOutput(ns("status")),
      shiny::uiOutput(ns("generated_location")),
      br(),
      shiny::h5("Working project"),
      shiny::textOutput(ns("working_project_name")),
      shiny::actionButton(
        ns("save_to_project"),
        "Save cohort bundle to working project",
        class = "btn-primary"
      ),
      shiny::verbatimTextOutput(ns("save_status")),
      DT::DTOutput(ns("preview_table"))
    )
  )
}

custom_cohort_server <- function(id, app_root, project_name = NULL) {
  shiny::moduleServer(
    id,
    function(input, output, session) {
      continuous_settings <- shiny::reactiveVal(.ccb_continuous_defaults())
      categorical_settings <- shiny::reactiveVal(.ccb_categorical_defaults())
      truth_settings <- shiny::reactiveVal(.ccb_truth_defaults())
      generated_result <- shiny::reactiveVal(NULL)
      status <- shiny::reactiveVal("Not generated yet.")
      save_status <- shiny::reactiveVal("Not saved to a working project yet.")

      current_project_name <- shiny::reactive({
        if (is.null(project_name)) return("")
        value <- if (is.function(project_name)) project_name() else project_name
        value <- trimws(as.character(.ccb_or(value, "")))
        value
      })

      output$status <- shiny::renderText(status())
      output$save_status <- shiny::renderText(save_status())
      output$working_project_name <- shiny::renderText({
        nm <- current_project_name()
        if (nzchar(nm)) nm else "No working project name set above."
      })
      output$generated_location <- shiny::renderUI({
        x <- generated_result()
        if (is.null(x)) return(NULL)
        shiny::tags$div(
          class = "clinical-note",
          shiny::tags$b("Generated cohort location"),
          shiny::tags$br(),
          shiny::tags$code(x$output_dir)
        )
      })

      shiny::observeEvent(input$continuous_covariate, {
        x <- continuous_settings()
        row <- x[x$covariate == input$continuous_covariate, , drop = FALSE]
        if (!nrow(row)) return()
        shiny::updateSelectInput(
          session, "continuous_distribution", selected = row$distribution[1]
        )
        shiny::updateSliderInput(
          session, "continuous_shift", value = row$mean_shift_sd[1]
        )
        shiny::updateSliderInput(
          session, "continuous_sd_mult", value = row$sd_multiplier[1]
        )
      }, ignoreInit = FALSE)

      output$continuous_range <- shiny::renderUI({
        x <- continuous_settings()
        row <- x[x$covariate == input$continuous_covariate, , drop = FALSE]
        if (!nrow(row)) return(NULL)
        shiny::tags$div(
          shiny::tags$b("Biological range"),
          shiny::tags$br(),
          paste0(row$minimum[1], " to ", row$maximum[1], " ", row$unit[1]),
          shiny::tags$br(),
          paste0("Baseline mean = ", row$mean[1], "; SD = ", row$sd[1], " ", row$unit[1])
        )
      })

      shiny::observeEvent(input$apply_continuous, {
        x <- continuous_settings()
        i <- match(input$continuous_covariate, x$covariate)

        if (is.na(i)) {
          defaults <- .ccb_continuous_defaults()
          row <- defaults[
            defaults$covariate == input$continuous_covariate,
            ,
            drop = FALSE
          ]
          if (!nrow(row)) {
            shiny::showNotification(
              "Could not find the selected continuous covariate definition.",
              type = "error"
            )
            return()
          }
          x <- rbind(x, row)
          rownames(x) <- NULL
          i <- nrow(x)
        }

        x$distribution[i] <- input$continuous_distribution
        x$mean_shift_sd[i] <- input$continuous_shift
        x$sd_multiplier[i] <- input$continuous_sd_mult
        continuous_settings(x)
        shiny::showNotification(
          paste0("Added / updated continuous covariate: ", input$continuous_covariate),
          type = "message"
        )
      })

      output$continuous_plot <- shiny::renderPlot({
        x <- continuous_settings()
        row <- x[x$covariate == input$continuous_covariate, , drop = FALSE]
        shiny::req(nrow(row) == 1)
        seed_value <- if (is.null(input$seed) || !is.finite(input$seed)) 20260817 else as.integer(input$seed)
        set.seed(seed_value + match(row$covariate[1], x$covariate))
        values <- .ccb_generate_continuous(2000, row)
        d <- stats::density(values)
        graphics::plot(
          d,
          main = paste(row$covariate[1], "distribution preview"),
          xlab = paste0(row$covariate[1], " (", row$unit[1], ")"),
          ylab = "Density"
        )
        graphics::abline(v = mean(values), lty = 2)
        graphics::abline(v = c(row$minimum[1], row$maximum[1]), lty = 3)
      })

      output$continuous_table <- DT::renderDT({
        x <- continuous_settings()
        show <- x[, c(
          "covariate", "unit", "mean", "sd", "minimum", "maximum",
          "distribution", "mean_shift_sd", "sd_multiplier"
        )]
        names(show) <- c(
          "Covariate", "Unit", "Mean", "SD", "Min", "Max",
          "Distribution", "Center shift (SD)", "Spread x"
        )
        DT::datatable(
          show,
          rownames = FALSE,
          selection = "single",
          options = list(scrollX = TRUE, paging = FALSE, searching = FALSE, info = FALSE)
        )
      })

      shiny::observeEvent(input$continuous_table_rows_selected, {
        rows <- input$continuous_table_rows_selected
        if (!length(rows)) return()
        x <- continuous_settings()
        if (rows[1] <= nrow(x)) {
          shiny::updateSelectInput(session, "continuous_covariate", selected = x$covariate[rows[1]])
        }
      })

      shiny::observeEvent(input$remove_continuous, {
        rows <- input$continuous_table_rows_selected
        if (!length(rows)) {
          shiny::showNotification(
            "Select a continuous-covariate row first.",
            type = "warning"
          )
          return()
        }

        x <- continuous_settings()
        rows <- rows[rows <= nrow(x)]
        if (!length(rows)) return()

        removed <- paste(x$covariate[rows], collapse = ", ")
        x <- x[-rows, , drop = FALSE]
        rownames(x) <- NULL
        continuous_settings(x)

        if (nrow(x)) {
          shiny::updateSelectInput(
            session,
            "continuous_covariate",
            selected = x$covariate[1]
          )
        }

        shiny::showNotification(
          paste0("Removed continuous covariate: ", removed),
          type = "message"
        )
      })

      shiny::observeEvent(input$categorical_covariate, {
        x <- categorical_settings()
        row <- x[x$covariate == input$categorical_covariate, , drop = FALSE]
        if (!nrow(row)) return()
        if (identical(row$type[1], "binary")) {
          shiny::updateSliderInput(
            session, "binary_prevalence", value = round(100 * row$p1[1])
          )
        } else {
          shiny::updateSliderInput(session, "ecog_p0", value = round(100 * row$p0[1]))
          shiny::updateSliderInput(session, "ecog_p1", value = round(100 * row$p1[1]))
          shiny::updateSliderInput(session, "ecog_p2", value = round(100 * row$p2[1]))
        }
      }, ignoreInit = FALSE)

      output$categorical_editor <- shiny::renderUI({
        x <- categorical_settings()
        row <- x[x$covariate == input$categorical_covariate, , drop = FALSE]
        if (!nrow(row)) return(NULL)

        if (identical(row$type[1], "binary")) {
          shiny::tagList(
            shiny::tags$p(
              shiny::tags$b(paste0("0 = ", row$level0[1], "; 1 = ", row$level1[1]))
            ),
            shiny::sliderInput(
              session$ns("binary_prevalence"),
              paste0("Prevalence of 1 (", row$level1[1], ")"),
              min = 0,
              max = 100,
              value = round(100 * row$p1[1]),
              step = 1,
              post = "%"
            )
          )
        } else {
          shiny::tagList(
            shiny::tags$p(
              shiny::tags$b("ECOG probabilities are edited independently")
            ),
            shiny::tags$p(
              paste0("0 = ", row$level0[1], "; 1 = ", row$level1[1], "; 2 = ", row$level2[1])
            ),
            shiny::sliderInput(
              session$ns("ecog_p0"),
              paste0("P(ECOG 0) - ", row$level0[1]),
              min = 0,
              max = 100,
              value = round(100 * row$p0[1]),
              step = 0.1,
              post = "%"
            ),
            shiny::sliderInput(
              session$ns("ecog_p1"),
              paste0("P(ECOG 1) - ", row$level1[1]),
              min = 0,
              max = 100,
              value = round(100 * row$p1[1]),
              step = 0.1,
              post = "%"
            ),
            shiny::sliderInput(
              session$ns("ecog_p2"),
              paste0("P(ECOG 2) - ", row$level2[1]),
              min = 0,
              max = 100,
              value = round(100 * row$p2[1]),
              step = 0.1,
              post = "%"
            ),
            shiny::tags$p(
              class = "subtle",
              paste(
                "Enter the three category weights independently.",
                "When Add / replace is clicked, the app normalizes them to sum to 100%.",
                "For example, 50 / 38.9 / 11.1 gives P(0)=0.50, P(1)=0.389, P(2)=0.111."
              )
            )
          )
        }
      })

      shiny::observeEvent(input$apply_categorical, {
        x <- categorical_settings()
        i <- match(input$categorical_covariate, x$covariate)

        if (is.na(i)) {
          defaults <- .ccb_categorical_defaults()
          row <- defaults[
            defaults$covariate == input$categorical_covariate,
            ,
            drop = FALSE
          ]
          if (!nrow(row)) {
            shiny::showNotification(
              "Could not find the selected categorical covariate definition.",
              type = "error"
            )
            return()
          }
          x <- rbind(x, row)
          rownames(x) <- NULL
          i <- nrow(x)
        }

        if (identical(x$type[i], "binary")) {
          p1 <- as.numeric(input$binary_prevalence) / 100
          x$p1[i] <- p1
          x$p0[i] <- 1 - p1
          x$p2[i] <- 0
        } else {
          weights <- c(
            as.numeric(input$ecog_p0),
            as.numeric(input$ecog_p1),
            as.numeric(input$ecog_p2)
          )
          if (any(!is.finite(weights)) || sum(weights) <= 0) {
            shiny::showNotification(
              "ECOG category weights must be non-negative and total more than zero.",
              type = "error"
            )
            return()
          }
          probs <- weights / sum(weights)
          x$p0[i] <- probs[1]
          x$p1[i] <- probs[2]
          x$p2[i] <- probs[3]
          x$ordinal_shift[i] <- NA_real_
        }
        categorical_settings(x)
        shiny::showNotification(
          paste0("Added / updated categorical covariate: ", input$categorical_covariate),
          type = "message"
        )
      })

      output$categorical_plot <- shiny::renderPlot({
        x <- categorical_settings()
        row <- x[x$covariate == input$categorical_covariate, , drop = FALSE]
        shiny::req(nrow(row) == 1)

        if (identical(row$type[1], "binary")) {
          probs <- c(row$p0[1], row$p1[1])
          labels <- c(paste0("0: ", row$level0[1]), paste0("1: ", row$level1[1]))
        } else {
          probs <- c(row$p0[1], row$p1[1], row$p2[1])
          labels <- c(
            paste0("0: ", row$level0[1]),
            paste0("1: ", row$level1[1]),
            paste0("2: ", row$level2[1])
          )
        }

        graphics::barplot(
          probs,
          names.arg = labels,
          ylim = c(0, 1),
          ylab = "Probability",
          main = paste(row$covariate[1], "distribution")
        )
      })

      output$categorical_table <- DT::renderDT({
        x <- categorical_settings()
        show <- x[, c(
          "covariate", "type", "level0", "level1", "level2", "p0", "p1", "p2"
        )]
        show$p0 <- round(show$p0, 3)
        show$p1 <- round(show$p1, 3)
        show$p2 <- round(show$p2, 3)
        names(show) <- c(
          "Covariate", "Type", "0 label", "1 label", "2 label", "P(0)", "P(1)", "P(2)"
        )
        DT::datatable(
          show,
          rownames = FALSE,
          selection = "single",
          options = list(scrollX = TRUE, paging = FALSE, searching = FALSE, info = FALSE)
        )
      })

      shiny::observeEvent(input$categorical_table_rows_selected, {
        rows <- input$categorical_table_rows_selected
        if (!length(rows)) return()
        x <- categorical_settings()
        if (rows[1] <= nrow(x)) {
          shiny::updateSelectInput(session, "categorical_covariate", selected = x$covariate[rows[1]])
        }
      })

      shiny::observeEvent(input$remove_categorical, {
        rows <- input$categorical_table_rows_selected
        if (!length(rows)) {
          shiny::showNotification(
            "Select a categorical-covariate row first.",
            type = "warning"
          )
          return()
        }

        x <- categorical_settings()
        rows <- rows[rows <= nrow(x)]
        if (!length(rows)) return()

        removed <- paste(x$covariate[rows], collapse = ", ")
        x <- x[-rows, , drop = FALSE]
        rownames(x) <- NULL
        categorical_settings(x)

        if (nrow(x)) {
          shiny::updateSelectInput(
            session,
            "categorical_covariate",
            selected = x$covariate[1]
          )
        }

        shiny::showNotification(
          paste0("Removed categorical covariate: ", removed),
          type = "message"
        )
      })

      truth_editor_defaults <- function(covariate) {
        continuous <- .ccb_continuous_defaults()
        categorical <- .ccb_categorical_defaults()

        if (covariate %in% continuous$covariate) {
          row <- continuous[continuous$covariate == covariate, , drop = FALSE]
          shiny::updateSelectInput(session, "truth_form", selected = "power")
          shiny::updateNumericInput(session, "truth_reference", value = row$mean[1])
          shiny::updateNumericInput(session, "truth_effect", value = 0.5)
        } else if (covariate %in% categorical$covariate) {
          shiny::updateSelectInput(session, "truth_form", selected = "binary_multiplier")
          shiny::updateNumericInput(session, "truth_reference", value = 1)
          shiny::updateNumericInput(session, "truth_effect", value = 1.2)
        }
      }

      shiny::observeEvent(input$truth_covariate, {
        selected <- input$truth_table_rows_selected
        if (length(selected)) return()
        truth_editor_defaults(input$truth_covariate)
      }, ignoreInit = FALSE)

      shiny::observeEvent(input$add_truth, {
        x <- truth_settings()
        new_row <- data.frame(
          covariate = as.character(input$truth_covariate),
          parameter = as.character(input$truth_parameter),
          form = as.character(input$truth_form),
          reference = as.numeric(input$truth_reference),
          effect = as.numeric(input$truth_effect),
          stringsAsFactors = FALSE
        )

        if (!is.finite(new_row$reference[1]) || !is.finite(new_row$effect[1])) {
          shiny::showNotification("Reference and effect must be numeric.", type = "error")
          return()
        }

        same <- x$covariate == new_row$covariate & x$parameter == new_row$parameter
        if (any(same)) {
          x[which(same)[1], ] <- new_row[1, ]
          action <- "Replaced existing relationship"
        } else {
          x <- rbind(x, new_row)
          action <- "Added relationship"
        }

        rownames(x) <- NULL
        truth_settings(x)
        shiny::showNotification(
          paste0(action, ": ", new_row$covariate[1], " -> ", new_row$parameter[1]),
          type = "message"
        )
      })

      shiny::observeEvent(input$new_truth, {
        proxy <- DT::dataTableProxy(session$ns("truth_table"))
        DT::selectRows(proxy, NULL)
        truth_editor_defaults(input$truth_covariate)
        shiny::showNotification("Ready to add a new synthetic-truth relationship.", type = "message")
      })

      shiny::observeEvent(input$truth_table_rows_selected, {
        rows <- input$truth_table_rows_selected
        if (!length(rows)) return()
        x <- truth_settings()
        if (rows[1] > nrow(x)) return()
        row <- x[rows[1], , drop = FALSE]
        shiny::updateSelectInput(session, "truth_covariate", selected = row$covariate[1])
        shiny::updateSelectInput(session, "truth_parameter", selected = row$parameter[1])
        shiny::updateSelectInput(session, "truth_form", selected = row$form[1])
        shiny::updateNumericInput(session, "truth_reference", value = row$reference[1])
        shiny::updateNumericInput(session, "truth_effect", value = row$effect[1])
      })

      shiny::observeEvent(input$remove_truth, {
        rows <- input$truth_table_rows_selected
        if (!length(rows)) {
          shiny::showNotification("Select a relationship row first.", type = "warning")
          return()
        }
        x <- truth_settings()
        x <- x[-rows, , drop = FALSE]
        rownames(x) <- NULL
        truth_settings(x)
        shiny::showNotification("Removed selected synthetic-truth relationship.", type = "message")
      })

      output$truth_table <- DT::renderDT({
        x <- truth_settings()
        show <- x
        names(show) <- c("Covariate", "PK parameter", "Form", "Reference / active", "Effect")
        DT::datatable(
          show,
          rownames = FALSE,
          selection = "single",
          options = list(scrollX = TRUE, paging = FALSE, searching = FALSE, info = FALSE)
        )
      })

      make_population <- function() {
        .ccb_population_v2(
          n = as.integer(input$n),
          seed = as.integer(input$seed),
          continuous_settings = continuous_settings(),
          categorical_settings = categorical_settings(),
          stress = input$stress
        )
      }

      preview_population <- shiny::eventReactive(input$preview, {
        make_population()
      })

      output$preview_table <- DT::renderDT({
        x <- preview_population()
        DT::datatable(
          head(x, 100),
          rownames = FALSE,
          options = list(
            scrollX = TRUE,
            scrollY = "300px",
            paging = FALSE,
            searching = FALSE,
            info = FALSE
          )
        )
      })

      shiny::observeEvent(input$generate, {
        tryCatch(
          {
            status("Generating synthetic cohort...")
            pop <- make_population()
            sample_times <- .ccb_numvec(input$sample_times)
            if (any(sample_times < 0)) stop("Sampling times must be non-negative.")

            sim <- .ccb_simulate_v2(
              pop = pop,
              seed = as.integer(input$seed),
              stress = input$stress,
              KA = input$ka,
              CL = input$cl,
              VC = input$vc,
              Q = input$q,
              VP = input$vp,
              iiv_cl = input$iiv_cl,
              iiv_vc = input$iiv_vc,
              prop_sd = input$ruv,
              dose = input$dose,
              n_doses = as.integer(input$n_doses),
              tau = input$tau,
              sample_times = sample_times,
              effects = truth_settings()
            )

            run_id <- paste0("custom_", format(Sys.time(), "%Y%m%d_%H%M%S"))
            out_dir <- file.path(app_root, "generated_cohorts", run_id)
            dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

            dataset_path <- file.path(out_dir, "poppk_dataset.csv")
            subject_truth_path <- file.path(out_dir, "subject_truth.csv")
            record_truth_path <- file.path(out_dir, "record_truth.csv")
            spec_path <- file.path(out_dir, "cohort_spec.yml")
            manifest_path <- file.path(out_dir, "output_manifest.csv")

            utils::write.csv(sim$poppk_dataset, dataset_path, row.names = FALSE, na = "")
            utils::write.csv(sim$subject_truth, subject_truth_path, row.names = FALSE)
            utils::write.csv(sim$record_truth, record_truth_path, row.names = FALSE)

            continuous_yaml <- lapply(
              seq_len(nrow(continuous_settings())),
              function(i) as.list(continuous_settings()[i, , drop = FALSE])
            )
            categorical_yaml <- lapply(
              seq_len(nrow(categorical_settings())),
              function(i) as.list(categorical_settings()[i, , drop = FALSE])
            )
            truth_yaml <- lapply(
              seq_len(nrow(truth_settings())),
              function(i) as.list(truth_settings()[i, , drop = FALSE])
            )

            spec <- list(
              cohort_type = "custom_synthetic",
              generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
              working_project_name = current_project_name(),
              model = "oral_2cmt_first_order",
              seed = as.integer(input$seed),
              n_subjects = nrow(pop),
              stress_profile = input$stress,
              typical = list(KA = input$ka, CL = input$cl, VC = input$vc, Q = input$q, VP = input$vp),
              iiv_log_sd = list(CL = sim$iiv_cl_used, VC = sim$iiv_vc_used),
              ruv = list(type = "proportional", sd = input$ruv),
              dosing = list(amount_mg = input$dose, n_doses = as.integer(input$n_doses), interval_h = input$tau),
              sampling_times_after_each_dose_h = as.list(sample_times),
              continuous_covariates = continuous_yaml,
              categorical_covariates = categorical_yaml,
              synthetic_truth_relationships = truth_yaml,
              note = paste(
                "Synthetic truth is stored separately.",
                "ETA and true PK parameters are not included in poppk_dataset.csv."
              )
            )
            yaml::write_yaml(spec, spec_path)

            manifest <- data.frame(
              file = c(
                "poppk_dataset.csv", "subject_truth.csv", "record_truth.csv",
                "cohort_spec.yml"
              ),
              role = c(
                "PopPK fitting dataset", "Subject-level simulation truth",
                "Observation-level simulation truth", "Reproducible cohort specification"
              ),
              stringsAsFactors = FALSE
            )
            utils::write.csv(manifest, manifest_path, row.names = FALSE)

            generated_result(list(
              dataset_path = normalizePath(dataset_path, winslash = "/", mustWork = TRUE),
              subject_truth_path = normalizePath(subject_truth_path, winslash = "/", mustWork = TRUE),
              record_truth_path = normalizePath(record_truth_path, winslash = "/", mustWork = TRUE),
              spec_path = normalizePath(spec_path, winslash = "/", mustWork = TRUE),
              output_dir = normalizePath(out_dir, winslash = "/", mustWork = TRUE)
            ))

            status(paste0(
              "COMPLETE\n",
              nrow(pop), " subjects\n",
              nrow(sim$poppk_dataset), " event records\n",
              "Truth relationships: ", nrow(truth_settings())
            ))
          },
          error = function(e) {
            status(paste0("ERROR: ", conditionMessage(e)))
            shiny::showNotification(conditionMessage(e), type = "error", duration = NULL)
          }
        )
      })

      shiny::observeEvent(input$save_to_project, {
        x <- generated_result()
        if (is.null(x)) {
          shiny::showNotification("Generate a cohort first.", type = "warning")
          return()
        }

        nm <- current_project_name()
        if (!nzchar(nm)) {
          shiny::showNotification("Enter a Working project name at the top of the app first.", type = "error")
          return()
        }

        slug <- if (exists("slugify_project_name", mode = "function")) {
          slugify_project_name(nm)
        } else {
          z <- gsub("[^A-Za-z0-9_-]+", "_", trimws(nm))
          z <- gsub("_+", "_", z)
          z <- gsub("^_|_$", "", z)
          if (!nzchar(z)) "project" else z
        }

        project_root <- file.path(app_root, "projects", slug)
        cohort_root <- file.path(project_root, "cohorts", basename(x$output_dir))
        dir.create(cohort_root, recursive = TRUE, showWarnings = FALSE)

        files <- c(
          x$dataset_path,
          x$subject_truth_path,
          x$record_truth_path,
          x$spec_path,
          file.path(x$output_dir, "output_manifest.csv")
        )
        files <- files[file.exists(files)]
        ok <- file.copy(files, cohort_root, overwrite = TRUE)
        if (!all(ok)) stop("Could not copy all cohort bundle files into the working project.")

        copied_spec <- file.path(cohort_root, "cohort_spec.yml")
        if (file.exists(copied_spec) && requireNamespace("yaml", quietly = TRUE)) {
          spec <- yaml::read_yaml(copied_spec)
          spec$project <- list(
            name = nm,
            root = normalizePath(project_root, winslash = "/", mustWork = FALSE),
            cohort_root = normalizePath(cohort_root, winslash = "/", mustWork = FALSE),
            saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
          )
          yaml::write_yaml(spec, copied_spec)
        }

        save_status(paste0(
          "SAVED TO WORKING PROJECT\n",
          normalizePath(cohort_root, winslash = "/", mustWork = TRUE)
        ))
        shiny::showNotification(
          paste0("Saved cohort bundle to project: ", nm),
          type = "message"
        )
      })

      generated_result
    }
  )
}

custom_cohort_backend_smoke <- function() {
  continuous <- .ccb_continuous_defaults()[c(2, 3), , drop = FALSE]
  categorical <- .ccb_categorical_defaults()[c(5, 6), , drop = FALSE]
  effects <- data.frame(
    covariate = c("WT", "CRCL"),
    parameter = c("CL", "CL"),
    form = c("power", "power"),
    reference = c(70, 90),
    effect = c(0.75, 0.50),
    stringsAsFactors = FALSE
  )

  pop <- .ccb_population_v2(
    n = 10,
    seed = 12345,
    continuous_settings = continuous,
    categorical_settings = categorical,
    stress = "none"
  )

  sim <- .ccb_simulate_v2(
    pop = pop,
    seed = 12345,
    stress = "none",
    KA = 1,
    CL = 5,
    VC = 20,
    Q = 3,
    VP = 30,
    iiv_cl = 0.20,
    iiv_vc = 0.20,
    prop_sd = 0.15,
    dose = 100,
    n_doses = 1,
    tau = 24,
    sample_times = c(0.5, 1, 2, 4, 8, 12, 24),
    effects = effects
  )

  x <- sim$poppk_dataset
  out <- data.frame(
    subjects = length(unique(x$ID)),
    records = nrow(x),
    dose_records = sum(x$EVID == 1),
    observation_records = sum(x$EVID == 0),
    finite_observation_dv = sum(is.finite(x$DV[x$EVID == 0])),
    eta_leak = any(grepl("^ETA_", names(x))),
    truth_parameter_leak = any(grepl("_TRUE$", names(x))),
    stringsAsFactors = FALSE
  )

  out$PASS <-
    out$subjects == 10 &&
    out$records == 80 &&
    out$dose_records == 10 &&
    out$observation_records == 70 &&
    out$finite_observation_dv == 70 &&
    !out$eta_leak &&
    !out$truth_parameter_leak

  out
}
