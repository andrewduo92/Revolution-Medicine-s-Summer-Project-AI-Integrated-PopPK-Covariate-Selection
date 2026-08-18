# ============================================================
# Model Validation App v0.5
# Classical PopPK
#
# Stage 01 live integration:
# active cohort -> saved Model Setup -> nlmixr2 FOCEI base fit
#
# Downstream stages remain intentionally inactive.
# ============================================================


.cp_or <- function(x, y) {
  if (
    is.null(x) ||
    !length(x) ||
    all(is.na(x)) ||
    !nzchar(as.character(x[[1]]))
  ) {
    y
  } else {
    x
  }
}


.cp_slug <- function(x) {

  x <- trimws(
    as.character(
      .cp_or(x, "project")
    )
  )

  x <- gsub(
    "[^A-Za-z0-9_-]+",
    "_",
    x
  )

  x <- gsub(
    "_+",
    "_",
    x
  )

  x <- gsub(
    "^_|_$",
    "",
    x
  )

  if (!nzchar(x)) {
    x <- "project"
  }

  x
}


.cp_latest_model_setup <- function(
    app_root,
    project_name) {

  project_slug <-
    .cp_slug(
      project_name
    )

  root <- file.path(
    app_root,
    "projects",
    project_slug,
    "model_setup"
  )

  if (!dir.exists(root)) {
    return(NULL)
  }

  files <- list.files(
    root,
    pattern = "^model_setup\\.yml$",
    recursive = TRUE,
    full.names = TRUE
  )

  if (!length(files)) {
    return(NULL)
  }

  info <- file.info(files)

  files[
    which.max(
      info$mtime
    )
  ]
}


.cp_read_initial <- function(
    setup_path) {

  defaults <- list(
    KA = 1,
    CL = 5,
    VC = 20,
    Q = 3,
    VP = 30
  )

  if (
    is.null(setup_path) ||
    !file.exists(setup_path)
  ) {
    return(defaults)
  }

  x <- yaml::read_yaml(
    setup_path
  )

  z <- x$initial

  if (is.null(z)) {
    z <- x$typical
  }

  if (is.null(z)) {
    return(defaults)
  }

  pick <- function(
      keys,
      default) {

    for (key in keys) {

      value <- z[[key]]

      if (
        !is.null(value) &&
        length(value) &&
        is.finite(
          suppressWarnings(
            as.numeric(value[[1]])
          )
        )
      ) {
        return(
          as.numeric(
            value[[1]]
          )
        )
      }
    }

    default
  }

  list(
    KA = pick(
      c("KA", "ka"),
      defaults$KA
    ),

    CL = pick(
      c("CL", "cl"),
      defaults$CL
    ),

    VC = pick(
      c("VC", "Vc", "vc"),
      defaults$VC
    ),

    Q = pick(
      c("Q", "q"),
      defaults$Q
    ),

    VP = pick(
      c("VP", "Vp", "vp"),
      defaults$VP
    )
  )
}


.cp_standardize_data <- function(
    data,
    mapping) {

  if (
    is.null(data) ||
    !nrow(data)
  ) {
    stop(
      "No active cohort is available."
    )
  }

  required_roles <- c(
    "id",
    "time",
    "dv",
    "amt",
    "evid"
  )

  for (role in required_roles) {

    nm <- mapping[[role]]

    if (
      is.null(nm) ||
      !nzchar(nm) ||
      !nm %in% names(data)
    ) {
      stop(
        "Required PopPK mapping is missing: ",
        toupper(role)
      )
    }
  }


  out <- data


  copy_role <- function(
      role,
      target) {

    nm <- mapping[[role]]

    if (
      !is.null(nm) &&
      nzchar(nm) &&
      nm %in% names(out)
    ) {
      out[[target]] <<-
        out[[nm]]
    }
  }


  copy_role(
    "id",
    "ID"
  )

  copy_role(
    "time",
    "TIME"
  )

  copy_role(
    "dv",
    "DV"
  )

  copy_role(
    "amt",
    "AMT"
  )

  copy_role(
    "evid",
    "EVID"
  )

  copy_role(
    "cmt",
    "CMT"
  )

  copy_role(
    "mdv",
    "MDV"
  )


  original_id <-
    as.character(
      out$ID
    )

  numeric_id <-
    suppressWarnings(
      as.numeric(
        original_id
      )
    )

  if (
    any(
      !is.finite(
        numeric_id
      )
    )
  ) {

    out$ORIGINAL_ID <-
      original_id

    out$ID <-
      as.integer(
        factor(
          original_id,
          levels = unique(
            original_id
          )
        )
      )

  } else {

    out$ID <-
      numeric_id
  }


  for (
    nm in c(
      "TIME",
      "DV",
      "AMT",
      "EVID"
    )
  ) {

    out[[nm]] <-
      suppressWarnings(
        as.numeric(
          out[[nm]]
        )
      )
  }


  if (
    !"CMT" %in% names(out) ||
    all(
      is.na(
        suppressWarnings(
          as.numeric(
            out$CMT
          )
        )
      )
    )
  ) {

    out$CMT <-
      ifelse(
        out$EVID == 1,
        1,
        2
      )

  } else {

    out$CMT <-
      suppressWarnings(
        as.numeric(
          out$CMT
        )
      )
  }


  if (
    !"MDV" %in% names(out)
  ) {

    out$MDV <-
      ifelse(
        out$EVID == 1,
        1,
        0
      )

  } else {

    out$MDV <-
      suppressWarnings(
        as.numeric(
          out$MDV
        )
      )
  }


  out$AMT[
    is.na(
      out$AMT
    ) &
      out$EVID == 0
  ] <- 0


  dose_rows <-
    out$EVID == 1

  obs_rows <-
    out$EVID == 0


  if (!any(dose_rows, na.rm = TRUE)) {
    stop(
      "No dose records were detected."
    )
  }

  if (!any(obs_rows, na.rm = TRUE)) {
    stop(
      "No observation records were detected."
    )
  }

  if (
    any(
      !is.finite(
        out$TIME
      )
    )
  ) {
    stop(
      "TIME contains non-finite values."
    )
  }

  if (
    any(
      !is.finite(
        out$AMT[dose_rows]
      )
    )
  ) {
    stop(
      "Dose records contain missing/non-numeric AMT."
    )
  }

  if (
    any(
      !is.finite(
        out$DV[
          obs_rows &
            out$MDV == 0
        ]
      )
    )
  ) {
    stop(
      "Observation records contain missing/non-numeric DV."
    )
  }


  out <- out[
    order(
      out$ID,
      out$TIME,
      -out$EVID
    ),
    ,
    drop = FALSE
  ]

  rownames(out) <- NULL

  out
}


.cp_make_base_model <- function(
    initial) {

  if (
    any(
      !is.finite(
        unlist(initial)
      )
    ) ||
    any(
      unlist(initial) <= 0
    )
  ) {
    stop(
      paste(
        "KA, CL, Vc, Q, and Vp initial",
        "estimates must all be positive."
      )
    )
  }


  eval(
    bquote(
      function() {

        ini({

          tka <-
            .(log(initial$KA))

          tcl <-
            .(log(initial$CL))

          tvc <-
            .(log(initial$VC))

          tq <-
            .(log(initial$Q))

          tvp <-
            .(log(initial$VP))

          eta.cl ~ 0.04

          eta.vc ~ 0.04

          prop.err <- 0.15
        })


        model({

          ka <-
            exp(tka)

          cl <-
            exp(
              tcl +
                eta.cl
            )

          vc <-
            exp(
              tvc +
                eta.vc
            )

          q <-
            exp(tq)

          vp <-
            exp(tvp)


          d/dt(depot) <-
            -ka * depot


          d/dt(central) <-
            ka * depot -
            (cl / vc) *
              central -
            (q / vc) *
              central +
            (q / vp) *
              peripheral


          d/dt(peripheral) <-
            (q / vc) *
              central -
            (q / vp) *
              peripheral


          cp <-
            central /
            vc


          cp ~ prop(
            prop.err
          )
        })
      }
    )
  )
}


.cp_first_numeric <- function(
    x) {

  z <- suppressWarnings(
    as.numeric(
      x
    )
  )

  z <- z[
    is.finite(z)
  ]

  if (length(z)) {
    z[[1]]
  } else {
    NA_real_
  }
}


.cp_fit_metrics <- function(
    fit) {

  objf <- tryCatch(
    .cp_first_numeric(
      fit$objf
    ),
    error = function(e) {
      NA_real_
    }
  )

  aic <- tryCatch(
    .cp_first_numeric(
      stats::AIC(
        fit
      )
    ),
    error = function(e) {
      NA_real_
    }
  )

  bic <- tryCatch(
    .cp_first_numeric(
      stats::BIC(
        fit
      )
    ),
    error = function(e) {
      NA_real_
    }
  )


  data.frame(
    Metric = c(
      "OBJF",
      "AIC",
      "BIC"
    ),

    Value = c(
      objf,
      aic,
      bic
    ),

    stringsAsFactors = FALSE
  )
}


.cp_parameter_table <- function(
    fit) {

  fx <- tryCatch(
    nlmixr2est::fixef(
      fit
    ),
    error = function(e) {
      NULL
    }
  )

  if (is.null(fx)) {

    return(
      data.frame(
        Parameter = character(),
        Estimate = numeric(),
        Typical_Value = numeric()
      )
    )
  }


  fx <-
    as.numeric(
      fx
    )

  names(fx) <-
    names(
      nlmixr2est::fixef(
        fit
      )
    )


  transform_names <- c(
    tka = "KA",
    tcl = "CL",
    tvc = "Vc",
    tq = "Q",
    tvp = "Vp"
  )


  typical <- vapply(
    names(fx),
    function(nm) {

      if (
        nm %in%
          names(
            transform_names
          )
      ) {

        exp(
          fx[[nm]]
        )

      } else {

        fx[[nm]]
      }
    },
    numeric(1)
  )


  data.frame(
    Parameter =
      names(fx),

    Estimate =
      unname(fx),

    Typical_Value =
      unname(typical),

    stringsAsFactors = FALSE
  )
}


.cp_run_stage01 <- function(
    data,
    mapping,
    app_root,
    project_name,
    dataset_name) {

  if (
    !requireNamespace(
      "nlmixr2",
      quietly = TRUE
    )
  ) {
    stop(
      "Package nlmixr2 is not installed."
    )
  }

  if (
    !requireNamespace(
      "nlmixr2est",
      quietly = TRUE
    )
  ) {
    stop(
      "Package nlmixr2est is not installed."
    )
  }

  if (
    !requireNamespace(
      "rxode2",
      quietly = TRUE
    )
  ) {
    stop(
      "Package rxode2 is not installed."
    )
  }


  setup_path <-
    .cp_latest_model_setup(
      app_root,
      project_name
    )


  if (is.null(setup_path)) {

    stop(
      paste(
        "No saved Model Setup was found.",
        "Return to 03 Model Setup and click",
        "Save Model Setup first."
      )
    )
  }


  initial <-
    .cp_read_initial(
      setup_path
    )


  model_data <-
    .cp_standardize_data(
      data,
      mapping
    )


  model <-
    .cp_make_base_model(
      initial
    )


  fit <-
    nlmixr2est::nlmixr2(
      model,
      model_data,
      est = "focei",
      control =
        nlmixr2est::foceiControl()
    )


  metrics <-
    .cp_fit_metrics(
      fit
    )


  parameters <-
    .cp_parameter_table(
      fit
    )


  run_id <- paste0(
    "run_",
    format(
      Sys.time(),
      "%Y%m%d_%H%M%S"
    )
  )


  project_slug <-
    .cp_slug(
      project_name
    )


  out_dir <- file.path(
    app_root,
    "projects",
    project_slug,
    "classical_poppk",
    "01_Base_Model",
    run_id
  )


  dir.create(
    file.path(
      out_dir,
      "Fits"
    ),
    recursive = TRUE,
    showWarnings = FALSE
  )

  dir.create(
    file.path(
      out_dir,
      "Tables"
    ),
    recursive = TRUE,
    showWarnings = FALSE
  )

  dir.create(
    file.path(
      out_dir,
      "Models"
    ),
    recursive = TRUE,
    showWarnings = FALSE
  )


  fit_path <- file.path(
    out_dir,
    "Fits",
    "stage01_base_model_fit.rds"
  )


  saveRDS(
    fit,
    fit_path
  )


  utils::write.csv(
    model_data,
    file.path(
      out_dir,
      "Tables",
      "stage01_model_input.csv"
    ),
    row.names = FALSE,
    na = ""
  )


  utils::write.csv(
    metrics,
    file.path(
      out_dir,
      "Tables",
      "stage01_fit_metrics.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    parameters,
    file.path(
      out_dir,
      "Tables",
      "stage01_parameter_estimates.csv"
    ),
    row.names = FALSE
  )


  model_spec <- list(

    stage =
      "01_Base_Model",

    generated_at =
      format(
        Sys.time(),
        "%Y-%m-%d %H:%M:%S %Z"
      ),

    project_name =
      project_name,

    dataset_name =
      dataset_name,

    source_model_setup =
      normalizePath(
        setup_path,
        winslash = "/",
        mustWork = TRUE
      ),

    structural_model =
      "oral_2cmt_first_order",

    estimation =
      "FOCEI",

    provisional_iiv =
      c(
        "CL",
        "Vc"
      ),

    provisional_ruv =
      "proportional",

    initial =
      initial,

    note =
      paste(
        "Stage 01 is a provisional base fit.",
        "Formal IIV/RUV candidate comparison belongs",
        "to Classical PopPK Stage 02."
      )
  )


  yaml::write_yaml(
    model_spec,
    file.path(
      out_dir,
      "Models",
      "stage01_model_spec.yml"
    )
  )


  manifest <- data.frame(

    artifact = c(
      "Fits/stage01_base_model_fit.rds",
      "Tables/stage01_model_input.csv",
      "Tables/stage01_fit_metrics.csv",
      "Tables/stage01_parameter_estimates.csv",
      "Models/stage01_model_spec.yml"
    ),

    role = c(
      "nlmixr2 FOCEI fit object",
      "standardized model input",
      "fit criteria",
      "fixed-effect estimates",
      "reproducible Stage 01 specification"
    ),

    stringsAsFactors = FALSE
  )


  utils::write.csv(
    manifest,
    file.path(
      out_dir,
      "output_manifest.csv"
    ),
    row.names = FALSE
  )


  list(
    fit = fit,
    metrics = metrics,
    parameters = parameters,
    initial = initial,
    model_data = model_data,
    setup_path = setup_path,
    fit_path = fit_path,
    output_dir =
      normalizePath(
        out_dir,
        winslash = "/",
        mustWork = TRUE
      )
  )
}


classical_poppk_ui <- function(id) {

  ns <- shiny::NS(id)

  shiny::tagList(

    shiny::div(
      class = "section-card",

      shiny::h3(
        "2 Classical PopPK"
      ),

      shiny::p(
        paste(
          "Validated oral two-compartment",
          "nlmixr2 workflow."
        )
      )
    ),


    shiny::tabsetPanel(
      id = ns(
        "classical_stage_tabs"
      ),

      selected =
        "01 Base Model",


      shiny::tabPanel(
        "01 Base Model",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "Model input"
          ),

          shiny::uiOutput(
            ns(
              "stage01_input_status"
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Provisional Base Model"
          ),

          shiny::p(
            paste(
              "Oral 2CMT, first-order absorption,",
              "FOCEI, provisional IIV on CL + Vc,",
              "proportional residual error."
            )
          ),

          shiny::p(
            class = "subtle",

            paste(
              "Formal IIV/RUV candidate comparison",
              "is intentionally deferred to Stage 02."
            )
          ),

          shiny::actionButton(
            ns(
              "run_stage01"
            ),
            "Run Stage 01 Base Model",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          shiny::verbatimTextOutput(
            ns(
              "stage01_run_status"
            )
          )
        ),


        shiny::fluidRow(

          shiny::column(
            5,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Fit Criteria"
              ),

              DT::DTOutput(
                ns(
                  "stage01_metrics"
                )
              )
            )
          ),


          shiny::column(
            7,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Fixed Effects"
              ),

              DT::DTOutput(
                ns(
                  "stage01_parameters"
                )
              )
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Saved Stage 01 Run"
          ),

          shiny::verbatimTextOutput(
            ns(
              "stage01_output_path"
            )
          )
        )
      ),


      shiny::tabPanel(
        "02 IIV / RUV / FOCEI",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "02 IIV / RUV / FOCEI"
          ),

          shiny::p(
            paste(
              "Evaluate alternative between-subject variability",
              "(IIV) and residual unexplained variability (RUV)",
              "structures using FOCEI."
            )
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Stage 01 establishes the structural model.",
              "Stage 02 asks which variability model is supported",
              "by the data."
            )
          )
        ),


        shiny::fluidRow(

          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "IIV Candidate Structures"
              ),

              shiny::checkboxGroupInput(
                ns("stage02_iiv"),
                NULL,
                choices = c(
                  "CL + Vc" =
                    "CL_VC",

                  "CL + Vc + Q + Vp" =
                    "CL_VC_Q_VP",

                  "CL + Vc + Q + Vp + KA" =
                    "CL_VC_Q_VP_KA"
                ),
                selected = c(
                  "CL_VC",
                  "CL_VC_Q_VP",
                  "CL_VC_Q_VP_KA"
                )
              ),

              shiny::hr(),

              shiny::h5(
                "What does this mean?"
              ),

              shiny::uiOutput(
                ns("stage02_iiv_explanation")
              )
            )
          ),


          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "RUV Candidate Structures"
              ),

              shiny::checkboxGroupInput(
                ns("stage02_ruv"),
                NULL,
                choices = c(
                  "Proportional" =
                    "proportional",

                  "Additive" =
                    "additive",

                  "Combined additive + proportional" =
                    "combined"
                ),
                selected = c(
                  "proportional",
                  "additive",
                  "combined"
                )
              ),

              shiny::hr(),

              shiny::h5(
                "What does this mean?"
              ),

              shiny::uiOutput(
                ns("stage02_ruv_explanation")
              )
            )
          )
        ),


        shiny::fluidRow(

          shiny::column(
            4,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Initial ETA SD"
              ),

              shiny::numericInput(
                ns("stage02_eta_sd"),
                NULL,
                value = 0.20,
                min = 0.01,
                step = 0.05
              ),

              shiny::p(
                class = "subtle",
                paste(
                  "Starting value only.",
                  "FOCEI estimates the final IIV."
                )
              ),

              shiny::p(
                paste(
                  "An ETA SD of 0.20 corresponds",
                  "to an initial variance of 0.04."
                )
              )
            )
          ),


          shiny::column(
            4,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Initial Proportional SD"
              ),

              shiny::numericInput(
                ns("stage02_prop_sd"),
                NULL,
                value = 0.15,
                min = 0.001,
                step = 0.01
              ),

              shiny::p(
                class = "subtle",
                paste(
                  "Starting fractional residual error.",
                  "0.15 is approximately 15%."
                )
              ),

              shiny::p(
                "Used for proportional and combined candidates."
              )
            )
          ),


          shiny::column(
            4,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Initial Additive SD"
              ),

              shiny::numericInput(
                ns("stage02_add_sd"),
                NULL,
                value = 0.10,
                min = 0.0001,
                step = 0.05
              ),

              shiny::p(
                class = "subtle",
                paste(
                  "Starting residual SD in the same",
                  "units as DV."
                )
              ),

              shiny::p(
                "Used only for additive and combined candidates."
              )
            )
          )
        ),


        shiny::fluidRow(

          shiny::column(
            5,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Model Selection"
              ),

              shiny::selectInput(
                ns("stage02_selection"),
                "Production selection criterion",
                choices = c(
                  "BIC — validated production rule" =
                    "BIC"
                ),
                selected = "BIC"
              ),

              shiny::p(
                class = "subtle",
                paste(
                  "Lower is better.",
                  "BIC rewards improved fit while",
                  "penalizing unnecessary complexity."
                )
              ),

              shiny::uiOutput(
                ns("stage02_grid_size")
              )
            )
          ),


          shiny::column(
            7,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Candidate Model Preview"
              ),

              shiny::uiOutput(
                ns("stage02_math_preview")
              )
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "FOCEI Candidate Grid"
          ),

          shiny::p(
            paste(
              "Each selected IIV structure will be fit",
              "against each selected RUV structure."
            )
          ),

          shiny::actionButton(
            ns("stage02_run"),
            "Run Stage 02 Candidate Grid",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          shiny::verbatimTextOutput(
            ns("stage02_status")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Candidate Comparison"
          ),

          DT::DTOutput(
            ns("stage02_comparison")
          ),

          shiny::plotOutput(
            ns("stage02_comparison_plot"),
            height = "260px"
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Selected Model"
          ),

          shiny::uiOutput(
            ns("stage02_selected_model")
          ),

          shiny::verbatimTextOutput(
            ns("stage02_output_path")
          )
        )
      ),


      shiny::tabPanel(
        "03 Parameter Uncertainty",
        shiny::br(),
        shiny::div(
          class = "section-card",
          shiny::h4(
            "03 Parameter Uncertainty"
          ),
          shiny::p(
            "Backend integration pending."
          )
        )
      ),


      shiny::tabPanel(
        "04 GOF",
        shiny::br(),
        shiny::div(
          class = "section-card",
          shiny::h4(
            "04 GOF"
          ),
          shiny::p(
            "Backend integration pending."
          )
        )
      ),


      shiny::tabPanel(
        "05 ETA / Shrinkage",
        shiny::br(),
        shiny::div(
          class = "section-card",
          shiny::h4(
            "05 ETA / Shrinkage"
          ),
          shiny::p(
            "Backend integration pending."
          )
        )
      ),


      shiny::tabPanel(
        "06 VPC",
        shiny::br(),
        shiny::div(
          class = "section-card",
          shiny::h4("06 VPC"),
          shiny::p(
            "Backend integration pending."
          )
        )
      ),


      shiny::tabPanel(
        "07 Bootstrap",
        shiny::br(),
        shiny::div(
          class = "section-card",
          shiny::h4(
            "07 Bootstrap"
          ),
          shiny::p(
            "Backend integration pending."
          )
        )
      ),


      shiny::tabPanel(
        "08 NPDE",
        shiny::br(),
        shiny::div(
          class = "section-card",
          shiny::h4("08 NPDE"),
          shiny::p(
            "Backend integration pending."
          )
        )
      ),


      shiny::tabPanel(
        "09 SCM",
        shiny::br(),
        shiny::div(
          class = "section-card",
          shiny::h4("09 SCM"),
          shiny::p(
            "Backend integration pending."
          )
        )
      ),


      shiny::tabPanel(
        "10 Qualification / ETA Export",
        shiny::br(),
        shiny::div(
          class = "section-card",
          shiny::h4(
            "10 Qualification / ETA Export"
          ),
          shiny::p(
            "Backend integration pending."
          )
        )
      )
    )
  )
}


classical_poppk_server <- function(
    id,
    app_root,
    data_reactive,
    dataset_name_reactive,
    project_name_reactive,
    mapping_reactive) {

  shiny::moduleServer(
    id,
    function(
      input,
      output,
      session
    ) {

      stage01 <-
        shiny::reactiveVal(
          NULL
        )


      stage01_status <-
        shiny::reactiveVal(
          "Not run in this session."
        )


      # ======================================================
      # Stage 02 educational controls
      # ======================================================

      output$stage02_iiv_explanation <-
        shiny::renderUI({

          selected <- input$stage02_iiv

          if (!length(selected)) {

            return(
              shiny::p(
                class = "status-review",
                "Select at least one IIV structure."
              )
            )
          }

          pieces <- list()


          if ("CL_VC" %in% selected) {

            pieces <- c(
              pieces,
              list(
                shiny::tags$b(
                  "CL + Vc"
                ),

                shiny::p(
                  paste(
                    "Subjects may differ in clearance",
                    "and central volume."
                  )
                ),

                shiny::tags$code(
                  "CL_i = CLpop × exp(ETA_CL)"
                ),

                shiny::br(),

                shiny::tags$code(
                  "Vc_i = Vcpop × exp(ETA_Vc)"
                ),

                shiny::br(),
                shiny::br()
              )
            )
          }


          if ("CL_VC_Q_VP" %in% selected) {

            pieces <- c(
              pieces,
              list(
                shiny::tags$b(
                  "CL + Vc + Q + Vp"
                ),

                shiny::p(
                  paste(
                    "Adds subject-to-subject variability",
                    "in intercompartmental clearance and",
                    "peripheral volume."
                  )
                )
              )
            )
          }


          if ("CL_VC_Q_VP_KA" %in% selected) {

            pieces <- c(
              pieces,
              list(
                shiny::tags$b(
                  "CL + Vc + Q + Vp + KA"
                ),

                shiny::p(
                  paste(
                    "Also allows absorption rate",
                    "to vary between subjects."
                  )
                )
              )
            )
          }


          shiny::tagList(
            pieces
          )
        })


      output$stage02_ruv_explanation <-
        shiny::renderUI({

          selected <- input$stage02_ruv

          if (!length(selected)) {

            return(
              shiny::p(
                class = "status-review",
                "Select at least one RUV structure."
              )
            )
          }


          pieces <- list()


          if (
            "proportional" %in%
              selected
          ) {

            pieces <- c(
              pieces,
              list(
                shiny::tags$b(
                  "Proportional"
                ),

                shiny::tags$code(
                  "DV = IPRED × (1 + EPSprop)"
                ),

                shiny::p(
                  paste(
                    "Residual variability grows as",
                    "concentration increases."
                  )
                )
              )
            )
          }


          if (
            "additive" %in%
              selected
          ) {

            pieces <- c(
              pieces,
              list(
                shiny::tags$b(
                  "Additive"
                ),

                shiny::tags$code(
                  "DV = IPRED + EPSadd"
                ),

                shiny::p(
                  paste(
                    "Residual SD remains approximately",
                    "constant in concentration units."
                  )
                )
              )
            )
          }


          if (
            "combined" %in%
              selected
          ) {

            pieces <- c(
              pieces,
              list(
                shiny::tags$b(
                  "Combined"
                ),

                shiny::tags$code(
                  paste(
                    "DV = IPRED × (1 + EPSprop)",
                    "+ EPSadd"
                  )
                ),

                shiny::p(
                  paste(
                    "Allows both concentration-dependent",
                    "and constant residual variability."
                  )
                )
              )
            )
          }


          shiny::tagList(
            pieces
          )
        })


      output$stage02_grid_size <-
        shiny::renderUI({

          niiv <-
            length(
              input$stage02_iiv
            )

          nruv <-
            length(
              input$stage02_ruv
            )

          nfits <-
            niiv *
            nruv


          shiny::tagList(

            shiny::h5(
              paste0(
                "Candidate fits: ",
                nfits
              )
            ),

            shiny::p(
              class = "subtle",

              paste0(
                niiv,
                " IIV structure",
                ifelse(
                  niiv == 1,
                  "",
                  "s"
                ),
                " × ",
                nruv,
                " RUV structure",
                ifelse(
                  nruv == 1,
                  "",
                  "s"
                ),
                " = ",
                nfits,
                " FOCEI fit",
                ifelse(
                  nfits == 1,
                  "",
                  "s"
                )
              )
            )
          )
        })


      output$stage02_math_preview <-
        shiny::renderUI({

          eta_sd <-
            input$stage02_eta_sd

          prop_sd <-
            input$stage02_prop_sd

          add_sd <-
            input$stage02_add_sd


          shiny::tagList(

            shiny::tags$pre(
              paste0(
                "ETA ~ N(0, ",
                format(
                  eta_sd^2,
                  digits = 4
                ),
                ")\n\n",

                "Initial ETA SD = ",
                eta_sd,
                "\n",

                "Initial proportional SD = ",
                prop_sd,
                "\n",

                "Initial additive SD = ",
                add_sd,
                "\n\n",

                "Selection = lowest ",
                input$stage02_selection
              )
            ),

            shiny::p(
              class = "subtle",

              paste(
                "These SD values are optimizer starting",
                "values, not fixed final estimates."
              )
            )
          )
        })


      stage02_status <-
        shiny::reactiveVal(
          "READY — configure candidate structures and run Stage 02."
        )


      stage02_result <-
        shiny::reactiveVal(
          NULL
        )


      output$stage02_status <-
        shiny::renderText(
          stage02_status()
        )


      output$stage02_comparison <-
        DT::renderDT({

          x <- stage02_result()

          if (is.null(x)) {

            return(
              DT::datatable(
                data.frame(
                  Status =
                    "Run Stage 02 to generate candidate comparison."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          tab <- x$comparison


          display <- data.frame(

            Candidate =
              tab$candidate_id,

            IIV =
              tab$iiv_structure,

            RUV =
              tab$residual_error,

            Fit_Success =
              tab$fit_success,

            Fit_Valid =
              tab$fit_valid,

            OBJF =
              round(
                tab$OBJF,
                3
              ),

            AIC =
              round(
                tab$AIC,
                3
              ),

            BIC =
              round(
                tab$BIC,
                3
              ),

            Delta_BIC =
              round(
                tab$delta_BIC,
                3
              ),

            Selected =
              tab$selected,

            stringsAsFactors = FALSE
          )


          DT::datatable(
            display,
            rownames = FALSE,
            selection = "single",
            options = list(
              pageLength = 10,
              scrollX = TRUE,
              dom = "tip"
            )
          )
        })


      output$stage02_comparison_plot <-
        shiny::renderPlot({

          x <- stage02_result()

          shiny::req(
            !is.null(x)
          )

          tab <- x$comparison

          keep <-
            tab$fit_success &
            tab$fit_valid &
            is.finite(
              tab$delta_BIC
            )

          tab <- tab[
            keep,
            ,
            drop = FALSE
          ]

          shiny::req(
            nrow(tab) > 0
          )


          labels <- paste(
            gsub(
              "_",
              "+",
              tab$iiv_structure
            ),
            tab$residual_error,
            sep = " / "
          )


          ord <- order(
            tab$delta_BIC,
            decreasing = TRUE
          )


          graphics::par(
            mar = c(
              4,
              12,
              2,
              2
            )
          )


          graphics::barplot(
            tab$delta_BIC[ord],
            names.arg = labels[ord],
            horiz = TRUE,
            las = 1,
            xlab = "Delta BIC from selected model",
            main = "Stage 02 Candidate Comparison"
          )


          graphics::abline(
            v = 0,
            lty = 2
          )
        })


      output$stage02_selected_model <-
        shiny::renderUI({

          x <- stage02_result()

          if (is.null(x)) {

            return(
              shiny::p(
                class = "subtle",
                paste(
                  "The selected model will appear here",
                  "after Stage 02 is run."
                )
              )
            )
          }


          sel <- x$selected


          shiny::tagList(

            shiny::h4(
              sel$candidate_id[1]
            ),

            shiny::p(
              shiny::tags$b(
                "IIV: "
              ),
              sel$iiv_structure[1]
            ),

            shiny::p(
              shiny::tags$b(
                "RUV: "
              ),
              sel$residual_error[1]
            ),

            shiny::p(
              shiny::tags$b(
                "BIC: "
              ),
              round(
                sel$BIC[1],
                3
              )
            ),

            shiny::p(
              shiny::tags$b(
                "Selection rule: "
              ),
              sel$selection_rule[1]
            )
          )
        })


      output$stage02_output_path <-
        shiny::renderText({

          x <- stage02_result()

          if (is.null(x)) {
            return("")
          }


          paste(

            "COMPLETE",

            "",

            paste0(
              "Selected fit: ",
              x$selected_fit_path
            ),

            paste0(
              "Output: ",
              x$output_dir
            ),

            paste0(
              "Worker log: ",
              x$worker_log
            ),

            sep = "\n"
          )
        })


      shiny::observeEvent(
        input$stage02_run,
        {

          dat <- data_reactive()

          shiny::req(
            !is.null(dat)
          )


          project_name <-
            project_name_reactive()


          dataset_name <-
            dataset_name_reactive()


          shiny::validate(

            shiny::need(
              nzchar(
                project_name
              ),
              "Enter or open a working project first."
            ),

            shiny::need(
              length(
                input$stage02_iiv
              ) > 0,
              "Select at least one IIV structure."
            ),

            shiny::need(
              length(
                input$stage02_ruv
              ) > 0,
              "Select at least one RUV structure."
            ),

            shiny::need(
              is.finite(
                input$stage02_eta_sd
              ) &&
              input$stage02_eta_sd > 0,
              "Initial ETA SD must be > 0."
            ),

            shiny::need(
              is.finite(
                input$stage02_prop_sd
              ) &&
              input$stage02_prop_sd > 0,
              "Initial proportional SD must be > 0."
            ),

            shiny::need(
              is.finite(
                input$stage02_add_sd
              ) &&
              input$stage02_add_sd > 0,
              "Initial additive SD must be > 0."
            )
          )


          stage02_result(
            NULL
          )


          n_candidates <-
            length(
              input$stage02_iiv
            ) *
            length(
              input$stage02_ruv
            )


          stage02_status(
            paste0(
              "RUNNING — ",
              n_candidates,
              " FOCEI candidate fit",
              ifelse(
                n_candidates == 1,
                "",
                "s"
              ),
              ". Please wait."
            )
          )


          tryCatch(
            {

              result <-
                shiny::withProgress(
                  message =
                    "Running Stage 02 IIV / RUV / FOCEI candidate grid",

                  detail =
                    paste(
                      n_candidates,
                      "candidate fits in isolated R worker"
                    ),

                  value = 0.5,

                  {

                    .cp_run_stage02_isolated(

                      data =
                        dat,

                      mapping =
                        mapping_reactive(),

                      app_root =
                        app_root,

                      project_name =
                        project_name,

                      dataset_name =
                        dataset_name,

                      iiv_structures =
                        input$stage02_iiv,

                      ruv_structures =
                        input$stage02_ruv,

                      eta_sd =
                        input$stage02_eta_sd,

                      prop_sd =
                        input$stage02_prop_sd,

                      add_sd =
                        input$stage02_add_sd
                    )
                  }
                )


              stage02_result(
                result
              )


              stage02_status(
                paste0(
                  "COMPLETE — selected ",
                  result$selected$candidate_id[1],
                  " by lowest valid BIC."
                )
              )


              shiny::showNotification(
                paste(
                  "Stage 02 complete.",
                  "Selected:",
                  result$selected$candidate_id[1]
                ),
                type = "message",
                duration = 8
              )
            },

            error = function(e) {

              stage02_status(
                paste0(
                  "ERROR — ",
                  conditionMessage(e)
                )
              )


              shiny::showNotification(
                conditionMessage(e),
                type = "error",
                duration = NULL
              )
            }
          )
        },
        ignoreInit = TRUE
      )



      output$stage01_input_status <-
        shiny::renderUI({

          dat <-
            data_reactive()

          project_name <-
            project_name_reactive()

          dataset_name <-
            dataset_name_reactive()

          if (is.null(dat)) {

            return(
              shiny::p(
                class = "status-review",
                "No active cohort loaded."
              )
            )
          }


          setup_path <-
            .cp_latest_model_setup(
              app_root,
              project_name
            )


          n_subjects <-
            if (
              "ID" %in%
                names(dat)
            ) {

              length(
                unique(
                  dat$ID
                )
              )

            } else {

              NA_integer_
            }


          shiny::tagList(

            shiny::p(
              shiny::tags$b(
                "Project: "
              ),
              .cp_or(
                project_name,
                "-"
              )
            ),

            shiny::p(
              shiny::tags$b(
                "Active dataset: "
              ),
              .cp_or(
                dataset_name,
                "-"
              )
            ),

            shiny::p(
              shiny::tags$b(
                "Records: "
              ),
              nrow(dat)
            ),

            shiny::p(
              shiny::tags$b(
                "Subjects: "
              ),
              n_subjects
            ),

            shiny::p(
              shiny::tags$b(
                "Saved Model Setup: "
              ),

              if (
                is.null(
                  setup_path
                )
              ) {
                "NOT FOUND"
              } else {
                setup_path
              }
            )
          )
        })


      output$stage01_run_status <-
        shiny::renderText(
          stage01_status()
        )


      shiny::observeEvent(
        input$run_stage01,
        {

          tryCatch(
            {

              dat <-
                data_reactive()

              shiny::req(
                !is.null(dat)
              )


              stage01_status(
                paste(
                  "RUNNING",
                  "FOCEI base model...",
                  sep = "\n"
                )
              )


              result <-
                shiny::withProgress(
                  message =
                    "Running Stage 01 Base Model",

                  value = 0,

                  {

                    shiny::incProgress(
                      0.15,
                      detail =
                        "Checking cohort and Model Setup"
                    )


                    shiny::incProgress(
                      0.15,
                      detail =
                        "Preparing oral 2CMT model"
                    )


                    result <-
                      .cp_run_stage01_isolated(
                        data = dat,
                        mapping =
                          mapping_reactive(),
                        app_root =
                          app_root,
                        project_name =
                          project_name_reactive(),
                        dataset_name =
                          dataset_name_reactive()
                      )


                    shiny::incProgress(
                      0.70,
                      detail =
                        "Saving Stage 01 artifacts"
                    )


                    result
                  }
                )


              stage01(
                result
              )


              stage01_status(
                paste(
                  "COMPLETE",
                  "",
                  paste0(
                    "Fit: ",
                    result$fit_path
                  ),
                  "",
                  paste0(
                    "Output: ",
                    result$output_dir
                  ),
                  sep = "\n"
                )
              )


              shiny::showNotification(
                "Stage 01 Base Model completed.",
                type = "message"
              )

            },
            error = function(e) {

              stage01_status(
                paste0(
                  "ERROR\n",
                  conditionMessage(
                    e
                  )
                )
              )


              shiny::showNotification(
                conditionMessage(e),
                type = "error",
                duration = NULL
              )
            }
          )
        }
      )


      output$stage01_metrics <-
        DT::renderDT({

          x <- stage01()

          shiny::req(
            !is.null(x)
          )

          DT::datatable(
            x$metrics,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              ordering = FALSE,
              info = FALSE
            ),
            class =
              "compact stripe hover"
          )
        })


      output$stage01_parameters <-
        DT::renderDT({

          x <- stage01()

          shiny::req(
            !is.null(x)
          )

          DT::datatable(
            x$parameters,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              scrollX = TRUE
            ),
            class =
              "compact stripe hover"
          )
        })


      output$stage01_output_path <-
        shiny::renderText({

          x <- stage01()

          if (is.null(x)) {
            return(
              "No Stage 01 run saved in this session."
            )
          }

          paste(
            paste0(
              "Model Setup: ",
              x$setup_path
            ),

            paste0(
              "Fit artifact: ",
              x$fit_path
            ),

            paste0(
              "Run directory: ",
              x$output_dir
            ),

            paste0(
              "Worker log: ",
              .cp_or(
                x$worker_log,
                "-"
              )
            ),

            sep = "\n"
          )
        })
    }
  )
}


classical_poppk_stage01_smoke <- function() {

  dat <- data.frame(
    ID = rep(
      1:2,
      each = 3
    ),

    TIME = rep(
      c(
        0,
        1,
        2
      ),
      2
    ),

    DV = c(
      NA,
      1,
      0.5,
      NA,
      1.2,
      0.6
    ),

    AMT = c(
      100,
      0,
      0,
      100,
      0,
      0
    ),

    EVID = c(
      1,
      0,
      0,
      1,
      0,
      0
    ),

    CMT = c(
      1,
      2,
      2,
      1,
      2,
      2
    ),

    MDV = c(
      1,
      0,
      0,
      1,
      0,
      0
    )
  )


  out <-
    .cp_standardize_data(
      dat,
      list(
        id = "ID",
        time = "TIME",
        dv = "DV",
        amt = "AMT",
        evid = "EVID",
        cmt = "CMT",
        mdv = "MDV"
      )
    )


  initial <- list(
    KA = 1,
    CL = 5,
    VC = 20,
    Q = 3,
    VP = 30
  )


  model <-
    .cp_make_base_model(
      initial
    )


  result <- data.frame(

    records =
      nrow(out),

    subjects =
      length(
        unique(
          out$ID
        )
      ),

    doses =
      sum(
        out$EVID == 1
      ),

    observations =
      sum(
        out$EVID == 0
      ),

    model_created =
      is.function(
        model
      ),

    stringsAsFactors = FALSE
  )


  result$PASS <-
    result$records == 6 &&
    result$subjects == 2 &&
    result$doses == 2 &&
    result$observations == 4 &&
    result$model_created


  result
}


# ============================================================
# ISOLATED STAGE 01 EXECUTION
#
# nlmixr2/lotri model estimation is run in a fresh
# Rscript --vanilla process rather than inside the Shiny
# process.  This keeps the validated scientific model unchanged
# while isolating estimation from Shiny session state.
# ============================================================


.cp_run_stage01_isolated <- function(
    data,
    mapping,
    app_root,
    project_name,
    dataset_name) {

  worker_path <- file.path(
    app_root,
    "scripts",
    "classical_stage01_worker.R"
  )

  if (!file.exists(worker_path)) {
    stop(
      paste(
        "Stage 01 worker script was not found:",
        worker_path
      )
    )
  }


  project_slug <-
    .cp_slug(
      project_name
    )


  log_dir <- file.path(
    app_root,
    "projects",
    project_slug,
    "classical_poppk",
    "Logs"
  )

  dir.create(
    log_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  stamp <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )


  log_path <- file.path(
    log_dir,
    paste0(
      "stage01_worker_",
      stamp,
      ".log"
    )
  )


  request_path <- tempfile(
    pattern =
      "classical_stage01_request_",
    fileext = ".rds"
  )


  result_path <- tempfile(
    pattern =
      "classical_stage01_result_",
    fileext = ".rds"
  )


  on.exit(
    {
      unlink(
        c(
          request_path,
          result_path
        )
      )
    },
    add = TRUE
  )


  request <- list(

    module_path =
      normalizePath(
        file.path(
          app_root,
          "R",
          "classical_poppk.R"
        ),
        winslash = "/",
        mustWork = TRUE
      ),

    app_root =
      normalizePath(
        app_root,
        winslash = "/",
        mustWork = TRUE
      ),

    project_name =
      project_name,

    dataset_name =
      dataset_name,

    mapping =
      mapping,

    data =
      data
  )


  saveRDS(
    request,
    request_path
  )


  rscript <- Sys.which(
    "Rscript"
  )

  if (!nzchar(rscript)) {
    stop(
      "Rscript executable could not be located."
    )
  }


  status <- system2(
    command = rscript,

    args = c(
      "--vanilla",
      worker_path,
      request_path,
      result_path
    ),

    stdout = log_path,
    stderr = log_path
  )


  if (
    !identical(
      as.integer(status),
      0L
    ) ||
    !file.exists(result_path)
  ) {

    log_text <- character()

    if (file.exists(log_path)) {

      log_text <- readLines(
        log_path,
        warn = FALSE
      )

      log_text <- tail(
        log_text,
        40
      )
    }


    stop(
      paste(
        c(
          "Isolated Stage 01 worker failed.",
          paste0(
            "Log: ",
            log_path
          ),
          "",
          log_text
        ),
        collapse = "\n"
      )
    )
  }


  result <- readRDS(
    result_path
  )


  result$worker_log <-
    normalizePath(
      log_path,
      winslash = "/",
      mustWork = TRUE
    )


  result
}


# ============================================================
# STAGE 02 EDUCATIONAL HELPERS
# ============================================================


.cp_stage02_iiv_label <- function(x) {

  labels <- c(
    CL_VC =
      "CL + Vc",

    CL_VC_Q_VP =
      "CL + Vc + Q + Vp",

    CL_VC_Q_VP_KA =
      "CL + Vc + Q + Vp + KA"
  )

  unname(
    labels[x]
  )
}


.cp_stage02_ruv_label <- function(x) {

  labels <- c(
    proportional =
      "Proportional",

    additive =
      "Additive",

    combined =
      "Combined"
  )

  unname(
    labels[x]
  )
}


# ============================================================
# ISOLATED STAGE 02 EXECUTION
# ============================================================

.cp_run_stage02_isolated <- function(
    data,
    mapping,
    app_root,
    project_name,
    dataset_name,
    iiv_structures,
    ruv_structures,
    eta_sd = 0.20,
    prop_sd = 0.15,
    add_sd = 0.10,
    model_setup_path = NULL) {

  worker_path <- file.path(
    app_root,
    "scripts",
    "classical_stage02_worker.R"
  )

  backend_path <- file.path(
    app_root,
    "R",
    "classical_stage02_backend.R"
  )

  module_path <- file.path(
    app_root,
    "R",
    "classical_poppk.R"
  )

  if (!file.exists(worker_path)) {
    stop(
      paste(
        "Stage 02 worker not found:",
        worker_path
      )
    )
  }

  if (!file.exists(backend_path)) {
    stop(
      paste(
        "Stage 02 backend not found:",
        backend_path
      )
    )
  }

  if (is.null(model_setup_path)) {

    model_setup_path <- .cp_latest_model_setup(
      app_root = app_root,
      project_name = project_name
    )
  }

  if (
    is.null(model_setup_path) ||
    !file.exists(model_setup_path)
  ) {
    stop(
      "A saved Model Setup is required before Stage 02."
    )
  }

  project_slug <- .cp_slug(
    project_name
  )

  log_dir <- file.path(
    app_root,
    "projects",
    project_slug,
    "classical_poppk",
    "02_IIV_RUV_FOCEI",
    "Logs"
  )

  dir.create(
    log_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  stamp <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )

  log_path <- file.path(
    log_dir,
    paste0(
      "stage02_worker_",
      stamp,
      ".log"
    )
  )

  request_path <- tempfile(
    pattern = "stage02_request_",
    fileext = ".rds"
  )

  result_path <- tempfile(
    pattern = "stage02_result_",
    fileext = ".rds"
  )

  on.exit(
    unlink(
      c(
        request_path,
        result_path
      )
    ),
    add = TRUE
  )

  request <- list(

    module_path = normalizePath(
      module_path,
      winslash = "/",
      mustWork = TRUE
    ),

    backend_path = normalizePath(
      backend_path,
      winslash = "/",
      mustWork = TRUE
    ),

    app_root = normalizePath(
      app_root,
      winslash = "/",
      mustWork = TRUE
    ),

    project_name = project_name,

    dataset_name = dataset_name,

    data = data,

    mapping = mapping,

    iiv_structures = iiv_structures,

    ruv_structures = ruv_structures,

    eta_sd = eta_sd,

    prop_sd = prop_sd,

    add_sd = add_sd,

    model_setup_path = model_setup_path
  )

  saveRDS(
    request,
    request_path
  )

  rscript <- Sys.which(
    "Rscript"
  )

  if (!nzchar(rscript)) {
    stop(
      "Rscript executable could not be located."
    )
  }

  status <- system2(
    command = rscript,

    args = c(
      "--vanilla",
      worker_path,
      request_path,
      result_path
    ),

    stdout = log_path,
    stderr = log_path
  )

  if (
    !identical(
      as.integer(status),
      0L
    ) ||
    !file.exists(result_path)
  ) {

    log_text <- character()

    if (file.exists(log_path)) {

      log_text <- readLines(
        log_path,
        warn = FALSE
      )

      log_text <- tail(
        log_text,
        60
      )
    }

    stop(
      paste(
        c(
          "Isolated Stage 02 worker failed.",
          paste0(
            "Log: ",
            log_path
          ),
          "",
          log_text
        ),
        collapse = "\n"
      )
    )
  }

  result <- readRDS(
    result_path
  )

  result$worker_log <- normalizePath(
    log_path,
    winslash = "/",
    mustWork = TRUE
  )

  result
}
