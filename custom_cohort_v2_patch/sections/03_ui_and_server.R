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
              shiny::actionButton(ns("apply_continuous"), "Apply settings"),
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
          shiny::actionButton(ns("apply_categorical"), "Apply categorical settings"),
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
      DT::DTOutput(ns("preview_table"))
    )
  )
}

custom_cohort_server <- function(id, app_root) {
  shiny::moduleServer(
    id,
    function(input, output, session) {
      continuous_settings <- shiny::reactiveVal(.ccb_continuous_defaults())
      categorical_settings <- shiny::reactiveVal(.ccb_categorical_defaults())
      truth_settings <- shiny::reactiveVal(.ccb_truth_defaults())
      generated_result <- shiny::reactiveVal(NULL)
      status <- shiny::reactiveVal("Not generated yet.")

      output$status <- shiny::renderText(status())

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
        shiny::req(!is.na(i))
        x$distribution[i] <- input$continuous_distribution
        x$mean_shift_sd[i] <- input$continuous_shift
        x$sd_multiplier[i] <- input$continuous_sd_mult
        continuous_settings(x)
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
          options = list(scrollX = TRUE, paging = FALSE, searching = FALSE, info = FALSE)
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
          shiny::updateSliderInput(
            session, "ordinal_shift", value = row$ordinal_shift[1]
          )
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
              shiny::tags$b("ECOG remains ordinal: 0 / 1 / 2")
            ),
            shiny::tags$p(
              paste0("0 = ", row$level0[1], "; 1 = ", row$level1[1], "; 2 = ", row$level2[1])
            ),
            shiny::sliderInput(
              session$ns("ordinal_shift"),
              "Shift ECOG distribution",
              min = -1,
              max = 1,
              value = row$ordinal_shift[1],
              step = 0.1
            ),
            shiny::tags$p(
              class = "subtle",
              "-1 shifts toward ECOG 0; 0 keeps the reference distribution; +1 shifts toward ECOG 2."
            )
          )
        }
      })

      shiny::observeEvent(input$apply_categorical, {
        x <- categorical_settings()
        i <- match(input$categorical_covariate, x$covariate)
        shiny::req(!is.na(i))

        if (identical(x$type[i], "binary")) {
          p1 <- as.numeric(input$binary_prevalence) / 100
          x$p1[i] <- p1
          x$p0[i] <- 1 - p1
          x$p2[i] <- 0
        } else {
          shift <- as.numeric(input$ordinal_shift)
          probs <- .ccb_ordinal_probabilities(shift)
          x$p0[i] <- probs[1]
          x$p1[i] <- probs[2]
          x$p2[i] <- probs[3]
          x$ordinal_shift[i] <- shift
        }
        categorical_settings(x)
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
          options = list(scrollX = TRUE, paging = FALSE, searching = FALSE, info = FALSE)
        )
      })

      shiny::observeEvent(input$truth_covariate, {
        covariate <- input$truth_covariate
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
      }, ignoreInit = FALSE)

      shiny::observeEvent(input$add_truth, {
        x <- truth_settings()
        new_row <- data.frame(
          covariate = input$truth_covariate,
          parameter = input$truth_parameter,
          form = input$truth_form,
          reference = as.numeric(input$truth_reference),
          effect = as.numeric(input$truth_effect),
          stringsAsFactors = FALSE
        )

        if (!is.finite(new_row$reference) || !is.finite(new_row$effect)) {
          shiny::showNotification("Reference and effect must be numeric.", type = "error")
          return()
        }

        same <- x$covariate == new_row$covariate & x$parameter == new_row$parameter
        if (any(same)) x <- x[!same, , drop = FALSE]
        x <- rbind(x, new_row)
        rownames(x) <- NULL
        truth_settings(x)
      })

      shiny::observeEvent(input$remove_truth, {
        rows <- input$truth_table_rows_selected
        if (!length(rows)) return()
        x <- truth_settings()
        x <- x[-rows, , drop = FALSE]
        rownames(x) <- NULL
        truth_settings(x)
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
