# ============================================================
# AI Integration v0.5 - Project-scoped results helpers
# ============================================================

.aiui_slug <- function(x) {

  x <- trimws(as.character(x))
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)

  if (!nzchar(x)) {
    x <- "project"
  }

  x
}


.aiui_project_root <- function(
    app_root,
    project_name) {

  file.path(
    app_root,
    "projects",
    .aiui_slug(project_name)
  )
}


.aiui_ai_root <- function(
    app_root,
    project_name) {

  file.path(
    .aiui_project_root(
      app_root,
      project_name
    ),
    "ai_integration"
  )
}


.aiui_projects <- function(app_root) {

  root <- file.path(
    app_root,
    "projects"
  )

  if (!dir.exists(root)) {
    return(character())
  }

  x <- list.dirs(
    root,
    recursive = FALSE,
    full.names = FALSE
  )

  sort(x)
}


.aiui_run_dirs <- function(root) {

  if (!dir.exists(root)) {
    return(character())
  }

  runs <- list.dirs(
    root,
    recursive = FALSE,
    full.names = TRUE
  )

  runs <- runs[
    grepl(
      "^run_",
      basename(runs)
    )
  ]

  sort(
    runs,
    decreasing = TRUE
  )
}


.aiui_latest_run <- function(
    root,
    required = character()) {

  runs <- .aiui_run_dirs(
    root
  )

  if (!length(runs)) {
    return(NULL)
  }

  if (!length(required)) {
    return(runs[1])
  }

  for (run_dir in runs) {

    paths <- file.path(
      run_dir,
      required
    )

    if (all(
      file.exists(paths)
    )) {
      return(run_dir)
    }
  }

  NULL
}


.aiui_read_csv <- function(path) {

  if (!file.exists(path)) {
    return(NULL)
  }

  tryCatch(
    utils::read.csv(
      path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    ),
    error = function(e) NULL
  )
}


.aiui_stage_status <- function(
    app_root,
    project_name) {

  ai_root <- .aiui_ai_root(
    app_root,
    project_name
  )

  specs <- list(

    list(
      stage = "AI01",
      label = "AI Dataset",
      directory = "01_AI_Dataset",
      required = "Data/ai01_subject_eta_covariates.csv"
    ),

    list(
      stage = "AI02",
      label = "XGBoost",
      directory = "02_XGBoost",
      required = "Tables/ai02_source_covariate_importance.csv"
    ),

    list(
      stage = "AI03",
      label = "SHAP",
      directory = "03_SHAP",
      required = "Tables/ai03_source_covariate_shap_importance.csv"
    ),

    list(
      stage = "AI04",
      label = "SGNN V3.0.1 - Integration/Testing",
      directory = "04_SGNN",
      required = "Tables/sgnn_v3_final_evidence.csv"
    ),

    list(
      stage = "AI05",
      label = "Consensus",
      directory = "05_Consensus",
      required = "Tables/ai05_main_effect_consensus.csv"
    ),

    list(
      stage = "AI06",
      label = "Scientist Specification",
      directory = "06_AI_Model_Specification",
      required = character()
    ),

    list(
      stage = "AI07",
      label = "AI-Informed NLME Refit",
      directory = "07_AI_NLME_Refit",
      required = "Fits/ai07_informed_fit.rds"
    ),

    list(
      stage = "AI08",
      label = "Independent Qualification",
      directory = "08_AI_Qualification",
      required = "Tables/ai08_npde_summary.csv"
    ),

    list(
      stage = "AI09",
      label = "Final Three-Model Comparison",
      directory = "09_Final_Comparison",
      required = "Tables/ai09_three_model_comparison.csv"
    )
  )


  rows <- lapply(
    specs,
    function(spec) {

      root <- file.path(
        ai_root,
        spec$directory
      )

      if (
        identical(
          spec$stage,
          "AI06"
        )
      ) {

        run <- .aiui_latest_run(
          root
        )

      } else {

        run <- .aiui_latest_run(
          root,
          spec$required
        )
      }


      status <- "NOT RUN"
      detail <- ""


      if (!is.null(run)) {

        status <- "COMPLETE"


        if (
          identical(
            spec$stage,
            "AI04"
          )
        ) {

          lineage_path <- file.path(
            run,
            "Tables",
            "ai04_lineage.csv"
          )

          lineage <- .aiui_read_csv(
            lineage_path
          )

          run_mode <- ""

          if (
            !is.null(lineage) &&
            nrow(lineage)
          ) {

            if (
              all(
                c("item", "value") %in%
                names(lineage)
              )
            ) {

              idx <- grepl(
                "run.?mode",
                lineage$item,
                ignore.case = TRUE
              )

              if (any(idx)) {

                run_mode <- tolower(
                  trimws(
                    as.character(
                      lineage$value[
                        which(idx)[1]
                      ]
                    )
                  )
                )
              }
            }

            if (
              !nzchar(run_mode) &&
              "run_mode" %in%
              names(lineage)
            ) {

              run_mode <- tolower(
                trimws(
                  as.character(
                    lineage$run_mode[1]
                  )
                )
              )
            }
          }


          if (identical(
            run_mode,
            "full"
          )) {

            status <- "COMPLETE"

            detail <-
              "Full-mode SGNN V3.0.1 run complete"

          } else {

            status <- "SMOKE PASS"

            detail <-
              "Software-path smoke run only; full SGNN not yet completed"
          }
        }


        if (
          identical(
            spec$stage,
            "AI06"
          )
        ) {

          final_path <- file.path(
            run,
            "Tables",
            "ai06_final_specification.csv"
          )

          template_path <- file.path(
            run,
            "Tables",
            "ai06_scientist_review_template.csv"
          )

          if (file.exists(
            final_path
          )) {

            status <- "READY FOR AI07"
            detail <-
              "Scientist specification finalized"

          } else if (file.exists(
            template_path
          )) {

            status <-
              "AWAITING SCIENTIST DECISION"
          }
        }


        if (
          identical(
            spec$stage,
            "AI08"
          )
        ) {

          summary_path <- file.path(
            run,
            "Tables",
            "ai08_npde_summary.csv"
          )

          tab <- .aiui_read_csv(
            summary_path
          )

          if (
            !is.null(tab) &&
            nrow(tab)
          ) {

            status <- as.character(
              tab$qualification_status[1]
            )

            detail <- paste0(
              "n_sim=",
              tab$n_sim[1],
              "; diagnostic=",
              tab$diagnostic_status[1]
            )
          }
        }
      }



      # ------------------------------------------------------
      # AI04 saved-run status:
      #
      # A smoke run exercises the software path but must NOT
      # make SGNN look like a completed full scientific run.
      # ------------------------------------------------------

      if (
        identical(
          spec$stage,
          "AI04"
        ) &&
        !is.null(run)
      ) {

        lineage_path <- file.path(
          run,
          "Tables",
          "ai04_lineage.csv"
        )

        lineage <- .aiui_read_csv(
          lineage_path
        )

        run_mode <- ""


        if (
          !is.null(lineage) &&
          nrow(lineage)
        ) {

          # Common item/value lineage layout.
          if (
            all(
              c(
                "item",
                "value"
              ) %in%
              names(lineage)
            )
          ) {

            idx <- grepl(
              "run.?mode",
              as.character(
                lineage$item
              ),
              ignore.case = TRUE
            )

            if (any(idx)) {

              run_mode <- tolower(
                trimws(
                  as.character(
                    lineage$value[
                      which(idx)[1]
                    ]
                  )
                )
              )
            }
          }


          # Alternate one-row layout.
          if (
            !nzchar(run_mode) &&
            "run_mode" %in%
            names(lineage)
          ) {

            run_mode <- tolower(
              trimws(
                as.character(
                  lineage$run_mode[1]
                )
              )
            )
          }
        }


        if (
          identical(
            run_mode,
            "full"
          )
        ) {

          status <- "COMPLETE"

          detail <-
            "Full SGNN V3.0.1 run complete"

        } else {

          status <- "SMOKE PASS"

          detail <-
            paste(
              "Software-path smoke run complete;",
              "full SGNN has not yet completed."
            )
        }
      }


      data.frame(
        Stage = spec$stage,
        Workflow = spec$label,
        Status = status,
        Latest_Run =
          if (
            is.null(run)
          ) {
            ""
          } else {
            basename(run)
          },
        Detail = detail,
        stringsAsFactors = FALSE
      )
    }
  )


  do.call(
    rbind,
    rows
  )
}


.aiui_latest_ai05 <- function(
    app_root,
    project_name) {

  root <- file.path(
    .aiui_ai_root(
      app_root,
      project_name
    ),
    "05_Consensus"
  )

  run <- .aiui_latest_run(
    root,
    "Tables/ai05_main_effect_consensus.csv"
  )

  if (is.null(run)) {
    return(NULL)
  }

  list(
    run_dir = run,
    table = .aiui_read_csv(
      file.path(
        run,
        "Tables",
        "ai05_main_effect_consensus.csv"
      )
    )
  )
}


.aiui_latest_ai06 <- function(
    app_root,
    project_name) {

  root <- file.path(
    .aiui_ai_root(
      app_root,
      project_name
    ),
    "06_AI_Model_Specification"
  )

  runs <- .aiui_run_dirs(
    root
  )

  if (!length(runs)) {
    return(NULL)
  }

  for (run in runs) {

    template <- file.path(
      run,
      "Tables",
      "ai06_scientist_review_template.csv"
    )

    final <- file.path(
      run,
      "Tables",
      "ai06_final_specification.csv"
    )

    if (
      file.exists(template) ||
      file.exists(final)
    ) {

      return(
        list(
          run_dir = run,
          template_path = template,
          final_path = final,
          template =
            .aiui_read_csv(template),
          final =
            .aiui_read_csv(final)
        )
      )
    }
  }

  NULL
}


.aiui_latest_formal_ai08 <- function(
    app_root,
    project_name) {

  root <- file.path(
    .aiui_ai_root(
      app_root,
      project_name
    ),
    "08_AI_Qualification"
  )

  runs <- .aiui_run_dirs(
    root
  )

  for (run in runs) {

    path <- file.path(
      run,
      "Tables",
      "ai08_npde_summary.csv"
    )

    tab <- .aiui_read_csv(
      path
    )

    if (
      !is.null(tab) &&
      nrow(tab) &&
      is.finite(
        suppressWarnings(
          as.numeric(
            tab$n_sim[1]
          )
        )
      ) &&
      as.numeric(
        tab$n_sim[1]
      ) >= 200
    ) {

      return(
        list(
          run_dir = run,
          summary = tab
        )
      )
    }
  }

  NULL
}


.aiui_final_results <- function(
    app_root,
    project_name) {

  root <- file.path(
    .aiui_ai_root(
      app_root,
      project_name
    ),
    "09_Final_Comparison"
  )

  run <- .aiui_latest_run(
    root,
    "Tables/ai09_three_model_comparison.csv"
  )

  if (is.null(run)) {
    return(NULL)
  }


  read_table <- function(name) {

    .aiui_read_csv(
      file.path(
        run,
        "Tables",
        name
      )
    )
  }


  list(
    run_dir = run,

    models =
      read_table(
        "ai09_three_model_comparison.csv"
      ),

    effects =
      read_table(
        "ai09_covariate_effect_comparison.csv"
      ),

    qualification =
      read_table(
        "ai09_ai_qualification_summary.csv"
      ),

    decision =
      read_table(
        "ai09_final_decision_summary.csv"
      ),

    liver_drop =
      read_table(
        "ai09_liver_mets_drop_one_lrt.csv"
      )
  )
}
