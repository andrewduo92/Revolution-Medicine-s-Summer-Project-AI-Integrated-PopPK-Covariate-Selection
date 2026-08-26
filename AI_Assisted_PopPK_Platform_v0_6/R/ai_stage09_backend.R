# ============================================================
# AI09 - Final Model Comparison / Evidence Synthesis
#
# AI09 does NOT perform ML fitting or NLME fitting.
#
# It assembles completed evidence from:
#   Classical Stage 08
#   Classical Stage 07 SCM screen
#   saved SCM-informed model, when available
#   AI06 scientist specification
#   AI07 AI-informed NLME refit
#   AI08 formal qualification
#
# Output:
# projects/<project>/ai_integration/09_Final_Comparison/run_*/
# ============================================================


.ai9_slug <- function(x) {

  x <- trimws(as.character(x)[1])
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)

  if (!nzchar(x)) {
    x <- "project"
  }

  x
}


.ai9_run_dirs <- function(root) {

  if (!dir.exists(root)) {
    return(character())
  }

  x <- list.dirs(
    root,
    recursive = FALSE,
    full.names = TRUE
  )

  x <- x[
    grepl(
      "^run_",
      basename(x)
    )
  ]

  sort(
    x,
    decreasing = TRUE
  )
}


.ai9_latest_run <- function(root) {

  x <- .ai9_run_dirs(root)

  if (!length(x)) {
    return(NULL)
  }

  x[1]
}


.ai9_read_csv <- function(path) {

  if (
    is.null(path) ||
    !file.exists(path)
  ) {
    return(NULL)
  }

  utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}


.ai9_find_csv <- function(
    root,
    patterns) {

  if (
    is.null(root) ||
    !dir.exists(root)
  ) {
    return("")
  }

  files <- list.files(
    root,
    recursive = TRUE,
    full.names = TRUE,
    pattern = "\\.csv$"
  )

  if (!length(files)) {
    return("")
  }

  for (pattern in patterns) {

    hit <- files[
      grepl(
        pattern,
        basename(files),
        ignore.case = TRUE
      )
    ]

    if (length(hit)) {
      return(hit[1])
    }
  }

  ""
}


.ai9_metric_value <- function(
    tab,
    metric,
    value_column = "value") {

  if (
    is.null(tab) ||
    !"metric" %in% names(tab) ||
    !value_column %in% names(tab)
  ) {
    return(NA_real_)
  }

  i <- which(
    toupper(
      as.character(tab$metric)
    ) ==
      toupper(metric)
  )

  if (!length(i)) {
    return(NA_real_)
  }

  suppressWarnings(
    as.numeric(
      tab[[value_column]][i[1]]
    )
  )
}


.ai9_formal_ai08 <- function(root) {

  runs <- .ai9_run_dirs(root)

  for (run in runs) {

    summary_path <- file.path(
      run,
      "Tables",
      "ai08_npde_summary.csv"
    )

    decision_path <- file.path(
      run,
      "Tables",
      "ai08_qualification_decision.csv"
    )

    if (
      !file.exists(summary_path) ||
      !file.exists(decision_path)
    ) {
      next
    }


    summary <- .ai9_read_csv(
      summary_path
    )

    decision <- .ai9_read_csv(
      decision_path
    )


    if (
      is.null(summary) ||
      !nrow(summary) ||
      !"n_sim" %in% names(summary)
    ) {
      next
    }


    n_sim <- suppressWarnings(
      as.numeric(
        summary$n_sim[1]
      )
    )


    formal_yes <- FALSE

    if (
      !is.null(decision) &&
      all(
        c(
          "item",
          "value"
        ) %in%
          names(decision)
      )
    ) {

      ii <- which(
        decision$item ==
          "Formal qualification"
      )

      if (length(ii)) {

        formal_yes <-
          toupper(
            as.character(
              decision$value[ii[1]]
            )
          ) ==
          "YES"
      }
    }


    if (
      is.finite(n_sim) &&
      n_sim >= 200 &&
      formal_yes
    ) {

      return(run)
    }
  }


  NULL
}


.ai9_unique_run_dir <- function(root) {

  dir.create(
    root,
    recursive = TRUE,
    showWarnings = FALSE
  )

  stamp <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )

  out <- file.path(
    root,
    paste0(
      "run_",
      stamp
    )
  )

  i <- 1L

  while (dir.exists(out)) {

    out <- file.path(
      root,
      paste0(
        "run_",
        stamp,
        "_",
        sprintf(
          "%02d",
          i
        )
      )
    )

    i <- i + 1L
  }

  dir.create(
    out,
    recursive = TRUE,
    showWarnings = FALSE
  )

  out
}


.ai9_scm_metrics <- function(scm_run) {

  result <- c(
    OBJF = NA_real_,
    AIC = NA_real_,
    BIC = NA_real_
  )

  if (is.null(scm_run)) {
    return(result)
  }


  path <- .ai9_find_csv(
    scm_run,
    c(
      "scm_model_comparison",
      "model_comparison",
      "comparison_matrix"
    )
  )

  if (!nzchar(path)) {
    return(result)
  }


  tab <- tryCatch(
    .ai9_read_csv(path),
    error = function(e) NULL
  )

  if (
    is.null(tab) ||
    !"metric" %in% names(tab)
  ) {
    return(result)
  }


  candidate_columns <- c(
    "scm_informed",
    "SCM_Informed",
    "scm",
    "value"
  )

  candidate_columns <-
    candidate_columns[
      candidate_columns %in%
        names(tab)
    ]


  if (!length(candidate_columns)) {
    return(result)
  }


  col <- candidate_columns[1]

  result["OBJF"] <-
    .ai9_metric_value(
      tab,
      "OBJF",
      col
    )

  result["AIC"] <-
    .ai9_metric_value(
      tab,
      "AIC",
      col
    )

  result["BIC"] <-
    .ai9_metric_value(
      tab,
      "BIC",
      col
    )

  result
}


.ai9_run <- function(
    app_root,
    project_name) {

  project_name <-
    as.character(
      project_name
    )[1]

  project_slug <-
    .ai9_slug(
      project_name
    )


  project_root <- file.path(
    app_root,
    "projects",
    project_slug
  )


  # ==========================================================
  # Source runs
  # ==========================================================

  classical_run <- .ai9_latest_run(
    file.path(
      project_root,
      "classical_poppk",
      "08_Qualification_ETA_Export"
    )
  )


  ai06_run <- .ai9_latest_run(
    file.path(
      project_root,
      "ai_integration",
      "06_AI_Model_Specification"
    )
  )


  ai07_run <- .ai9_latest_run(
    file.path(
      project_root,
      "ai_integration",
      "07_AI_NLME_Refit"
    )
  )


  ai08_run <- .ai9_formal_ai08(
    file.path(
      project_root,
      "ai_integration",
      "08_AI_Qualification"
    )
  )


  scm_run <- .ai9_latest_run(
    file.path(
      project_root,
      "comparison_reporting",
      "01_SCM_Informed"
    )
  )


  # ==========================================================
  # Required source validation
  # ==========================================================

  required <- list(
    Classical_Stage08 = classical_run,
    AI06 = ai06_run,
    AI07 = ai07_run,
    AI08_Formal = ai08_run
  )


  missing <- names(required)[
    vapply(
      required,
      is.null,
      logical(1)
    )
  ]


  if (length(missing)) {

    stop(
      paste(
        "AI09 cannot run. Missing required source stage(s):",
        paste(
          missing,
          collapse = ", "
        )
      )
    )
  }


  # ==========================================================
  # Read source tables
  # ==========================================================

  classical_fit <- .ai9_read_csv(
    file.path(
      classical_run,
      "Tables",
      "stage08_fit_statistics.csv"
    )
  )


  classical_scm <- .ai9_read_csv(
    file.path(
      classical_run,
      "Tables",
      "stage08_scm_forward_candidates.csv"
    )
  )


  ai06 <- .ai9_read_csv(
    file.path(
      ai06_run,
      "Tables",
      "ai06_final_specification.csv"
    )
  )


  ai07_comparison <- .ai9_read_csv(
    file.path(
      ai07_run,
      "Tables",
      "ai07_model_comparison.csv"
    )
  )


  ai07_lrt <- .ai9_read_csv(
    file.path(
      ai07_run,
      "Tables",
      "ai07_joint_lrt.csv"
    )
  )


  ai07_effects <- .ai9_read_csv(
    file.path(
      ai07_run,
      "Tables",
      "ai07_covariate_effect_estimates.csv"
    )
  )


  ai07_relationships <- .ai9_read_csv(
    file.path(
      ai07_run,
      "Tables",
      "ai07_selected_relationships.csv"
    )
  )


  ai08_summary <- .ai9_read_csv(
    file.path(
      ai08_run,
      "Tables",
      "ai08_npde_summary.csv"
    )
  )


  ai08_decision <- .ai9_read_csv(
    file.path(
      ai08_run,
      "Tables",
      "ai08_qualification_decision.csv"
    )
  )


  # ==========================================================
  # Output directory
  # ==========================================================

  stage_root <- file.path(
    project_root,
    "ai_integration",
    "09_Final_Comparison"
  )


  out <- .ai9_unique_run_dir(
    stage_root
  )


  tables_dir <- file.path(
    out,
    "Tables"
  )

  dir.create(
    tables_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  # ==========================================================
  # 1. Three-model comparison
  # ==========================================================

  classical_objf <- .ai9_metric_value(
    classical_fit,
    "OBJF"
  )

  classical_aic <- .ai9_metric_value(
    classical_fit,
    "AIC"
  )

  classical_bic <- .ai9_metric_value(
    classical_fit,
    "BIC"
  )


  ai_objf <- .ai9_metric_value(
    ai07_comparison,
    "OBJF",
    "scm_informed"
  )

  ai_aic <- .ai9_metric_value(
    ai07_comparison,
    "AIC",
    "scm_informed"
  )

  ai_bic <- .ai9_metric_value(
    ai07_comparison,
    "BIC",
    "scm_informed"
  )


  scm_metrics <- .ai9_scm_metrics(
    scm_run
  )


  three_model <- data.frame(

    model = c(
      "Original Classical",
      "SCM-Informed",
      "AI-Informed"
    ),

    status = c(
      "AVAILABLE",
      if (
        is.null(scm_run)
      ) {
        "NOT AVAILABLE"
      } else {
        "AVAILABLE"
      },
      "AVAILABLE"
    ),

    OBJF = c(
      classical_objf,
      unname(
        scm_metrics["OBJF"]
      ),
      ai_objf
    ),

    AIC = c(
      classical_aic,
      unname(
        scm_metrics["AIC"]
      ),
      ai_aic
    ),

    BIC = c(
      classical_bic,
      unname(
        scm_metrics["BIC"]
      ),
      ai_bic
    ),

    source = c(
      classical_run,
      if (
        is.null(scm_run)
      ) {
        "No fitted SCM-informed model detected"
      } else {
        scm_run
      },
      ai07_run
    ),

    stringsAsFactors = FALSE
  )


  utils::write.csv(
    three_model,
    file.path(
      tables_dir,
      "ai09_three_model_comparison.csv"
    ),
    row.names = FALSE
  )


  # ==========================================================
  # 2. Covariate-effect comparison
  # ==========================================================

  scm_effects <- data.frame()

  if (
    !is.null(classical_scm) &&
    nrow(classical_scm)
  ) {

    scm_effects <- data.frame(
      parameter =
        as.character(
          classical_scm$parameter
        ),
      covariate =
        as.character(
          classical_scm$covariate
        ),
      classical_scm_screened = TRUE,
      classical_scm_forward_pass =
        classical_scm$passes_forward_rule,
      classical_scm_delta_objf =
        classical_scm$delta_objf,
      classical_scm_p_value =
        classical_scm$p_value,
      stringsAsFactors = FALSE
    )
  }


  ai_effect_table <- data.frame()

  if (
    !is.null(ai07_relationships) &&
    nrow(ai07_relationships)
  ) {

    ai_effect_table <- data.frame(
      parameter =
        as.character(
          ai07_relationships$parameter
        ),
      covariate =
        as.character(
          ai07_relationships$source_covariate
        ),
      ai07_selected = TRUE,
      selected_form =
        as.character(
          ai07_relationships$selected_form
        ),
      reference_value =
        ai07_relationships$reference_value,
      level_value =
        as.character(
          ai07_relationships$level_value
        ),
      stringsAsFactors = FALSE
    )
  }


  if (
    !is.null(ai07_effects) &&
    nrow(ai07_effects)
  ) {

    theta <- data.frame(
      parameter =
        as.character(
          ai07_effects$parameter
        ),
      covariate =
        as.character(
          ai07_effects$covariate
        ),
      theta_name =
        as.character(
          ai07_effects$theta_name
        ),
      ai07_estimate =
        ai07_effects$estimate,
      stringsAsFactors = FALSE
    )


    ai_effect_table <- merge(
      ai_effect_table,
      theta,
      by = c(
        "parameter",
        "covariate"
      ),
      all = TRUE
    )
  }


  if (
    nrow(scm_effects) &&
    nrow(ai_effect_table)
  ) {

    effect_comparison <- merge(
      scm_effects,
      ai_effect_table,
      by = c(
        "parameter",
        "covariate"
      ),
      all = TRUE
    )

  } else if (nrow(scm_effects)) {

    effect_comparison <- scm_effects

  } else {

    effect_comparison <- ai_effect_table
  }


  if (
    !is.null(ai06) &&
    nrow(ai06)
  ) {

    evidence <- data.frame(
      parameter =
        tolower(
          as.character(
            ai06$PARAMETER
          )
        ),
      covariate =
        as.character(
          ai06$SOURCE_COVARIATE
        ),
      consensus_class =
        as.character(
          ai06$CONSENSUS_CLASS
        ),
      tree_evidence =
        as.character(
          ai06$TREE_EVIDENCE
        ),
      sgnn_evidence =
        as.character(
          ai06$SGNN_EVIDENCE_CLASS
        ),
      stringsAsFactors = FALSE
    )


    effect_comparison$parameter <-
      tolower(
        as.character(
          effect_comparison$parameter
        )
      )


    effect_comparison <- merge(
      effect_comparison,
      evidence,
      by = c(
        "parameter",
        "covariate"
      ),
      all = TRUE
    )
  }


  if (
    "classical_scm_screened" %in%
      names(effect_comparison)
  ) {

    effect_comparison$classical_scm_screened[
      is.na(
        effect_comparison$classical_scm_screened
      )
    ] <- FALSE
  }


  if (
    "ai07_selected" %in%
      names(effect_comparison)
  ) {

    effect_comparison$ai07_selected[
      is.na(
        effect_comparison$ai07_selected
      )
    ] <- FALSE
  }


  utils::write.csv(
    effect_comparison,
    file.path(
      tables_dir,
      "ai09_covariate_effect_comparison.csv"
    ),
    row.names = FALSE
  )


  # ==========================================================
  # 3. AI qualification summary
  # ==========================================================

  qualification <- ai08_summary


  utils::write.csv(
    qualification,
    file.path(
      tables_dir,
      "ai09_ai_qualification_summary.csv"
    ),
    row.names = FALSE
  )


  # ==========================================================
  # 4. Joint NLME evidence
  # ==========================================================

  delta_objf <-
    if (
      !is.null(ai07_lrt) &&
      nrow(ai07_lrt)
    ) {
      suppressWarnings(
        as.numeric(
          ai07_lrt$delta_objf[1]
        )
      )
    } else {
      NA_real_
    }


  joint_p <-
    if (
      !is.null(ai07_lrt) &&
      nrow(ai07_lrt)
    ) {
      suppressWarnings(
        as.numeric(
          ai07_lrt$joint_lrt_p_value[1]
        )
      )
    } else {
      NA_real_
    }


  aic_improvement <-
    .ai9_metric_value(
      ai07_comparison,
      "AIC",
      "improvement_vs_base_repeat"
    )


  bic_improvement <-
    .ai9_metric_value(
      ai07_comparison,
      "BIC",
      "improvement_vs_base_repeat"
    )


  qualification_status <-
    if (
      !is.null(ai08_summary) &&
      nrow(ai08_summary) &&
      "qualification_status" %in%
        names(ai08_summary)
    ) {
      as.character(
        ai08_summary$qualification_status[1]
      )
    } else {
      "UNKNOWN"
    }


  synthesis_status <-
    if (
      identical(
        toupper(
          qualification_status
        ),
        "PASS"
      ) &&
      is.finite(joint_p) &&
      joint_p < 0.05
    ) {

      "READY FOR SCIENTIST REVIEW / REPORTING"

    } else {

      "REVIEW REQUIRED"
    }


  three_model_status <-
    if (is.null(scm_run)) {

      paste(
        "PARTIAL:",
        "no fitted SCM-informed multivariable model detected"
      )

    } else {

      "COMPLETE"
    }


  decision <- data.frame(

    item = c(
      "Project",
      "AI06 selected relationships",
      "AI07 delta OBJF vs base repeat",
      "AI07 joint LRT p-value",
      "AI07 AIC improvement",
      "AI07 BIC improvement",
      "AI08 formal qualification",
      "Fitted SCM-informed model available",
      "Three-model comparison completeness",
      "AI09 synthesis status"
    ),

    value = c(
      project_name,
      if (
        is.null(ai06)
      ) {
        NA
      } else {
        sum(
          ai06$INCLUDE %in%
            c(
              TRUE,
              "TRUE"
            )
        )
      },
      delta_objf,
      joint_p,
      aic_improvement,
      bic_improvement,
      qualification_status,
      if (
        is.null(scm_run)
      ) {
        "NO"
      } else {
        "YES"
      },
      three_model_status,
      synthesis_status
    ),

    stringsAsFactors = FALSE
  )


  utils::write.csv(
    decision,
    file.path(
      tables_dir,
      "ai09_final_decision_summary.csv"
    ),
    row.names = FALSE
  )


  # ==========================================================
  # 5. Novel AI-discovered relationships
  # ==========================================================

  ai_selected <- unique(
    paste(
      tolower(
        as.character(
          ai07_relationships$parameter
        )
      ),
      toupper(
        as.character(
          ai07_relationships$source_covariate
        )
      ),
      sep = "||"
    )
  )


  scm_screened <- character()

  if (
    !is.null(classical_scm) &&
    nrow(classical_scm)
  ) {

    scm_screened <- unique(
      paste(
        tolower(
          as.character(
            classical_scm$parameter
          )
        ),
        toupper(
          as.character(
            classical_scm$covariate
          )
        ),
        sep = "||"
      )
    )
  }


  novel_keys <- setdiff(
    ai_selected,
    scm_screened
  )


  novel <- data.frame(
    parameter = character(),
    covariate = character(),
    selected_form = character(),
    ai07_estimate = numeric(),
    discovery_basis = character(),
    incremental_drop_one_test = character(),
    formal_incremental_support = character(),
    stringsAsFactors = FALSE
  )


  if (length(novel_keys)) {

    for (key in novel_keys) {

      parts <- strsplit(
        key,
        "\\|\\|"
      )[[1]]


      parameter <- parts[1]
      covariate <- parts[2]


      rr <- ai07_relationships[
        tolower(
          ai07_relationships$parameter
        ) ==
          parameter &
        toupper(
          ai07_relationships$source_covariate
        ) ==
          covariate,
        ,
        drop = FALSE
      ]


      ee <- ai07_effects[
        tolower(
          ai07_effects$parameter
        ) ==
          parameter &
        toupper(
          ai07_effects$covariate
        ) ==
          covariate,
        ,
        drop = FALSE
      ]


      row <- data.frame(
        parameter = parameter,
        covariate = covariate,
        selected_form =
          if (nrow(rr)) {
            as.character(
              rr$selected_form[1]
            )
          } else {
            NA_character_
          },
        ai07_estimate =
          if (nrow(ee)) {
            as.numeric(
              ee$estimate[1]
            )
          } else {
            NA_real_
          },
        discovery_basis =
          paste(
            "Selected by AI06/AI07 but absent from",
            "Classical Stage 07 SCM forward-screen candidates"
          ),
        incremental_drop_one_test =
          "NOT RUN",
        formal_incremental_support =
          "NOT ASSESSED",
        stringsAsFactors = FALSE
      )


      novel <- rbind(
        novel,
        row
      )
    }
  }


  if (!nrow(novel)) {

    novel <- data.frame(
      parameter = NA_character_,
      covariate = NA_character_,
      selected_form = NA_character_,
      ai07_estimate = NA_real_,
      discovery_basis =
        "No AI-selected relationship was absent from the Classical SCM screen.",
      incremental_drop_one_test =
        "NOT APPLICABLE",
      formal_incremental_support =
        "NOT APPLICABLE",
      stringsAsFactors = FALSE
    )
  }


  utils::write.csv(
    novel,
    file.path(
      tables_dir,
      "ai09_novel_ai_discovered_relationships.csv"
    ),
    row.names = FALSE
  )


  # Existing UI/export compatibility.
  #
  # This does NOT claim a drop-one fit was performed.
  # It explicitly reports NOT RUN until such a sensitivity
  # analysis is executed.

  liver_row <- novel[
    toupper(
      novel$covariate
    ) ==
      "LIVER_METS",
    ,
    drop = FALSE
  ]


  if (!nrow(liver_row)) {
    liver_row <- novel
  }


  utils::write.csv(
    liver_row,
    file.path(
      tables_dir,
      "ai09_liver_mets_drop_one_lrt.csv"
    ),
    row.names = FALSE
  )


  # ==========================================================
  # Lineage
  # ==========================================================

  lineage <- data.frame(

    item = c(
      "Project",
      "Classical Stage08",
      "SCM-informed model",
      "AI06 source",
      "AI07 source",
      "Formal AI08 source",
      "Created"
    ),

    value = c(
      project_name,
      classical_run,
      if (
        is.null(scm_run)
      ) {
        "NOT AVAILABLE"
      } else {
        scm_run
      },
      ai06_run,
      ai07_run,
      ai08_run,
      format(
        Sys.time(),
        "%Y-%m-%d %H:%M:%S %Z"
      )
    ),

    stringsAsFactors = FALSE
  )


  utils::write.csv(
    lineage,
    file.path(
      tables_dir,
      "ai09_lineage.csv"
    ),
    row.names = FALSE
  )


  files <- list.files(
    tables_dir,
    full.names = TRUE
  )


  manifest <- data.frame(
    file = basename(files),
    path = files,
    size_bytes =
      as.numeric(
        file.info(files)$size
      ),
    stringsAsFactors = FALSE
  )


  utils::write.csv(
    manifest,
    file.path(
      out,
      "output_manifest.csv"
    ),
    row.names = FALSE
  )


  writeLines(
    c(
      "AI09 Final Model Comparison",
      "===========================",
      "",
      paste0(
        "Project: ",
        project_name
      ),
      "",
      paste0(
        "Status: ",
        synthesis_status
      ),
      "",
      paste0(
        "Three-model comparison: ",
        three_model_status
      ),
      "",
      paste0(
        "Formal AI08 qualification: ",
        qualification_status
      ),
      "",
      paste0(
        "AI07 joint LRT p-value: ",
        format(
          joint_p,
          scientific = TRUE
        )
      ),
      "",
      paste0(
        "Novel AI relationship count: ",
        length(
          novel_keys
        )
      ),
      "",
      paste(
        "AI09 is an evidence-synthesis stage.",
        "No NLME refitting occurs here."
      ),
      "",
      paste(
        "Novel relationships are identified relative to",
        "Classical Stage 07 SCM screening."
      ),
      "",
      paste(
        "A relationship is not labeled formally incrementally",
        "supported unless a dedicated drop-one NLME sensitivity",
        "test has actually been performed."
      )
    ),
    file.path(
      out,
      "README.txt"
    )
  )


  list(
    status = synthesis_status,
    output_dir = out,
    three_model = three_model,
    effects = effect_comparison,
    qualification = qualification,
    decision = decision,
    novel = novel
  )
}
