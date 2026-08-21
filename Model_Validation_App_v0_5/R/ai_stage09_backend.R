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



# ============================================================
# AI09 — AI Method Evidence Comparison
#
# ACTIVE REDESIGN
#
# Evidence methods:
#
#   1. XGBoost
#   2. XGBoost + SHAP
#   3. SGNN V3
#
# Downstream context:
#
#   AI06 scientist selection
#   AI07 formal NLME testing / finalization
#   AI08 qualification
#
# IMPORTANT:
#
#   * Classical SCM is NOT part of this comparison.
#   * XGBoost and SHAP are one tree-model family.
#   * SGNN is an independent neural evidence family.
#   * SGNN legacy RANK/SCORE fields are not fabricated.
#   * AI09 performs no model fitting or ML training.
# ============================================================


.ai9_pick_column <- function(
    tab,
    candidates,
    required = TRUE) {

  if (
    is.null(tab) ||
    !length(
      names(tab)
    )
  ) {

    if (required) {
      stop(
        "Cannot identify a column from an empty table."
      )
    }

    return(
      NA_character_
    )
  }


  available <-
    names(tab)


  idx <-
    match(
      tolower(
        candidates
      ),
      tolower(
        available
      )
    )


  idx <-
    idx[
      !is.na(idx)
    ]


  if (!length(idx)) {

    if (required) {

      stop(
        paste(
          "Required column not found.",
          "Expected one of:",
          paste(
            candidates,
            collapse = ", "
          ),
          "| Available:",
          paste(
            available,
            collapse = ", "
          )
        )
      )
    }


    return(
      NA_character_
    )
  }


  available[
    idx[1]
  ]
}


.ai9_as_bool <- function(x) {

  if (is.logical(x)) {
    return(x)
  }


  value <-
    tolower(
      trimws(
        as.character(x)
      )
    )


  value %in%
    c(
      "true",
      "t",
      "1",
      "yes",
      "y"
    )
}


.ai9_safe_max <- function(x) {

  x <-
    suppressWarnings(
      as.numeric(x)
    )


  x <-
    x[
      is.finite(x)
    ]


  if (!length(x)) {
    return(
      NA_real_
    )
  }


  max(x)
}


.ai9_safe_min <- function(x) {

  x <-
    suppressWarnings(
      as.numeric(x)
    )


  x <-
    x[
      is.finite(x)
    ]


  if (!length(x)) {
    return(
      NA_real_
    )
  }


  min(x)
}


.ai9_latest_run_with_artifact <- function(
    stage_root,
    artifact_relative_path) {

  if (!dir.exists(stage_root)) {

    stop(
      "AI09 stage root was not found: ",
      stage_root
    )
  }


  candidates <-
    list.dirs(
      stage_root,
      full.names = TRUE,
      recursive = FALSE
    )


  # Allow artifact directly under stage root too.
  candidates <-
    unique(
      c(
        stage_root,
        candidates
      )
    )


  artifact_paths <-
    file.path(
      candidates,
      artifact_relative_path
    )


  keep <-
    file.exists(
      artifact_paths
    )


  candidates <-
    candidates[
      keep
    ]


  artifact_paths <-
    artifact_paths[
      keep
    ]


  if (!length(candidates)) {

    stop(
      paste(
        "No run containing required artifact was found:",
        artifact_relative_path,
        "under",
        stage_root
      )
    )
  }


  mtimes <-
    file.info(
      artifact_paths
    )$mtime


  candidates[
    which.max(
      mtimes
    )
  ]
}


.ai9_read_csv_required <- function(
    path,
    label) {

  if (!file.exists(path)) {

    stop(
      label,
      " was not found: ",
      path
    )
  }


  tab <-
    utils::read.csv(
      path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )


  if (!nrow(tab)) {

    stop(
      label,
      " is empty: ",
      path
    )
  }


  tab
}


.ai9_normalize_target <- function(x) {

  x <-
    toupper(
      trimws(
        as.character(x)
      )
    )


  x[
    x %in%
      c(
        "CL",
        "ETA_CL"
      )
  ] <-
    "ETA_CL"


  x[
    x %in%
      c(
        "VC",
        "ETA_VC",
        "ETA_VC"
      )
  ] <-
    "ETA_VC"


  x
}


.ai9_normalize_source_covariate <- function(x) {

  x <-
    trimws(
      as.character(x)
    )


  # Canonical source-level naming.
  x[
    toupper(x) %in%
      c(
        "SEX_MALE",
        "SEX__MALE",
        "SEX_MALE_1"
      )
  ] <-
    "SEX"


  toupper(x)
}


# ============================================================
# SGNN V3 source-level main-effect aggregation
#
# XGB and SHAP operate at source-covariate level.
#
# SGNN may contain encoded categorical features. AI09 therefore
# collapses MAIN effects to SOURCE_FEATURE without inventing a
# new score:
#
#   ROBUST > UNCERTAIN > NOT_SUPPORTED
#
# Population frequency = maximum encoded-level frequency.
# Median rank = best observed Stage-1 median rank.
#
# Legacy SGNN RANK and SCORE remain unused.
# ============================================================


.ai9_sgnn_source_main_effects <- function(
    final_evidence,
    stage1_stability) {

  target_col <-
    .ai9_pick_column(
      final_evidence,
      c(
        "TARGET"
      )
    )


  feature_col <-
    .ai9_pick_column(
      final_evidence,
      c(
        "FEATURE"
      )
    )


  source_col <-
    .ai9_pick_column(
      final_evidence,
      c(
        "SOURCE_FEATURE"
      )
    )


  type_col <-
    .ai9_pick_column(
      final_evidence,
      c(
        "FEATURE_TYPE"
      )
    )


  class_col <-
    .ai9_pick_column(
      final_evidence,
      c(
        "EVIDENCE_CLASS",
        "V3_CLASS"
      )
    )


  support_col <-
    .ai9_pick_column(
      final_evidence,
      c(
        "SUPPORT",
        "FINAL_SELECTED_V3"
      ),
      required = FALSE
    )


  population_frequency_col <-
    .ai9_pick_column(
      final_evidence,
      c(
        "POPULATION_SELECTION_FREQUENCY"
      ),
      required = FALSE
    )


  population_stable_col <-
    .ai9_pick_column(
      final_evidence,
      c(
        "POPULATION_STABLE"
      ),
      required = FALSE
    )


  final <-
    data.frame(

      TARGET =
        .ai9_normalize_target(
          final_evidence[[target_col]]
        ),

      FEATURE =
        as.character(
          final_evidence[[feature_col]]
        ),

      SOURCE_COVARIATE =
        .ai9_normalize_source_covariate(
          final_evidence[[source_col]]
        ),

      FEATURE_TYPE =
        toupper(
          as.character(
            final_evidence[[type_col]]
          )
        ),

      SGNN_EVIDENCE_CLASS =
        toupper(
          as.character(
            final_evidence[[class_col]]
          )
        ),

      stringsAsFactors =
        FALSE
    )


  final$SGNN_SUPPORT <-
    if (
      !is.na(
        support_col
      )
    ) {

      .ai9_as_bool(
        final_evidence[[support_col]]
      )

    } else {

      final$SGNN_EVIDENCE_CLASS ==
        "ROBUST"
    }


  final$SGNN_POPULATION_SELECTION_FREQUENCY <-
    if (
      !is.na(
        population_frequency_col
      )
    ) {

      suppressWarnings(
        as.numeric(
          final_evidence[[population_frequency_col]]
        )
      )

    } else {

      NA_real_
    }


  final$SGNN_POPULATION_STABLE <-
    if (
      !is.na(
        population_stable_col
      )
    ) {

      .ai9_as_bool(
        final_evidence[[population_stable_col]]
      )

    } else {

      NA
    }


  final <-
    final[
      final$FEATURE_TYPE ==
        "MAIN" &
      nzchar(
        final$SOURCE_COVARIATE
      ),
      ,
      drop = FALSE
    ]


  # ----------------------------------------------------------
  # Stage-1 gate/rank diagnostics
  # ----------------------------------------------------------

  if (
    !is.null(
      stage1_stability
    ) &&
    nrow(
      stage1_stability
    )
  ) {

    s1_target <-
      .ai9_pick_column(
        stage1_stability,
        c(
          "TARGET"
        )
      )


    s1_feature <-
      .ai9_pick_column(
        stage1_stability,
        c(
          "FEATURE"
        )
      )


    s1_gate <-
      .ai9_pick_column(
        stage1_stability,
        c(
          "MEAN_GATE_SCORE"
        ),
        required = FALSE
      )


    s1_rank <-
      .ai9_pick_column(
        stage1_stability,
        c(
          "MEDIAN_RANK"
        ),
        required = FALSE
      )


    s1_top5 <-
      .ai9_pick_column(
        stage1_stability,
        c(
          "TOP5_FREQUENCY"
        ),
        required = FALSE
      )


    s1 <-
      data.frame(

        TARGET =
          .ai9_normalize_target(
            stage1_stability[[s1_target]]
          ),

        FEATURE =
          as.character(
            stage1_stability[[s1_feature]]
          ),

        stringsAsFactors =
          FALSE
      )


    s1$SGNN_MEAN_GATE_SCORE <-
      if (
        !is.na(
          s1_gate
        )
      ) {

        suppressWarnings(
          as.numeric(
            stage1_stability[[s1_gate]]
          )
        )

      } else {

        NA_real_
      }


    s1$SGNN_MEDIAN_RANK <-
      if (
        !is.na(
          s1_rank
        )
      ) {

        suppressWarnings(
          as.numeric(
            stage1_stability[[s1_rank]]
          )
        )

      } else {

        NA_real_
      }


    s1$SGNN_TOP5_FREQUENCY <-
      if (
        !is.na(
          s1_top5
        )
      ) {

        suppressWarnings(
          as.numeric(
            stage1_stability[[s1_top5]]
          )
        )

      } else {

        NA_real_
      }


    final <-
      merge(
        final,
        s1,
        by =
          c(
            "TARGET",
            "FEATURE"
          ),
        all.x = TRUE,
        sort = FALSE
      )

  } else {

    final$SGNN_MEAN_GATE_SCORE <-
      NA_real_

    final$SGNN_MEDIAN_RANK <-
      NA_real_

    final$SGNN_TOP5_FREQUENCY <-
      NA_real_
  }


  # ----------------------------------------------------------
  # Collapse encoded MAIN effects to source covariate
  # ----------------------------------------------------------

  key <-
    paste(
      final$TARGET,
      final$SOURCE_COVARIATE,
      sep = "\r"
    )


  groups <-
    split(
      final,
      key
    )


  rows <-
    lapply(
      groups,
      function(g) {

        classes <-
          unique(
            toupper(
              g$SGNN_EVIDENCE_CLASS
            )
          )


        evidence_class <-
          if (
            "ROBUST" %in%
              classes
          ) {

            "ROBUST"

          } else if (
            "UNCERTAIN" %in%
              classes
          ) {

            "UNCERTAIN"

          } else if (
            "NOT_SUPPORTED" %in%
              classes
          ) {

            "NOT_SUPPORTED"

          } else {

            paste(
              classes,
              collapse = "; "
            )
          }


        data.frame(

          TARGET =
            g$TARGET[1],

          SOURCE_COVARIATE =
            g$SOURCE_COVARIATE[1],

          SGNN_FEATURES =
            paste(
              unique(
                g$FEATURE
              ),
              collapse = "; "
            ),

          SGNN_EVIDENCE_CLASS =
            evidence_class,

          SGNN_SUPPORT =
            any(
              g$SGNN_SUPPORT,
              na.rm = TRUE
            ),

          SGNN_POPULATION_SELECTION_FREQUENCY =
            .ai9_safe_max(
              g$SGNN_POPULATION_SELECTION_FREQUENCY
            ),

          SGNN_POPULATION_STABLE =
            any(
              g$SGNN_POPULATION_STABLE,
              na.rm = TRUE
            ),

          SGNN_BEST_MEDIAN_RANK =
            .ai9_safe_min(
              g$SGNN_MEDIAN_RANK
            ),

          SGNN_MAX_MEAN_GATE_SCORE =
            .ai9_safe_max(
              g$SGNN_MEAN_GATE_SCORE
            ),

          SGNN_MAX_TOP5_FREQUENCY =
            .ai9_safe_max(
              g$SGNN_TOP5_FREQUENCY
            ),

          stringsAsFactors =
            FALSE
        )
      }
    )


  out <-
    do.call(
      rbind,
      rows
    )


  rownames(out) <- NULL


  out
}


# ============================================================
# New AI09 active backend
# ============================================================


.ai9_build_ai_method_comparison <- function(
    app_root,
    project_name) {

  project_root <-
    file.path(
      app_root,
      "projects",
      project_name
    )


  ai_root <-
    file.path(
      project_root,
      "ai_integration"
    )


  if (!dir.exists(ai_root)) {

    stop(
      "AI integration project root was not found: ",
      ai_root
    )
  }


  # ==========================================================
  # Discover current runs by REQUIRED ARTIFACT, not merely
  # lexicographic directory name.
  #
  # This prevents an older run_* directory from masking a newer
  # campaign_* or qualification_* directory.
  # ==========================================================

  ai02_root <-
    file.path(
      ai_root,
      "02_XGBoost"
    )


  ai03_root <-
    file.path(
      ai_root,
      "03_SHAP"
    )


  ai04_root <-
    file.path(
      ai_root,
      "04_SGNN"
    )


  ai05_root <-
    file.path(
      ai_root,
      "05_Consensus"
    )


  ai06_root <-
    file.path(
      ai_root,
      "06_AI_Model_Specification"
    )


  ai07_root <-
    file.path(
      ai_root,
      "07_AI_NLME_Refit"
    )


  ai08_root <-
    file.path(
      ai_root,
      "08_AI_Qualification"
    )


  ai02_run <-
    .ai9_latest_run_with_artifact(
      ai02_root,
      file.path(
        "Tables",
        "ai02_source_covariate_importance.csv"
      )
    )


  ai03_run <-
    .ai9_latest_run_with_artifact(
      ai03_root,
      file.path(
        "Tables",
        "ai03_source_covariate_shap_importance.csv"
      )
    )


  ai04_run <-
    .ai9_latest_run_with_artifact(
      ai04_root,
      file.path(
        "Tables",
        "sgnn_v3_final_evidence.csv"
      )
    )


  ai05_run <-
    .ai9_latest_run_with_artifact(
      ai05_root,
      file.path(
        "Tables",
        "ai05_main_effect_consensus.csv"
      )
    )


  ai06_run <-
    .ai9_latest_run_with_artifact(
      ai06_root,
      file.path(
        "Tables",
        "ai06_final_specification.csv"
      )
    )


  ai07_run <-
    .ai9_latest_run_with_artifact(
      ai07_root,
      file.path(
        "Tables",
        "ai07_final_model_selection.csv"
      )
    )


  ai08_run <-
    .ai9_latest_run_with_artifact(
      ai08_root,
      file.path(
        "Tables",
        "ai08_overall_qualification_summary.csv"
      )
    )


  # ==========================================================
  # Source paths
  # ==========================================================

  xgb_path <-
    file.path(
      ai02_run,
      "Tables",
      "ai02_source_covariate_importance.csv"
    )


  shap_path <-
    file.path(
      ai03_run,
      "Tables",
      "ai03_source_covariate_shap_importance.csv"
    )


  shap_relationship_path <-
    file.path(
      ai03_run,
      "Tables",
      "ai03_relationship_suggestions.csv"
    )


  sgnn_final_path <-
    file.path(
      ai04_run,
      "Tables",
      "sgnn_v3_final_evidence.csv"
    )


  sgnn_stage1_path <-
    file.path(
      ai04_run,
      "Tables",
      "v3_stage1_main_stability.csv"
    )


  consensus_path <-
    file.path(
      ai05_run,
      "Tables",
      "ai05_main_effect_consensus.csv"
    )


  ai06_path <-
    file.path(
      ai06_run,
      "Tables",
      "ai06_final_specification.csv"
    )


  ai07_selection_path <-
    file.path(
      ai07_run,
      "Tables",
      "ai07_final_model_selection.csv"
    )


  ai07_spec_path <-
    file.path(
      ai07_run,
      "Tables",
      "ai07_final_model_specification.csv"
    )


  ai08_path <-
    file.path(
      ai08_run,
      "Tables",
      "ai08_overall_qualification_summary.csv"
    )


  # ==========================================================
  # XGBoost
  # ==========================================================

  xgb_raw <-
    .ai9_read_csv_required(
      xgb_path,
      "AI02 source-covariate importance"
    )


  xgb_target <-
    .ai9_pick_column(
      xgb_raw,
      c(
        "target"
      )
    )


  xgb_covariate <-
    .ai9_pick_column(
      xgb_raw,
      c(
        "source_covariate"
      )
    )


  xgb_importance <-
    .ai9_pick_column(
      xgb_raw,
      c(
        "importance"
      )
    )


  xgb_rank <-
    .ai9_pick_column(
      xgb_raw,
      c(
        "rank"
      )
    )


  xgb <-
    data.frame(

      TARGET =
        .ai9_normalize_target(
          xgb_raw[[xgb_target]]
        ),

      SOURCE_COVARIATE =
        .ai9_normalize_source_covariate(
          xgb_raw[[xgb_covariate]]
        ),

      XGB_IMPORTANCE =
        suppressWarnings(
          as.numeric(
            xgb_raw[[xgb_importance]]
          )
        ),

      XGB_RANK =
        suppressWarnings(
          as.numeric(
            xgb_raw[[xgb_rank]]
          )
        ),

      stringsAsFactors =
        FALSE
    )


  # ==========================================================
  # SHAP
  # ==========================================================

  shap_raw <-
    .ai9_read_csv_required(
      shap_path,
      "AI03 source-covariate SHAP importance"
    )


  shap_target <-
    .ai9_pick_column(
      shap_raw,
      c(
        "target"
      )
    )


  shap_covariate <-
    .ai9_pick_column(
      shap_raw,
      c(
        "source_covariate"
      )
    )


  shap_value <-
    .ai9_pick_column(
      shap_raw,
      c(
        "mean_abs_shap"
      )
    )


  shap_rank <-
    .ai9_pick_column(
      shap_raw,
      c(
        "rank"
      )
    )


  shap <-
    data.frame(

      TARGET =
        .ai9_normalize_target(
          shap_raw[[shap_target]]
        ),

      SOURCE_COVARIATE =
        .ai9_normalize_source_covariate(
          shap_raw[[shap_covariate]]
        ),

      SHAP_MEAN_ABS =
        suppressWarnings(
          as.numeric(
            shap_raw[[shap_value]]
          )
        ),

      SHAP_RANK =
        suppressWarnings(
          as.numeric(
            shap_raw[[shap_rank]]
          )
        ),

      stringsAsFactors =
        FALSE
    )


  # ==========================================================
  # SHAP relationship suggestions
  # ==========================================================

  relationship <-
    NULL


  if (
    file.exists(
      shap_relationship_path
    )
  ) {

    rel_raw <-
      utils::read.csv(
        shap_relationship_path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )


    if (nrow(rel_raw)) {

      rel_target <-
        .ai9_pick_column(
          rel_raw,
          c(
            "target"
          )
        )


      rel_feature <-
        .ai9_pick_column(
          rel_raw,
          c(
            "feature",
            "source_covariate"
          )
        )


      rel_type <-
        .ai9_pick_column(
          rel_raw,
          c(
            "suggested_relationship"
          ),
          required = FALSE
        )


      rel_form <-
        .ai9_pick_column(
          rel_raw,
          c(
            "possible_PopPK_form"
          ),
          required = FALSE
        )


      rel_threshold <-
        .ai9_pick_column(
          rel_raw,
          c(
            "suggested_threshold"
          ),
          required = FALSE
        )


      relationship <-
        data.frame(

          TARGET =
            .ai9_normalize_target(
              rel_raw[[rel_target]]
            ),

          SOURCE_COVARIATE =
            .ai9_normalize_source_covariate(
              rel_raw[[rel_feature]]
            ),

          SHAP_RELATIONSHIP =
            if (
              !is.na(
                rel_type
              )
            ) {
              as.character(
                rel_raw[[rel_type]]
              )
            } else {
              NA_character_
            },

          SHAP_POPPK_FORM =
            if (
              !is.na(
                rel_form
              )
            ) {
              as.character(
                rel_raw[[rel_form]]
              )
            } else {
              NA_character_
            },

          SHAP_THRESHOLD =
            if (
              !is.na(
                rel_threshold
              )
            ) {
              suppressWarnings(
                as.numeric(
                  rel_raw[[rel_threshold]]
                )
              )
            } else {
              NA_real_
            },

          stringsAsFactors =
            FALSE
        )
    }
  }


  # ==========================================================
  # XGB + SHAP validated tree-family evidence from AI05
  #
  # AI05 is used here only to retrieve the existing integrated
  # TREE_EVIDENCE classification.
  # ==========================================================

  consensus_raw <-
    .ai9_read_csv_required(
      consensus_path,
      "AI05 main-effect consensus"
    )


  consensus_target <-
    .ai9_pick_column(
      consensus_raw,
      c(
        "TARGET"
      )
    )


  consensus_covariate <-
    .ai9_pick_column(
      consensus_raw,
      c(
        "SOURCE_COVARIATE"
      )
    )


  tree_evidence_col <-
    .ai9_pick_column(
      consensus_raw,
      c(
        "TREE_EVIDENCE"
      )
    )


  consensus_class_col <-
    .ai9_pick_column(
      consensus_raw,
      c(
        "CONSENSUS_CLASS"
      ),
      required = FALSE
    )


  tree <-
    data.frame(

      TARGET =
        .ai9_normalize_target(
          consensus_raw[[consensus_target]]
        ),

      SOURCE_COVARIATE =
        .ai9_normalize_source_covariate(
          consensus_raw[[consensus_covariate]]
        ),

      XGB_SHAP_TREE_EVIDENCE =
        as.character(
          consensus_raw[[tree_evidence_col]]
        ),

      AI05_CONSENSUS_CLASS =
        if (
          !is.na(
            consensus_class_col
          )
        ) {
          as.character(
            consensus_raw[[consensus_class_col]]
          )
        } else {
          NA_character_
        },

      stringsAsFactors =
        FALSE
    )


  # ==========================================================
  # SGNN V3
  # ==========================================================

  sgnn_final <-
    .ai9_read_csv_required(
      sgnn_final_path,
      "SGNN V3 final evidence"
    )


  sgnn_stage1 <-
    if (
      file.exists(
        sgnn_stage1_path
      )
    ) {

      utils::read.csv(
        sgnn_stage1_path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )

    } else {

      NULL
    }


  sgnn <-
    .ai9_sgnn_source_main_effects(
      final_evidence =
        sgnn_final,
      stage1_stability =
        sgnn_stage1
    )


  # ==========================================================
  # Join the THREE ACTIVE AI evidence views
  # ==========================================================

  matrix <-
    merge(
      xgb,
      shap,
      by =
        c(
          "TARGET",
          "SOURCE_COVARIATE"
        ),
      all = TRUE,
      sort = FALSE
    )


  if (
    !is.null(
      relationship
    ) &&
    nrow(
      relationship
    )
  ) {

    matrix <-
      merge(
        matrix,
        relationship,
        by =
          c(
            "TARGET",
            "SOURCE_COVARIATE"
          ),
        all = TRUE,
        sort = FALSE
      )
  }


  matrix <-
    merge(
      matrix,
      tree,
      by =
        c(
          "TARGET",
          "SOURCE_COVARIATE"
        ),
      all = TRUE,
      sort = FALSE
    )


  matrix <-
    merge(
      matrix,
      sgnn,
      by =
        c(
          "TARGET",
          "SOURCE_COVARIATE"
        ),
      all = TRUE,
      sort = FALSE
    )


  # ==========================================================
  # AI06 scientist selection
  # ==========================================================

  ai06_raw <-
    .ai9_read_csv_required(
      ai06_path,
      "AI06 final specification"
    )


  ai06_target <-
    .ai9_pick_column(
      ai06_raw,
      c(
        "TARGET"
      )
    )


  ai06_covariate <-
    .ai9_pick_column(
      ai06_raw,
      c(
        "SOURCE_COVARIATE"
      )
    )


  ai06_include <-
    .ai9_pick_column(
      ai06_raw,
      c(
        "INCLUDE"
      ),
      required = FALSE
    )


  ai06_form <-
    .ai9_pick_column(
      ai06_raw,
      c(
        "SELECTED_FORM"
      ),
      required = FALSE
    )


  ai06_order <-
    .ai9_pick_column(
      ai06_raw,
      c(
        "NLME_QUEUE_ORDER"
      ),
      required = FALSE
    )


  ai06_rationale <-
    .ai9_pick_column(
      ai06_raw,
      c(
        "SCIENTIST_RATIONALE"
      ),
      required = FALSE
    )


  ai06 <-
    data.frame(

      TARGET =
        .ai9_normalize_target(
          ai06_raw[[ai06_target]]
        ),

      SOURCE_COVARIATE =
        .ai9_normalize_source_covariate(
          ai06_raw[[ai06_covariate]]
        ),

      AI06_SELECTED =
        if (
          !is.na(
            ai06_include
          )
        ) {
          .ai9_as_bool(
            ai06_raw[[ai06_include]]
          )
        } else {
          TRUE
        },

      AI06_SELECTED_FORM =
        if (
          !is.na(
            ai06_form
          )
        ) {
          as.character(
            ai06_raw[[ai06_form]]
          )
        } else {
          NA_character_
        },

      AI06_QUEUE_ORDER =
        if (
          !is.na(
            ai06_order
          )
        ) {
          suppressWarnings(
            as.numeric(
              ai06_raw[[ai06_order]]
            )
          )
        } else {
          NA_real_
        },

      AI06_SCIENTIST_RATIONALE =
        if (
          !is.na(
            ai06_rationale
          )
        ) {
          as.character(
            ai06_raw[[ai06_rationale]]
          )
        } else {
          NA_character_
        },

      stringsAsFactors =
        FALSE
    )


  matrix <-
    merge(
      matrix,
      ai06,
      by =
        c(
          "TARGET",
          "SOURCE_COVARIATE"
        ),
      all.x = TRUE,
      sort = FALSE
    )


  matrix$AI06_SELECTED[
    is.na(
      matrix$AI06_SELECTED
    )
  ] <-
    FALSE


  # ==========================================================
  # AI07 frozen final-model relationship
  # ==========================================================

  ai07_selection <-
    .ai9_read_csv_required(
      ai07_selection_path,
      "AI07 final model selection"
    )


  ai07_model_id_col <-
    .ai9_pick_column(
      ai07_selection,
      c(
        "MODEL_ID"
      )
    )


  final_model_id <-
    as.character(
      ai07_selection[
        1,
        ai07_model_id_col
      ]
    )


  matrix$AI07_FINAL_MODEL_RELATIONSHIP <-
    FALSE


  if (
    file.exists(
      ai07_spec_path
    )
  ) {

    ai07_spec <-
      utils::read.csv(
        ai07_spec_path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )


    if (nrow(ai07_spec)) {

      spec_target <-
        .ai9_pick_column(
          ai07_spec,
          c(
            "TARGET",
            "target"
          ),
          required = FALSE
        )


      spec_parameter <-
        .ai9_pick_column(
          ai07_spec,
          c(
            "PARAMETER",
            "parameter"
          ),
          required = FALSE
        )


      spec_covariate <-
        .ai9_pick_column(
          ai07_spec,
          c(
            "SOURCE_COVARIATE",
            "source_covariate",
            "COVARIATE",
            "covariate"
          )
        )


      if (
        !is.na(
          spec_target
        )
      ) {

        target_value <-
          .ai9_normalize_target(
            ai07_spec[[spec_target]]
          )

      } else if (
        !is.na(
          spec_parameter
        )
      ) {

        target_value <-
          .ai9_normalize_target(
            ai07_spec[[spec_parameter]]
          )

      } else {

        target_value <-
          rep(
            NA_character_,
            nrow(
              ai07_spec
            )
          )
      }


      final_relationships <-
        data.frame(

          TARGET =
            target_value,

          SOURCE_COVARIATE =
            .ai9_normalize_source_covariate(
              ai07_spec[[spec_covariate]]
            ),

          stringsAsFactors =
            FALSE
        )


      final_key <-
        paste(
          final_relationships$TARGET,
          final_relationships$SOURCE_COVARIATE,
          sep = "::"
        )


      matrix_key <-
        paste(
          matrix$TARGET,
          matrix$SOURCE_COVARIATE,
          sep = "::"
        )


      matrix$AI07_FINAL_MODEL_RELATIONSHIP <-
        matrix_key %in%
        final_key
    }
  }


  matrix$AI07_FINAL_MODEL_ID <-
    ifelse(
      matrix$AI07_FINAL_MODEL_RELATIONSHIP,
      final_model_id,
      ""
    )


  # ==========================================================
  # Descriptive evidence pattern
  #
  # This is NOT an independent vote count.
  # ==========================================================

  matrix$AI_EVIDENCE_PATTERN <-
    paste0(
      "XGB rank=",
      ifelse(
        is.finite(
          matrix$XGB_RANK
        ),
        matrix$XGB_RANK,
        "NA"
      ),
      "; XGB+SHAP=",
      ifelse(
        is.na(
          matrix$XGB_SHAP_TREE_EVIDENCE
        ),
        "NA",
        matrix$XGB_SHAP_TREE_EVIDENCE
      ),
      "; SGNN=",
      ifelse(
        is.na(
          matrix$SGNN_EVIDENCE_CLASS
        ),
        "NA",
        matrix$SGNN_EVIDENCE_CLASS
      )
    )


  # ==========================================================
  # Sort
  # ==========================================================

  target_order <-
    match(
      matrix$TARGET,
      c(
        "ETA_CL",
        "ETA_VC"
      )
    )


  target_order[
    is.na(
      target_order
    )
  ] <-
    99


  xgb_sort <-
    matrix$XGB_RANK


  xgb_sort[
    !is.finite(
      xgb_sort
    )
  ] <-
    Inf


  shap_sort <-
    matrix$SHAP_RANK


  shap_sort[
    !is.finite(
      shap_sort
    )
  ] <-
    Inf


  matrix <-
    matrix[
      order(
        target_order,
        xgb_sort,
        shap_sort,
        matrix$SOURCE_COVARIATE
      ),
      ,
      drop = FALSE
    ]


  rownames(matrix) <- NULL


  # ==========================================================
  # Final AI07 + AI08 model-level outcome
  # ==========================================================

  selection_value <-
    function(name) {

      if (
        name %in%
          names(
            ai07_selection
          )
      ) {

        return(
          ai07_selection[
            1,
            name
          ]
        )
      }


      NA
    }


  ai08_summary <-
    .ai9_read_csv_required(
      ai08_path,
      "AI08 overall qualification"
    )


  ai08_value <-
    function(name) {

      if (
        name %in%
          names(
            ai08_summary
          )
      ) {

        return(
          ai08_summary[
            1,
            name
          ]
        )
      }


      NA
    }


  final_outcome <-
    data.frame(

      MODEL_ID =
        final_model_id,

      COVARIATES =
        selection_value(
          "COVARIATES"
        ),

      MODEL_FORMS =
        selection_value(
          "MODEL_FORMS"
        ),

      OBJF =
        suppressWarnings(
          as.numeric(
            selection_value(
              "OBJF"
            )
          )
        ),

      DELTA_OBJF =
        suppressWarnings(
          as.numeric(
            selection_value(
              "DELTA_OBJF"
            )
          )
        ),

      DELTA_DF =
        suppressWarnings(
          as.numeric(
            selection_value(
              "DELTA_DF"
            )
          )
        ),

      LRT_P_VALUE =
        suppressWarnings(
          as.numeric(
            selection_value(
              "LRT_P_VALUE"
            )
          )
        ),

      AIC =
        suppressWarnings(
          as.numeric(
            selection_value(
              "AIC"
            )
          )
        ),

      DELTA_AIC =
        suppressWarnings(
          as.numeric(
            selection_value(
              "DELTA_AIC"
            )
          )
        ),

      BIC =
        suppressWarnings(
          as.numeric(
            selection_value(
              "BIC"
            )
          )
        ),

      DELTA_BIC =
        suppressWarnings(
          as.numeric(
            selection_value(
              "DELTA_BIC"
            )
          )
        ),

      GOF_STATUS =
        selection_value(
          "GOF_STATUS"
        ),

      AI08_QUALIFICATION_INTENSITY =
        ai08_value(
          "QUALIFICATION_INTENSITY"
        ),

      AI08_OVERALL_DISPOSITION =
        ai08_value(
          "OVERALL_DISPOSITION"
        ),

      AI08_ACCEPTABLE_COMPONENTS =
        suppressWarnings(
          as.numeric(
            ai08_value(
              "ACCEPTABLE_COMPONENTS"
            )
          )
        ),

      AI08_REQUIRED_COMPONENTS =
        suppressWarnings(
          as.numeric(
            ai08_value(
              "REQUIRED_COMPONENTS"
            )
          )
        ),

      AI08_DECISION_AUTHORITY =
        ai08_value(
          "DECISION_AUTHORITY"
        ),

      SCIENTIST_RATIONALE =
        selection_value(
          "SCIENTIST_RATIONALE"
        ),

      stringsAsFactors =
        FALSE
    )


  # ==========================================================
  # AI09 output directory
  # ==========================================================

  ai09_root <-
    file.path(
      ai_root,
      "09_Final_Comparison"
    )


  dir.create(
    ai09_root,
    recursive = TRUE,
    showWarnings = FALSE
  )


  base_name <-
    paste0(
      "run_",
      format(
        Sys.time(),
        "%Y%m%d_%H%M%S"
      )
    )


  run_dir <-
    file.path(
      ai09_root,
      base_name
    )


  suffix <- 1L


  while (
    dir.exists(
      run_dir
    )
  ) {

    run_dir <-
      file.path(
        ai09_root,
        paste0(
          base_name,
          "_",
          sprintf(
            "%02d",
            suffix
          )
        )
      )

    suffix <-
      suffix + 1L
  }


  tables_dir <-
    file.path(
      run_dir,
      "Tables"
    )


  dir.create(
    tables_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  # ==========================================================
  # Provenance manifest
  # ==========================================================

  source_manifest <-
    data.frame(

      STAGE =
        c(
          "AI02_XGBOOST",
          "AI03_SHAP",
          "AI03_SHAP_RELATIONSHIPS",
          "AI04_SGNN_FINAL",
          "AI04_SGNN_STAGE1",
          "AI05_TREE_EVIDENCE",
          "AI06_SCIENTIST_SELECTION",
          "AI07_FINAL_MODEL",
          "AI08_QUALIFICATION"
        ),

      ARTIFACT =
        c(
          xgb_path,
          shap_path,
          shap_relationship_path,
          sgnn_final_path,
          sgnn_stage1_path,
          consensus_path,
          ai06_path,
          ai07_selection_path,
          ai08_path
        ),

      EXISTS =
        file.exists(
          c(
            xgb_path,
            shap_path,
            shap_relationship_path,
            sgnn_final_path,
            sgnn_stage1_path,
            consensus_path,
            ai06_path,
            ai07_selection_path,
            ai08_path
          )
        ),

      stringsAsFactors =
        FALSE
    )


  # ==========================================================
  # Explicit active-method metadata
  # ==========================================================

  method_definition <-
    data.frame(

      METHOD =
        c(
          "XGBoost",
          "XGBoost + SHAP",
          "SGNN V3"
        ),

      EVIDENCE_ROLE =
        c(
          "Tree-model feature importance and ranking",
          paste(
            "Tree-model interpretation:",
            "SHAP magnitude, rank, relationship, and integrated tree evidence"
          ),
          paste(
            "Independent neural evidence:",
            "final evidence class and stability diagnostics"
          )
        ),

      INDEPENDENT_EVIDENCE_FAMILY =
        c(
          FALSE,
          FALSE,
          TRUE
        ),

      NOTES =
        c(
          "XGBoost and SHAP originate from the same tree-model family.",
          paste(
            "SHAP explains XGBoost behavior and is not counted",
            "as an independent second vote."
          ),
          paste(
            "Final SGNN evidence class is authoritative;",
            "legacy blank RANK/SCORE fields are not reconstructed."
          )
        ),

      stringsAsFactors =
        FALSE
    )


  # ==========================================================
  # Write NEW AI09 artifacts
  # ==========================================================

  matrix_path <-
    file.path(
      tables_dir,
      "ai09_ai_method_evidence_matrix.csv"
    )


  final_outcome_path <-
    file.path(
      tables_dir,
      "ai09_final_model_outcome.csv"
    )


  manifest_path <-
    file.path(
      tables_dir,
      "ai09_ai_evidence_source_manifest.csv"
    )


  method_definition_path <-
    file.path(
      tables_dir,
      "ai09_ai_method_definition.csv"
    )


  utils::write.csv(
    matrix,
    matrix_path,
    row.names = FALSE
  )


  utils::write.csv(
    final_outcome,
    final_outcome_path,
    row.names = FALSE
  )


  utils::write.csv(
    source_manifest,
    manifest_path,
    row.names = FALSE
  )


  utils::write.csv(
    method_definition,
    method_definition_path,
    row.names = FALSE
  )


  # ==========================================================
  # Guardrail — no classical / SCM columns in active matrix
  # ==========================================================

  forbidden_columns <-
    grep(
      "SCM|CLASSICAL",
      names(
        matrix
      ),
      ignore.case = TRUE,
      value = TRUE
    )


  if (length(forbidden_columns)) {

    stop(
      paste(
        "AI09 AI-only guardrail failed.",
        "Unexpected classical/SCM column(s):",
        paste(
          forbidden_columns,
          collapse = ", "
        )
      )
    )
  }


  list(

    status =
      "PASS",

    run_dir =
      run_dir,

    matrix =
      matrix,

    final_outcome =
      final_outcome,

    source_manifest =
      source_manifest,

    method_definition =
      method_definition,

    matrix_path =
      matrix_path,

    final_outcome_path =
      final_outcome_path,

    manifest_path =
      manifest_path,

    method_definition_path =
      method_definition_path
  )
}


