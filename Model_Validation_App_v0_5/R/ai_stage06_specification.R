# ============================================================
# AI Integration - AI06 Scientist Model Specification
#
# AI06 converts AI05 prioritization into a scientist-controlled
# model specification.
#
# Nothing is automatically retained.
# ============================================================


.ai6_slug <- function(x) {

  x <- trimws(as.character(x))
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)

  if (!nzchar(x)) {
    x <- "project"
  }

  x
}


.ai6_latest_ai05 <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .ai6_slug(project_name),
    "ai_integration",
    "05_Consensus"
  )

  if (!dir.exists(root)) {
    stop(
      "AI05 directory was not found: ",
      root
    )
  }

  runs <- list.dirs(
    root,
    recursive = FALSE,
    full.names = TRUE
  )

  runs <- sort(
    runs[
      grepl(
        "^run_[0-9]{8}_[0-9]{6}",
        basename(runs)
      )
    ],
    decreasing = TRUE
  )

  for (run_dir in runs) {

    path <- file.path(
      run_dir,
      "Tables",
      "ai05_main_effect_consensus.csv"
    )

    if (file.exists(path)) {

      return(
        list(
          run_dir = run_dir,
          main_path = path,
          interaction_path = file.path(
            run_dir,
            "Tables",
            "ai05_interaction_consensus.csv"
          )
        )
      )
    }
  }

  stop(
    "No completed AI05 consensus run was found."
  )
}


.ai6_unique_run_dir <- function(root) {

  dir.create(
    root,
    recursive = TRUE,
    showWarnings = FALSE
  )

  stamp <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )

  run_dir <- file.path(
    root,
    paste0("run_", stamp)
  )

  i <- 1L

  while (dir.exists(run_dir)) {

    run_dir <- file.path(
      root,
      paste0(
        "run_",
        stamp,
        "_",
        sprintf("%02d", i)
      )
    )

    i <- i + 1L
  }

  dir.create(
    run_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  run_dir
}


.ai6_parameter <- function(target) {

  target <- toupper(
    trimws(
      as.character(target)
    )
  )

  if (identical(
    target,
    "ETA_CL"
  )) {
    return("CL")
  }

  if (identical(
    target,
    "ETA_VC"
  )) {
    return("Vc")
  }

  stop(
    "Unsupported AI06 target: ",
    target
  )
}


.ai6_suggested_form <- function(
    relationship) {

  relationship <- tolower(
    trimws(
      as.character(
        relationship
      )
    )
  )

  if (grepl(
    "threshold|piecewise",
    relationship
  )) {
    return("THRESHOLD_CANDIDATE")
  }

  if (grepl(
    "nonlinear|curved",
    relationship
  )) {
    return("NONLINEAR_CANDIDATE")
  }

  if (grepl(
    "monotonic",
    relationship
  )) {
    return("POWER_CANDIDATE")
  }

  "STANDARD_MAIN_EFFECT"
}


.ai6_create_template <- function(
    app_root,
    project_name) {

  ai05 <- .ai6_latest_ai05(
    app_root,
    project_name
  )

  main <- utils::read.csv(
    ai05$main_path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )


  template <- data.frame(
    INCLUDE = FALSE,
    TARGET =
      as.character(
        main$TARGET
      ),
    PARAMETER =
      vapply(
        main$TARGET,
        .ai6_parameter,
        character(1)
      ),
    SOURCE_COVARIATE =
      as.character(
        main$SOURCE_COVARIATE
      ),
    CONSENSUS_CLASS =
      as.character(
        main$CONSENSUS_CLASS
      ),
    TREE_EVIDENCE =
      as.character(
        main$TREE_EVIDENCE
      ),
    SGNN_EVIDENCE_CLASS =
      as.character(
        main$SGNN_EVIDENCE_CLASS
      ),
    SHAP_RELATIONSHIP =
      as.character(
        main$SHAP_RELATIONSHIP
      ),
    SHAP_THRESHOLD =
      suppressWarnings(
        as.numeric(
          main$SHAP_THRESHOLD
        )
      ),
    AI_SUGGESTED_FORM =
      vapply(
        main$SHAP_RELATIONSHIP,
        .ai6_suggested_form,
        character(1)
      ),
    SELECTED_FORM = "",
    REFERENCE_VALUE = NA_real_,
    SCALE_VALUE = NA_real_,
    SELECTED_THRESHOLD = NA_real_,
    SELECTED_LEVEL = "",
    SCIENTIST_RATIONALE = "",
    stringsAsFactors = FALSE
  )


  order_value <- c(
    HIGH_PRIORITY = 1,
    REVIEW = 2,
    LOW_PRIORITY = 3
  )

  template$.order <- unname(
    order_value[
      template$CONSENSUS_CLASS
    ]
  )

  template <- template[
    order(
      template$TARGET,
      template$.order,
      template$SOURCE_COVARIATE
    ),
    ,
    drop = FALSE
  ]

  template$.order <- NULL
  rownames(template) <- NULL


  stage_root <- file.path(
    app_root,
    "projects",
    .ai6_slug(project_name),
    "ai_integration",
    "06_AI_Model_Specification"
  )

  run_dir <- .ai6_unique_run_dir(
    stage_root
  )

  tables_dir <- file.path(
    run_dir,
    "Tables"
  )

  dir.create(
    tables_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  template_path <- file.path(
    tables_dir,
    "ai06_scientist_review_template.csv"
  )


  utils::write.csv(
    template,
    template_path,
    row.names = FALSE
  )


  if (file.exists(
    ai05$interaction_path
  )) {

    interactions <- utils::read.csv(
      ai05$interaction_path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )

    interaction_review <- data.frame(
      INCLUDE = FALSE,
      TARGET =
        as.character(
          interactions$TARGET
        ),
      PARAMETER =
        vapply(
          interactions$TARGET,
          .ai6_parameter,
          character(1)
        ),
      INTERACTION =
        as.character(
          interactions$PAIR
        ),
      CONSENSUS_CLASS =
        as.character(
          interactions$CONSENSUS_CLASS
        ),
      SGNN_EVIDENCE_CLASS =
        as.character(
          interactions$SGNN_EVIDENCE_CLASS
        ),
      SHAP_INTERACTION_RANK =
        suppressWarnings(
          as.numeric(
            interactions$SHAP_INTERACTION_RANK
          )
        ),
      SELECTED_FORM = "",
      SCIENTIST_RATIONALE = "",
      stringsAsFactors = FALSE
    )

    utils::write.csv(
      interaction_review,
      file.path(
        tables_dir,
        "ai06_interaction_review_template.csv"
      ),
      row.names = FALSE
    )
  }


  lineage <- data.frame(
    item = c(
      "Project",
      "Source AI05 run",
      "Automatic inclusion",
      "Decision authority"
    ),
    value = c(
      project_name,
      ai05$run_dir,
      "None",
      "Scientist"
    ),
    stringsAsFactors = FALSE
  )


  utils::write.csv(
    lineage,
    file.path(
      tables_dir,
      "ai06_lineage.csv"
    ),
    row.names = FALSE
  )


  writeLines(
    c(
      "AI Integration - AI06 Scientist Specification",
      "==============================================",
      "",
      "AI06 is the scientist-controlled decision boundary.",
      "",
      "The generated review template defaults INCLUDE = FALSE.",
      "AI priority does not equal PopPK covariate retention.",
      "Formal testing occurs in AI07."
    ),
    file.path(
      run_dir,
      "README.txt"
    )
  )


  list(
    status = "AWAITING SCIENTIST DECISION",
    output_dir = run_dir,
    source_ai05_run = ai05$run_dir,
    template = template,
    template_path = template_path
  )
}


.ai6_finalize_specification <- function(
    review_csv,
    interaction_csv = NULL) {

  if (!file.exists(review_csv)) {
    stop(
      "AI06 scientist review CSV was not found: ",
      review_csv
    )
  }

  x <- utils::read.csv(
    review_csv,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  required <- c(
    "INCLUDE",
    "TARGET",
    "PARAMETER",
    "SOURCE_COVARIATE",
    "SELECTED_FORM"
  )

  missing <- setdiff(
    required,
    names(x)
  )

  if (length(missing)) {
    stop(
      "AI06 review table missing column(s): ",
      paste(missing, collapse = ", ")
    )
  }

  if (!"REFERENCE_VALUE" %in% names(x)) {
    x$REFERENCE_VALUE <- NA_real_
  }

  if (!"SCALE_VALUE" %in% names(x)) {
    x$SCALE_VALUE <- NA_real_
  }

  if (!"SELECTED_THRESHOLD" %in% names(x)) {
    x$SELECTED_THRESHOLD <- NA_real_
  }

  if (!"SELECTED_LEVEL" %in% names(x)) {
    x$SELECTED_LEVEL <- ""
  }

  include <- tolower(
    trimws(
      as.character(x$INCLUDE)
    )
  ) %in% c(
    "true",
    "t",
    "1",
    "yes",
    "y"
  )

  selected <- x[
    include,
    ,
    drop = FALSE
  ]

  if (!nrow(selected)) {
    stop(
      "AI06 requires at least one scientist-selected relationship."
    )
  }

  allowed_forms <- c(
    "POWER_MEDIAN",
    "POWER_CUSTOM",
    "CENTERED_10_MEDIAN",
    "CENTERED_CUSTOM",
    "THRESHOLD",
    "BINARY_LEVEL"
  )

  selected$SELECTED_FORM <- toupper(
    trimws(
      as.character(
        selected$SELECTED_FORM
      )
    )
  )

  bad <- !selected$SELECTED_FORM %in%
    allowed_forms

  if (any(bad)) {
    stop(
      paste(
        "Unsupported AI06 form(s):",
        paste(
          unique(
            selected$SELECTED_FORM[bad]
          ),
          collapse = ", "
        )
      )
    )
  }

  parameter <- tolower(
    trimws(
      as.character(
        selected$PARAMETER
      )
    )
  )

  if (any(
    !parameter %in% c("cl", "vc")
  )) {
    stop(
      "AI06 currently supports CL and Vc only."
    )
  }

  selected$PARAMETER <- parameter

  for (i in seq_len(nrow(selected))) {

    form <- selected$SELECTED_FORM[i]

    if (
      identical(
        form,
        "POWER_CUSTOM"
      )
    ) {

      ref <- suppressWarnings(
        as.numeric(
          selected$REFERENCE_VALUE[i]
        )
      )

      if (
        !is.finite(ref) ||
        ref <= 0
      ) {
        stop(
          "POWER_CUSTOM requires a positive REFERENCE_VALUE for ",
          selected$SOURCE_COVARIATE[i]
        )
      }
    }

    if (
      identical(
        form,
        "CENTERED_CUSTOM"
      )
    ) {

      ref <- suppressWarnings(
        as.numeric(
          selected$REFERENCE_VALUE[i]
        )
      )

      scale <- suppressWarnings(
        as.numeric(
          selected$SCALE_VALUE[i]
        )
      )

      if (
        !is.finite(ref) ||
        !is.finite(scale) ||
        scale <= 0
      ) {
        stop(
          "CENTERED_CUSTOM requires finite REFERENCE_VALUE ",
          "and positive SCALE_VALUE for ",
          selected$SOURCE_COVARIATE[i]
        )
      }
    }

    if (
      identical(
        form,
        "THRESHOLD"
      )
    ) {

      threshold <- suppressWarnings(
        as.numeric(
          selected$SELECTED_THRESHOLD[i]
        )
      )

      if (!is.finite(threshold)) {
        stop(
          "THRESHOLD requires SELECTED_THRESHOLD for ",
          selected$SOURCE_COVARIATE[i]
        )
      }
    }

    if (
      identical(
        form,
        "BINARY_LEVEL"
      )
    ) {

      level <- trimws(
        as.character(
          selected$SELECTED_LEVEL[i]
        )
      )

      if (!nzchar(level)) {
        stop(
          "BINARY_LEVEL requires SELECTED_LEVEL for ",
          selected$SOURCE_COVARIATE[i]
        )
      }
    }
  }

  out_dir <- dirname(
    dirname(
      review_csv
    )
  )

  final_path <- file.path(
    out_dir,
    "Tables",
    "ai06_final_specification.csv"
  )

  utils::write.csv(
    selected,
    final_path,
    row.names = FALSE
  )

  final_interaction_path <- ""

  if (
    !is.null(interaction_csv) &&
    file.exists(interaction_csv)
  ) {

    interactions <- utils::read.csv(
      interaction_csv,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )

    if (
      nrow(interactions) &&
      "INCLUDE" %in% names(interactions)
    ) {

      keep <- tolower(
        trimws(
          as.character(
            interactions$INCLUDE
          )
        )
      ) %in% c(
        "true",
        "t",
        "1",
        "yes",
        "y"
      )

      interactions <- interactions[
        keep,
        ,
        drop = FALSE
      ]

      if (nrow(interactions)) {

        final_interaction_path <- file.path(
          out_dir,
          "Tables",
          "ai06_final_interactions.csv"
        )

        utils::write.csv(
          interactions,
          final_interaction_path,
          row.names = FALSE
        )
      }
    }
  }

  decision <- data.frame(
    item = c(
      "AI06 status",
      "Selected main effects",
      "Selected interactions",
      "Decision authority"
    ),
    value = c(
      "READY FOR AI07",
      nrow(selected),
      if (
        nzchar(final_interaction_path)
      ) {
        nrow(interactions)
      } else {
        0
      },
      "Scientist"
    ),
    stringsAsFactors = FALSE
  )

  utils::write.csv(
    decision,
    file.path(
      out_dir,
      "Tables",
      "ai06_decision_summary.csv"
    ),
    row.names = FALSE
  )

  list(
    status = "READY FOR AI07",
    specification = selected,
    specification_path = final_path,
    interaction_path =
      final_interaction_path
  )
}
