# ============================================================
# AI Integration - AI05 Consensus
#
# Combines:
#   AI02 XGBoost
#   AI03 SHAP
#   AI04 SGNN V3
#
# Important:
#   XGBoost and SHAP are one evidence family because SHAP
#   explains the AI02 XGBoost models.
#
#   Only SGNN ROBUST is positive SGNN support.
#
#   AI05 prioritizes candidates. It never retains covariates.
# ============================================================


.ai5_slug <- function(x) {

  x <- trimws(as.character(x))
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)

  if (!nzchar(x)) {
    x <- "project"
  }

  x
}


.ai5_unique_run_dir <- function(root) {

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


.ai5_latest_run_with_file <- function(
    root,
    relative_file) {

  if (!dir.exists(root)) {
    stop(
      "Required AI stage directory was not found: ",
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
      relative_file
    )

    if (file.exists(path)) {

      return(
        list(
          run_dir = run_dir,
          path = path
        )
      )
    }
  }

  stop(
    paste(
      "No completed run containing",
      relative_file,
      "was found under",
      root
    )
  )
}


.ai5_latest_ai04_full <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .ai5_slug(project_name),
    "ai_integration",
    "04_SGNN"
  )

  if (!dir.exists(root)) {
    stop(
      "AI04 directory was not found: ",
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

    consensus_path <- file.path(
      run_dir,
      "Tables",
      "sgnn_v3_consensus_evidence.csv"
    )

    lineage_path <- file.path(
      run_dir,
      "Tables",
      "ai04_lineage.csv"
    )

    if (
      !file.exists(consensus_path) ||
      !file.exists(lineage_path)
    ) {
      next
    }

    lineage <- utils::read.csv(
      lineage_path,
      stringsAsFactors = FALSE
    )

    run_mode <- lineage$value[
      lineage$item == "Run mode"
    ]

    if (
      length(run_mode) &&
      identical(
        tolower(as.character(run_mode[1])),
        "full"
      )
    ) {

      return(
        list(
          run_dir = run_dir,
          consensus_path = consensus_path
        )
      )
    }
  }

  stop(
    paste(
      "No completed full-mode AI04 SGNN run was found.",
      "Smoke evidence cannot be used for scientific AI05 consensus."
    )
  )
}


.ai5_tree_evidence <- function(
    xgb_rank,
    shap_rank) {

  if (
    is.finite(xgb_rank) &&
    is.finite(shap_rank) &&
    xgb_rank <= 5 &&
    shap_rank <= 5
  ) {
    return("STRONG")
  }

  if (
    (is.finite(xgb_rank) && xgb_rank <= 5) ||
    (is.finite(shap_rank) && shap_rank <= 5)
  ) {
    return("MODERATE")
  }

  if (
    is.finite(xgb_rank) &&
    is.finite(shap_rank) &&
    xgb_rank <= 10 &&
    shap_rank <= 10
  ) {
    return("MODERATE")
  }

  "WEAK"
}


.ai5_consensus_class <- function(
    tree_evidence,
    sgnn_class) {

  sgnn_class <- toupper(
    trimws(
      as.character(sgnn_class)
    )
  )

  if (
    identical(sgnn_class, "ROBUST") &&
    tree_evidence %in%
      c("STRONG", "MODERATE")
  ) {
    return("HIGH_PRIORITY")
  }

  if (
    identical(sgnn_class, "ROBUST")
  ) {
    return("REVIEW")
  }

  if (
    identical(tree_evidence, "STRONG")
  ) {
    return("REVIEW")
  }

  if (
    identical(sgnn_class, "UNCERTAIN") &&
    tree_evidence %in%
      c("STRONG", "MODERATE")
  ) {
    return("REVIEW")
  }

  "LOW_PRIORITY"
}


.ai5_manifest <- function(run_dir) {

  files <- list.files(
    run_dir,
    recursive = TRUE,
    full.names = TRUE
  )

  files <- files[
    file.info(files)$isdir %in% FALSE
  ]

  files <- files[
    basename(files) != "output_manifest.csv"
  ]

  data.frame(
    relative_path =
      substring(
        files,
        nchar(run_dir) + 2L
      ),
    bytes =
      as.numeric(
        file.info(files)$size
      ),
    md5 =
      unname(
        tools::md5sum(files)
      ),
    stringsAsFactors = FALSE
  )
}


.ai5_run <- function(
    app_root,
    project_name) {

  project_slug <- .ai5_slug(
    project_name
  )

  ai_root <- file.path(
    app_root,
    "projects",
    project_slug,
    "ai_integration"
  )

  ai02 <- .ai5_latest_run_with_file(
    file.path(
      ai_root,
      "02_XGBoost"
    ),
    file.path(
      "Tables",
      "ai02_source_covariate_importance.csv"
    )
  )

  ai03 <- .ai5_latest_run_with_file(
    file.path(
      ai_root,
      "03_SHAP"
    ),
    file.path(
      "Tables",
      "ai03_source_covariate_shap_importance.csv"
    )
  )

  ai04 <- .ai5_latest_ai04_full(
    app_root,
    project_name
  )

  xgb <- utils::read.csv(
    ai02$path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  shap <- utils::read.csv(
    ai03$path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  relationship_path <- file.path(
    ai03$run_dir,
    "Tables",
    "ai03_relationship_suggestions.csv"
  )

  relationships <-
    if (file.exists(
      relationship_path
    )) {
      utils::read.csv(
        relationship_path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    } else {
      data.frame()
    }

  sgnn <- utils::read.csv(
    ai04$consensus_path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )


  # ----------------------------------------------------------
  # Main effects
  # ----------------------------------------------------------

  xgb_main <- xgb[
    ,
    c(
      "target",
      "source_covariate",
      "importance",
      "rank"
    ),
    drop = FALSE
  ]

  names(xgb_main) <- c(
    "TARGET",
    "SOURCE_COVARIATE",
    "XGB_IMPORTANCE",
    "XGB_RANK"
  )


  shap_main <- shap[
    ,
    c(
      "target",
      "source_covariate",
      "mean_abs_shap",
      "rank"
    ),
    drop = FALSE
  ]

  names(shap_main) <- c(
    "TARGET",
    "SOURCE_COVARIATE",
    "SHAP_MEAN_ABS",
    "SHAP_RANK"
  )


  main <- merge(
    xgb_main,
    shap_main,
    by = c(
      "TARGET",
      "SOURCE_COVARIATE"
    ),
    all = TRUE,
    sort = FALSE
  )


  sgnn_main <- sgnn[
    toupper(
      as.character(
        sgnn$FEATURE_TYPE
      )
    ) == "MAIN",
    ,
    drop = FALSE
  ]


  sgnn_main2 <- data.frame(
    TARGET =
      as.character(
        sgnn_main$TARGET
      ),
    SOURCE_COVARIATE =
      as.character(
        sgnn_main$SOURCE_FEATURE
      ),
    SGNN_FEATURE =
      as.character(
        sgnn_main$FEATURE
      ),
    SGNN_RANK =
      suppressWarnings(
        as.numeric(
          sgnn_main$RANK
        )
      ),
    SGNN_SCORE =
      suppressWarnings(
        as.numeric(
          sgnn_main$SCORE
        )
      ),
    SGNN_STABILITY =
      suppressWarnings(
        as.numeric(
          sgnn_main$STABILITY
        )
      ),
    SGNN_SUPPORT =
      as.character(
        sgnn_main$SUPPORT
      ),
    SGNN_EVIDENCE_CLASS =
      as.character(
        sgnn_main$EVIDENCE_CLASS
      ),
    stringsAsFactors = FALSE
  )


  main <- merge(
    main,
    sgnn_main2,
    by = c(
      "TARGET",
      "SOURCE_COVARIATE"
    ),
    all = TRUE,
    sort = FALSE
  )


  if (nrow(relationships)) {

    rel <- relationships[
      ,
      c(
        "target",
        "feature",
        "suggested_threshold",
        "suggested_relationship",
        "possible_PopPK_form"
      ),
      drop = FALSE
    ]

    names(rel) <- c(
      "TARGET",
      "SOURCE_COVARIATE",
      "SHAP_THRESHOLD",
      "SHAP_RELATIONSHIP",
      "SHAP_POPPK_FORM"
    )

    main <- merge(
      main,
      rel,
      by = c(
        "TARGET",
        "SOURCE_COVARIATE"
      ),
      all.x = TRUE,
      sort = FALSE
    )
  } else {

    main$SHAP_THRESHOLD <- NA_real_
    main$SHAP_RELATIONSHIP <- ""
    main$SHAP_POPPK_FORM <- ""
  }


  main$TREE_EVIDENCE <-
    mapply(
      .ai5_tree_evidence,
      xgb_rank =
        suppressWarnings(
          as.numeric(
            main$XGB_RANK
          )
        ),
      shap_rank =
        suppressWarnings(
          as.numeric(
            main$SHAP_RANK
          )
        ),
      USE.NAMES = FALSE
    )


  main$CONSENSUS_CLASS <-
    mapply(
      .ai5_consensus_class,
      tree_evidence =
        main$TREE_EVIDENCE,
      sgnn_class =
        main$SGNN_EVIDENCE_CLASS,
      USE.NAMES = FALSE
    )


  main$SCIENTIST_DECISION <- ""
  main$SCIENTIST_RATIONALE <- ""


  priority_order <- c(
    HIGH_PRIORITY = 1,
    REVIEW = 2,
    LOW_PRIORITY = 3
  )

  main$.priority <- unname(
    priority_order[
      main$CONSENSUS_CLASS
    ]
  )

  main <- main[
    order(
      main$TARGET,
      main$.priority,
      main$XGB_RANK,
      main$SHAP_RANK,
      na.last = TRUE
    ),
    ,
    drop = FALSE
  ]

  main$.priority <- NULL

  rownames(main) <- NULL


  # ----------------------------------------------------------
  # Interaction evidence
  # ----------------------------------------------------------

  interaction_path <- file.path(
    ai03$run_dir,
    "Tables",
    "ai03_interaction_rankings.csv"
  )

  encoding_path <- file.path(
    ai02$run_dir,
    "Tables",
    "ai02_feature_encoding_map.csv"
  )

  interaction_consensus <- data.frame()

  if (
    file.exists(interaction_path) &&
    file.exists(encoding_path)
  ) {

    shap_int <- utils::read.csv(
      interaction_path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )

    fmap <- utils::read.csv(
      encoding_path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )

    feature_to_source <- setNames(
      as.character(
        fmap$source_covariate
      ),
      as.character(
        fmap$encoded_feature
      )
    )

    shap_int$PARENT_1_SOURCE <-
      unname(
        feature_to_source[
          as.character(
            shap_int$feature_1
          )
        ]
      )

    shap_int$PARENT_2_SOURCE <-
      unname(
        feature_to_source[
          as.character(
            shap_int$feature_2
          )
        ]
      )

    shap_int <- shap_int[
      !is.na(
        shap_int$PARENT_1_SOURCE
      ) &
      !is.na(
        shap_int$PARENT_2_SOURCE
      ) &
      shap_int$PARENT_1_SOURCE !=
        shap_int$PARENT_2_SOURCE,
      ,
      drop = FALSE
    ]


    shap_int$PAIR <- vapply(
      seq_len(
        nrow(shap_int)
      ),
      function(i) {
        paste(
          sort(
            c(
              shap_int$PARENT_1_SOURCE[i],
              shap_int$PARENT_2_SOURCE[i]
            )
          ),
          collapse = " x "
        )
      },
      character(1)
    )


    shap_int_source <- aggregate(
      mean_abs_interaction_shap ~
        target + PAIR,
      data = shap_int,
      FUN = max
    )


    shap_int_source$SHAP_INTERACTION_RANK <-
      ave(
        -shap_int_source$mean_abs_interaction_shap,
        shap_int_source$target,
        FUN = function(x) {
          rank(
            x,
            ties.method = "min"
          )
        }
      )


    names(shap_int_source)[
      names(shap_int_source) ==
        "target"
    ] <- "TARGET"

    names(shap_int_source)[
      names(shap_int_source) ==
        "mean_abs_interaction_shap"
    ] <- "SHAP_INTERACTION_SCORE"


    sgnn_int <- sgnn[
      toupper(
        as.character(
          sgnn$FEATURE_TYPE
        )
      ) == "INTERACTION",
      ,
      drop = FALSE
    ]


    if (nrow(sgnn_int)) {

      sgnn_int$PAIR <- vapply(
        seq_len(
          nrow(sgnn_int)
        ),
        function(i) {
          paste(
            sort(
              c(
                as.character(
                  sgnn_int$PARENT_1_SOURCE[i]
                ),
                as.character(
                  sgnn_int$PARENT_2_SOURCE[i]
                )
              )
            ),
            collapse = " x "
          )
        },
        character(1)
      )


      sgnn_int2 <- data.frame(
        TARGET =
          as.character(
            sgnn_int$TARGET
          ),
        PAIR =
          sgnn_int$PAIR,
        SGNN_FEATURE =
          as.character(
            sgnn_int$FEATURE
          ),
        SGNN_INTERACTION_RANK =
          suppressWarnings(
            as.numeric(
              sgnn_int$RANK
            )
          ),
        SGNN_INTERACTION_SCORE =
          suppressWarnings(
            as.numeric(
              sgnn_int$SCORE
            )
          ),
        SGNN_STABILITY =
          suppressWarnings(
            as.numeric(
              sgnn_int$STABILITY
            )
          ),
        SGNN_EVIDENCE_CLASS =
          as.character(
            sgnn_int$EVIDENCE_CLASS
          ),
        stringsAsFactors = FALSE
      )


      interaction_consensus <- merge(
        shap_int_source,
        sgnn_int2,
        by = c(
          "TARGET",
          "PAIR"
        ),
        all = TRUE,
        sort = FALSE
      )


      interaction_consensus$CONSENSUS_CLASS <-
        mapply(
          function(
              shap_rank,
              sgnn_class) {

            sgnn_class <- toupper(
              trimws(
                as.character(
                  sgnn_class
                )
              )
            )

            if (
              identical(
                sgnn_class,
                "ROBUST"
              ) &&
              is.finite(shap_rank) &&
              shap_rank <= 10
            ) {
              return(
                "HIGH_PRIORITY"
              )
            }

            if (
              identical(
                sgnn_class,
                "ROBUST"
              ) ||
              (
                is.finite(
                  shap_rank
                ) &&
                shap_rank <= 5
              )
            ) {
              return(
                "REVIEW"
              )
            }

            if (
              identical(
                sgnn_class,
                "UNCERTAIN"
              ) &&
              is.finite(shap_rank) &&
              shap_rank <= 10
            ) {
              return(
                "REVIEW"
              )
            }

            "LOW_PRIORITY"
          },
          shap_rank =
            suppressWarnings(
              as.numeric(
                interaction_consensus$SHAP_INTERACTION_RANK
              )
            ),
          sgnn_class =
            interaction_consensus$SGNN_EVIDENCE_CLASS,
          USE.NAMES = FALSE
        )


      interaction_consensus$SCIENTIST_DECISION <- ""
      interaction_consensus$SCIENTIST_RATIONALE <- ""
    }
  }


  stage_root <- file.path(
    ai_root,
    "05_Consensus"
  )

  run_dir <- .ai5_unique_run_dir(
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


  utils::write.csv(
    main,
    file.path(
      tables_dir,
      "ai05_main_effect_consensus.csv"
    ),
    row.names = FALSE
  )


  if (nrow(
    interaction_consensus
  )) {

    utils::write.csv(
      interaction_consensus,
      file.path(
        tables_dir,
        "ai05_interaction_consensus.csv"
      ),
      row.names = FALSE
    )
  }


  summary <- aggregate(
    SOURCE_COVARIATE ~
      TARGET + CONSENSUS_CLASS,
    data = main,
    FUN = length
  )

  names(summary)[
    names(summary) ==
      "SOURCE_COVARIATE"
  ] <- "N"


  utils::write.csv(
    summary,
    file.path(
      tables_dir,
      "ai05_consensus_summary.csv"
    ),
    row.names = FALSE
  )


  lineage <- data.frame(
    item = c(
      "Project",
      "AI02 source run",
      "AI03 source run",
      "AI04 source run",
      "Tree evidence dependency rule",
      "SGNN positive support rule",
      "Automatic retention"
    ),
    value = c(
      project_name,
      ai02$run_dir,
      ai03$run_dir,
      ai04$run_dir,
      "XGBoost + SHAP treated as one evidence family",
      "EVIDENCE_CLASS == ROBUST only",
      "None"
    ),
    stringsAsFactors = FALSE
  )


  utils::write.csv(
    lineage,
    file.path(
      tables_dir,
      "ai05_lineage.csv"
    ),
    row.names = FALSE
  )


  writeLines(
    c(
      "AI Integration - AI05 Consensus",
      "================================",
      "",
      "AI05 prioritizes evidence for scientist review.",
      "",
      "Important:",
      "- XGBoost and SHAP are one tree-model evidence family.",
      "- SGNN is a separate evidence family.",
      "- Only SGNN ROBUST is positive SGNN support.",
      "- UNCERTAIN remains visible.",
      "- AI05 never automatically retains PopPK covariates."
    ),
    file.path(
      run_dir,
      "README.txt"
    )
  )


  manifest <- .ai5_manifest(
    run_dir
  )

  utils::write.csv(
    manifest,
    file.path(
      run_dir,
      "output_manifest.csv"
    ),
    row.names = FALSE
  )


  list(
    status = "COMPLETE",
    output_dir = run_dir,
    main_consensus = main,
    interaction_consensus =
      interaction_consensus,
    summary = summary,
    ai02_run = ai02$run_dir,
    ai03_run = ai03$run_dir,
    ai04_run = ai04$run_dir
  )
}
