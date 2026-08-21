# ============================================================
# AI Integration - AI07
# Scientist-approved AI-informed nlmixr2 refit
# ============================================================


.ai7_require_backends <- function(app_root) {

  files <- c(
    "classical_stage04_backend.R",
    "classical_stage05_backend.R",
    "classical_stage06_backend.R",
    "classical_stage07_backend.R",
    "comparison_scm_backend.R"
  )

  for (file in files) {

    source(
      file.path(
        app_root,
        "R",
        file
      ),
      local = .GlobalEnv
    )
  }

  invisible(TRUE)
}



# Compatibility helper required by Classical Stage 07 dependencies.
# Uses the same project-slug convention as AI07.
if (!exists(".cp_slug", mode = "function", inherits = TRUE)) {
  .cp_slug <- function(x) {

    x <- trimws(as.character(x))
    x <- gsub("[^A-Za-z0-9_-]+", "_", x)
    x <- gsub("_+", "_", x)
    x <- gsub("^_|_$", "", x)

    if (!nzchar(x)) {
      x <- "project"
    }

    x
  }
}


.ai7_slug <- function(x) {

  x <- trimws(as.character(x))
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)

  if (!nzchar(x)) {
    x <- "project"
  }

  x
}


.ai7_latest_ai06 <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .ai7_slug(project_name),
    "ai_integration",
    "06_AI_Model_Specification"
  )

  if (!dir.exists(root)) {
    stop(
      "AI06 directory was not found: ",
      root
    )
  }

  runs <- sort(
    list.dirs(
      root,
      recursive = FALSE,
      full.names = TRUE
    ),
    decreasing = TRUE
  )

  for (run_dir in runs) {

    path <- file.path(
      run_dir,
      "Tables",
      "ai06_final_specification.csv"
    )

    if (file.exists(path)) {

      return(
        list(
          run_dir = run_dir,
          specification_path = path,
          interaction_path = file.path(
            run_dir,
            "Tables",
            "ai06_final_interactions.csv"
          )
        )
      )
    }
  }

  stop(
    "No finalized AI06 specification was found."
  )
}


.ai7_unique_run_dir <- function(root) {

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


.ai7_model_column <- function(
    parameter,
    covariate,
    index) {

  paste0(
    "AI7_",
    toupper(parameter),
    "_",
    toupper(
      gsub(
        "[^A-Za-z0-9]+",
        "_",
        covariate
      )
    ),
    "_",
    index
  )
}


.ai7_subject_values <- function(
    data,
    covariate) {

  if (!covariate %in% names(data)) {
    stop(
      "AI07 source covariate missing: ",
      covariate
    )
  }

  ids <- unique(
    as.character(
      data$ID
    )
  )

  values <- vapply(
    ids,
    function(id) {

      x <- data[
        as.character(data$ID) == id,
        covariate
      ]

      observed <- unique(
        x[
          !is.na(x)
        ]
      )

      if (length(observed) != 1L) {
        stop(
          paste(
            "AI07 requires one time-invariant value for",
            covariate,
            "in subject",
            id
          )
        )
      }

      observed[[1]]
    },
    FUN.VALUE =
      if (
        is.numeric(data[[covariate]])
      ) {
        numeric(1)
      } else {
        character(1)
      }
  )

  values
}


.ai7_apply_transform <- function(
    data,
    row,
    index) {

  covariate <- as.character(
    row$SOURCE_COVARIATE
  )

  parameter <- tolower(
    as.character(
      row$PARAMETER
    )
  )

  form <- toupper(
    trimws(
      as.character(
        row$SELECTED_FORM
      )
    )
  )

  column <- .ai7_model_column(
    parameter,
    covariate,
    index
  )

  x <- data[[covariate]]

  reference_used <- NA_real_
  scale_used <- NA_real_
  threshold_used <- NA_real_
  level_used <- ""

  if (
    form %in%
      c(
        "POWER_MEDIAN",
        "POWER_CUSTOM",
        "CENTERED_10_MEDIAN",
        "CENTERED_CUSTOM",
        "THRESHOLD"
      )
  ) {

    x_numeric <- suppressWarnings(
      as.numeric(x)
    )

    if (any(
      !is.finite(x_numeric)
    )) {
      stop(
        "Non-finite numeric values for AI07 covariate ",
        covariate
      )
    }
  }

  if (identical(
    form,
    "POWER_MEDIAN"
  )) {

    reference_used <- stats::median(
      .ai7_subject_values(
        data,
        covariate
      )
    )

    if (
      reference_used <= 0 ||
      any(x_numeric <= 0)
    ) {
      stop(
        "POWER_MEDIAN requires positive values for ",
        covariate
      )
    }

    data[[column]] <-
      log(
        x_numeric /
          reference_used
      )
  }


  if (identical(
    form,
    "POWER_CUSTOM"
  )) {

    reference_used <- suppressWarnings(
      as.numeric(
        row$REFERENCE_VALUE
      )
    )

    if (
      !is.finite(reference_used) ||
      reference_used <= 0 ||
      any(x_numeric <= 0)
    ) {
      stop(
        "Invalid POWER_CUSTOM specification for ",
        covariate
      )
    }

    data[[column]] <-
      log(
        x_numeric /
          reference_used
      )
  }


  if (identical(
    form,
    "CENTERED_10_MEDIAN"
  )) {

    reference_used <- stats::median(
      .ai7_subject_values(
        data,
        covariate
      )
    )

    scale_used <- 10

    data[[column]] <-
      (
        x_numeric -
          reference_used
      ) / scale_used
  }


  if (identical(
    form,
    "CENTERED_CUSTOM"
  )) {

    reference_used <- suppressWarnings(
      as.numeric(
        row$REFERENCE_VALUE
      )
    )

    scale_used <- suppressWarnings(
      as.numeric(
        row$SCALE_VALUE
      )
    )

    if (
      !is.finite(reference_used) ||
      !is.finite(scale_used) ||
      scale_used <= 0
    ) {
      stop(
        "Invalid CENTERED_CUSTOM specification for ",
        covariate
      )
    }

    data[[column]] <-
      (
        x_numeric -
          reference_used
      ) / scale_used
  }


  if (identical(
    form,
    "THRESHOLD"
  )) {

    threshold_used <- suppressWarnings(
      as.numeric(
        row$SELECTED_THRESHOLD
      )
    )

    if (!is.finite(
      threshold_used
    )) {
      stop(
        "Invalid threshold for ",
        covariate
      )
    }

    data[[column]] <-
      as.numeric(
        x_numeric >
          threshold_used
      )
  }


  if (identical(
    form,
    "BINARY_LEVEL"
  )) {

    level_used <- trimws(
      as.character(
        row$SELECTED_LEVEL
      )
    )

    if (!nzchar(level_used)) {
      stop(
        "BINARY_LEVEL requires SELECTED_LEVEL for ",
        covariate
      )
    }

    data[[column]] <-
      as.numeric(
        as.character(x) ==
          level_used
      )

    if (
      length(
        unique(
          data[[column]]
        )
      ) < 2L
    ) {
      stop(
        paste(
          "BINARY_LEVEL produced no contrast for",
          covariate,
          "level",
          level_used
        )
      )
    }
  }


  if (!column %in% names(data)) {
    stop(
      "Unsupported AI07 selected form: ",
      form
    )
  }


  if (
    any(
      !is.finite(
        data[[column]]
      )
    )
  ) {
    stop(
      "AI07 transform produced non-finite values for ",
      covariate
    )
  }


  selected <- data.frame(
    candidate_id = paste0(
      "AI07_",
      index
    ),
    parameter = parameter,
    covariate = covariate,
    source_covariate = covariate,
    selected_form = form,
    covariate_model_column = column,
    reference_value = reference_used,
    scale_value = scale_used,
    threshold_value = threshold_used,
    level_value = level_used,
    stringsAsFactors = FALSE
  )


  list(
    data = data,
    selected = selected
  )
}


.ai7_prepare_selected <- function(
    prepared,
    specification) {

  data <- prepared$data

  selected_rows <- vector(
    "list",
    nrow(specification)
  )

  for (i in seq_len(
    nrow(specification)
  )) {

    result <- .ai7_apply_transform(
      data,
      specification[
        i,
        ,
        drop = FALSE
      ],
      i
    )

    data <- result$data
    selected_rows[[i]] <-
      result$selected
  }

  list(
    data = data,
    selected = do.call(
      rbind,
      selected_rows
    )
  )
}


.ai7_theta_table <- function(
    fit,
    selected) {

  fixed <- nlmixr2est::fixef(
    fit
  )

  values <- as.numeric(
    fixed
  )

  names(values) <- names(
    fixed
  )

  data.frame(
    parameter =
      selected$parameter,
    covariate =
      selected$covariate,
    selected_form =
      selected$selected_form,
    theta_name =
      selected$theta_name,
    estimate =
      unname(
        values[
          selected$theta_name
        ]
      ),
    stringsAsFactors = FALSE
  )
}



# ============================================================
# AI07 one-model-at-a-time campaign
#
# A campaign is anchored to one finalized AI06 run.
# Initialization writes the model plan and persistent run
# summary only. No nlmixr2 fitting occurs here.
# ============================================================


.ai7_build_model_plan <- function(specification) {

  if (
    is.null(specification) ||
    !nrow(specification)
  ) {

    stop(
      "AI07 requires at least one finalized AI06 covariate."
    )
  }


  required <- c(
    "PARAMETER",
    "SOURCE_COVARIATE",
    "SELECTED_FORM"
  )


  missing <- setdiff(
    required,
    names(specification)
  )


  if (length(missing)) {

    stop(
      paste(
        "AI06 specification is missing:",
        paste(
          missing,
          collapse = ", "
        )
      )
    )
  }


  # ----------------------------------------------------------
  # Included AI06 relationships only
  # ----------------------------------------------------------

  if (
    "INCLUDE" %in%
      names(specification)
  ) {

    include_value <-
      tolower(
        trimws(
          as.character(
            specification$INCLUDE
          )
        )
      )


    specification <-
      specification[
        include_value %in%
          c(
            "true",
            "t",
            "1",
            "yes",
            "y"
          ),
        ,
        drop = FALSE
      ]
  }


  if (!nrow(specification)) {

    stop(
      "AI06 contains no included covariates for AI07."
    )
  }


  # ----------------------------------------------------------
  # Scientist-defined queue order
  # ----------------------------------------------------------

  if (
    "NLME_QUEUE_ORDER" %in%
      names(specification)
  ) {

    specification$.QUEUE_ORDER <-
      suppressWarnings(
        as.integer(
          specification$NLME_QUEUE_ORDER
        )
      )


    specification <-
      specification[
        order(
          specification$.QUEUE_ORDER,
          na.last = TRUE
        ),
        ,
        drop = FALSE
      ]

  } else {

    specification$.QUEUE_ORDER <-
      seq_len(
        nrow(specification)
      )
  }


  rownames(specification) <- NULL


  covariate <-
    as.character(
      specification$SOURCE_COVARIATE
    )


  parameter <-
    toupper(
      as.character(
        specification$PARAMETER
      )
    )


  form <-
    as.character(
      specification$SELECTED_FORM
    )


  n <- nrow(specification)


  effect_label <- function(i) {

    paste0(
      covariate[i],
      " -> ",
      parameter[i]
    )
  }


  combination_label <- function(index) {

    paste(
      vapply(
        index,
        effect_label,
        character(1)
      ),
      collapse = " + "
    )
  }


  combination_forms <- function(index) {

    paste(
      form[index],
      collapse = " + "
    )
  }


  combination_key <- function(index) {

    paste(
      sort(
        as.integer(index)
      ),
      collapse = ","
    )
  }


  make_row <- function(
      model_id,
      model_type,
      parent_model,
      index,
      added_index = NA_integer_) {

    data.frame(

      MODEL_ID =
        model_id,

      MODEL_TYPE =
        model_type,

      PARENT_MODEL =
        parent_model,

      EFFECT_COUNT =
        length(index),

      SPEC_ROWS =
        combination_key(
          index
        ),

      COVARIATES =
        combination_label(
          index
        ),

      ADDED_EFFECT =
        if (
          length(added_index) &&
          is.finite(added_index)
        ) {

          effect_label(
            added_index
          )

        } else {

          ""
        },

      MODEL_FORMS =
        combination_forms(
          index
        ),

      stringsAsFactors = FALSE
    )
  }


  rows <- list()


  rows[[1]] <-
    data.frame(

      MODEL_ID =
        "M0",

      MODEL_TYPE =
        "BASE",

      PARENT_MODEL =
        "",

      EFFECT_COUNT =
        0L,

      SPEC_ROWS =
        "",

      COVARIATES =
        "Base model",

      ADDED_EFFECT =
        "",

      MODEL_FORMS =
        "",

      stringsAsFactors = FALSE
    )


  model_lookup <-
    character()


  model_counter <- 1L


  # ==========================================================
  # 1. SINGLE-EFFECT MODELS
  # ==========================================================

  for (i in seq_len(n)) {

    model_id <-
      paste0(
        "M",
        model_counter
      )


    rows[[
      length(rows) + 1L
    ]] <-
      make_row(
        model_id =
          model_id,
        model_type =
          "SINGLE",
        parent_model =
          "M0",
        index =
          i,
        added_index =
          i
      )


    model_lookup[
      combination_key(i)
    ] <-
      model_id


    model_counter <-
      model_counter + 1L
  }


  # ==========================================================
  # 2. ORIGINAL SCIENTIST-ORDERED CUMULATIVE PATH
  #
  # Preserve existing model IDs and campaign compatibility.
  # ==========================================================

  if (n >= 2L) {

    for (k in 2:n) {

      index <-
        seq_len(k)


      parent_index <-
        seq_len(
          k - 1L
        )


      parent_id <-
        unname(
          model_lookup[
            combination_key(
              parent_index
            )
          ]
        )


      model_id <-
        paste0(
          "M",
          model_counter
        )


      rows[[
        length(rows) + 1L
      ]] <-
        make_row(
          model_id =
            model_id,
          model_type =
            "CUMULATIVE",
          parent_model =
            parent_id,
          index =
            index,
          added_index =
            k
        )


      model_lookup[
        combination_key(
          index
        )
      ] <-
        model_id


      model_counter <-
        model_counter + 1L
    }
  }


  # ==========================================================
  # 3. ADDITIONAL COMBINATIONS
  #
  # Enumerate all remaining non-empty subsets.
  #
  # Parent rule:
  #   remove the highest AI06 queue-order member.
  #
  # This produces a deterministic nested comparison while
  # preserving scientist-defined ordering.
  # ==========================================================

  if (n >= 2L) {

    for (
      subset_size in 2:n
    ) {

      combinations <-
        utils::combn(
          seq_len(n),
          subset_size,
          simplify = FALSE
        )


      for (
        index in combinations
      ) {

        key <-
          combination_key(
            index
          )


        # Already represented by the cumulative path.

        if (
          key %in%
            names(
              model_lookup
            )
        ) {

          next
        }


        parent_index <-
          index[
            -length(index)
          ]


        added_index <-
          index[
            length(index)
          ]


        parent_key <-
          combination_key(
            parent_index
          )


        if (
          !parent_key %in%
            names(
              model_lookup
            )
        ) {

          stop(
            paste(
              "AI07 could not resolve nested parent for",
              key
            )
          )
        }


        parent_id <-
          unname(
            model_lookup[
              parent_key
            ]
          )


        model_id <-
          paste0(
            "M",
            model_counter
          )


        rows[[
          length(rows) + 1L
        ]] <-
          make_row(
            model_id =
              model_id,
            model_type =
              "COMBINATION",
            parent_model =
              parent_id,
            index =
              index,
            added_index =
              added_index
          )


        model_lookup[
          key
        ] <-
          model_id


        model_counter <-
          model_counter + 1L
      }
    }
  }


  plan <-
    do.call(
      rbind,
      rows
    )


  rownames(plan) <- NULL

  plan
}


.ai7_campaign_root <- function(
    app_root,
    project_name,
    ai06_run_dir) {

  source_run <-
    basename(
      normalizePath(
        ai06_run_dir,
        winslash = "/",
        mustWork = TRUE
      )
    )


  root <-
    file.path(
      app_root,
      "projects",
      .ai7_slug(
        project_name
      ),
      "ai_integration",
      "07_AI_NLME_Refit",
      paste0(
        "campaign_",
        source_run
      )
    )


  root
}


.ai7_initialize_campaign <- function(
    app_root,
    project_name) {

  # ----------------------------------------------------------
  # Existing finalized AI06 contract
  # ----------------------------------------------------------

  ai06 <-
    .ai7_latest_ai06(
      app_root,
      project_name
    )


  specification <-
    utils::read.csv(
      ai06$specification_path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )


  if (
    is.null(specification) ||
    !nrow(specification)
  ) {

    stop(
      "Finalized AI06 specification is empty."
    )
  }


  plan <-
    .ai7_build_model_plan(
      specification
    )


  campaign_root <-
    .ai7_campaign_root(
      app_root =
        app_root,
      project_name =
        project_name,
      ai06_run_dir =
        ai06$run_dir
    )


  tables_dir <-
    file.path(
      campaign_root,
      "Tables"
    )


  dir.create(
    tables_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  # ----------------------------------------------------------
  # Preserve the exact AI06 specification used to create
  # this campaign.
  # ----------------------------------------------------------

  source_spec_path <-
    file.path(
      tables_dir,
      "ai07_source_ai06_specification.csv"
    )


  utils::write.csv(
    specification,
    source_spec_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Persist model plan
  # ----------------------------------------------------------

  plan_path <-
    file.path(
      tables_dir,
      "ai07_model_plan.csv"
    )


  utils::write.csv(
    plan,
    plan_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Persistent model-run summary
  #
  # Positive DELTA_OBJF means the candidate has a lower
  # objective function than its defined parent.
  # ----------------------------------------------------------

  summary_path <-
    file.path(
      tables_dir,
      "ai07_model_run_summary.csv"
    )


  # ----------------------------------------------------------
  # Build fresh summary template from the current model plan.
  #
  # If the campaign already exists, completed model results
  # are merged back by MODEL_ID so initialization never erases
  # prior work.
  # ----------------------------------------------------------

  summary_template <-
    plan


  summary_template$STATUS <-
    ifelse(
      summary_template$MODEL_ID == "M0",
      "BASE NOT FIT",
      "WAITING"
    )


  summary_template$OBJF <- NA_real_
  summary_template$DELTA_OBJF <- NA_real_
  summary_template$DELTA_DF <- NA_integer_
  summary_template$LRT_P_VALUE <- NA_real_

  summary_template$AIC <- NA_real_
  summary_template$DELTA_AIC <- NA_real_

  summary_template$BIC <- NA_real_
  summary_template$DELTA_BIC <- NA_real_

  summary_template$LOGLIK <- NA_real_

  summary_template$GOF_STATUS <- ""
  summary_template$RUN_DIR <- ""
  summary_template$COMPLETED_AT <- ""
  summary_template$ERROR_MESSAGE <- ""


  if (
    file.exists(
      summary_path
    )
  ) {

    old_summary <-
      tryCatch(
        utils::read.csv(
          summary_path,
          stringsAsFactors = FALSE,
          check.names = FALSE
        ),
        error =
          function(e) NULL
      )


    if (
      !is.null(old_summary) &&
      nrow(old_summary) &&
      "MODEL_ID" %in%
        names(old_summary)
    ) {

      # Preserve any additional historical columns.

      extra_columns <-
        setdiff(
          names(old_summary),
          names(summary_template)
        )


      for (
        nm in extra_columns
      ) {

        if (
          is.numeric(
            old_summary[[nm]]
          )
        ) {

          summary_template[[nm]] <-
            rep(
              NA_real_,
              nrow(summary_template)
            )

        } else {

          summary_template[[nm]] <-
            rep(
              "",
              nrow(summary_template)
            )
        }
      }


      match_old <-
        match(
          summary_template$MODEL_ID,
          old_summary$MODEL_ID
        )


      common_columns <-
        intersect(
          names(summary_template),
          names(old_summary)
        )


      for (
        nm in common_columns
      ) {

        keep <-
          which(
            !is.na(
              match_old
            )
          )


        if (length(keep)) {

          summary_template[
            keep,
            nm
          ] <-
            old_summary[
              match_old[keep],
              nm
            ]
        }
      }
    }
  }


  summary <-
    summary_template


  utils::write.csv(
    summary,
    summary_path,
    row.names = FALSE
  )


  lineage <-
    data.frame(

      item =
        c(
          "Project",
          "Source AI06 run",
          "Source AI06 specification",
          "Campaign",
          "Model execution",
          "VPC execution",
          "Decision authority"
        ),

      value =
        c(
          project_name,
          ai06$run_dir,
          ai06$specification_path,
          campaign_root,
          "One model at a time",
          "Optional - not automatic",
          "Scientist"
        ),

      stringsAsFactors = FALSE
    )


  utils::write.csv(
    lineage,
    file.path(
      tables_dir,
      "ai07_campaign_lineage.csv"
    ),
    row.names = FALSE
  )


  list(

    status =
      "AI07 CAMPAIGN READY",

    campaign_root =
      campaign_root,

    tables_dir =
      tables_dir,

    plan_path =
      plan_path,

    summary_path =
      summary_path,

    source_specification_path =
      source_spec_path,

    plan =
      plan,

    summary =
      summary
  )
}



# ============================================================
# AI07 one-model-at-a-time NLME execution
#
# Positive improvement convention:
#
#   DELTA_OBJF = parent OBJF - candidate OBJF
#   DELTA_AIC  = parent AIC  - candidate AIC
#   DELTA_BIC  = parent BIC  - candidate BIC
#
# Therefore:
#
#   positive value = candidate improved the metric
#
# VPC is intentionally NOT executed here.
# ============================================================


.ai7_order_specification <- function(specification) {

  if (
    "NLME_QUEUE_ORDER" %in%
      names(specification)
  ) {

    specification$.QUEUE_ORDER <-
      suppressWarnings(
        as.integer(
          specification$NLME_QUEUE_ORDER
        )
      )


    specification <-
      specification[
        order(
          specification$.QUEUE_ORDER,
          na.last = TRUE
        ),
        ,
        drop = FALSE
      ]
  }


  rownames(specification) <- NULL

  specification
}


.ai7_parse_spec_rows <- function(x) {

  x <-
    trimws(
      as.character(x)
    )


  if (!nzchar(x)) {
    return(integer())
  }


  out <-
    suppressWarnings(
      as.integer(
        trimws(
          strsplit(
            x,
            ",",
            fixed = TRUE
          )[[1]]
        )
      )
    )


  out <-
    out[
      is.finite(out)
    ]


  unique(out)
}


.ai7_gof_status_from_file <- function(path) {

  if (!file.exists(path)) {
    return("GENERATED")
  }


  tab <-
    tryCatch(
      utils::read.csv(
        path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      ),
      error =
        function(e) NULL
    )


  if (
    is.null(tab) ||
    !nrow(tab)
  ) {

    return("GENERATED")
  }


  status_columns <-
    grep(
      "status",
      names(tab),
      ignore.case = TRUE,
      value = TRUE
    )


  if (!length(status_columns)) {
    return("GENERATED")
  }


  values <-
    unlist(
      lapply(
        status_columns,
        function(nm) {
          as.character(
            tab[[nm]]
          )
        }
      ),
      use.names = FALSE
    )


  values <-
    toupper(
      trimws(
        values
      )
    )


  values <-
    values[
      !is.na(values) &
      nzchar(values)
    ]


  if (!length(values)) {
    return("GENERATED")
  }


  if (
    any(
      grepl(
        "FAIL|ERROR",
        values
      )
    )
  ) {

    return("FAIL")
  }


  if (
    any(
      grepl(
        "REVIEW|WARN",
        values
      )
    )
  ) {

    return("REVIEW")
  }


  if (
    any(
      grepl(
        "PASS",
        values
      )
    )
  ) {

    return("PASS")
  }


  paste(
    unique(values),
    collapse = " / "
  )
}


.ai7_update_campaign_summary <- function(
    summary,
    model_id,
    values) {

  i <-
    match(
      model_id,
      summary$MODEL_ID
    )


  if (is.na(i)) {

    stop(
      "AI07 summary does not contain model ",
      model_id
    )
  }


  for (nm in names(values)) {

    if (!nm %in% names(summary)) {

      if (
        is.numeric(
          values[[nm]]
        )
      ) {

        summary[[nm]] <-
          rep(
            NA_real_,
            nrow(summary)
          )

      } else {

        summary[[nm]] <-
          rep(
            "",
            nrow(summary)
          )
      }
    }


    summary[[nm]][i] <-
      values[[nm]]
  }


  summary
}


.ai7_run_campaign_model <- function(
    app_root,
    project_name,
    model_id) {

  # ----------------------------------------------------------
  # Validated reusable backends
  # ----------------------------------------------------------

  .ai7_require_backends(
    app_root
  )


  .cp7_require_packages()


  # ----------------------------------------------------------
  # Resolve / preserve campaign
  # ----------------------------------------------------------

  campaign <-
    .ai7_initialize_campaign(
      app_root =
        app_root,
      project_name =
        project_name
    )


  campaign_root <-
    campaign$campaign_root


  plan <-
    utils::read.csv(
      campaign$plan_path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )


  summary <-
    utils::read.csv(
      campaign$summary_path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )


  specification <-
    utils::read.csv(
      campaign$source_specification_path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )


  specification <-
    .ai7_order_specification(
      specification
    )


  model_id <-
    trimws(
      as.character(
        model_id
      )
    )


  if (
    !nzchar(model_id) ||
    !model_id %in%
      plan$MODEL_ID
  ) {

    stop(
      "Unknown AI07 campaign model: ",
      model_id
    )
  }


  # M0 is automatically created as the common reference.
  if (identical(model_id, "M0")) {

    stop(
      "M0 is managed automatically. Run a candidate model."
    )
  }


  model_row <-
    plan[
      plan$MODEL_ID == model_id,
      ,
      drop = FALSE
    ]


  # ----------------------------------------------------------
  # Campaign directories
  # ----------------------------------------------------------

  fits_dir <-
    file.path(
      campaign_root,
      "Fits"
    )


  models_dir <-
    file.path(
      campaign_root,
      "Models"
    )


  runs_dir <-
    file.path(
      campaign_root,
      "Model_Runs"
    )


  invisible(
    lapply(
      c(
        fits_dir,
        models_dir,
        runs_dir
      ),
      dir.create,
      recursive = TRUE,
      showWarnings = FALSE
    )
  )


  model_run_dir <-
    file.path(
      runs_dir,
      model_id
    )


  tables_dir <-
    file.path(
      model_run_dir,
      "Tables"
    )


  figures_dir <-
    file.path(
      model_run_dir,
      "Figures"
    )


  data_dir <-
    file.path(
      model_run_dir,
      "Data"
    )


  invisible(
    lapply(
      c(
        model_run_dir,
        tables_dir,
        figures_dir,
        data_dir
      ),
      dir.create,
      recursive = TRUE,
      showWarnings = FALSE
    )
  )


  # ----------------------------------------------------------
  # Stage 07-compatible source data and parameters
  # ----------------------------------------------------------

  prepared <-
    .cp7_prepare_stage07(
      app_root,
      project_name
    )


  parameters <-
    .cp7_extract_parameters(
      prepared$stage02$fit
    )


  # ==========================================================
  # COMMON M0 BASE REFERENCE
  #
  # Fit once, then reuse for all single-effect models.
  # ==========================================================

  base_fit_path <-
    file.path(
      fits_dir,
      "M0_fit.rds"
    )


  if (
    file.exists(
      base_fit_path
    )
  ) {

    base_fit <-
      tryCatch(
        readRDS(
          base_fit_path
        ),
        error =
          function(e) NULL
      )


    if (
      is.null(base_fit) ||
      !inherits(
        base_fit,
        "nlmixr2FitCore"
      )
    ) {

      base_fit <- NULL
    }

  } else {

    base_fit <- NULL
  }


  if (is.null(base_fit)) {

    base_repeat <-
      .cp7_fit_base(
        prepared,
        parameters
      )


    base_fit <-
      base_repeat$fit


    saveRDS(
      base_fit,
      base_fit_path
    )


    base_objf <-
      .cp7_safe_metric(
        base_fit,
        "objf"
      )


    base_aic <-
      .cp7_safe_metric(
        base_fit,
        "AIC"
      )


    base_bic <-
      .cp7_safe_metric(
        base_fit,
        "BIC"
      )


    base_loglik <-
      .cp7_safe_metric(
        base_fit,
        "logLik"
      )


    summary <-
      .ai7_update_campaign_summary(
        summary,
        "M0",
        list(
          STATUS =
            "COMPLETE",
          OBJF =
            base_objf,
          AIC =
            base_aic,
          BIC =
            base_bic,
          LOGLIK =
            base_loglik,
          GOF_STATUS =
            "REFERENCE",
          RUN_DIR =
            fits_dir,
          COMPLETED_AT =
            format(
              Sys.time(),
              "%Y-%m-%d %H:%M:%S %Z"
            )
        )
      )


    utils::write.csv(
      summary,
      campaign$summary_path,
      row.names = FALSE
    )
  }


  # ----------------------------------------------------------
  # Resolve parent fit
  # ----------------------------------------------------------

  parent_id <-
    trimws(
      as.character(
        model_row$PARENT_MODEL[1]
      )
    )


  if (
    !nzchar(parent_id)
  ) {

    stop(
      model_id,
      " has no defined parent model."
    )
  }


  if (
    identical(
      parent_id,
      "M0"
    )
  ) {

    parent_fit <-
      base_fit

  } else {

    parent_summary_i <-
      match(
        parent_id,
        summary$MODEL_ID
      )


    if (
      is.na(
        parent_summary_i
      )
    ) {

      stop(
        "Parent model ",
        parent_id,
        " is absent from the AI07 summary."
      )
    }


    parent_status <-
      toupper(
        trimws(
          as.character(
            summary$STATUS[
              parent_summary_i
            ]
          )
        )
      )


    if (
      !startsWith(
        parent_status,
        "COMPLETE"
      )
    ) {

      stop(
        "Cannot run ",
        model_id,
        ": parent ",
        parent_id,
        " is not complete."
      )
    }


    parent_fit_path <-
      file.path(
        fits_dir,
        paste0(
          parent_id,
          "_fit.rds"
        )
      )


    if (
      !file.exists(
        parent_fit_path
      )
    ) {

      stop(
        "Parent fit file is missing: ",
        parent_fit_path
      )
    }


    parent_fit <-
      readRDS(
        parent_fit_path
      )


    if (
      !inherits(
        parent_fit,
        "nlmixr2FitCore"
      )
    ) {

      stop(
        "Saved parent fit is invalid: ",
        parent_id
      )
    }
  }


  # ----------------------------------------------------------
  # Resolve specification rows for this candidate model
  # ----------------------------------------------------------

  spec_rows <-
    .ai7_parse_spec_rows(
      model_row$SPEC_ROWS[1]
    )


  if (!length(spec_rows)) {

    stop(
      "AI07 model ",
      model_id,
      " has no specification rows."
    )
  }


  if (
    any(
      spec_rows < 1L |
      spec_rows > nrow(specification)
    )
  ) {

    stop(
      "AI07 model ",
      model_id,
      " references invalid AI06 specification rows."
    )
  }


  model_specification <-
    specification[
      spec_rows,
      ,
      drop = FALSE
    ]


  # ----------------------------------------------------------
  # Apply AI06-selected mathematical transformations
  # ----------------------------------------------------------

  transformed <-
    .ai7_prepare_selected(
      prepared,
      model_specification
    )


  prepared$data <-
    transformed$data


  selected <-
    transformed$selected


  # ----------------------------------------------------------
  # Build requested single/cumulative NLME model
  # ----------------------------------------------------------

  built <-
    .cscm_build_model(
      parameters,
      selected
    )


  selected <-
    built$selected


  # ----------------------------------------------------------
  # Persist planned model before fitting
  # ----------------------------------------------------------

  writeLines(
    built$model_text,
    file.path(
      models_dir,
      paste0(
        model_id,
        "_model.R"
      )
    )
  )


  utils::write.csv(
    selected,
    file.path(
      tables_dir,
      "ai07_selected_relationships.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    prepared$data,
    file.path(
      data_dir,
      "ai07_model_input_transformed.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Mark running
  # ----------------------------------------------------------

  summary <-
    .ai7_update_campaign_summary(
      summary,
      model_id,
      list(
        STATUS =
          "RUNNING",
        RUN_DIR =
          model_run_dir,
        ERROR_MESSAGE =
          ""
      )
    )


  utils::write.csv(
    summary,
    campaign$summary_path,
    row.names = FALSE
  )


  # ==========================================================
  # FIT
  # ==========================================================

  fit <-
    .cp7_safe_fit(
      built$model,
      prepared$data,
      n_fixed =
        6L +
        nrow(selected)
    )


  if (
    !inherits(
      fit,
      "nlmixr2FitCore"
    )
  ) {

    msg <-
      if (
        inherits(
          fit,
          "error"
        )
      ) {

        conditionMessage(
          fit
        )

      } else {

        "unknown nlmixr2 fitting failure"
      }


    summary <-
      utils::read.csv(
        campaign$summary_path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )


    summary <-
      .ai7_update_campaign_summary(
        summary,
        model_id,
        list(
          STATUS =
            "FAILED",
          ERROR_MESSAGE =
            msg,
          COMPLETED_AT =
            format(
              Sys.time(),
              "%Y-%m-%d %H:%M:%S %Z"
            )
        )
      )


    utils::write.csv(
      summary,
      campaign$summary_path,
      row.names = FALSE
    )


    stop(
      "AI07 ",
      model_id,
      " fit failed: ",
      msg
    )
  }


  candidate_fit_path <-
    file.path(
      fits_dir,
      paste0(
        model_id,
        "_fit.rds"
      )
    )


  saveRDS(
    fit,
    candidate_fit_path
  )


  # ==========================================================
  # FIT STATISTICS
  # ==========================================================

  parent_objf <-
    .cp7_safe_metric(
      parent_fit,
      "objf"
    )


  candidate_objf <-
    .cp7_safe_metric(
      fit,
      "objf"
    )


  parent_aic <-
    .cp7_safe_metric(
      parent_fit,
      "AIC"
    )


  candidate_aic <-
    .cp7_safe_metric(
      fit,
      "AIC"
    )


  parent_bic <-
    .cp7_safe_metric(
      parent_fit,
      "BIC"
    )


  candidate_bic <-
    .cp7_safe_metric(
      fit,
      "BIC"
    )


  parent_loglik <-
    .cp7_safe_metric(
      parent_fit,
      "logLik"
    )


  candidate_loglik <-
    .cp7_safe_metric(
      fit,
      "logLik"
    )


  delta_objf <-
    parent_objf -
    candidate_objf


  delta_aic <-
    parent_aic -
    candidate_aic


  delta_bic <-
    parent_bic -
    candidate_bic


  candidate_effect_count <-
    suppressWarnings(
      as.integer(
        model_row$EFFECT_COUNT[1]
      )
    )


  parent_plan <-
    plan[
      plan$MODEL_ID ==
        parent_id,
      ,
      drop = FALSE
    ]


  parent_effect_count <-
    if (
      nrow(
        parent_plan
      )
    ) {

      suppressWarnings(
        as.integer(
          parent_plan$EFFECT_COUNT[1]
        )
      )

    } else {

      NA_integer_
    }


  delta_df <-
    candidate_effect_count -
    parent_effect_count


  lrt_p <-
    if (
      is.finite(
        delta_objf
      ) &&
      is.finite(
        delta_df
      ) &&
      delta_df > 0L &&
      delta_objf > 0
    ) {

      stats::pchisq(
        delta_objf,
        df =
          delta_df,
        lower.tail =
          FALSE
      )

    } else {

      1
    }


  metrics <-
    data.frame(

      MODEL_ID =
        model_id,

      PARENT_MODEL =
        parent_id,

      PARENT_OBJF =
        parent_objf,

      OBJF =
        candidate_objf,

      DELTA_OBJF =
        delta_objf,

      DELTA_DF =
        delta_df,

      LRT_P_VALUE =
        lrt_p,

      PARENT_AIC =
        parent_aic,

      AIC =
        candidate_aic,

      DELTA_AIC =
        delta_aic,

      PARENT_BIC =
        parent_bic,

      BIC =
        candidate_bic,

      DELTA_BIC =
        delta_bic,

      PARENT_LOGLIK =
        parent_loglik,

      LOGLIK =
        candidate_loglik,

      stringsAsFactors =
        FALSE
    )


  utils::write.csv(
    metrics,
    file.path(
      tables_dir,
      "ai07_model_metrics.csv"
    ),
    row.names = FALSE
  )


  # ==========================================================
  # COVARIATE EFFECT ESTIMATES
  # ==========================================================

  theta <-
    .ai7_theta_table(
      fit,
      selected
    )


  utils::write.csv(
    theta,
    file.path(
      tables_dir,
      "ai07_covariate_effect_estimates.csv"
    ),
    row.names = FALSE
  )


  # ==========================================================
  # GOF
  #
  # Development GOF runs after each candidate fit.
  # VPC intentionally does not run here.
  # ==========================================================

  gof_status <-
    "NOT RUN"


  gof_error <-
    ""


  gof_result <-
    tryCatch(
      {

        fit_table <-
          .cp4_observation_fit_table(
            fit
          )


        utils::write.csv(
          fit_table,
          file.path(
            tables_dir,
            "ai07_gof_fit_table.csv"
          ),
          row.names = FALSE
        )


        gof <-
          .cp4_gof_analysis(
            fit_table =
              fit_table,
            tables_dir =
              tables_dir,
            figures_dir =
              figures_dir
          )


        gof_status <-
          .ai7_gof_status_from_file(
            file.path(
              tables_dir,
              "stage04_gof_interpretation.csv"
            )
          )


        gof
      },
      error =
        function(e) {

          gof_error <<-
            conditionMessage(
              e
            )


          gof_status <<-
            "ERROR"


          NULL
        }
    )


  # ==========================================================
  # UPDATE PERSISTENT CAMPAIGN SUMMARY
  # ==========================================================

  summary <-
    utils::read.csv(
      campaign$summary_path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )


  summary <-
    .ai7_update_campaign_summary(
      summary,
      model_id,
      list(
        STATUS =
          "COMPLETE",
        OBJF =
          candidate_objf,
        DELTA_OBJF =
          delta_objf,
        DELTA_DF =
          delta_df,
        LRT_P_VALUE =
          lrt_p,
        AIC =
          candidate_aic,
        DELTA_AIC =
          delta_aic,
        BIC =
          candidate_bic,
        DELTA_BIC =
          delta_bic,
        LOGLIK =
          candidate_loglik,
        GOF_STATUS =
          gof_status,
        RUN_DIR =
          model_run_dir,
        ERROR_MESSAGE =
          gof_error,
        COMPLETED_AT =
          format(
            Sys.time(),
            "%Y-%m-%d %H:%M:%S %Z"
          )
      )
    )


  utils::write.csv(
    summary,
    campaign$summary_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Update saved execution queue if this model is queued
  # ----------------------------------------------------------

  queue_path <-
    file.path(
      campaign_root,
      "Tables",
      "ai07_execution_queue.csv"
    )


  if (
    file.exists(
      queue_path
    )
  ) {

    queue <-
      tryCatch(
        utils::read.csv(
          queue_path,
          stringsAsFactors = FALSE,
          check.names = FALSE
        ),
        error =
          function(e) NULL
      )


    if (
      !is.null(queue) &&
      nrow(queue) &&
      "MODEL_ID" %in%
        names(queue)
    ) {

      qi <-
        match(
          model_id,
          queue$MODEL_ID
        )


      if (!is.na(qi)) {

        if (
          !"QUEUE_STATUS" %in%
            names(queue)
        ) {

          queue$QUEUE_STATUS <-
            rep(
              "",
              nrow(queue)
            )
        }


        queue$QUEUE_STATUS[qi] <-
          "COMPLETE"


        utils::write.csv(
          queue,
          queue_path,
          row.names = FALSE
        )
      }
    }
  }


  list(

    status =
      paste(
        model_id,
        "COMPLETE"
      ),

    model_id =
      model_id,

    parent_model =
      parent_id,

    campaign_root =
      campaign_root,

    run_dir =
      model_run_dir,

    fit =
      fit,

    fit_path =
      candidate_fit_path,

    metrics =
      metrics,

    theta =
      theta,

    gof_status =
      gof_status,

    gof =
      gof_result
  )
}



# ============================================================
# AI07 final model selection / freeze for AI08
#
# Scientist selects exactly one COMPLETE AI07 candidate.
#
# This function DOES NOT refit the model.
# It freezes the already-completed fit and its exact AI06
# specification for independent AI08 qualification.
# ============================================================


.ai7_finalize_model_for_ai08 <- function(
    app_root,
    project_name,
    model_id,
    scientist_rationale = "") {

  # ----------------------------------------------------------
  # Resolve existing campaign
  # ----------------------------------------------------------

  campaign <-
    .ai7_initialize_campaign(
      app_root =
        app_root,
      project_name =
        project_name
    )


  model_id <-
    trimws(
      as.character(
        model_id
      )
    )


  scientist_rationale <-
    trimws(
      as.character(
        scientist_rationale
      )
    )


  if (!nzchar(model_id)) {

    stop(
      "Select a completed AI07 model before finalizing."
    )
  }


  if (identical(model_id, "M0")) {

    stop(
      paste(
        "M0 is the base reference and cannot be finalized",
        "as the AI-informed candidate model."
      )
    )
  }


  # ----------------------------------------------------------
  # Read campaign contracts
  # ----------------------------------------------------------

  plan <-
    utils::read.csv(
      campaign$plan_path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )


  summary <-
    utils::read.csv(
      campaign$summary_path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )


  specification <-
    utils::read.csv(
      campaign$source_specification_path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )


  plan_i <-
    match(
      model_id,
      plan$MODEL_ID
    )


  summary_i <-
    match(
      model_id,
      summary$MODEL_ID
    )


  if (is.na(plan_i)) {

    stop(
      "Selected model is absent from the AI07 model plan: ",
      model_id
    )
  }


  if (is.na(summary_i)) {

    stop(
      "Selected model is absent from the AI07 run summary: ",
      model_id
    )
  }


  status <-
    toupper(
      trimws(
        as.character(
          summary$STATUS[
            summary_i
          ]
        )
      )
    )


  if (
    !startsWith(
      status,
      "COMPLETE"
    )
  ) {

    stop(
      "AI07 model ",
      model_id,
      " is not COMPLETE and cannot advance to AI08."
    )
  }


  # ----------------------------------------------------------
  # Require saved fitted model
  # ----------------------------------------------------------

  fit_path <-
    file.path(
      campaign$campaign_root,
      "Fits",
      paste0(
        model_id,
        "_fit.rds"
      )
    )


  if (!file.exists(fit_path)) {

    stop(
      "Completed AI07 fit file was not found: ",
      fit_path
    )
  }


  fit <-
    tryCatch(
      readRDS(
        fit_path
      ),
      error =
        function(e) NULL
    )


  if (
    is.null(fit) ||
    !inherits(
      fit,
      "nlmixr2FitCore"
    )
  ) {

    stop(
      "Saved AI07 fit is not a valid nlmixr2 fit: ",
      model_id
    )
  }


  # ----------------------------------------------------------
  # Resolve exact AI06 specification rows represented by
  # this model.
  # ----------------------------------------------------------

  spec_rows <-
    .ai7_parse_spec_rows(
      plan$SPEC_ROWS[
        plan_i
      ]
    )


  if (!length(spec_rows)) {

    stop(
      "Selected AI07 model has no covariate specification rows."
    )
  }


  if (
    any(
      spec_rows < 1L |
      spec_rows > nrow(specification)
    )
  ) {

    stop(
      paste(
        "Selected AI07 model references invalid AI06",
        "specification rows."
      )
    )
  }


  final_specification <-
    specification[
      spec_rows,
      ,
      drop = FALSE
    ]


  rownames(
    final_specification
  ) <- NULL


  # ----------------------------------------------------------
  # Final-model directories
  # ----------------------------------------------------------

  final_root <-
    file.path(
      campaign$campaign_root,
      "Final_Model"
    )


  final_fits_dir <-
    file.path(
      final_root,
      "Fits"
    )


  final_models_dir <-
    file.path(
      final_root,
      "Models"
    )


  final_tables_dir <-
    file.path(
      final_root,
      "Tables"
    )


  invisible(
    lapply(
      c(
        final_root,
        final_fits_dir,
        final_models_dir,
        final_tables_dir
      ),
      dir.create,
      recursive = TRUE,
      showWarnings = FALSE
    )
  )


  # ----------------------------------------------------------
  # Freeze fit
  # ----------------------------------------------------------

  frozen_fit_path <-
    file.path(
      final_fits_dir,
      "ai07_final_fit.rds"
    )


  if (
    !file.copy(
      fit_path,
      frozen_fit_path,
      overwrite = TRUE
    )
  ) {

    stop(
      "Could not freeze final AI07 fit."
    )
  }


  # ----------------------------------------------------------
  # Freeze model source if present
  # ----------------------------------------------------------

  source_model_path <-
    file.path(
      campaign$campaign_root,
      "Models",
      paste0(
        model_id,
        "_model.R"
      )
    )


  frozen_model_path <-
    file.path(
      final_models_dir,
      "ai07_final_model.R"
    )


  if (
    file.exists(
      source_model_path
    )
  ) {

    file.copy(
      source_model_path,
      frozen_model_path,
      overwrite = TRUE
    )
  }


  # ----------------------------------------------------------
  # Final selection record
  # ----------------------------------------------------------

  safe_value <-
    function(name) {

      if (!name %in% names(summary)) {
        return(NA)
      }


      summary[
        summary_i,
        name
      ][[1]]
    }


  final_selection <-
    data.frame(

      MODEL_ID =
        model_id,

      MODEL_TYPE =
        as.character(
          plan$MODEL_TYPE[
            plan_i
          ]
        ),

      PARENT_MODEL =
        as.character(
          plan$PARENT_MODEL[
            plan_i
          ]
        ),

      COVARIATES =
        as.character(
          plan$COVARIATES[
            plan_i
          ]
        ),

      MODEL_FORMS =
        as.character(
          plan$MODEL_FORMS[
            plan_i
          ]
        ),

      STATUS =
        status,

      OBJF =
        safe_value(
          "OBJF"
        ),

      DELTA_OBJF =
        safe_value(
          "DELTA_OBJF"
        ),

      DELTA_DF =
        safe_value(
          "DELTA_DF"
        ),

      LRT_P_VALUE =
        safe_value(
          "LRT_P_VALUE"
        ),

      AIC =
        safe_value(
          "AIC"
        ),

      DELTA_AIC =
        safe_value(
          "DELTA_AIC"
        ),

      BIC =
        safe_value(
          "BIC"
        ),

      DELTA_BIC =
        safe_value(
          "DELTA_BIC"
        ),

      GOF_STATUS =
        safe_value(
          "GOF_STATUS"
        ),

      SOURCE_FIT_PATH =
        fit_path,

      FROZEN_FIT_PATH =
        frozen_fit_path,

      SOURCE_MODEL_PATH =
        if (
          file.exists(
            source_model_path
          )
        ) {
          source_model_path
        } else {
          ""
        },

      FROZEN_MODEL_PATH =
        if (
          file.exists(
            frozen_model_path
          )
        ) {
          frozen_model_path
        } else {
          ""
        },

      SCIENTIST_RATIONALE =
        scientist_rationale,

      FINALIZED_AT =
        format(
          Sys.time(),
          "%Y-%m-%d %H:%M:%S %Z"
        ),

      AI08_STATUS =
        "READY FOR AI08",

      stringsAsFactors =
        FALSE
    )


  # ----------------------------------------------------------
  # Save selection both at campaign-table level and inside
  # frozen Final_Model package.
  # ----------------------------------------------------------

  campaign_selection_path <-
    file.path(
      campaign$tables_dir,
      "ai07_final_model_selection.csv"
    )


  utils::write.csv(
    final_selection,
    campaign_selection_path,
    row.names = FALSE
  )


  final_selection_path <-
    file.path(
      final_tables_dir,
      "ai07_final_model_selection.csv"
    )


  utils::write.csv(
    final_selection,
    final_selection_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Freeze exact scientist-selected specification
  # ----------------------------------------------------------

  campaign_spec_path <-
    file.path(
      campaign$tables_dir,
      "ai07_final_model_specification.csv"
    )


  utils::write.csv(
    final_specification,
    campaign_spec_path,
    row.names = FALSE
  )


  frozen_spec_path <-
    file.path(
      final_tables_dir,
      "ai07_final_model_specification.csv"
    )


  utils::write.csv(
    final_specification,
    frozen_spec_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Lineage
  # ----------------------------------------------------------

  lineage <-
    data.frame(

      item =
        c(
          "Project",
          "AI07 campaign",
          "Selected final model",
          "Parent model",
          "Final covariates",
          "Source fit",
          "Frozen fit",
          "AI06 source specification",
          "Scientist rationale",
          "Decision authority",
          "Downstream status"
        ),

      value =
        c(
          project_name,
          campaign$campaign_root,
          model_id,
          as.character(
            plan$PARENT_MODEL[
              plan_i
            ]
          ),
          as.character(
            plan$COVARIATES[
              plan_i
            ]
          ),
          fit_path,
          frozen_fit_path,
          campaign$source_specification_path,
          scientist_rationale,
          "Scientist",
          "READY FOR AI08"
        ),

      stringsAsFactors =
        FALSE
    )


  lineage_path <-
    file.path(
      final_tables_dir,
      "ai07_final_model_lineage.csv"
    )


  utils::write.csv(
    lineage,
    lineage_path,
    row.names = FALSE
  )


  list(

    status =
      "READY FOR AI08",

    model_id =
      model_id,

    campaign_root =
      campaign$campaign_root,

    final_root =
      final_root,

    final_selection =
      final_selection,

    final_selection_path =
      final_selection_path,

    frozen_fit_path =
      frozen_fit_path,

    frozen_specification_path =
      frozen_spec_path,

    lineage_path =
      lineage_path
  )
}


.ai7_run <- function(
    app_root,
    project_name,
    n_vpc = 20,
    vpc_seed = 20260821) {

  .ai7_require_backends(
    app_root
  )

  .cp7_require_packages()

  ai06 <- .ai7_latest_ai06(
    app_root,
    project_name
  )

  specification <- utils::read.csv(
    ai06$specification_path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  prepared <- .cp7_prepare_stage07(
    app_root,
    project_name
  )

  transformed <- .ai7_prepare_selected(
    prepared,
    specification
  )

  prepared$data <- transformed$data

  selected <- transformed$selected

  parameters <- .cp7_extract_parameters(
    prepared$stage02$fit
  )

  base_repeat <- .cp7_fit_base(
    prepared,
    parameters
  )

  built <- .cscm_build_model(
    parameters,
    selected
  )

  selected <- built$selected

  fit <- .cp7_safe_fit(
    built$model,
    prepared$data,
    n_fixed =
      6L +
      nrow(selected)
  )

  if (!inherits(
    fit,
    "nlmixr2FitCore"
  )) {

    msg <- if (
      inherits(
        fit,
        "error"
      )
    ) {
      conditionMessage(fit)
    } else {
      "unknown fitting failure"
    }

    stop(
      "AI07 nlmixr2 fit failed: ",
      msg
    )
  }


  stage_root <- file.path(
    app_root,
    "projects",
    .ai7_slug(project_name),
    "ai_integration",
    "07_AI_NLME_Refit"
  )

  output_dir <- .ai7_unique_run_dir(
    stage_root
  )

  fits_dir <- file.path(
    output_dir,
    "Fits"
  )

  models_dir <- file.path(
    output_dir,
    "Models"
  )

  data_dir <- file.path(
    output_dir,
    "Data"
  )

  tables_dir <- file.path(
    output_dir,
    "Tables"
  )

  figures_dir <- file.path(
    output_dir,
    "Figures"
  )

  simulations_dir <- file.path(
    output_dir,
    "Simulations"
  )

  invisible(
    lapply(
      c(
        fits_dir,
        models_dir,
        data_dir,
        tables_dir,
        figures_dir,
        simulations_dir
      ),
      dir.create,
      recursive = TRUE,
      showWarnings = FALSE
    )
  )


  saveRDS(
    fit,
    file.path(
      fits_dir,
      "ai07_informed_fit.rds"
    )
  )

  saveRDS(
    base_repeat$fit,
    file.path(
      fits_dir,
      "ai07_base_repeat_fit.rds"
    )
  )

  writeLines(
    built$model_text,
    file.path(
      models_dir,
      "ai07_informed_model.R"
    )
  )

  utils::write.csv(
    prepared$data,
    file.path(
      data_dir,
      "ai07_model_input_transformed.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    selected,
    file.path(
      tables_dir,
      "ai07_selected_relationships.csv"
    ),
    row.names = FALSE
  )


  theta <- .ai7_theta_table(
    fit,
    selected
  )

  utils::write.csv(
    theta,
    file.path(
      tables_dir,
      "ai07_covariate_effect_estimates.csv"
    ),
    row.names = FALSE
  )


  comparison <- .cscm_metric_table(
    stage02_fit =
      prepared$stage02$fit,
    base_repeat_fit =
      base_repeat$fit,
    scm_fit =
      fit
  )

  utils::write.csv(
    comparison,
    file.path(
      tables_dir,
      "ai07_model_comparison.csv"
    ),
    row.names = FALSE
  )


  joint_test <- .cscm_joint_test(
    base_repeat_fit =
      base_repeat$fit,
    scm_fit =
      fit,
    n_covariates =
      nrow(selected)
  )

  utils::write.csv(
    joint_test,
    file.path(
      tables_dir,
      "ai07_joint_lrt.csv"
    ),
    row.names = FALSE
  )


  eta_extract <- .cp5_extract_subject_etas(
    fit
  )

  eta_data <- eta_extract$data

  eta_targets <- setdiff(
    names(eta_data),
    "ID"
  )

  eta_summary <- .cp5_eta_summary(
    eta_data,
    eta_targets
  )

  shrinkage <- .cp5_shrinkage(
    fit,
    eta_data,
    eta_targets
  )

  utils::write.csv(
    eta_data,
    file.path(
      tables_dir,
      "ai07_subject_eta_estimates.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    eta_summary,
    file.path(
      tables_dir,
      "ai07_eta_summary.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    shrinkage,
    file.path(
      tables_dir,
      "ai07_eta_shrinkage.csv"
    ),
    row.names = FALSE
  )


  fit_table <- .cp4_observation_fit_table(
    fit
  )

  gof <- .cp4_gof_analysis(
    fit_table = fit_table,
    tables_dir = tables_dir,
    figures_dir = figures_dir
  )


  vpc <- .cp4_vpc_analysis(
    selected_fit = fit,
    fit_table = fit_table,
    n_vpc = as.integer(n_vpc),
    seed = as.integer(vpc_seed),
    tables_dir = tables_dir,
    figures_dir = figures_dir,
    simulations_dir = simulations_dir
  )


  lineage <- data.frame(
    item = c(
      "Project",
      "Source AI06 run",
      "Estimation",
      "Base comparison",
      "Selected relationships",
      "VPC simulations",
      "Automatic covariate retention"
    ),
    value = c(
      project_name,
      ai06$run_dir,
      "FOCEI",
      "Stage 02 / SCM-compatible base repeat",
      nrow(selected),
      as.integer(n_vpc),
      "None - scientist-approved AI06 specification only"
    ),
    stringsAsFactors = FALSE
  )

  utils::write.csv(
    lineage,
    file.path(
      tables_dir,
      "ai07_lineage.csv"
    ),
    row.names = FALSE
  )


  list(
    status = "COMPLETE",
    output_dir = output_dir,
    fit = fit,
    base_repeat_fit =
      base_repeat$fit,
    selected_relationships =
      selected,
    model_data =
      prepared$data,
    comparison =
      comparison,
    joint_test =
      joint_test,
    theta_estimates =
      theta,
    eta_summary =
      eta_summary,
    shrinkage =
      shrinkage,
    fit_table =
      fit_table,
    gof =
      gof,
    vpc =
      vpc
  )
}
