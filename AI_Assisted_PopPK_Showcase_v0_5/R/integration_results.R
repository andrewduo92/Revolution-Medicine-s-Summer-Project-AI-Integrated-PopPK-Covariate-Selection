repo_root_from_app <- function(app_root) {
  normalizePath(dirname(app_root), winslash = "/", mustWork = TRUE)
}

first_existing_dir <- function(paths) {
  hit <- paths[dir.exists(paths)]
  if (length(hit)) normalizePath(hit[[1]], winslash = "/", mustWork = TRUE) else ""
}

integration_paths <- function(app_root) {
  repo_root <- repo_root_from_app(app_root)
  list(
    repo_root = repo_root,
    classical_root = first_existing_dir(c(
      file.path(repo_root, "Model_Validation", "Oral_2CMT"),
      file.path(repo_root, "Model_Validation")
    )),
    ai_app_root = first_existing_dir(c(
      file.path(repo_root, "RShiny_AI_Integration_Starter")
    )),
    validation_library = first_existing_dir(c(
      file.path(repo_root, "Model_Validation_App_v0_2", "examples"),
      file.path(repo_root, "Model_Validation_App_v0_4_1", "examples"),
      file.path(app_root, "examples")
    ))
  )
}

list_ai_projects <- function(ai_app_root) {
  if (!nzchar(ai_app_root)) return(character(0))
  root <- file.path(ai_app_root, "projects")
  if (!dir.exists(root)) return(character(0))
  dirs <- list.dirs(root, full.names = FALSE, recursive = FALSE)
  dirs[nzchar(dirs)]
}

safe_read_csv <- function(path, n_max = Inf) {
  if (!file.exists(path)) return(NULL)
  out <- tryCatch(
    utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE),
    error = function(e) NULL
  )
  if (!is.null(out) && is.finite(n_max) && nrow(out) > n_max) out <- utils::head(out, n_max)
  out
}

relative_path <- function(path, root) {
  p <- normalizePath(path, winslash = "/", mustWork = FALSE)
  r <- normalizePath(root, winslash = "/", mustWork = FALSE)
  prefix <- paste0(r, "/")
  if (startsWith(p, prefix)) substring(p, nchar(prefix) + 1L) else p
}

stage_manifest <- function(stage_root, max_files = 400) {
  if (!dir.exists(stage_root)) {
    return(data.frame(File = character(0), Type = character(0), Size_MB = numeric(0), stringsAsFactors = FALSE))
  }
  files <- list.files(stage_root, recursive = TRUE, full.names = TRUE, all.files = FALSE)
  files <- files[file.info(files)$isdir %in% FALSE]
  if (!length(files)) {
    return(data.frame(File = character(0), Type = character(0), Size_MB = numeric(0), stringsAsFactors = FALSE))
  }
  info <- file.info(files)
  out <- data.frame(
    File = vapply(files, relative_path, character(1), root = stage_root),
    Type = ifelse(nzchar(tools::file_ext(files)), tolower(tools::file_ext(files)), "file"),
    Size_MB = round(info$size / 1024^2, 3),
    stringsAsFactors = FALSE
  )
  out <- out[order(out$File), , drop = FALSE]
  utils::head(out, max_files)
}

find_csvs <- function(root, pattern = "\\.csv$", max_files = 200) {
  if (!dir.exists(root)) return(character(0))
  files <- list.files(root, pattern = pattern, recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  files <- sort(unique(files))
  utils::head(files, max_files)
}

find_pngs <- function(root, max_files = 200) {
  if (!dir.exists(root)) return(character(0))
  files <- list.files(root, pattern = "\\.png$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  utils::head(sort(unique(files)), max_files)
}

choose_preferred_file <- function(files, preferred_patterns) {
  if (!length(files)) return("")
  low <- tolower(basename(files))
  for (pat in preferred_patterns) {
    hit <- grep(tolower(pat), low, fixed = TRUE)
    if (length(hit)) return(files[[hit[[1]]]])
  }
  files[[1]]
}

classical_stage_definitions <- function() {
  data.frame(
    Stage = c(
      "00 Data Checkout", "01 Base Model", "02 IIV / RUV / FOCEI", "03 Parameter Uncertainty", "04 GOF",
      "05 VPC", "06 SCM", "07A Final Model Qualification", "07B Bootstrap",
      "07C Subject-Level ETA Export", "Classical NPDE"
    ),
    Pattern = c(
      "00.*Data.*Checkout", "01.*Base.*Model", "02.*(IIV|RUV|FOCEI)|IIV.*RUV", "03.*Parameter.*Uncertainty", "04.*GOF",
      "05.*VPC", "06.*SCM", "07.*Final.*Model.*Qualification", "07.*Final.*Model.*Qualification",
      "07.*Final.*Model.*Qualification", "NPDE"
    ),
    DetailPattern = c("", "", "", "", "", "", "", "", "Bootstrap", "ETA", ""),
    stringsAsFactors = FALSE
  )
}

find_classical_stage_dir <- function(classical_root, pattern, detail_pattern = "") {
  if (!nzchar(classical_root) || !dir.exists(classical_root)) return("")
  dirs <- list.dirs(classical_root, recursive = TRUE, full.names = TRUE)
  hit <- dirs[grepl(pattern, basename(dirs), ignore.case = TRUE, perl = TRUE)]
  if (length(hit) && nzchar(detail_pattern)) {
    detail <- hit[vapply(hit, function(x) {
      any(grepl(detail_pattern, list.files(x, recursive = TRUE), ignore.case = TRUE))
    }, logical(1))]
    if (length(detail)) hit <- detail
  }
  if (length(hit)) normalizePath(hit[[1]], winslash = "/", mustWork = TRUE) else ""
}

classical_status_table <- function(classical_root) {
  defs <- classical_stage_definitions()
  rows <- lapply(seq_len(nrow(defs)), function(i) {
    d <- find_classical_stage_dir(classical_root, defs$Pattern[[i]], defs$DetailPattern[[i]])
    status <- if (defs$Stage[[i]] == "Classical NPDE") {
      if (nzchar(d)) "AVAILABLE" else "PLANNED"
    } else if (nzchar(d)) {
      "AVAILABLE"
    } else {
      "NOT FOUND"
    }
    data.frame(Stage = defs$Stage[[i]], Status = status, Location = d, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

ai_stage_definitions <- function() {
  data.frame(
    Stage = c(
      "AI01 Subject-Level Dataset", "AI02 XGBoost", "AI03 SHAP", "AI04 SGNN V3.0.1", "AI05 Consensus",
      "AI06 Model Specification", "AI07 NLME Refit", "AI08 Model Qualification",
      "AI09 Final Comparison"
    ),
    Directory = c(
      "__INPUT__", "02_XGBoost", "03_SHAP", "04_SGNN", "05_Consensus",
      "06_AI_Model_Specification", "07_AI_NLME_Refit", "08_AI_Model_Qualification",
      "09_Final_Comparison"
    ),
    stringsAsFactors = FALSE
  )
}

ai_status_table <- function(project_root) {
  defs <- ai_stage_definitions()
  rows <- lapply(seq_len(nrow(defs)), function(i) {
    if (identical(defs$Directory[[i]], "__INPUT__")) {
      d <- if (nzchar(project_root)) file.path(project_root, "input") else ""
      csvs <- if (nzchar(d) && dir.exists(d)) list.files(d, pattern = "\\.csv$", ignore.case = TRUE) else character(0)
      status <- if (length(csvs)) "AVAILABLE" else "NOT FOUND"
    } else {
      d <- if (nzchar(project_root)) file.path(project_root, "results", defs$Directory[[i]]) else ""
      status <- if (nzchar(d) && dir.exists(d) && length(list.files(d, recursive = TRUE))) "AVAILABLE" else "NOT FOUND"
    }
    data.frame(Stage = defs$Stage[[i]], Status = status, Location = d, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

ai_stage_root <- function(project_root, directory) {
  if (!nzchar(project_root)) return("")
  file.path(project_root, "results", directory)
}

stage_table_choices <- function(stage_root, preferred_patterns = character(0)) {
  files <- find_csvs(stage_root)
  if (!length(files)) return(character(0))
  labels <- vapply(files, relative_path, character(1), root = stage_root)
  stats::setNames(files, labels)
}

stage_figure_choices <- function(stage_root) {
  files <- find_pngs(stage_root)
  if (!length(files)) return(character(0))
  labels <- vapply(files, relative_path, character(1), root = stage_root)
  stats::setNames(files, labels)
}

read_ai09_decision <- function(project_root) {
  root <- ai_stage_root(project_root, "09_Final_Comparison")
  if (!dir.exists(root)) return("Not available")
  decision_file <- file.path(root, "Tables", "ai09_final_decision.csv")
  x <- safe_read_csv(decision_file)
  if (!is.null(x) && nrow(x)) {
    vals <- unlist(x[1, , drop = TRUE], use.names = FALSE)
    hit <- vals[grepl("PREFERRED|PASS|REVIEW|FAIL", vals, ignore.case = TRUE)]
    if (length(hit)) return(as.character(hit[[1]]))
  }
  readme <- file.path(root, "README.md")
  if (file.exists(readme)) {
    txt <- readLines(readme, warn = FALSE)
    hit <- grep("AI-INFORMED PREFERRED", txt, value = TRUE, ignore.case = TRUE)
    if (length(hit)) return("AI-INFORMED PREFERRED")
  }
  "Available - inspect AI09 outputs"
}

save_integration_settings <- function(app_root, classical_bootstrap_reps, ai_bootstrap_reps = 500L) {
  cfg_dir <- file.path(app_root, "config")
  dir.create(cfg_dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(cfg_dir, "integration_settings.yml")
  cfg <- list(
    version = "0.5",
    classical = list(
      bootstrap_replicates = as.integer(classical_bootstrap_reps),
      bootstrap_choices = c(100L, 200L, 500L, 1000L),
      npde = list(status = "PLANNED", implementation = "Develop classical NPDE before parity comparison")
    ),
    ai = list(
      sgnn_version = "3.0.1",
      bootstrap_replicates_reference = as.integer(ai_bootstrap_reps)
    ),
    scientific_rule = "ML finds patterns -> Consensus prioritizes -> nlmixr2 formally tests -> Scientist decides"
  )
  yaml::write_yaml(cfg, path)
  normalizePath(path, winslash = "/", mustWork = TRUE)
}


# ============================================================
# v0.5 CLASSICAL BACKEND INTEGRATION OVERRIDES
# Added after validation of:
#   02_IIV_RUV_FOCEI
#   08_Classical_NPDE
#
# These definitions intentionally override earlier v0.5
# prototype status functions.
# ============================================================


.read_all_csv_values <- function(path) {

  if (!file.exists(path)) {
    return(character(0))
  }

  x <- tryCatch(
    utils::read.csv(
      path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    ),
    error = function(e) NULL
  )

  if (is.null(x) || !nrow(x)) {
    return(character(0))
  }

  trimws(
    as.character(
      unlist(
        x,
        use.names = FALSE
      )
    )
  )
}


classical_iiv_ruv_status <- function(classical_root) {

  interpretation_file <- file.path(
    classical_root,
    "02_IIV_RUV_FOCEI",
    "Tables",
    "final_iiv_ruv_focei_interpretation.csv"
  )

  if (!file.exists(interpretation_file)) {
    return("NOT FOUND")
  }

  vals <- .read_all_csv_values(
    interpretation_file
  )

  if (!length(vals)) {
    return("AVAILABLE")
  }

  txt <- toupper(
    paste(
      vals,
      collapse = " | "
    )
  )

  if (grepl("FAIL", txt, fixed = TRUE)) {
    return("FAIL")
  }

  if (grepl("REVIEW", txt, fixed = TRUE)) {
    return("REVIEW")
  }

  if (grepl("COMPLETE", txt, fixed = TRUE)) {
    return("COMPLETE")
  }

  "AVAILABLE"
}


classical_npde_status <- function(classical_root) {

  interpretation_file <- file.path(
    classical_root,
    "08_Classical_NPDE",
    "Results",
    "Tables",
    "oral_2cmt_classical_npde_interpretation.csv"
  )

  if (!file.exists(interpretation_file)) {
    return("NOT FOUND")
  }

  vals <- .read_all_csv_values(
    interpretation_file
  )

  if (!length(vals)) {
    return("AVAILABLE")
  }

  txt <- toupper(
    paste(
      vals,
      collapse = " | "
    )
  )

  if (grepl("FAIL", txt, fixed = TRUE)) {
    return("FAIL")
  }

  if (grepl("REVIEW", txt, fixed = TRUE)) {
    return("REVIEW")
  }

  if (grepl("PASS", txt, fixed = TRUE)) {
    return("PASS")
  }

  if (grepl("COMPLETE", txt, fixed = TRUE)) {
    return("COMPLETE")
  }

  "AVAILABLE"
}


classical_status_table <- function(classical_root) {

  stage02_dir <- file.path(
    classical_root,
    "02_IIV_RUV_FOCEI"
  )

  qualification_dir <- file.path(
    classical_root,
    "07_Final_Model_Qualification"
  )

  npde_dir <- file.path(
    classical_root,
    "08_Classical_NPDE"
  )

  stage_dirs <- c(
    file.path(
      classical_root,
      "01_Base_Model_Development"
    ),

    stage02_dir,

    file.path(
      classical_root,
      "03_Parameter_Uncertainty"
    ),

    file.path(
      classical_root,
      "04_GOF"
    ),

    qualification_dir,

    file.path(
      classical_root,
      "05_VPC"
    ),

    qualification_dir,

    npde_dir,

    file.path(
      classical_root,
      "06_SCM"
    ),

    qualification_dir
  )

  stages <- c(
    "Base Model",
    "IIV / RUV / FOCEI",
    "Parameter Uncertainty",
    "GOF",
    "ETA / Shrinkage",
    "VPC",
    "Bootstrap",
    "Classical NPDE",
    "SCM",
    "Qualification / ETA Export"
  )

  status <- ifelse(
    dir.exists(stage_dirs),
    "AVAILABLE",
    "NOT FOUND"
  )

  status[
    stages == "IIV / RUV / FOCEI"
  ] <- classical_iiv_ruv_status(
    classical_root
  )

  status[
    stages == "Classical NPDE"
  ] <- classical_npde_status(
    classical_root
  )

  data.frame(
    Stage = stages,
    Status = status,
    Location = ifelse(
      dir.exists(stage_dirs),
      stage_dirs,
      ""
    ),
    stringsAsFactors = FALSE
  )
}


classical_integration_smoke <- function(classical_root) {

  stage02_dir <- file.path(
    classical_root,
    "02_IIV_RUV_FOCEI"
  )

  stage02_interpretation <- file.path(
    stage02_dir,
    "Tables",
    "final_iiv_ruv_focei_interpretation.csv"
  )

  stage02_selection <- file.path(
    stage02_dir,
    "Tables",
    "final_iiv_ruv_selection.csv"
  )

  stage02_fit <- file.path(
    stage02_dir,
    "Fits",
    "oral_2cmt_iiv_ruv_focei_selected_fit.rds"
  )

  qualification_dir <- file.path(
    classical_root,
    "07_Final_Model_Qualification"
  )

  npde_dir <- file.path(
    classical_root,
    "08_Classical_NPDE"
  )

  npde_interpretation <- file.path(
    npde_dir,
    "Results",
    "Tables",
    "oral_2cmt_classical_npde_interpretation.csv"
  )

  npde_summary <- file.path(
    npde_dir,
    "Results",
    "Tables",
    "oral_2cmt_classical_npde_summary.csv"
  )

  checks <- data.frame(

    Check = c(
      "Classical root detected",
      "Stage 02 interpretation detected",
      "Stage 02 final selection detected",
      "Stage 02 status COMPLETE",
      "Stage 02 selected fit detected",
      "Final qualification tree detected",
      "Classical NPDE interpretation detected",
      "Classical NPDE summary detected",
      "Classical NPDE status PASS"
    ),

    Pass = c(
      dir.exists(classical_root),

      file.exists(
        stage02_interpretation
      ),

      file.exists(
        stage02_selection
      ),

      identical(
        classical_iiv_ruv_status(
          classical_root
        ),
        "COMPLETE"
      ),

      file.exists(
        stage02_fit
      ),

      dir.exists(
        qualification_dir
      ),

      file.exists(
        npde_interpretation
      ),

      file.exists(
        npde_summary
      ),

      identical(
        classical_npde_status(
          classical_root
        ),
        "PASS"
      )
    ),

    Detail = c(
      classical_root,

      stage02_interpretation,

      stage02_selection,

      classical_iiv_ruv_status(
        classical_root
      ),

      stage02_fit,

      qualification_dir,

      npde_interpretation,

      npde_summary,

      classical_npde_status(
        classical_root
      )
    ),

    stringsAsFactors = FALSE
  )

  checks
}

