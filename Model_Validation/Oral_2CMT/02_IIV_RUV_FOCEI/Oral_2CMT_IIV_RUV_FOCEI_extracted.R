params <-
list(selection_rule = "Lowest BIC among valid FOCEi candidates", 
    copy_selected_fit = TRUE, timezone = "America/Los_Angeles")

## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(
  echo = TRUE,
  message = FALSE,
  warning = FALSE,
  fig.width = 8,
  fig.height = 5
)

required_pkgs <- c("dplyr", "ggplot2", "readr", "tibble", "stringr")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("Missing required packages: ", paste(missing_pkgs, collapse = ", "))
}

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(readr)
  library(tibble)
  library(stringr)
})

safe_pkg_version <- function(pkg) {
  if (requireNamespace(pkg, quietly = TRUE)) {
    as.character(utils::packageVersion(pkg))
  } else {
    "NOT_INSTALLED"
  }
}

as_bool <- function(x) {
  if (is.logical(x)) return(x)
  if (is.numeric(x)) return(x != 0)
  x_chr <- toupper(trimws(as.character(x)))
  x_chr %in% c("TRUE", "T", "YES", "Y", "1")
}

required_file <- function(path, label) {
  if (!file.exists(path)) {
    stop(label, " not found at: ", path)
  }
  normalizePath(path, mustWork = TRUE)
}

safe_read_csv <- function(path, label) {
  required_file(path, label)
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
}

write_csv_safe <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(x, path, na = "")
  invisible(path)
}

safe_numeric <- function(x) suppressWarnings(as.numeric(x))

clean_metric <- function(x) {
  ifelse(is.finite(x), x, NA_real_)
}

metric_flag <- function(x, low = -Inf, high = Inf) {
  x_num <- suppressWarnings(as.numeric(x))
  dplyr::case_when(
    is.na(x_num) ~ "missing",
    !is.finite(x_num) ~ "nonfinite",
    x_num <= low ~ "low_or_boundary",
    x_num >= high ~ "high_or_boundary",
    TRUE ~ "ok"
  )
}

obj_to_tibble <- function(obj, component, source_label) {
  if (is.null(obj)) {
    return(tibble(
      component = component,
      row = NA_character_,
      col = NA_character_,
      value = NA_real_,
      source = source_label,
      note = "object_null"
    ))
  }

  if (is.matrix(obj)) {
    m <- as.matrix(obj)
    rn <- rownames(m)
    cn <- colnames(m)
    if (is.null(rn)) rn <- paste0("row", seq_len(nrow(m)))
    if (is.null(cn)) cn <- paste0("col", seq_len(ncol(m)))
    grid <- expand.grid(row = rn, col = cn, stringsAsFactors = FALSE)
    grid$value <- as.numeric(m[cbind(match(grid$row, rn), match(grid$col, cn))])
    return(tibble(
      component = component,
      row = grid$row,
      col = grid$col,
      value = grid$value,
      source = source_label,
      note = "extracted_matrix"
    ))
  }

  if (is.numeric(obj) && is.null(dim(obj))) {
    nm <- names(obj)
    if (is.null(nm)) nm <- paste0(component, seq_along(obj))
    return(tibble(
      component = component,
      row = nm,
      col = NA_character_,
      value = as.numeric(obj),
      source = source_label,
      note = "extracted_numeric_vector"
    ))
  }

  if (is.data.frame(obj)) {
    df <- as.data.frame(obj)
    value_col <- names(df)[vapply(df, is.numeric, logical(1))][1]
    if (length(value_col) == 0 || is.na(value_col)) {
      return(tibble(
        component = component,
        row = seq_len(nrow(df)) |> as.character(),
        col = NA_character_,
        value = NA_real_,
        source = source_label,
        note = "data_frame_without_numeric_value"
      ))
    }
    row_label <- if ("name" %in% names(df)) as.character(df$name) else as.character(seq_len(nrow(df)))
    return(tibble(
      component = component,
      row = row_label,
      col = value_col,
      value = as.numeric(df[[value_col]]),
      source = source_label,
      note = "extracted_data_frame"
    ))
  }

  tibble(
    component = component,
    row = NA_character_,
    col = NA_character_,
    value = NA_real_,
    source = source_label,
    note = paste("unsupported_object_class", paste(class(obj), collapse = "/"))
  )
}

try_extract_component <- function(fit, component = c("omega", "sigma")) {
  component <- match.arg(component)

  direct_candidates <- list()
  if (component %in% names(fit)) direct_candidates[[paste0("fit$", component)]] <- fit[[component]]
  if (component %in% names(attributes(fit))) direct_candidates[[paste0("attr(fit, '", component, "')")]] <- attr(fit, component)

  if (length(direct_candidates) > 0) {
    first_name <- names(direct_candidates)[1]
    return(obj_to_tibble(direct_candidates[[1]], component, first_name))
  }

  function_candidates <- list(
    c("nlmixr2", component),
    c("nlmixr2est", component),
    c("rxode2", component),
    c("", component)
  )

  for (fc in function_candidates) {
    pkg <- fc[1]
    fn <- fc[2]
    fun <- NULL
    if (nzchar(pkg) && requireNamespace(pkg, quietly = TRUE)) {
      fun <- tryCatch(getExportedValue(pkg, fn), error = function(e) NULL)
    } else if (!nzchar(pkg)) {
      fun <- tryCatch(get(fn, mode = "function"), error = function(e) NULL)
    }
    if (!is.null(fun)) {
      out <- tryCatch(fun(fit), error = function(e) NULL)
      if (!is.null(out)) {
        return(obj_to_tibble(out, component, paste0(ifelse(nzchar(pkg), paste0(pkg, "::"), ""), fn, "(fit)")))
      }
    }
  }

  tibble(
    component = component,
    row = NA_character_,
    col = NA_character_,
    value = NA_real_,
    source = "not_extracted",
    note = paste0(component, " could not be extracted from stored fit object by standard accessors")
  )
}


## ----directories--------------------------------------------------------------
analysis_dir <- normalizePath(".", mustWork = TRUE)
oral_root <- normalizePath(file.path(analysis_dir, ".."), mustWork = TRUE)
source_stage_dir <- file.path(oral_root, "01_Base_Model_Development")
source_tables_dir <- file.path(source_stage_dir, "Results", "Tables")
source_fits_dir <- file.path(source_stage_dir, "Results", "Fits")

out_dirs <- list(
  models = file.path(analysis_dir, "Models"),
  fits = file.path(analysis_dir, "Fits"),
  tables = file.path(analysis_dir, "Tables"),
  figures = file.path(analysis_dir, "Figures"),
  logs = file.path(analysis_dir, "Logs")
)

for (d in out_dirs) dir.create(d, recursive = TRUE, showWarnings = FALSE)

path_tbl <- tibble(
  key = names(out_dirs),
  path = unlist(out_dirs, use.names = FALSE)
)
path_tbl


## ----input-paths--------------------------------------------------------------
input_paths <- tibble(
  input_name = c(
    "focei_base_model_comparison",
    "selected_focei_base_model_summary",
    "selected_focei_base_model_fit_table",
    "saem_sensitivity_summary",
    "candidate_plan",
    "selected_focei_fit"
  ),
  path = c(
    file.path(source_tables_dir, "focei_base_model_comparison_oral_2cmt.csv"),
    file.path(source_tables_dir, "selected_focei_base_model_summary_oral_2cmt.csv"),
    file.path(source_tables_dir, "selected_focei_base_model_fit_table_oral_2cmt.csv"),
    file.path(source_tables_dir, "saem_sensitivity_summary_oral_2cmt.csv"),
    file.path(source_tables_dir, "oral_2cmt_base_model_candidate_plan.csv"),
    file.path(source_fits_dir, "selected_focei_base_model_oral_2cmt.rds")
  ),
  exists = file.exists(path)
)

write_csv_safe(input_paths, file.path(out_dirs$tables, "oral_2cmt_iiv_ruv_focei_input_manifest.csv"))
input_paths


## ----read-inputs--------------------------------------------------------------
comparison <- safe_read_csv(
  file.path(source_tables_dir, "focei_base_model_comparison_oral_2cmt.csv"),
  "FOCEi base model comparison table"
)

selected_summary <- safe_read_csv(
  file.path(source_tables_dir, "selected_focei_base_model_summary_oral_2cmt.csv"),
  "Selected FOCEi base model summary"
)

selected_fit_table <- safe_read_csv(
  file.path(source_tables_dir, "selected_focei_base_model_fit_table_oral_2cmt.csv"),
  "Selected FOCEi fit table"
)

saem_summary <- NULL
saem_path <- file.path(source_tables_dir, "saem_sensitivity_summary_oral_2cmt.csv")
if (file.exists(saem_path)) {
  saem_summary <- readr::read_csv(saem_path, show_col_types = FALSE, progress = FALSE)
}

candidate_plan <- NULL
candidate_plan_path <- file.path(source_tables_dir, "oral_2cmt_base_model_candidate_plan.csv")
if (file.exists(candidate_plan_path)) {
  candidate_plan <- readr::read_csv(candidate_plan_path, show_col_types = FALSE, progress = FALSE)
}

required_cols <- c(
  "candidate_id", "estimator", "iiv_structure", "residual_error",
  "fit_success", "fit_valid", "OBJF", "AIC", "BIC"
)
missing_cols <- setdiff(required_cols, names(comparison))
if (length(missing_cols) > 0) {
  stop("FOCEi comparison table is missing required columns: ", paste(missing_cols, collapse = ", "))
}


## ----candidate-summary--------------------------------------------------------
comparison2 <- comparison %>%
  mutate(
    fit_success_bool = as_bool(fit_success),
    fit_valid_bool = as_bool(fit_valid),
    OBJF_num = clean_metric(safe_numeric(OBJF)),
    AIC_num = clean_metric(safe_numeric(AIC)),
    BIC_num = clean_metric(safe_numeric(BIC)),
    runtime_min_num = if ("runtime_min" %in% names(.)) clean_metric(safe_numeric(runtime_min)) else NA_real_,
    valid_for_selection = fit_success_bool & fit_valid_bool & is.finite(BIC_num) & is.finite(AIC_num) & is.finite(OBJF_num)
  )

valid_candidates <- comparison2 %>% filter(valid_for_selection)
if (nrow(valid_candidates) == 0) {
  stop("No valid FOCEi candidates available for IIV/RUV/FOCEI selection.")
}

selected_candidate_id <- selected_summary$candidate_id[1]
if (is.na(selected_candidate_id) || !nzchar(selected_candidate_id)) {
  selected_candidate_id <- valid_candidates %>% arrange(BIC_num) %>% slice(1) %>% pull(candidate_id)
}

best_bic <- min(valid_candidates$BIC_num, na.rm = TRUE)
best_aic <- min(valid_candidates$AIC_num, na.rm = TRUE)
best_objf <- min(valid_candidates$OBJF_num, na.rm = TRUE)
best_bic_candidate_id <- valid_candidates %>% arrange(BIC_num) %>% slice(1) %>% pull(candidate_id)

candidate_model_summary <- comparison2 %>%
  mutate(
    delta_BIC = BIC_num - best_bic,
    delta_AIC = AIC_num - best_aic,
    delta_OBJF = OBJF_num - best_objf,
    bic_rank = ifelse(valid_for_selection, rank(BIC_num, ties.method = "first"), NA_real_),
    aic_rank = ifelse(valid_for_selection, rank(AIC_num, ties.method = "first"), NA_real_),
    objf_rank = ifelse(valid_for_selection, rank(OBJF_num, ties.method = "first"), NA_real_),
    selected = candidate_id == selected_candidate_id,
    decision = case_when(
      selected ~ "SELECTED",
      !fit_success_bool ~ "REJECTED_fit_failed",
      !fit_valid_bool ~ "REJECTED_invalid_fit",
      !is.finite(BIC_num) ~ "REJECTED_nonfinite_selection_metric",
      TRUE ~ "NOT_SELECTED"
    ),
    selection_basis = params$selection_rule
  ) %>%
  arrange(desc(selected), BIC_num)

write_csv_safe(candidate_model_summary, file.path(out_dirs$tables, "candidate_model_summary.csv"))

candidate_model_summary %>%
  select(candidate_id, iiv_structure, residual_error, fit_success, fit_valid, OBJF, AIC, BIC, delta_BIC, selected, decision)


## ----iiv-summary--------------------------------------------------------------
iiv_model_comparison <- candidate_model_summary %>%
  filter(valid_for_selection) %>%
  group_by(iiv_structure) %>%
  arrange(BIC_num, .by_group = TRUE) %>%
  summarise(
    n_ruv_candidates = n(),
    best_candidate_id = first(candidate_id),
    best_residual_error = first(residual_error),
    best_OBJF = first(OBJF_num),
    best_AIC = first(AIC_num),
    best_BIC = first(BIC_num),
    best_delta_BIC = first(delta_BIC),
    selected_iiv_structure = any(selected),
    .groups = "drop"
  ) %>%
  arrange(best_BIC)

iiv_model_comparison <- iiv_model_comparison %>%
  mutate(
    iiv_rank_by_BIC = row_number(),
    decision = if_else(selected_iiv_structure, "SELECTED_IIV_STRUCTURE", "NOT_SELECTED")
  )

write_csv_safe(iiv_model_comparison, file.path(out_dirs$tables, "iiv_model_comparison.csv"))
iiv_model_comparison


## ----ruv-summary--------------------------------------------------------------
ruv_model_comparison <- candidate_model_summary %>%
  filter(valid_for_selection) %>%
  group_by(residual_error) %>%
  arrange(BIC_num, .by_group = TRUE) %>%
  summarise(
    n_iiv_candidates = n(),
    best_candidate_id = first(candidate_id),
    best_iiv_structure = first(iiv_structure),
    best_OBJF = first(OBJF_num),
    best_AIC = first(AIC_num),
    best_BIC = first(BIC_num),
    best_delta_BIC = first(delta_BIC),
    selected_ruv_structure = any(selected),
    .groups = "drop"
  ) %>%
  arrange(best_BIC)

ruv_model_comparison <- ruv_model_comparison %>%
  mutate(
    ruv_rank_by_BIC = row_number(),
    decision = if_else(selected_ruv_structure, "SELECTED_RUV_STRUCTURE", "NOT_SELECTED")
  )

write_csv_safe(ruv_model_comparison, file.path(out_dirs$tables, "ruv_model_comparison.csv"))
ruv_model_comparison


## ----final-selection----------------------------------------------------------
selected_row <- candidate_model_summary %>% filter(selected) %>% slice(1)
if (nrow(selected_row) == 0) {
  stop("Selected candidate from selected_summary was not found in candidate comparison table: ", selected_candidate_id)
}

selection_consistency <- if (identical(selected_candidate_id, best_bic_candidate_id)) {
  "selected_candidate_matches_lowest_BIC_valid_FOCEi_candidate"
} else {
  "selected_candidate_does_not_match_lowest_BIC_review_required"
}

selected_fit_source <- file.path(source_fits_dir, "selected_focei_base_model_oral_2cmt.rds")
selected_fit_destination <- file.path(out_dirs$fits, "oral_2cmt_iiv_ruv_focei_selected_fit.rds")

fit_copy_status <- "not_requested"
if (isTRUE(params$copy_selected_fit)) {
  required_file(selected_fit_source, "Selected FOCEi base model fit")
  ok <- file.copy(selected_fit_source, selected_fit_destination, overwrite = TRUE)
  fit_copy_status <- if (isTRUE(ok)) "copied" else "copy_failed"
}

final_iiv_ruv_selection <- selected_row %>%
  transmute(
    selected_candidate_id = candidate_id,
    model = "Oral_2CMT",
    structural_model = "oral two-compartment model with first-order absorption",
    estimator = estimator,
    iiv_structure = iiv_structure,
    residual_error = residual_error,
    selection_rule = params$selection_rule,
    selection_consistency = selection_consistency,
    OBJF = OBJF_num,
    AIC = AIC_num,
    BIC = BIC_num,
    delta_BIC = delta_BIC,
    fit_success = fit_success_bool,
    fit_valid = fit_valid_bool,
    fit_validity_notes = if ("fit_validity_notes" %in% names(.)) fit_validity_notes else NA_character_,
    selected_fit_source = selected_fit_source,
    selected_fit_destination = ifelse(isTRUE(params$copy_selected_fit), selected_fit_destination, NA_character_),
    selected_fit_copy_status = fit_copy_status,
    downstream_role = "final IIV/RUV/FOCEI structure for classical oral 2CMT validation"
  )

write_csv_safe(final_iiv_ruv_selection, file.path(out_dirs$tables, "final_iiv_ruv_selection.csv"))
final_iiv_ruv_selection


## ----parameter-estimates------------------------------------------------------
selected_summary_row <- selected_summary %>% slice(1)
estimate_cols <- names(selected_summary_row)[stringr::str_detect(names(selected_summary_row), "_est$")]

parameter_estimates_from_summary <- tibble(
  parameter = stringr::str_remove(estimate_cols, "_est$"),
  estimate = vapply(estimate_cols, function(nm) safe_numeric(selected_summary_row[[nm]][1]), numeric(1)),
  source = "selected_focei_base_model_summary_oral_2cmt.csv"
) %>%
  filter(!is.na(estimate)) %>%
  mutate(
    parameter_class = case_when(
      parameter %in% c("CL", "Vc", "Q", "Vp", "KA") ~ "structural_fixed_effect_or_typical_value",
      parameter %in% c("prop_sd", "add_sd") ~ "residual_error",
      TRUE ~ "other"
    ),
    plausibility_flag = case_when(
      parameter %in% c("CL", "Vc", "Q", "Vp", "KA") & estimate <= 0 ~ "review_nonpositive_structural_parameter",
      parameter %in% c("prop_sd", "add_sd") & estimate < 0 ~ "review_negative_residual_error",
      TRUE ~ "ok"
    )
  )

write_csv_safe(parameter_estimates_from_summary, file.path(out_dirs$tables, "parameter_estimates.csv"))

# Preserve the original fit table as an input-derived table for traceability.
write_csv_safe(selected_fit_table, file.path(out_dirs$tables, "selected_focei_fit_table_source_copy.csv"))

parameter_estimates_from_summary


## ----omega-sigma--------------------------------------------------------------
fit_obj <- NULL
fit_load_status <- "not_loaded"
if (file.exists(selected_fit_source)) {
  fit_obj <- tryCatch(readRDS(selected_fit_source), error = function(e) e)
  fit_load_status <- if (inherits(fit_obj, "error")) paste("load_failed:", fit_obj$message) else "loaded"
}

if (!inherits(fit_obj, "error") && !is.null(fit_obj)) {
  omega_summary <- try_extract_component(fit_obj, "omega")
  sigma_summary_from_fit <- try_extract_component(fit_obj, "sigma")
} else {
  omega_summary <- tibble(
    component = "omega", row = NA_character_, col = NA_character_, value = NA_real_,
    source = "fit_not_loaded", note = fit_load_status
  )
  sigma_summary_from_fit <- tibble(
    component = "sigma", row = NA_character_, col = NA_character_, value = NA_real_,
    source = "fit_not_loaded", note = fit_load_status
  )
}

sigma_summary_from_selected_summary <- parameter_estimates_from_summary %>%
  filter(parameter %in% c("prop_sd", "add_sd")) %>%
  transmute(
    component = "sigma_or_residual_error_sd",
    row = parameter,
    col = NA_character_,
    value = estimate,
    source = "selected_focei_base_model_summary_oral_2cmt.csv",
    note = "residual error standard deviation estimate from selected summary"
  )

sigma_summary <- bind_rows(sigma_summary_from_selected_summary, sigma_summary_from_fit)

write_csv_safe(omega_summary, file.path(out_dirs$tables, "omega_summary.csv"))
write_csv_safe(sigma_summary, file.path(out_dirs$tables, "sigma_summary.csv"))

omega_summary
sigma_summary


## ----convergence-summary------------------------------------------------------
convergence_summary <- candidate_model_summary %>%
  transmute(
    candidate_id,
    estimator,
    iiv_structure,
    residual_error,
    fit_success = fit_success_bool,
    fit_valid = fit_valid_bool,
    valid_for_selection,
    fit_validity_notes = if ("fit_validity_notes" %in% names(.)) fit_validity_notes else NA_character_,
    error_message = if ("error_message" %in% names(.)) error_message else NA_character_,
    runtime_min = runtime_min_num,
    OBJF = OBJF_num,
    AIC = AIC_num,
    BIC = BIC_num,
    selected,
    decision
  )

write_csv_safe(convergence_summary, file.path(out_dirs$tables, "convergence_summary.csv"))
convergence_summary


## ----saem-summary-------------------------------------------------------------
if (!is.null(saem_summary)) {
  write_csv_safe(saem_summary, file.path(out_dirs$tables, "saem_sensitivity_summary_source_copy.csv"))
  saem_summary
} else {
  tibble(note = "SAEM sensitivity summary was not found in source stage.")
}


## ----figures------------------------------------------------------------------
valid_plot_df <- candidate_model_summary %>%
  filter(valid_for_selection) %>%
  mutate(
    candidate_label = paste(iiv_structure, residual_error, sep = " | "),
    candidate_label = reorder(candidate_label, BIC_num)
  )

p_bic <- ggplot(valid_plot_df, aes(x = candidate_label, y = BIC_num)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "FOCEi candidate comparison by BIC",
    x = "IIV structure | RUV structure",
    y = "BIC"
  ) +
  theme_bw()

ggsave(file.path(out_dirs$figures, "oral_2cmt_iiv_ruv_focei_bic_comparison.png"), p_bic, width = 9, height = 5, dpi = 300)

p_aic <- ggplot(valid_plot_df, aes(x = candidate_label, y = AIC_num)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "FOCEi candidate comparison by AIC",
    x = "IIV structure | RUV structure",
    y = "AIC"
  ) +
  theme_bw()

ggsave(file.path(out_dirs$figures, "oral_2cmt_iiv_ruv_focei_aic_comparison.png"), p_aic, width = 9, height = 5, dpi = 300)

p_objf <- ggplot(valid_plot_df, aes(x = candidate_label, y = OBJF_num)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "FOCEi candidate comparison by objective function",
    x = "IIV structure | RUV structure",
    y = "OBJF"
  ) +
  theme_bw()

ggsave(file.path(out_dirs$figures, "oral_2cmt_iiv_ruv_focei_objf_comparison.png"), p_objf, width = 9, height = 5, dpi = 300)

p_heat <- ggplot(valid_plot_df, aes(x = residual_error, y = iiv_structure, fill = BIC_num)) +
  geom_tile() +
  geom_text(aes(label = round(BIC_num, 1)), size = 3) +
  labs(
    title = "BIC by IIV and residual-error structure",
    x = "Residual unexplained variability structure",
    y = "Interindividual variability structure",
    fill = "BIC"
  ) +
  theme_bw()

ggsave(file.path(out_dirs$figures, "oral_2cmt_iiv_ruv_focei_bic_heatmap.png"), p_heat, width = 8, height = 5, dpi = 300)

p_iiv <- ggplot(iiv_model_comparison, aes(x = reorder(iiv_structure, best_BIC), y = best_BIC)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Best BIC by IIV structure",
    x = "IIV structure",
    y = "Best BIC across RUV candidates"
  ) +
  theme_bw()

ggsave(file.path(out_dirs$figures, "oral_2cmt_iiv_structure_best_bic.png"), p_iiv, width = 8, height = 5, dpi = 300)

p_ruv <- ggplot(ruv_model_comparison, aes(x = reorder(residual_error, best_BIC), y = best_BIC)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Best BIC by RUV structure",
    x = "RUV structure",
    y = "Best BIC across IIV candidates"
  ) +
  theme_bw()

ggsave(file.path(out_dirs$figures, "oral_2cmt_ruv_structure_best_bic.png"), p_ruv, width = 8, height = 5, dpi = 300)

p_bic
p_heat


## ----model-spec---------------------------------------------------------------
model_spec_lines <- c(
  "model: Oral_2CMT",
  "stage: 02_IIV_RUV_FOCEI",
  paste0("run_timestamp: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
  paste0("selected_candidate_id: ", final_iiv_ruv_selection$selected_candidate_id[1]),
  paste0("structural_model: ", final_iiv_ruv_selection$structural_model[1]),
  paste0("estimator: ", final_iiv_ruv_selection$estimator[1]),
  paste0("iiv_structure: ", final_iiv_ruv_selection$iiv_structure[1]),
  paste0("residual_error: ", final_iiv_ruv_selection$residual_error[1]),
  paste0("selection_rule: ", final_iiv_ruv_selection$selection_rule[1]),
  paste0("selection_consistency: ", final_iiv_ruv_selection$selection_consistency[1]),
  paste0("OBJF: ", final_iiv_ruv_selection$OBJF[1]),
  paste0("AIC: ", final_iiv_ruv_selection$AIC[1]),
  paste0("BIC: ", final_iiv_ruv_selection$BIC[1]),
  paste0("selected_fit: ", final_iiv_ruv_selection$selected_fit_destination[1]),
  "downstream_use: selected classical IIV/RUV/FOCEI model object for parameter uncertainty, GOF, VPC, SCM, and final qualification"
)

model_spec_path <- file.path(out_dirs$models, "oral_2cmt_iiv_ruv_focei_model_spec.yml")
writeLines(model_spec_lines, model_spec_path)

cat(paste(model_spec_lines, collapse = "\n"))


## ----manifest-----------------------------------------------------------------
output_files <- list.files(
  analysis_dir,
  recursive = TRUE,
  full.names = TRUE,
  all.files = FALSE,
  no.. = TRUE
)
output_files <- output_files[file.info(output_files)$isdir == FALSE]

output_manifest <- tibble(
  file = normalizePath(output_files, mustWork = FALSE),
  relative_file = sub(paste0(normalizePath(analysis_dir, mustWork = TRUE), "/?"), "", normalizePath(output_files, mustWork = FALSE)),
  size_bytes = file.info(output_files)$size,
  modified_time = as.character(file.info(output_files)$mtime)
)

write_csv_safe(output_manifest, file.path(out_dirs$tables, "output_manifest.csv"))

provenance <- tibble(
  field = c(
    "run_timestamp",
    "working_directory",
    "source_stage_dir",
    "selection_rule",
    "selected_candidate_id",
    "selected_iiv_structure",
    "selected_residual_error",
    "selected_estimator",
    "selection_consistency",
    "R_version",
    "nlmixr2_version",
    "nlmixr2est_version",
    "rxode2_version",
    "dplyr_version",
    "ggplot2_version",
    "readr_version"
  ),
  value = c(
    as.character(Sys.time()),
    analysis_dir,
    source_stage_dir,
    params$selection_rule,
    final_iiv_ruv_selection$selected_candidate_id[1],
    final_iiv_ruv_selection$iiv_structure[1],
    final_iiv_ruv_selection$residual_error[1],
    final_iiv_ruv_selection$estimator[1],
    final_iiv_ruv_selection$selection_consistency[1],
    R.version.string,
    safe_pkg_version("nlmixr2"),
    safe_pkg_version("nlmixr2est"),
    safe_pkg_version("rxode2"),
    safe_pkg_version("dplyr"),
    safe_pkg_version("ggplot2"),
    safe_pkg_version("readr")
  )
)

write_csv_safe(provenance, file.path(out_dirs$tables, "run_provenance.csv"))

# Lightweight README for this stage.
readme_lines <- c(
  "# Oral 2CMT IIV / RUV / FOCEI",
  "",
  "This folder formalizes the classical random-effects and residual-error model-selection step for the oral two-compartment PopPK workflow.",
  "",
  "The script reads existing FOCEi candidate fits and comparison tables from `../01_Base_Model_Development` and does not silently refit or overwrite validated analyses.",
  "",
  "## Key outputs",
  "",
  "- `Tables/candidate_model_summary.csv`",
  "- `Tables/iiv_model_comparison.csv`",
  "- `Tables/ruv_model_comparison.csv`",
  "- `Tables/final_iiv_ruv_selection.csv`",
  "- `Tables/parameter_estimates.csv`",
  "- `Tables/omega_summary.csv`",
  "- `Tables/sigma_summary.csv`",
  "- `Tables/convergence_summary.csv`",
  "- `Models/oral_2cmt_iiv_ruv_focei_model_spec.yml`",
  "- `Fits/oral_2cmt_iiv_ruv_focei_selected_fit.rds`",
  "",
  "## Selection rule",
  "",
  paste0("Selected by: `", params$selection_rule, "`."),
  "",
  "## Final selection",
  "",
  paste0("Selected candidate: `", final_iiv_ruv_selection$selected_candidate_id[1], "`."),
  paste0("IIV structure: `", final_iiv_ruv_selection$iiv_structure[1], "`."),
  paste0("RUV structure: `", final_iiv_ruv_selection$residual_error[1], "`."),
  paste0("Estimator: `", final_iiv_ruv_selection$estimator[1], "`."),
  ""
)
writeLines(readme_lines, file.path(analysis_dir, "README.md"))

output_manifest
provenance


## ----final-interpretation-----------------------------------------------------
final_interpretation <- tibble(
  item = c(
    "stage_status",
    "selected_candidate_id",
    "selected_iiv_structure",
    "selected_ruv_structure",
    "selected_estimator",
    "selection_rule",
    "selection_consistency",
    "recommended_downstream_action"
  ),
  result = c(
    "COMPLETE",
    final_iiv_ruv_selection$selected_candidate_id[1],
    final_iiv_ruv_selection$iiv_structure[1],
    final_iiv_ruv_selection$residual_error[1],
    final_iiv_ruv_selection$estimator[1],
    final_iiv_ruv_selection$selection_rule[1],
    final_iiv_ruv_selection$selection_consistency[1],
    "Use selected IIV/RUV/FOCEI artifact for downstream classical validation; proceed to Classical NPDE development after confirming this stage output."
  )
)

write_csv_safe(final_interpretation, file.path(out_dirs$tables, "final_iiv_ruv_focei_interpretation.csv"))
final_interpretation


## ----session-info-------------------------------------------------------------
session_lines <- capture.output(sessionInfo())
writeLines(session_lines, file.path(out_dirs$logs, "session_info.txt"))
cat(paste(session_lines, collapse = "\n"))

