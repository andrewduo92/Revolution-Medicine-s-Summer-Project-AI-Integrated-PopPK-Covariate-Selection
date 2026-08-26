# ============================================================
# Model Validation App v0.5
# Data Checkout v1
#
# Non-destructive preparation of a PopPK analysis dataset.
# Source data are never overwritten. Checkout rules, audit trail,
# summaries, and the checked-out dataset are saved separately.
# ============================================================

.dc_core_columns <- function() {
  c(
    "STUDYID", "SITEID", "SUBJID", "USUBJID", "ARM", "ID",
    "DAY", "NOMTIME", "TIME", "TAD", "DOSESEQ", "DV", "AMT",
    "EVID", "CMT", "MDV", "ROUTE", "DOSE_LEVEL", "SOURCE"
  )
}

.dc_id_column <- function(data) {
  hit <- intersect(c("ID", "USUBJID", "SUBJID"), names(data))
  if (!length(hit)) stop("Data Checkout requires ID, USUBJID, or SUBJID.")
  hit[[1]]
}

.dc_first_nonmissing <- function(x) {
  z <- x[!is.na(x)]
  if (!length(z)) return(NA)
  z[[1]]
}

.dc_rule_text <- function(column, operator, value = "") {
  if (operator %in% c("is missing", "is not missing")) {
    paste(column, operator)
  } else {
    paste(column, operator, value)
  }
}

.dc_coerce_values <- function(x, template) {
  x <- trimws(x)
  if (is.numeric(template)) {
    out <- suppressWarnings(as.numeric(x))
    if (any(is.na(out) & nzchar(x))) stop("Rule value must be numeric for this column.")
    return(out)
  }
  if (is.logical(template)) {
    low <- tolower(x)
    out <- ifelse(low %in% c("true", "t", "1", "yes"), TRUE,
                  ifelse(low %in% c("false", "f", "0", "no"), FALSE, NA))
    if (any(is.na(out) & nzchar(x))) stop("Rule value must be TRUE/FALSE for this column.")
    return(out)
  }
  as.character(x)
}

.dc_match_rule <- function(x, operator, value) {
  if (operator == "is missing") return(is.na(x))
  if (operator == "is not missing") return(!is.na(x))

  raw_values <- trimws(unlist(strsplit(value, ",", fixed = TRUE)))
  raw_values <- raw_values[nzchar(raw_values)]
  values <- .dc_coerce_values(raw_values, x)

  if (operator %in% c("between", "not between") && length(values) != 2) {
    stop("Between rules require two comma-separated values, e.g. 18,90.")
  }
  if (!length(values)) stop("Enter a rule value.")

  if (operator == "==") return(!is.na(x) & x == values[[1]])
  if (operator == "!=") return(!is.na(x) & x != values[[1]])
  if (operator == ">") return(!is.na(x) & x > values[[1]])
  if (operator == ">=") return(!is.na(x) & x >= values[[1]])
  if (operator == "<") return(!is.na(x) & x < values[[1]])
  if (operator == "<=") return(!is.na(x) & x <= values[[1]])
  if (operator == "between") return(!is.na(x) & x >= values[[1]] & x <= values[[2]])
  if (operator == "not between") return(!is.na(x) & !(x >= values[[1]] & x <= values[[2]]))
  if (operator == "in") return(!is.na(x) & x %in% values)
  if (operator == "not in") return(!is.na(x) & !(x %in% values))

  stop("Unsupported operator: ", operator)
}

.dc_subject_snapshot <- function(data) {

  id_col <- .dc_id_column(data)

  ids <- unique(
    data[[id_col]]
  )

  out <- data.frame(
    ids,
    stringsAsFactors = FALSE
  )

  names(out)[1] <- id_col

  for (
    nm in setdiff(
      names(data),
      id_col
    )
  ) {

    vals <- lapply(
      ids,
      function(id) {

        .dc_first_nonmissing(
          data[
            data[[id_col]] == id,
            nm
          ]
        )
      }
    )

    vals <- unlist(
      vals,
      recursive = FALSE,
      use.names = FALSE
    )

    if (
      is.numeric(
        data[[nm]]
      )
    ) {
      vals <- suppressWarnings(
        as.numeric(vals)
      )
    }

    out[[nm]] <- vals
  }

  out
}


.dc_continuous_summary <- function(data) {
  nms <- names(data)[vapply(data, is.numeric, logical(1))]
  if (!length(nms)) return(data.frame())

  do.call(rbind, lapply(nms, function(nm) {
    x <- data[[nm]]
    data.frame(
      variable = nm,
      N = sum(!is.na(x)),
      missing = sum(is.na(x)),
      mean = if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE),
      sd = if (sum(!is.na(x)) < 2) NA_real_ else stats::sd(x, na.rm = TRUE),
      median = if (all(is.na(x))) NA_real_ else stats::median(x, na.rm = TRUE),
      min = if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE),
      max = if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  }))
}

.dc_categorical_summary <- function(data) {
  nms <- names(data)[vapply(data, function(x) {
    is.character(x) || is.factor(x) || is.logical(x) || length(unique(x[!is.na(x)])) <= 10
  }, logical(1))]

  rows <- list()
  k <- 0L
  for (nm in nms) {
    tab <- table(data[[nm]], useNA = "ifany")
    if (!length(tab)) next
    for (j in seq_along(tab)) {
      k <- k + 1L
      rows[[k]] <- data.frame(
        variable = nm,
        level = names(tab)[j],
        n = as.integer(tab[j]),
        percent = 100 * as.integer(tab[j]) / nrow(data),
        stringsAsFactors = FALSE
      )
    }
  }
  if (!length(rows)) return(data.frame())
  do.call(rbind, rows)
}

.dc_missingness <- function(data) {
  data.frame(
    variable = names(data),
    missing_n = vapply(data, function(x) sum(is.na(x)), numeric(1)),
    missing_percent = vapply(data, function(x) 100 * mean(is.na(x)), numeric(1)),
    stringsAsFactors = FALSE
  )
}

.dc_apply_checkout <- function(data, subject_rules, subject_logic,
                               record_rules, excluded_covariates,
                               protect_doses = TRUE) {
  id_col <- .dc_id_column(data)
  working <- data
  audit <- list()
  a <- 0L

  # Subject rules use the first non-missing value per subject.
  if (nrow(subject_rules)) {
    subj <- .dc_subject_snapshot(working)
    matches <- vector("list", nrow(subject_rules))

    for (i in seq_len(nrow(subject_rules))) {
      r <- subject_rules[i, , drop = FALSE]
      if (!r$column %in% names(subj)) next
      matches[[i]] <- .dc_match_rule(subj[[r$column]], r$operator, r$value)
    }

    valid <- vapply(matches, length, integer(1)) == nrow(subj)
    matches <- matches[valid]
    used_rules <- subject_rules[valid, , drop = FALSE]

    if (length(matches)) {
      mat <- do.call(cbind, matches)
      if (is.null(dim(mat))) mat <- matrix(mat, ncol = 1)
      exclude_subject <- if (identical(subject_logic, "ALL")) {
        apply(mat, 1, all)
      } else {
        apply(mat, 1, any)
      }

      excluded_ids <- subj[[id_col]][exclude_subject]

      for (i in seq_len(nrow(used_rules))) {
        hit <- mat[, i] & exclude_subject
        if (any(hit)) {
          for (id in subj[[id_col]][hit]) {
            a <- a + 1L
            audit[[a]] <- data.frame(
              ID = as.character(id), TIME = NA_real_, scope = "Subject",
              reason = used_rules$label[i], stringsAsFactors = FALSE
            )
          }
        }
      }

      working <- working[!(working[[id_col]] %in% excluded_ids), , drop = FALSE]
    }
  }

  # Record rules can remove matching rows or whole subjects.
  if (nrow(record_rules) && nrow(working)) {
    for (i in seq_len(nrow(record_rules))) {
      r <- record_rules[i, , drop = FALSE]
      if (!r$column %in% names(working)) next

      hit <- .dc_match_rule(working[[r$column]], r$operator, r$value)

      if (isTRUE(protect_doses) && "EVID" %in% names(working) && r$action == "Matching records") {
        hit[!is.na(working$EVID) & working$EVID == 1] <- FALSE
      }

      if (r$action == "Entire subject") {
        ids <- unique(working[[id_col]][hit])
        if (length(ids)) {
          for (id in ids) {
            a <- a + 1L
            audit[[a]] <- data.frame(
              ID = as.character(id), TIME = NA_real_, scope = "Subject",
              reason = r$label, stringsAsFactors = FALSE
            )
          }
          working <- working[!(working[[id_col]] %in% ids), , drop = FALSE]
        }
      } else {
        idx <- which(hit)
        if (length(idx)) {
          tm <- if ("TIME" %in% names(working)) working$TIME[idx] else rep(NA_real_, length(idx))
          for (j in seq_along(idx)) {
            a <- a + 1L
            audit[[a]] <- data.frame(
              ID = as.character(working[[id_col]][idx[j]]),
              TIME = suppressWarnings(as.numeric(tm[j])),
              scope = "Record", reason = r$label, stringsAsFactors = FALSE
            )
          }
          working <- working[-idx, , drop = FALSE]
        }
      }
    }
  }

  core <- intersect(.dc_core_columns(), names(working))
  removable <- setdiff(excluded_covariates, core)
  working <- working[, setdiff(names(working), removable), drop = FALSE]

  audit_df <- if (length(audit)) do.call(rbind, audit) else data.frame(
    ID = character(), TIME = numeric(), scope = character(), reason = character(),
    stringsAsFactors = FALSE
  )

  list(data = working, audit = audit_df)
}

.dc_quality_checks <- function(data) {
  id_col <- tryCatch(.dc_id_column(data), error = function(e) NA_character_)
  checks <- list()
  add <- function(check, status, detail) {
    checks[[length(checks) + 1L]] <<- data.frame(
      check = check, status = status, detail = detail, stringsAsFactors = FALSE
    )
  }

  add("Subject identifier", ifelse(is.na(id_col), "FAIL", "PASS"),
      ifelse(is.na(id_col), "No ID/USUBJID/SUBJID column", paste("Using", id_col)))

  if ("TIME" %in% names(data)) {
    nneg <- sum(data$TIME < 0, na.rm = TRUE)
    add("Non-negative TIME", ifelse(nneg == 0, "PASS", "WARN"), paste(nneg, "negative TIME records"))
  }

  if (all(c("EVID", "AMT") %in% names(data))) {
    bad <- sum(data$EVID == 1 & (is.na(data$AMT) | data$AMT <= 0), na.rm = TRUE)
    add("Dose records have AMT", ifelse(bad == 0, "PASS", "WARN"), paste(bad, "dose records without positive AMT"))
  }

  if (all(c("EVID", "DV") %in% names(data))) {
    bad <- sum(data$EVID == 0 & is.na(data$DV), na.rm = TRUE)
    add("Observation records have DV", ifelse(bad == 0, "PASS", "WARN"), paste(bad, "observation records with missing DV"))
  }

  if ("DV" %in% names(data)) {
    bad <- sum(data$DV < 0, na.rm = TRUE)
    add("Non-negative DV", ifelse(bad == 0, "PASS", "WARN"), paste(bad, "negative DV values"))
  }

  eta_cols <- grep("^ETA(_|$)", names(data), value = TRUE, ignore.case = TRUE)
  add("No ETA leakage", ifelse(length(eta_cols) == 0, "PASS", "WARN"),
      ifelse(length(eta_cols), paste("Found:", paste(eta_cols, collapse = ", ")), "No ETA columns detected"))

  if (all(c(id_col, "TIME", "EVID", "CMT") %in% names(data))) {
    key <- paste(data[[id_col]], data$TIME, data$EVID, data$CMT, sep = "|")
    ndupe <- sum(duplicated(key))
    add("Duplicate event keys", ifelse(ndupe == 0, "PASS", "WARN"), paste(ndupe, "duplicate ID/TIME/EVID/CMT rows"))
  }

  do.call(rbind, checks)
}


data_checkout_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tabPanel(
    "02 Data Checkout",
    br(),
    shiny::div(
      class = "section-card",
      shiny::h4("02 Data Checkout"),
      shiny::p(
        "Turn the inspected PopPK dataset into a documented analysis dataset without overwriting the source."
      ),
      shiny::p(
        class = "subtle",
        "Designed for longitudinal PopPK data such as STUDYID, SITEID, SUBJID, USUBJID, ARM, ID, DAY, NOMTIME, TIME, TAD, DOSESEQ, DV, AMT, EVID, CMT, MDV, ROUTE, DOSE_LEVEL, SOURCE, plus covariates."
      )
    ),

    shiny::tabsetPanel(
      id = ns("checkout_tabs"),

      shiny::tabPanel(
        "Summary",
        br(),
        shiny::fluidRow(
          shiny::column(3, shiny::div(class = "section-card", shiny::h5("Subjects"), shiny::h3(shiny::textOutput(ns("n_subjects"), inline = TRUE)))),
          shiny::column(3, shiny::div(class = "section-card", shiny::h5("Records"), shiny::h3(shiny::textOutput(ns("n_records"), inline = TRUE)))),
          shiny::column(3, shiny::div(class = "section-card", shiny::h5("Observations"), shiny::h3(shiny::textOutput(ns("n_observations"), inline = TRUE)))),
          shiny::column(3, shiny::div(class = "section-card", shiny::h5("Dose records"), shiny::h3(shiny::textOutput(ns("n_doses"), inline = TRUE))))
        ),
        shiny::fluidRow(
          shiny::column(
            5,
            shiny::div(
              class = "section-card",
              shiny::h4("Distribution viewer"),
              shiny::selectInput(ns("summary_variable"), "Variable", choices = NULL),
              shiny::plotOutput(ns("summary_plot"), height = "280px")
            )
          ),
          shiny::column(
            7,
            shiny::div(class = "section-card", shiny::h4("Continuous summary"), DT::DTOutput(ns("continuous_summary")))
          )
        ),
        shiny::fluidRow(
          shiny::column(6, shiny::div(class = "section-card", shiny::h4("Categorical summary"), DT::DTOutput(ns("categorical_summary")))),
          shiny::column(6, shiny::div(class = "section-card", shiny::h4("Missingness"), DT::DTOutput(ns("missingness"))))
        ),
        shiny::div(class = "section-card", shiny::h4("PopPK data-quality checks"), DT::DTOutput(ns("quality_checks")))
      ),

      shiny::tabPanel(
        "Subject Selection",
        br(),
        shiny::fluidRow(
          shiny::column(
            4,
            shiny::div(
              class = "section-card",
              shiny::h4("Add subject exclusion rule"),
              shiny::selectInput(ns("subject_column"), "Column", choices = NULL),
              shiny::selectInput(ns("subject_operator"), "Operator", choices = c("==", "!=", ">", ">=", "<", "<=", "between", "not between", "in", "not in", "is missing", "is not missing")),
              shiny::textInput(ns("subject_value"), "Value", ""),
              shiny::p(class = "subtle", "Examples: SEX == 0, AGE > 90, ARM == 2, CRCL between 30,60."),
              shiny::actionButton(ns("add_subject_rule"), "Add rule", class = "btn-primary"),
              shiny::radioButtons(ns("subject_logic"), "Exclude when", choices = c("ANY rule matches" = "ANY", "ALL rules match" = "ALL"), selected = "ANY")
            )
          ),
          shiny::column(
            8,
            shiny::div(
              class = "section-card",
              shiny::h4("Subject exclusion rules"),
              DT::DTOutput(ns("subject_rules_table")),
              shiny::actionButton(ns("remove_subject_rule"), "Remove selected"),
              shiny::actionButton(ns("clear_subject_rules"), "Clear all")
            )
          )
        )
      ),

      shiny::tabPanel(
        "Record Selection",
        br(),
        shiny::fluidRow(
          shiny::column(
            4,
            shiny::div(
              class = "section-card",
              shiny::h4("Add record exclusion rule"),
              shiny::selectInput(ns("record_column"), "Column", choices = NULL),
              shiny::selectInput(ns("record_operator"), "Operator", choices = c("==", "!=", ">", ">=", "<", "<=", "between", "not between", "in", "not in", "is missing", "is not missing")),
              shiny::textInput(ns("record_value"), "Value", ""),
              shiny::selectInput(ns("record_action"), "Action", choices = c("Exclude matching records only" = "Matching records", "Exclude entire subject if any record matches" = "Entire subject")),
              shiny::checkboxInput(ns("protect_doses"), "Protect dose records from record-only filters", TRUE),
              shiny::p(class = "subtle", "Example: TIME > 24 removes observations after 24 h while retaining the subject."),
              shiny::actionButton(ns("add_record_rule"), "Add rule", class = "btn-primary")
            )
          ),
          shiny::column(
            8,
            shiny::div(
              class = "section-card",
              shiny::h4("Record exclusion rules"),
              DT::DTOutput(ns("record_rules_table")),
              shiny::actionButton(ns("remove_record_rule"), "Remove selected"),
              shiny::actionButton(ns("clear_record_rules"), "Clear all")
            )
          )
        )
      ),

      shiny::tabPanel(
        "Covariates",
        br(),
        shiny::div(
          class = "section-card",
          shiny::h4("Covariate selection"),
          shiny::p("Structural PopPK columns are protected. Select a non-core row and remove it from the checked-out analysis dataset."),
          DT::DTOutput(ns("covariate_table")),
          shiny::actionButton(ns("remove_covariate"), "Remove selected"),
          shiny::actionButton(ns("restore_covariates"), "Restore all")
        )
      ),

      shiny::tabPanel(
        "Review & Apply",
        br(),
        shiny::fluidRow(
          shiny::column(6, shiny::div(class = "section-card", shiny::h4("Before / after"), DT::DTOutput(ns("impact_table")))),
          shiny::column(
            6,
            shiny::div(
              class = "section-card",
              shiny::h4("Distribution comparison"),
              shiny::selectInput(ns("compare_variable"), "Variable", choices = NULL),
              shiny::plotOutput(ns("compare_plot"), height = "260px")
            )
          )
        ),
        shiny::div(class = "section-card", shiny::h4("Exclusion audit"), DT::DTOutput(ns("audit_table"))),
        shiny::div(
          class = "section-card",
          shiny::h4("Apply checkout"),
          shiny::p("Applying creates a new checked-out CSV plus rules, summaries, and an exclusion audit. The source dataset is not overwritten."),
          shiny::actionButton(ns("reset_checkout"), "Reset all rules"),
          shiny::actionButton(ns("apply_checkout"), "Apply checkout + save", class = "btn-primary"),
          br(), br(),
          shiny::verbatimTextOutput(ns("checkout_status"))
        )
      )
    )
  )
}


data_checkout_server <- function(id, source_data, project_name, app_root) {
  shiny::moduleServer(id, function(input, output, session) {
    subject_rules <- shiny::reactiveVal(data.frame(
      column = character(), operator = character(), value = character(), label = character(),
      stringsAsFactors = FALSE
    ))
    record_rules <- shiny::reactiveVal(data.frame(
      column = character(), operator = character(), value = character(), action = character(), label = character(),
      stringsAsFactors = FALSE
    ))
    excluded_covariates <- shiny::reactiveVal(character())
    status <- shiny::reactiveVal("No checkout has been applied yet.")
    result <- shiny::reactiveVal(NULL)

    data_now <- shiny::reactive({
      x <- source_data()
      shiny::req(!is.null(x), is.data.frame(x), nrow(x) > 0)
      x
    })

    shiny::observeEvent(data_now(), {
      nms <- names(data_now())
      shiny::updateSelectInput(session, "summary_variable", choices = nms, selected = intersect(c("DV", "TIME", "WT", "AGE"), nms)[1])
      shiny::updateSelectInput(session, "compare_variable", choices = nms, selected = intersect(c("DV", "TIME", "WT", "AGE"), nms)[1])
      shiny::updateSelectInput(session, "subject_column", choices = nms, selected = intersect(c("SEX", "AGE", "ARM", "ID"), nms)[1])
      shiny::updateSelectInput(session, "record_column", choices = nms, selected = intersect(c("TIME", "TAD", "ARM", "DV"), nms)[1])
    }, ignoreInit = FALSE)

    output$n_subjects <- shiny::renderText({
      x <- data_now(); id <- .dc_id_column(x); length(unique(x[[id]]))
    })
    output$n_records <- shiny::renderText(nrow(data_now()))
    output$n_observations <- shiny::renderText({
      x <- data_now(); if ("EVID" %in% names(x)) sum(x$EVID == 0, na.rm = TRUE) else if ("MDV" %in% names(x)) sum(x$MDV == 0, na.rm = TRUE) else NA_integer_
    })
    output$n_doses <- shiny::renderText({
      x <- data_now(); if ("EVID" %in% names(x)) sum(x$EVID == 1, na.rm = TRUE) else if ("AMT" %in% names(x)) sum(!is.na(x$AMT) & x$AMT > 0) else NA_integer_
    })

    output$continuous_summary <- DT::renderDT({
      DT::datatable(.dc_continuous_summary(data_now()), rownames = FALSE, options = list(scrollX = TRUE, pageLength = 10))
    })
    output$categorical_summary <- DT::renderDT({
      DT::datatable(.dc_categorical_summary(data_now()), rownames = FALSE, options = list(scrollX = TRUE, pageLength = 10))
    })
    output$missingness <- DT::renderDT({
      DT::datatable(.dc_missingness(data_now()), rownames = FALSE, options = list(scrollX = TRUE, pageLength = 10))
    })
    output$quality_checks <- DT::renderDT({
      DT::datatable(.dc_quality_checks(data_now()), rownames = FALSE, options = list(dom = "t", scrollX = TRUE))
    })

    output$summary_plot <- shiny::renderPlot({
      x <- data_now(); nm <- input$summary_variable; shiny::req(nm %in% names(x)); v <- x[[nm]]
      if (is.numeric(v) && length(unique(v[!is.na(v)])) > 10) {
        graphics::hist(v, main = nm, xlab = nm, breaks = "FD")
      } else {
        graphics::barplot(table(v, useNA = "ifany"), main = nm, ylab = "Count", las = 2)
      }
    })

    shiny::observeEvent(input$add_subject_rule, {
      x <- data_now(); shiny::req(input$subject_column %in% names(x))
      err <- tryCatch({ .dc_match_rule(x[[input$subject_column]], input$subject_operator, input$subject_value); NULL }, error = function(e) e)
      if (!is.null(err)) { shiny::showNotification(conditionMessage(err), type = "error"); return() }
      r <- subject_rules()
      r <- rbind(r, data.frame(
        column = input$subject_column, operator = input$subject_operator, value = input$subject_value,
        label = .dc_rule_text(input$subject_column, input$subject_operator, input$subject_value), stringsAsFactors = FALSE
      ))
      subject_rules(r)
    })

    output$subject_rules_table <- DT::renderDT({
      DT::datatable(subject_rules(), rownames = FALSE, selection = "single", options = list(dom = "t", scrollX = TRUE))
    })
    shiny::observeEvent(input$remove_subject_rule, {
      idx <- input$subject_rules_table_rows_selected; if (!length(idx)) return()
      r <- subject_rules(); subject_rules(r[-idx, , drop = FALSE])
    })
    shiny::observeEvent(input$clear_subject_rules, subject_rules(subject_rules()[0, , drop = FALSE]))

    shiny::observeEvent(input$add_record_rule, {
      x <- data_now(); shiny::req(input$record_column %in% names(x))
      err <- tryCatch({ .dc_match_rule(x[[input$record_column]], input$record_operator, input$record_value); NULL }, error = function(e) e)
      if (!is.null(err)) { shiny::showNotification(conditionMessage(err), type = "error"); return() }
      r <- record_rules()
      label <- paste(.dc_rule_text(input$record_column, input$record_operator, input$record_value), "->", input$record_action)
      r <- rbind(r, data.frame(
        column = input$record_column, operator = input$record_operator, value = input$record_value,
        action = input$record_action, label = label, stringsAsFactors = FALSE
      ))
      record_rules(r)
    })

    output$record_rules_table <- DT::renderDT({
      DT::datatable(record_rules(), rownames = FALSE, selection = "single", options = list(dom = "t", scrollX = TRUE))
    })
    shiny::observeEvent(input$remove_record_rule, {
      idx <- input$record_rules_table_rows_selected; if (!length(idx)) return()
      r <- record_rules(); record_rules(r[-idx, , drop = FALSE])
    })
    shiny::observeEvent(input$clear_record_rules, record_rules(record_rules()[0, , drop = FALSE]))

    covariate_data <- shiny::reactive({
      x <- data_now(); core <- .dc_core_columns()
      data.frame(
        variable = names(x),
        class = vapply(x, function(z) class(z)[1], character(1)),
        role = ifelse(names(x) %in% core, "Protected PopPK structure", "Covariate / auxiliary"),
        included = !(names(x) %in% excluded_covariates()),
        stringsAsFactors = FALSE
      )
    })

    output$covariate_table <- DT::renderDT({
      DT::datatable(covariate_data(), rownames = FALSE, selection = "single", options = list(scrollX = TRUE, pageLength = 20))
    })
    shiny::observeEvent(input$remove_covariate, {
      idx <- input$covariate_table_rows_selected; if (!length(idx)) return()
      row <- covariate_data()[idx, , drop = FALSE]
      if (row$variable %in% .dc_core_columns()) {
        shiny::showNotification("Structural PopPK columns are protected and cannot be removed here.", type = "warning")
        return()
      }
      excluded_covariates(unique(c(excluded_covariates(), row$variable)))
    })
    shiny::observeEvent(input$restore_covariates, excluded_covariates(character()))

    preview <- shiny::reactive({
      .dc_apply_checkout(
        data = data_now(), subject_rules = subject_rules(), subject_logic = input$subject_logic,
        record_rules = record_rules(), excluded_covariates = excluded_covariates(),
        protect_doses = isTRUE(input$protect_doses)
      )
    })

    output$impact_table <- DT::renderDT({
      before <- data_now(); after <- preview()$data; idb <- .dc_id_column(before); ida <- .dc_id_column(after)
      obs_count <- function(x) if ("EVID" %in% names(x)) sum(x$EVID == 0, na.rm = TRUE) else if ("MDV" %in% names(x)) sum(x$MDV == 0, na.rm = TRUE) else NA_integer_
      dose_count <- function(x) if ("EVID" %in% names(x)) sum(x$EVID == 1, na.rm = TRUE) else if ("AMT" %in% names(x)) sum(!is.na(x$AMT) & x$AMT > 0) else NA_integer_
      tab <- data.frame(
        metric = c("Subjects", "Total records", "Observations", "Dose records", "Columns"),
        original = c(length(unique(before[[idb]])), nrow(before), obs_count(before), dose_count(before), ncol(before)),
        checked_out = c(length(unique(after[[ida]])), nrow(after), obs_count(after), dose_count(after), ncol(after)),
        stringsAsFactors = FALSE
      )
      DT::datatable(tab, rownames = FALSE, options = list(dom = "t"))
    })

    output$audit_table <- DT::renderDT({
      DT::datatable(preview()$audit, rownames = FALSE, options = list(scrollX = TRUE, pageLength = 15))
    })

    output$compare_plot <- shiny::renderPlot({
      before <- data_now(); after <- preview()$data; nm <- input$compare_variable
      shiny::req(nm %in% names(before), nm %in% names(after))
      x <- before[[nm]]; y <- after[[nm]]
      if (is.numeric(x) && length(unique(x[!is.na(x)])) > 10) {
        rng <- range(c(x, y), na.rm = TRUE)
        hx <- hist(x, plot = FALSE, breaks = 20)
        hy <- hist(y, plot = FALSE, breaks = hx$breaks)
        ymax <- max(c(hx$density, hy$density), na.rm = TRUE)
        plot(hx, freq = FALSE, main = paste(nm, "original vs checked-out"), xlab = nm, xlim = rng, ylim = c(0, ymax))
        lines(hy$mids, hy$density, type = "b")
        legend("topright", legend = c("Original histogram", "Checked-out density"), lty = c(NA, 1), pch = c(15, 1), bty = "n")
      } else {
        lev <- union(names(table(x, useNA = "ifany")), names(table(y, useNA = "ifany")))
        tx <- table(factor(x, levels = lev), useNA = "no")
        ty <- table(factor(y, levels = lev), useNA = "no")
        barplot(rbind(tx, ty), beside = TRUE, names.arg = lev, las = 2, main = paste(nm, "original vs checked-out"))
        legend("topright", legend = c("Original", "Checked-out"), pch = 15, bty = "n")
      }
    })

    shiny::observeEvent(input$reset_checkout, {
      subject_rules(subject_rules()[0, , drop = FALSE])
      record_rules(record_rules()[0, , drop = FALSE])
      excluded_covariates(character())
      status("Checkout rules reset. Source dataset unchanged.")
    })

    shiny::observeEvent(input$apply_checkout, {
      tryCatch({
        x <- preview()
        if (!nrow(x$data)) stop("Checkout would produce zero records. Adjust the exclusion rules.")

        project <- trimws(project_name())
        if (!nzchar(project)) project <- "unsaved_project"
        project_safe <- gsub("[^A-Za-z0-9._-]+", "_", project)
        run_id <- paste0("checkout_", format(Sys.time(), "%Y%m%d_%H%M%S"))

        if (identical(project_safe, "unsaved_project")) {
          out_dir <- file.path(app_root, "generated_checkouts", run_id)
        } else {
          out_dir <- file.path(app_root, "projects", project_safe, "checkout", run_id)
        }
        dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

        dataset_path <- file.path(out_dir, "checked_out_dataset.csv")
        audit_path <- file.path(out_dir, "exclusion_audit.csv")
        summary_path <- file.path(out_dir, "checkout_summary.csv")
        rules_path <- file.path(out_dir, "checkout_rules.yml")
        excluded_path <- file.path(out_dir, "excluded_covariates.csv")

        utils::write.csv(x$data, dataset_path, row.names = FALSE, na = "")
        utils::write.csv(x$audit, audit_path, row.names = FALSE, na = "")
        utils::write.csv(data.frame(variable = excluded_covariates(), stringsAsFactors = FALSE), excluded_path, row.names = FALSE)

        before <- data_now(); after <- x$data; idb <- .dc_id_column(before); ida <- .dc_id_column(after)
        summary <- data.frame(
          metric = c("subjects", "records", "columns"),
          original = c(length(unique(before[[idb]])), nrow(before), ncol(before)),
          checked_out = c(length(unique(after[[ida]])), nrow(after), ncol(after)),
          stringsAsFactors = FALSE
        )
        utils::write.csv(summary, summary_path, row.names = FALSE)

        yaml::write_yaml(list(
          project = project,
          created_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
          source_rows = nrow(before), source_columns = ncol(before),
          subject_rule_logic = input$subject_logic,
          subject_rules = split(subject_rules(), seq_len(nrow(subject_rules()))),
          record_rules = split(record_rules(), seq_len(nrow(record_rules()))),
          protect_dose_records = isTRUE(input$protect_doses),
          excluded_covariates = as.list(excluded_covariates()),
          note = "Source dataset was not overwritten. checked_out_dataset.csv is the analysis dataset produced by Data Checkout."
        ), rules_path)

        result(list(
          data = x$data,
          dataset_path = normalizePath(dataset_path, winslash = "/"),
          audit_path = normalizePath(audit_path, winslash = "/"),
          rules_path = normalizePath(rules_path, winslash = "/"),
          summary_path = normalizePath(summary_path, winslash = "/"),
          output_dir = normalizePath(out_dir, winslash = "/")
        ))

        status(paste0(
          "CHECKOUT COMPLETE\n",
          "Saved to: ", normalizePath(out_dir, winslash = "/"), "\n",
          "Subjects: ", length(unique(before[[idb]])), " -> ", length(unique(after[[ida]])), "\n",
          "Records: ", nrow(before), " -> ", nrow(after), "\n",
          "The source dataset was not overwritten."
        ))
      }, error = function(e) {
        status(paste0("ERROR: ", conditionMessage(e)))
        shiny::showNotification(conditionMessage(e), type = "error", duration = NULL)
      })
    })

    output$checkout_status <- shiny::renderText(status())
    result
  })
}


data_checkout_backend_smoke <- function() {
  d <- data.frame(
    STUDYID = "S1", SITEID = 1, SUBJID = rep(1:4, each = 3), USUBJID = rep(paste0("S1-", 1:4), each = 3),
    ARM = rep(c(1, 1, 2, 1), each = 3), ID = rep(1:4, each = 3), DAY = 1,
    NOMTIME = rep(c(0, 12, 36), 4), TIME = rep(c(0, 12, 36), 4), TAD = rep(c(0, 12, 36), 4),
    DOSESEQ = 1, DV = c(NA, 1, 0.5, NA, 2, 1, NA, 3, 2, NA, 4, 3),
    AMT = rep(c(100, 0, 0), 4), EVID = rep(c(1, 0, 0), 4), CMT = rep(c(1, 2, 2), 4),
    MDV = rep(c(1, 0, 0), 4), ROUTE = "ORAL", DOSE_LEVEL = 100, SOURCE = "SMOKE",
    SEX = rep(c(0, 1, 1, 1), each = 3), AGE = rep(c(65, 92, 70, 55), each = 3),
    WT = rep(c(60, 70, 80, 90), each = 3), stringsAsFactors = FALSE
  )

  sr <- data.frame(column = "SEX", operator = "==", value = "0", label = "SEX == 0", stringsAsFactors = FALSE)
  rr <- data.frame(column = "TIME", operator = ">", value = "24", action = "Matching records", label = "TIME > 24 -> Matching records", stringsAsFactors = FALSE)

  x <- .dc_apply_checkout(d, sr, "ANY", rr, "WT", TRUE)
  out <- data.frame(
    original_subjects = length(unique(d$ID)),
    checked_subjects = length(unique(x$data$ID)),
    original_records = nrow(d),
    checked_records = nrow(x$data),
    wt_removed = !("WT" %in% names(x$data)),
    core_preserved = all(intersect(.dc_core_columns(), names(d)) %in% names(x$data)),
    audit_rows = nrow(x$audit),
    stringsAsFactors = FALSE
  )
  out$PASS <- out$checked_subjects == 3 && out$checked_records == 6 && out$wt_removed && out$core_preserved && out$audit_rows >= 4
  out
}
