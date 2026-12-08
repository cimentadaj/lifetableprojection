#' Translatable label for an info box tab
#'
#' `shiny.semantic::tabset()` labels are fixed when the module UI is built, so
#' they would stay in the start-up language. This returns an inline output
#' that shows `text` until the server renders the translated label
#' (`create_shared_data_context()` renders `info_tab_upload_label` and
#' `info_tab_docs_label`).
#'
#' @param output_id Namespaced output id.
#' @param text Label shown before the first render.
#' @return A `span` output tag.
#' @noRd
create_info_tab_label <- function(output_id, text) {
  # Same markup as shiny::uiOutput(output_id, inline = TRUE), with a placeholder.
  shiny::span(id = output_id, class = "shiny-html-output", text)
}

#' Send translated file upload texts to the browser
#'
#' The "Browse..." button and "no file selected" placeholder of
#' `shiny.semantic::file_input()`, and the upload progress text written by
#' Shiny's JavaScript, are fixed in English. `inst/app/www/file_input_i18n.js`
#' swaps them for the texts sent here; call this after every language change.
#'
#' @param session Shiny session.
#' @param i18n Translator (already set to the session language).
#' @noRd
send_file_input_labels <- function(session, i18n) {
  session$sendCustomMessage("file-input-labels", list(
    browse = i18n$t("Browse..."),
    complete = i18n$t("Upload complete"),
    finishing = i18n$t("Finishing upload"),
    placeholder = i18n$t("no file selected")
  ))
}

#' Run a per-group estimation with a progress bar
#'
#' A run over many groups can take a minute (about 150 districts with some
#' orphanhood methods). With more than one group a progress bar says how many
#' groups are done; with a single group there is none.
#'
#' @param data Data frame to estimate, optionally with `.id`.
#' @param i18n Translator object.
#' @param run Function called as `run(progress)`, where `progress` is `NULL` or
#'   a function `(done, total)` to pass on to the backend.
#' @return The value returned by `run()`.
#' @noRd
run_with_group_progress <- function(data, i18n, run) {
  n_groups <- if (".id" %in% names(data)) length(unique(data$.id)) else 1L
  if (n_groups <= 1) {
    return(run(NULL))
  }
  shiny::withProgress(message = i18n$t("Estimating the groups"), value = 0, {
    run(function(done, total) {
      shiny::setProgress(done / total, detail = sprintf(
        i18n$t("%s of %s"), format(done, big.mark = ","), format(total, big.mark = ",")
      ))
    })
  })
}

#' Create Shared Data Context
#'
#' Sets up the upload, validation, and grouping workflow reused across the new
#' analytic modules. Returns a list of reactive helpers that modules can use to
#' access the prepared data.
#'
#' @param module_id Character identifier used only for logging context.
#' @param input Shiny input object within the module namespace.
#' @param output Shiny output object within the module namespace.
#' @param session Shiny session object within the module namespace.
#' @param i18n Translator helper.
#' @param sample_loader Optional function returning a data.frame used when the
#'   user clicks the sample data button. Defaults to the lifetable sample data.
#' @param validation_function Optional function for data validation. Defaults to validateData.
#' @return A list containing shared reactive values (data, grouping metadata,
#'   validation details, etc.).
#' @importFrom shiny reactiveVal reactive observeEvent observe isolate renderUI span
#' @importFrom dplyr distinct filter
#' @importFrom DT renderDT datatable dataTableOutput
#' @noRd
create_shared_data_context <- function(module_id, input, output, session, i18n, sample_loader = NULL, validation_function = NULL) {
  ns <- session$ns

  data_in <- reactiveVal(NULL)
  raw_data <- reactiveVal(NULL)
  raw_storage_key <- paste0("raw__", module_id)
  data_origin <- reactiveVal("none")
  group_selection_passed <- reactiveVal(FALSE)
  selected_grouping_vars <- reactiveVal(character(0))
  # Bumped on every upload so the grouping modal reopens even when the file
  # (and so every other reactive value) is unchanged, e.g. after Cancel.
  upload_count <- reactiveVal(0)

  sample_data <- if (is.null(sample_loader)) {
    handle_sample_data(i18n)
  } else {
    reactive(sample_loader())
  }

  uploaded_data <- reactive({
    req(input$file1)
    handle_file_upload(input, i18n)
  })

  observeEvent(uploaded_data(), {
    df <- uploaded_data()
    prev_origin <- data_origin()
    prev_status <- group_selection_passed()
    cat(sprintf("[DATA_CONTEXT][%s] ========== NEW DATA UPLOAD DETECTED ==========\n", module_id))
    cat(sprintf("[DATA_CONTEXT][%s] upload detected | prev_origin=%s | prev_group_passed=%s | rows=%s | cols=%s\n",
      module_id, prev_origin, prev_status, nrow(df), ncol(df)))
    cat(sprintf("[DATA_CONTEXT][%s] uploaded file name: %s\n", module_id,
      if (!is.null(input$file1) && !is.null(input$file1$name)) input$file1$name else "unknown"))

    cat(sprintf("[DATA_CONTEXT][%s] setting raw_data()\n", module_id))
    raw_data(df)
    cat(sprintf("[DATA_CONTEXT][%s] storing in session$userData[[%s]]\n", module_id, raw_storage_key))
    session$userData[[raw_storage_key]] <- df
    cat(sprintf("[DATA_CONTEXT][%s] setting data_in() - THIS SHOULD TRIGGER DOWNSTREAM OBSERVERS\n", module_id))
    data_in(df)
    cat(sprintf("[DATA_CONTEXT][%s] setting data_origin to 'upload'\n", module_id))
    data_origin("upload")
    cat(sprintf("[DATA_CONTEXT][%s] clearing selected_grouping_vars\n", module_id))
    selected_grouping_vars(character(0))
    cat(sprintf("[DATA_CONTEXT][%s] setting group_selection_passed(FALSE) to trigger modal\n", module_id))
    group_selection_passed(FALSE) # reset so the grouping modal reopens for new uploads
    upload_count(upload_count() + 1)
    cat(sprintf("[DATA_CONTEXT][%s] upload state reset | new_origin=%s | group_passed=%s | selected_vars=%s\n",
      module_id, data_origin(), group_selection_passed(), paste(selected_grouping_vars(), collapse = ",")))
    cat(sprintf("[DATA_CONTEXT][%s] ========== UPLOAD PROCESSING COMPLETE ==========\n", module_id))
  })

  observeEvent(input$use_sample_data, {
    prev_origin <- data_origin()
    prev_status <- group_selection_passed()
    cat(sprintf("[DATA_CONTEXT][%s] ========== SAMPLE DATA BUTTON CLICKED ==========\n", module_id))
    cat(sprintf("[DATA_CONTEXT][%s] prev_origin=%s | prev_group_passed=%s\n", module_id, prev_origin, prev_status))

    sample_df <- sample_data()
    if (is.null(sample_df)) {
      cat(sprintf("[DATA_CONTEXT][%s] ERROR: sample data requested but loader returned NULL\n", module_id))
      return()
    }

    sample_df <- as.data.frame(sample_df)
    cat(sprintf("[DATA_CONTEXT][%s] sample_df loaded | rows=%s | cols=%s\n", module_id, nrow(sample_df), ncol(sample_df)))

    if (!".id" %in% names(sample_df)) {
      cat(sprintf("[DATA_CONTEXT][%s] adding .id column with value 1L\n", module_id))
      sample_df$.id <- 1L
    }
    if (!".id_label" %in% names(sample_df)) {
      cat(sprintf("[DATA_CONTEXT][%s] adding .id_label column\n", module_id))
      sample_df$.id_label <- i18n$t("Sample dataset")
    }

    cat(sprintf(
      "[DATA_CONTEXT][%s] sample data loaded | rows=%s | cols=%s | unique_ids=%s\n",
      module_id, nrow(sample_df), ncol(sample_df), paste(unique(sample_df$.id), collapse = ", ")
    ))

    cat(sprintf("[DATA_CONTEXT][%s] setting group_selection_passed(TRUE) - sample data pre-approved\n", module_id))
    group_selection_passed(TRUE)
    cat(sprintf("[DATA_CONTEXT][%s] clearing selected_grouping_vars\n", module_id))
    selected_grouping_vars(character(0))
    cat(sprintf("[DATA_CONTEXT][%s] sample data applied | group_passed=%s | selected_vars=%s\n",
      module_id, group_selection_passed(), paste(selected_grouping_vars(), collapse = ",")))

    cat(sprintf("[DATA_CONTEXT][%s] setting raw_data()\n", module_id))
    raw_data(sample_df)
    cat(sprintf("[DATA_CONTEXT][%s] storing in session$userData[[%s]]\n", module_id, raw_storage_key))
    session$userData[[raw_storage_key]] <- sample_df
    cat(sprintf("[DATA_CONTEXT][%s] setting data_in() - THIS SHOULD TRIGGER DOWNSTREAM OBSERVERS\n", module_id))
    data_in(sample_df)
    cat(sprintf("[DATA_CONTEXT][%s] setting data_origin to 'sample'\n", module_id))
    data_origin("sample")

    cat(sprintf("[DATA_CONTEXT][%s] clearing modal UI\n", module_id))
    output$modal_ui <- renderUI(NULL)
    cat(sprintf("[DATA_CONTEXT][%s] ========== SAMPLE DATA PROCESSING COMPLETE ==========\n", module_id))
  })

  output$upload_log <- renderUI({
    # Force reactivity to language changes
    if (!is.null(session$userData$language_version)) {
      session$userData$language_version()
    }

    origin <- data_origin()
    if (identical(origin, "none")) return(NULL)
    file_label <- if (!is.null(input$file1) && !is.null(input$file1$name)) {
      input$file1$name
    } else {
      i18n$t("Uploaded file")
    }
    shiny::span(
      class = "simple-module-log",
      sprintf(
        i18n$t("Data source: %s"),
        if (identical(origin, "sample")) i18n$t("Sample dataset") else file_label
      )
    )
  })

  # Hook group selection modal
  handle_group_selection_modal(
    input, output, session,
    data = data_in,
    group_selection_passed = group_selection_passed,
    selected_grouping_vars = selected_grouping_vars,
    i18n = i18n,
    data_raw = raw_data,
    raw_key = raw_storage_key,
    show_trigger = upload_count
  )

  # Info box tab labels (see create_info_tab_label()). The tabset is built
  # once with the UI, so the labels are outputs that follow the language.
  output$info_tab_upload_label <- renderUI({
    if (!is.null(session$userData$language_version)) {
      session$userData$language_version()
    }
    i18n$t("Upload Instructions")
  })
  output$info_tab_docs_label <- renderUI({
    if (!is.null(session$userData$language_version)) {
      session$userData$language_version()
    }
    i18n$t("Method Documentation")
  })

  # Validation
  validate_func <- if (!is.null(validation_function)) validation_function else validateData

  validation_details <- reactive({
    req(data_in())
    validate_func(data_in(), i18n)
  })

  output$validation_summary <- renderUI({
    # Force reactivity to language changes
    if (!is.null(session$userData$language_version)) {
      session$userData$language_version()
    }

    req(group_selection_passed())
    results <- validation_details()
    displayValidationResults(results, i18n)
  })

  output$validation_table_ui <- renderUI({
    req(group_selection_passed())
    results <- validation_details()
    if (is.null(results) || all(results$pass == "Pass")) {
      return(NULL)
    }
    DT::dataTableOutput(ns("validation_table"))
  })

  output$validation_table <- DT::renderDT({
    req(group_selection_passed())
    results <- validation_details()
    if (is.null(results) || all(results$pass == "Pass")) {
      return(NULL)
    }
    DT::datatable(
      results,
      rownames = FALSE,
      options = list(
        pageLength = 5,
        searching = FALSE,
        lengthChange = FALSE,
        dom = "tip"
      )
    )
  })

  grouping_dropdowns <- setup_grouping_dropdowns(selected_grouping_vars, data_in, ns = session$ns)
  setup_grouping_dropdown_observers(input, selected_grouping_vars)

  output$grouping_controls <- renderUI({
    # Force reactivity to language changes
    tryCatch({
      if (!is.null(session$userData$language_version)) {
        lang_ver <- session$userData$language_version()
      }
    }, error = function(e) NULL)

    status <- group_selection_passed()
    cat(sprintf("[GROUPING_UI][%s] render request | group_selection_passed=%s\n", module_id, status))
    req(status)
    dropdowns <- grouping_dropdowns()
    drop_count <- if (is.null(dropdowns)) 0L else length(dropdowns)
    cat(sprintf("[GROUPING_UI][%s] render | dropdown_count=%s\n", module_id, drop_count))
    if (!is.null(dropdowns) && length(dropdowns) > 0) {
      cat(sprintf("[GROUPING_UI][%s] rendering %s column dropdowns\n", module_id, length(dropdowns)))
      return(shiny::div(
        class = "simple-module-grouping ui form",
        lapply(dropdowns, shiny::div, class = "field")
      ))
    }

    df <- data_in()
    if (!is.null(df) && ".id" %in% names(df)) {
      id_values <- unique(df$.id)
      if (length(id_values) > 0) {
        id_values_chr <- as.character(id_values)
        if (".id_label" %in% names(df)) {
          label_df <- dplyr::distinct(df, .id, .id_label)
          label_df <- label_df[match(id_values, label_df$.id), , drop = FALSE]
          labels <- if (!is.null(label_df$.id_label)) label_df$.id_label else id_values_chr
        } else {
          labels <- id_values_chr
        }
        choices <- stats::setNames(id_values_chr, labels)
        current <- input[[ns("group_id_select")]]
        if (is.null(current) || !current %in% id_values_chr) {
          current <- id_values_chr[1]
        }
        cat(sprintf(
          "[GROUPING_UI][%s] rendering fallback group selector | choices=%s | selected=%s\n",
          module_id, paste(labels, collapse = ", "), as.character(current)
        ))
        return(shiny::div(
          class = "simple-module-grouping ui form",
          shiny::div(
            class = "field",
            shiny.semantic::selectInput(
              ns("group_id_select"),
              i18n$t("Group to view"),
              choices = choices,
              selected = current,
              type = if (length(choices) > 15) "fluid search selection" else "fluid selection"
            )
          )
        ))
      }
    }

    cat(sprintf("[GROUPING_UI][%s] no grouping controls available; showing info message\n", module_id))
    shiny::span(
      class = "simple-module-log",
      i18n$t("No grouping variables selected. Analysis will run on the entire dataset.")
    )
  })

  labels_df <- reactive({
    req(data_in())
    suppressWarnings({
      dplyr::distinct(data_in(), .data$.id, .data$.id_label)
    })
  })

  available_groups <- reactive({
    req(labels_df())
    as.list(stats::setNames(labels_df()$.id, labels_df()$.id_label))
  })

  active_group_id <- reactive({
    req(data_in())
    df <- data_in()
    if (!group_selection_passed()) {
      ids <- if (".id" %in% names(df)) stats::na.omit(unique(df$.id)) else numeric(0)
      gid <- if (length(ids) > 0) ids[[1]] else NA
      cat(sprintf("[DATA_CONTEXT][%s] active_group_id (no grouping) -> %s\n", module_id, as.character(gid)))
      return(gid)
    }

    if (length(selected_grouping_vars()) == 0) {
      ids <- if (".id" %in% names(df)) stats::na.omit(unique(df$.id)) else numeric(0)
      gid <- if (length(ids) > 0) ids[[1]] else NA
      cat(sprintf("[DATA_CONTEXT][%s] active_group_id (no vars) -> %s\n", module_id, as.character(gid)))
      return(gid)
    }

    gid <- get_current_group_id(selected_grouping_vars, data_in, input)
    cat(sprintf("[DATA_CONTEXT][%s] active_group_id (selection) -> %s\n", module_id, as.character(gid)))
    gid
  })

  filtered_data <- reactive({
    req(data_in())
    df <- data_in()
    gid <- active_group_id()
    cat(sprintf("[DATA_CONTEXT][%s] filtered_data | gid: %s | rows: %s | cols: %s\n", module_id, as.character(gid), nrow(df), ncol(df)))
    if (is.null(gid) || length(gid) == 0 || all(is.na(gid)) || !".id" %in% names(df)) {
      cat(sprintf("[DATA_CONTEXT][%s] filtered_data -> returning full dataset (missing gid/.id)\n", module_id))
      return(df)
    }
    out <- dplyr::filter(df, .data$.id == gid[[1]])
    cat(sprintf("[DATA_CONTEXT][%s] filtered_data -> rows after filter: %s\n", module_id, nrow(out)))
    if (nrow(out) == 0) {
      cat(sprintf("[DATA_CONTEXT][%s] filtered_data -> fallback to full dataset\n", module_id))
      return(df)
    }
    out
  })

  list(
    data = data_in,
    data_origin = data_origin,
    group_selection_passed = group_selection_passed,
    selected_grouping_vars = selected_grouping_vars,
    grouping_dropdowns = grouping_dropdowns,
    validation_details = validation_details,
    labels_df = labels_df,
    available_groups = available_groups,
    active_group_id = active_group_id,
    filtered_data = filtered_data,
    sample_data = sample_data,
    raw_data = raw_data
  )
}

#' Groups whose checks all pass, and groups with a failed check
#'
#' @param results Validation results with a `.id` column (one row per check
#'   and group).
#' @return List with `passed` and `failed` group ids, or `NULL` when the
#'   results have no `.id`.
#' @noRd
validation_groups <- function(results) {
  if (is.null(results) || !".id" %in% names(results) || nrow(results) == 0) {
    return(NULL)
  }
  ok <- tapply(results$pass == "Pass", as.character(results$.id), all)
  list(passed = names(ok)[ok], failed = names(ok)[!ok])
}

#' Can the analysis go on after validation?
#'
#' Yes when every check passes, or, with groups, when at least one group
#' passes all its checks: the groups that fail are skipped by the run, which
#' reports them, as one broken group does not stop the others.
#'
#' @param results Validation results, optionally with `.id`.
#' @return `TRUE` or `FALSE`.
#' @noRd
validation_can_continue <- function(results) {
  if (is.null(results) || !is.data.frame(results) || nrow(results) == 0 ||
      all(results$pass == "Pass")) {
    return(TRUE)
  }
  groups <- validation_groups(results)
  !is.null(groups) && length(groups$passed) > 0
}

#' Labels of the groups of the shared data, by group id
#' @noRd
validation_group_labels <- function(shared) {
  df <- tryCatch(shared$data(), error = function(e) NULL)
  if (is.null(df) || !all(c(".id", ".id_label") %in% names(df))) {
    return(NULL)
  }
  first <- !duplicated(df$.id)
  stats::setNames(as.character(df$.id_label[first]), as.character(df$.id[first]))
}

#' One line per failed check message, naming the groups it affects
#'
#' @param results Validation results, optionally with `.id`.
#' @param i18n Translator object.
#' @param templates Message templates with `%s` (see [translate_messages()]).
#' @param labels Group labels by group id (see [validation_group_labels()]).
#' @return Character vector: each translated message once, followed, when the
#'   data have several groups, by the group (or the number of groups and the
#'   first three).
#' @noRd
validation_failure_lines <- function(results, i18n, templates, labels = NULL) {
  failed <- results[results$pass != "Pass", , drop = FALSE]
  messages <- translate_messages(failed$message, i18n, templates)
  several <- ".id" %in% names(results) && length(unique(results$.id)) > 1
  if (!several) {
    return(unique(messages))
  }
  ids <- as.character(failed$.id)
  vapply(unique(messages), function(msg) {
    hit <- unique(ids[messages == msg])
    shown <- if (is.null(labels)) hit else ifelse(is.na(labels[hit]), hit, labels[hit])
    where <- if (length(hit) <= 3) {
      paste(shown, collapse = "; ")
    } else {
      sprintf(i18n$t("%d groups, e.g. %s"), length(hit), paste(shown[1:3], collapse = "; "))
    }
    sprintf("%s (%s)", msg, where)
  }, character(1), USE.NAMES = FALSE)
}

#' Validation results as a table in the selected language
#'
#' @param results Validation results (`check`, `message`, `pass`, optionally
#'   `.id`).
#' @param i18n Translator object.
#' @param templates Message templates with `%s` (see [translate_messages()]).
#' @param labels Group labels by group id, to add a group column when the
#'   results cover several groups.
#' @return Data frame with translated check names, messages and results, and
#'   translated column names.
#' @noRd
translated_validation_table <- function(results, i18n, templates, labels = NULL) {
  several <- ".id" %in% names(results) && length(unique(results$.id)) > 1
  # With several groups, only the failed checks are listed, by group
  if (several) {
    results <- results[results$pass != "Pass", , drop = FALSE]
  }
  tbl <- data.frame(
    translate_messages(results$check, i18n),
    ifelse(is.na(results$message), "", translate_messages(results$message, i18n, templates)),
    ifelse(results$pass == "Pass", i18n$t("Pass"), i18n$t("Fail")),
    stringsAsFactors = FALSE
  )
  names(tbl) <- c(i18n$t("Check"), i18n$t("Message"), i18n$t("Result"))
  if (several) {
    ids <- as.character(results$.id)
    group <- if (is.null(labels)) ids else ifelse(is.na(labels[ids]), ids, labels[ids])
    tbl <- cbind(stats::setNames(data.frame(unname(group), stringsAsFactors = FALSE), i18n$t("Group")), tbl)
  }
  rownames(tbl) <- NULL
  tbl
}

#' Validation summary and table in the selected language
#'
#' Replaces the `validation_summary` and `validation_table` outputs of
#' [create_shared_data_context()] for modules whose validation messages are
#' translated with [translate_messages()]: check names, messages, the
#' pass/fail column and the table controls follow the selected language.
#'
#' @param output,session Module output and session.
#' @param i18n Translator object.
#' @param shared The shared data context.
#' @param templates Message templates with `%s` (see [translate_messages()]).
#' @noRd
render_translated_validation <- function(output, session, i18n, shared, templates) {
  language_dep <- function() {
    if (!is.null(session$userData$language_version)) {
      session$userData$language_version()
    }
  }
  failures <- function() {
    req(shared$group_selection_passed())
    results <- shared$validation_details()
    if (is.null(results) || nrow(results) == 0) return(NULL)
    results
  }

  output$validation_summary <- renderUI({
    language_dep()
    results <- failures()
    if (is.null(results)) return(NULL)
    if (all(results$pass == "Pass")) {
      return(displayValidationResults(results, i18n))
    }
    lines <- validation_failure_lines(results, i18n, templates, validation_group_labels(shared))
    groups <- validation_groups(results)
    if (!is.null(groups) && length(groups$passed) > 0) {
      n_failed <- length(groups$failed)
      n_total <- n_failed + length(groups$passed)
      return(shiny::wellPanel(
        class = "warning",
        HTML(paste0(htmltools::htmlEscape(sprintf(
          i18n$t("%d of %d groups cannot be estimated and will be skipped:"), n_failed, n_total
        )), "<br>")),
        HTML(paste("⚠️", htmltools::htmlEscape(lines), collapse = "<br>")),
        HTML(paste0("<br>", htmltools::htmlEscape(i18n$t("The other groups can be estimated: click Continue."))))
      ))
    }
    shiny::wellPanel(
      class = "danger",
      HTML(paste0(i18n$t("Check Failures:"), "<br>")),
      HTML(paste("❌", htmltools::htmlEscape(lines), collapse = "<br>"))
    )
  })

  output$validation_table <- DT::renderDT({
    language_dep()
    results <- failures()
    if (is.null(results) || all(results$pass == "Pass")) return(NULL)
    DT::datatable(
      translated_validation_table(results, i18n, templates, validation_group_labels(shared)),
      rownames = FALSE,
      options = list(
        pageLength = 5,
        searching = FALSE,
        lengthChange = FALSE,
        dom = "tip",
        language = list(
          info = i18n$t("Showing _START_ to _END_ of _TOTAL_ entries"),
          paginate = list(previous = i18n$t("Previous"), `next` = i18n$t("Next"))
        )
      )
    )
  })
}
