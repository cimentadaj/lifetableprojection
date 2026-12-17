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

#' Build a download with a progress bar
#'
#' Downloads of many groups (one chart per group, or results computed again
#' for every group) take a while. With more than one item, a progress bar
#' says "Preparing the download" and the step it is on, e.g. "Drawing the
#' charts: 12 of 504". Shiny sends progress messages at once, so they reach
#' the browser while the download handler runs.
#'
#' @param session Shiny session of the module.
#' @param i18n Translator object.
#' @param n_items Number of groups (or tables) in the download. With one or
#'   none there is no bar.
#' @param build Function called as `build(step)`. `step(label, done, total)`
#'   updates the bar: `label` is a translated step name, and `done` of
#'   `total` (both optional) how far that step is.
#' @return The value returned by `build()`.
#' @noRd
with_download_progress <- function(session, i18n, n_items, build) {
  if (is.null(n_items) || n_items <= 1) {
    return(build(function(label, done = NULL, total = NULL) invisible(NULL)))
  }
  progress <- shiny::Progress$new(session, min = 0, max = 1)
  on.exit(progress$close(), add = TRUE)
  progress$set(value = 0, message = i18n$t("Preparing the download"))
  build(function(label, done = NULL, total = NULL) {
    if (is.null(done) || is.null(total) || total <= 0) {
      progress$set(detail = label)
    } else {
      # "%s: %s" is translated so French gets its space before the colon
      progress$set(value = done / total, detail = sprintf(suppressWarnings(i18n$t("%s: %s")), label, sprintf(
        i18n$t("%s of %s"), format(done, big.mark = ","), format(total, big.mark = ",")
      )))
    }
    invisible(NULL)
  })
}

#' Compute every group again for a download, moving the progress bar
#'
#' Runs `fun` over the groups in about 20 chunks and moves the bar after
#' each one. Uses `future.apply` when it is installed, as these downloads did
#' before, so a parallel `future::plan()` still applies within each chunk.
#'
#' @param ids Group ids.
#' @param fun Function of one group id.
#' @param step Progress function from [with_download_progress()].
#' @param label Translated step name.
#' @param chunks Number of chunks.
#' @return List of the results of `fun`, in the order of `ids`.
#' @noRd
map_groups_with_progress <- function(ids, fun, step, label, chunks = 20) {
  if (length(ids) == 0) return(list())
  parts <- split(ids, ceiling(seq_along(ids) / ceiling(length(ids) / chunks)))
  use_future <- requireNamespace("future.apply", quietly = TRUE)
  out <- list()
  step(label, 0, length(ids))
  for (part in parts) {
    res <- if (use_future) {
      future.apply::future_lapply(part, fun, future.seed = TRUE)
    } else {
      lapply(part, fun)
    }
    out <- c(out, res)
    step(label, length(out), length(ids))
  }
  out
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
    if (!is.null(session$userData$language_version)) {
      session$userData$language_version()
    }
    req(group_selection_passed())
    results <- validation_details()
    if (is.null(results) || all(results$pass == "Pass")) {
      return(NULL)
    }
    validation_datatable(translated_validation_table(results, i18n), i18n)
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

#' The group whose results are shown, for the "Results for" line
#'
#' @param shared The shared data context.
#' @param i18n Translator object.
#' @return "Group: <label>" when the data have several groups, else `NULL`.
#' @noRd
results_group_part <- function(shared, i18n) {
  labels <- tryCatch(shared$labels_df(), error = function(e) NULL)
  if (is.null(labels) || nrow(labels) < 2) {
    return(NULL)
  }
  gid <- tryCatch(shared$active_group_id(), error = function(e) NULL)
  label <- labels$.id_label[match(gid, labels$.id)]
  if (length(label) == 0 || is.na(label[1])) {
    return(NULL)
  }
  paste0(i18n$t("Group"), ": ", trimws(label[1]))
}

#' Failed check messages and the groups each one affects
#'
#' @param results Validation results, optionally with `.id`.
#' @param i18n Translator object.
#' @param templates Message templates with `%s` (see [translate_messages()]).
#' @param labels Group labels by group id (see [validation_group_labels()]).
#' @return Data frame with one row per translated message: `message` and
#'   `groups`, the groups it affects when the data have several groups (or
#'   the number of groups and the first three), otherwise `NA`.
#' @noRd
validation_failure_items <- function(results, i18n, templates, labels = NULL) {
  failed <- results[results$pass != "Pass", , drop = FALSE]
  messages <- translate_messages(failed$message, i18n, templates)
  several <- ".id" %in% names(results) && length(unique(results$.id)) > 1
  if (!several) {
    return(data.frame(message = unique(messages), groups = NA_character_, stringsAsFactors = FALSE))
  }
  ids <- as.character(failed$.id)
  groups <- vapply(unique(messages), function(msg) {
    hit <- unique(ids[messages == msg])
    shown <- if (is.null(labels)) hit else ifelse(is.na(labels[hit]), hit, labels[hit])
    if (length(hit) <= 3) {
      paste(shown, collapse = "; ")
    } else {
      sprintf(i18n$t("%d groups, e.g. %s"), length(hit), paste(shown[1:3], collapse = "; "))
    }
  }, character(1), USE.NAMES = FALSE)
  data.frame(message = unique(messages), groups = groups, stringsAsFactors = FALSE)
}

#' One line per failed check message, naming the groups it affects
#'
#' @inheritParams validation_failure_items
#' @return Character vector: each translated message once, followed, when the
#'   data have several groups, by the group (or the number of groups and the
#'   first three).
#' @noRd
validation_failure_lines <- function(results, i18n, templates, labels = NULL) {
  items <- validation_failure_items(results, i18n, templates, labels)
  ifelse(is.na(items$groups), items$message, sprintf("%s (%s)", items$message, items$groups))
}

#' Data check results as a Semantic UI message
#'
#' @param type `"positive"`, `"warning"` or `"negative"`.
#' @param icon Semantic UI icon name.
#' @param header Header text.
#' @param items Optional output of [validation_failure_items()], shown as a
#'   list.
#' @param next_step Optional text under the list, saying what to do next.
#' @return A `div` of class `ui message`.
#' @noRd
validation_message_ui <- function(type, icon, header, items = NULL, next_step = NULL) {
  list_ui <- NULL
  if (!is.null(items) && nrow(items) > 0) {
    list_ui <- shiny::tags$ul(class = "list", lapply(seq_len(nrow(items)), function(i) {
      shiny::tags$li(
        items$message[i],
        if (!is.na(items$groups[i])) shiny::tags$span(class = "odap-check-groups", items$groups[i])
      )
    }))
  }
  shiny::div(
    class = paste("ui", type, "icon message odap-check-message"),
    shiny::tags$i(class = paste(icon, "icon")),
    shiny::div(
      class = "content",
      shiny::div(class = "header", header),
      list_ui,
      if (!is.null(next_step)) shiny::div(class = "odap-check-next", next_step)
    )
  )
}

#' Data check results as a table
#'
#' @param tbl Output of [translated_validation_table()].
#' @param i18n Translator object.
#' @return A DT widget: check names start with a capital, the result is a
#'   green or red label, and the table controls follow the language.
#' @noRd
validation_datatable <- function(tbl, i18n) {
  # Check names start with a capital ("check populations" reads as a heading)
  check_col <- which(names(tbl) == i18n$t("Check"))
  tbl[[check_col]] <- paste0(toupper(substr(tbl[[check_col]], 1, 1)), substring(tbl[[check_col]], 2))
  # The result as a coloured label; every other column stays escaped
  result_col <- which(names(tbl) == i18n$t("Result"))
  # Failed checks first, so they are never hidden on a later page
  tbl <- tbl[order(tbl[[result_col]] == i18n$t("Pass")), , drop = FALSE]
  tbl[[result_col]] <- sprintf(
    '<span class="ui mini %s label">%s</span>',
    ifelse(tbl[[result_col]] == i18n$t("Pass"), "green", "red"),
    htmltools::htmlEscape(tbl[[result_col]])
  )
  DT::datatable(
    tbl,
    rownames = FALSE,
    class = "compact stripe hover odap-check-table",
    escape = -result_col,
    options = list(
      pageLength = 10,
      searching = FALSE,
      lengthChange = FALSE,
      # Page controls only when there is more than one page
      dom = if (nrow(tbl) > 10) "tip" else "t",
      language = list(
        info = i18n$t("Showing _START_ to _END_ of _TOTAL_ entries"),
        paginate = list(previous = i18n$t("Previous"), `next` = i18n$t("Next"))
      )
    )
  )
}

#' Show numeric columns of a results table with a fixed number of decimals
#'
#' `round()` drops trailing zeros, so a column shows 0.058 next to 0.0952.
#' This pads them on screen only; downloads keep the values as they are.
#'
#' @param widget A `DT::datatable()`.
#' @param digits Named integer vector: column name as shown -> decimals.
#'   Names not in the table are skipped.
#' @return The widget with the columns formatted.
#' @noRd
fixed_decimals <- function(widget, digits) {
  digits <- digits[names(digits) %in% attr(widget$x, "colnames")]
  for (d in unique(digits)) {
    widget <- DT::formatRound(widget, names(digits)[digits == d], digits = d, mark = "")
  }
  widget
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
translated_validation_table <- function(results, i18n, templates = character(0), labels = NULL) {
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
    groups <- validation_groups(results)
    n_groups <- if (is.null(groups)) 1L else length(groups$failed) + length(groups$passed)
    if (all(results$pass == "Pass")) {
      return(validation_message_ui(
        "positive", "check circle", i18n$t("All checks passed"),
        next_step = if (n_groups > 1) {
          sprintf(i18n$t("%s groups are ready to estimate: click Continue."), format(n_groups, big.mark = ","))
        } else {
          i18n$t("The data are ready to estimate: click Continue.")
        }
      ))
    }
    items <- validation_failure_items(results, i18n, templates, validation_group_labels(shared))
    if (!is.null(groups) && length(groups$passed) > 0) {
      return(validation_message_ui(
        "warning", "exclamation triangle",
        sprintf(i18n$t("%d of %d groups cannot be estimated and will be skipped:"),
                length(groups$failed), n_groups),
        items = items,
        next_step = i18n$t("The other groups can be estimated: click Continue.")
      ))
    }
    validation_message_ui(
      "negative", "times circle", i18n$t("The data cannot be estimated yet"),
      items = items,
      next_step = i18n$t("Correct the file and upload it again.")
    )
  })

  output$validation_table <- DT::renderDT({
    language_dep()
    results <- failures()
    if (is.null(results) || all(results$pass == "Pass")) return(NULL)
    validation_datatable(
      translated_validation_table(results, i18n, templates, validation_group_labels(shared)),
      i18n
    )
  })
}
