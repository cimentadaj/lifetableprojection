#' Handle File Upload
#'
#' @param input Shiny input object
#' @param i18n Translator object for internationalization
#' @return The uploaded data, or `NULL` (with an error notification) when
#'   the file cannot be read
#' @importFrom shiny reactive
handle_file_upload <- function(input, i18n) {
  tryCatch(
    {
      df <- readData(input, i18n)
      sheets <- attr(df, "sheets")
      if (!is.null(sheets) && sheets > 1 && !is.null(shiny::getDefaultReactiveDomain())) {
        template <- "Read the sheet '%s' (the file has %d sheets)"
        text <- if (is.null(i18n)) template else i18n$t(template)
        shiny::showNotification(sprintf(text, attr(df, "sheet"), sheets), type = "message", duration = 10)
      }
      attr(df, "sheet") <- NULL
      attr(df, "sheets") <- NULL
      df
    },
    error = function(e) {
      if (inherits(e, "shiny.silent.error")) stop(e)
      template <- "Could not read the file: %s. Upload a CSV or Excel (.xlsx) file"
      text <- if (is.null(i18n)) template else i18n$t(template)
      if (!is.null(shiny::getDefaultReactiveDomain())) {
        shiny::showNotification(sprintf(text, conditionMessage(e)), type = "error", duration = 10)
      }
      NULL
    }
  )
}

#' Handle Sample Data
#'
#' @param i18n Translator object for internationalization
#' @return Reactive expression containing the sample data
#' @importFrom shiny reactive
handle_sample_data <- function(i18n) {
  reactive({
    dt_ex <- system.file("extdata/abridged_data.csv", package = "lifetableprojection")
    dt_read <- read.csv(dt_ex)
    dt_read
  })
}

#' Validate Uploaded Data
#'
#' @param data Reactive expression containing the data to validate
#' @return Reactive expression containing validation results
#' @importFrom shiny reactive req
validate_data <- function(data) {
  reactive({
    req(data())
    validateData(data())
  })
}

#' Handle Column Selection
#'
#' @param input Shiny input object
#' @param output Shiny output object
#' @param session Shiny session object
#' @param data Reactive expression containing the data
#' @param group_selection_passed Reactive value to flag whether the group selection stage has been passed
#' @param selected_grouping_vars Reactive value to store the variables selected as grouping vars
#' @param i18n Translator object for internationalization
#' @param show_trigger Optional reactive that changes on every upload. The modal
#'   is shown again when it changes and grouping is not confirmed yet, even if
#'   the uploaded data is identical to the previous upload.
#' @importFrom shiny observeEvent req
#' @importFrom shinyalert shinyalert
handle_group_selection_modal <- function(input, output, session, data, group_selection_passed, selected_grouping_vars, i18n, data_raw = NULL, raw_key = NULL, show_trigger = NULL) {
  ns <- session$ns
  modal_id <- ns("column_selection_modal")
  # Reactive expression for choices with safe defaults
  choices <- reactive({
    x <- names(data())
    if (is.null(x)) {
      return(character(0))
    } else {
      return(x)
    }
  })

  modal_show_pending <- FALSE

  show_group_selection_modal <- function() {
    if (is.null(data())) {
      cat("[GROUP_MODAL] show request skipped (no data available)\n")
      return()
    }

    if (isTRUE(modal_show_pending)) {
      cat(sprintf("[GROUP_MODAL] show request skipped (already pending) | modal_id=%s\n", modal_id))
      return()
    }
    modal_show_pending <<- TRUE
    cat(sprintf("[GROUP_MODAL] show request registered | modal_id=%s\n", modal_id))

    current_names <- paste(names(data()), collapse = ",")
    cat(sprintf("[GROUP_MODAL] preparing modal | rows=%s | cols=%s | columns=%s | group_passed=%s\n",
      nrow(data()), ncol(data()), current_names, group_selection_passed()))

    output$modal_error_message <- renderUI(NULL)

    output$modal_ui <- renderUI({
      cat(sprintf("[GROUP_MODAL] rendering modal UI | modal_id=%s\n", modal_id))
      shiny.semantic::modal(
        id = modal_id,
        header = i18n$t("Column Selection"),
        content = div(
          strong(p(i18n$t("If you're analysis needs to be performed by groups (e.g Sex, Province, Region, etc..), please select the columns that group your data. If your data is not group-wise, tick the box below."))),
          br(),
          shiny.semantic::selectInput(
            ns("id_columns"),
            label = i18n$t("Select Identifier Columns"),
            choices = choices(),
            multiple = TRUE
          ),
          br(),
          shiny.semantic::checkbox_input(
            ns("skip_grouping"),
            i18n$t("No grouping needed for this analysis"),
            is_marked = FALSE
          ),
          br(),
          br(),
          br(),
          uiOutput(ns("modal_error_message"))
        ),
        footer = tagList(
          actionButton(ns("confirm_column_selection"), i18n$t("Confirm"), class = "ui button primary"),
          actionButton(ns("cancel_column_selection"), i18n$t("Cancel"), class = "ui button")
        ),
        # Semantic UI focuses the first input when the modal opens: the column
        # search box, which opens its menu over the "No grouping" checkbox.
        settings = list(c("autofocus", "false"))
      )
    })
    cat(sprintf("[GROUP_MODAL] modal UI assigned | modal_id=%s; awaiting flush\n", modal_id))

    session$onFlushed(function() {
      cat(sprintf("[GROUP_MODAL] onFlushed -> scheduling modal show via shinyjs::delay | modal_id=%s\n", modal_id))
      shinyjs::delay(0, {
        cat(sprintf("[GROUP_MODAL] delayed show executing | modal_id=%s | pending=%s | group_passed=%s\n",
          modal_id, modal_show_pending, group_selection_passed()))
        if (!isTRUE(modal_show_pending)) {
          cat("[GROUP_MODAL] delayed show aborted (pending flag cleared)\n")
          return()
        }
        if (isTRUE(group_selection_passed())) {
          cat("[GROUP_MODAL] delayed show aborted (group already confirmed)\n")
          modal_show_pending <<- FALSE
          return()
        }
        shinyjs::runjs("$('.ui.dimmer.modals.transition').removeClass('visible active');")
        cat(sprintf("[GROUP_MODAL] calling shiny.semantic::show_modal | modal_id=%s\n", modal_id))
        shiny.semantic::show_modal(modal_id, session = session)
        modal_show_pending <<- FALSE
        cat(sprintf("[GROUP_MODAL] modal show complete | pending reset -> %s\n", modal_show_pending))
      })
    }, once = TRUE)
  }

  # Observe when data is updated AND group selection hasn't passed yet
  observeEvent(data(), {
    cat(sprintf("[GROUP_MODAL] data observer triggered | group_passed=%s | has_data=%s\n",
      group_selection_passed(), !is.null(data())))
    # Only show modal if group selection hasn't passed
    if (!group_selection_passed()) {
      show_group_selection_modal()
    }
  })

  # Re-uploading the same file after Cancel changes neither data() nor
  # group_selection_passed(), so the observers above and below never fire.
  if (!is.null(show_trigger)) {
    observeEvent(show_trigger(), {
      cat(sprintf("[GROUP_MODAL] upload trigger fired | group_passed=%s\n", group_selection_passed()))
      if (!isTRUE(group_selection_passed())) {
        show_group_selection_modal()
      }
    }, ignoreInit = TRUE)
  }

  observeEvent(group_selection_passed(), {
    cat(sprintf("[GROUP_MODAL] group_selection_passed changed -> %s | has_data=%s\n",
      group_selection_passed(), !is.null(data())))
    if (!isTRUE(group_selection_passed())) {
      if (!is.null(data())) {
        show_group_selection_modal()
      }
    } else {
      modal_show_pending <<- FALSE
      cat(sprintf("[GROUP_MODAL] grouping confirmed; pending reset -> %s\n", modal_show_pending))
      cat(sprintf("[GROUP_MODAL] grouping confirmed; hiding modal_id=%s\n", modal_id))
      shiny.semantic::hide_modal(modal_id, session = session)
      shinyjs::runjs("$('.ui.dimmer.modals.transition').removeClass('visible active');")
      shinyjs::runjs(sprintf("console.log('[GROUP_MODAL][client] hide invoked (id=%s) at ' + Date.now());", modal_id))
      output$modal_ui <- renderUI(NULL)
      cat(sprintf("[GROUP_MODAL] modal UI cleared | modal_id=%s\n", modal_id))
    }
  }, ignoreNULL = FALSE)

  validate_groups <- function(selected_columns) {
    if (isTRUE(input$skip_grouping)) {
      return(TRUE)
    }
    if (length(selected_columns) >= 0) {
      library(dplyr)
      df <- data()
      if (is.null(df)) {
        return(FALSE)
      }
      cg <- tryCatch({
        ODAPbackend:::create_groupid(df, selected_columns)
      }, error = function(e) {
        return(e)
      })
      if (inherits(cg, "error")) {
        return(FALSE)
      }
      valid_groups <- tryCatch({
        groups_identify_rows(cg)
      }, error = function(e) {
        FALSE
      })
      valid_groups
    } else {
      FALSE
    }
  }

  # Observe the confirm button click
  observeEvent(input$confirm_column_selection, {
    selected_columns <- input$id_columns
    if (isTRUE(input$skip_grouping)) {
      selected_columns <- character(0)
    }

    if (isTRUE(input$skip_grouping)) {
      df <- NULL

      if (!is.null(data_raw)) {
        df <- tryCatch({
          data_raw()
        }, error = function(e) {
          NULL
        })
      }

      if (is.null(df)) {
        df <- tryCatch({
          data()
        }, error = function(e) {
          NULL
        })
      }

      if (is.null(df)) {
        env <- environment(data)
        if (!is.null(env) && exists("value", envir = env, inherits = FALSE)) {
          df <- get("value", envir = env, inherits = FALSE)
        }
      }

      if (is.null(df) && !is.null(raw_key)) {
        df <- session$userData[[raw_key]]
      }

      if (is.null(df)) {
        output$modal_error_message <- renderUI({
          HTML(sprintf('<p style="color: red; font-weight: bold; font-size: 15px; text-align: center;">%s</p>',
            i18n$t("We could not detect any data rows to tag. Please reload your dataset and try again.")))
        })
        return()
      }
      if (!is.data.frame(df)) {
        df <- as.data.frame(df)
      }
      df$`.id` <- 1L
      df$`.id_label` <- i18n$t("All records")
      data(df)
      group_selection_passed(TRUE)
      selected_grouping_vars(character(0))
      shiny.semantic::hide_modal(modal_id, session = session)
      return()
    }

    if (length(selected_columns) == 0) {
      # Without columns, create_groupid() would put every row in its own group.
      output$modal_error_message <- renderUI({
        HTML(sprintf('<p style="color: red; font-weight: bold; font-size: 15px; text-align: center;">%s</p>',
          i18n$t("Select at least one grouping column, or tick the box below if your data has no groups.")))
      })
    } else if (length(selected_columns) > 3) {
      output$modal_error_message <- renderUI({
        HTML(sprintf('<p style="color: red; font-weight: bold; font-size: 15px; text-align: center;">%s</p>', 
          i18n$t("A maximum of 3 grouping variables are allowed.")))
      })
    } else if (!validate_groups(selected_columns)) {
      output$modal_error_message <- renderUI({
        HTML(sprintf('<p style="color: red; font-weight: bold; font-size: 15px; text-align: center;">%s</p>', 
          i18n$t("The specified columns do not identify each row uniquely or we've identified there are grouping columns not specified.")))
      })
    } else {
      updated_data <- tryCatch({
        ODAPbackend:::create_groupid(data(), selected_columns)
      }, error = function(e) {
        e
      })
      if (inherits(updated_data, "error")) {
        output$modal_error_message <- renderUI({
          HTML(sprintf('<p style="color: red; font-weight: bold; font-size: 15px; text-align: center;">%s</p>', 
            i18n$t("We could not tag your groups with the selected columns. Please check your file structure and try again.")))
        })
        cat(sprintf("[GROUP_MODAL] failed to update groups | modal_id=%s | error=%s\n", modal_id, updated_data$message))
        return()
      }
      cat("[GROUP_MODAL] Updated data labels preview:\n")
      capture.output(print(unique(updated_data[, c(".id", ".id_label")], drop = FALSE))) |> cat(sep = "\n")
      data(updated_data)
      group_selection_passed(TRUE)
      selected_grouping_vars(selected_columns)
      shiny.semantic::hide_modal(modal_id)
    }
  })

  # Close the modal when the "Cancel" button is clicked
  observeEvent(input$cancel_column_selection, {
    cat(sprintf("[GROUP_MODAL] cancel clicked | modal_id=%s | group_passed=%s\n",
      modal_id, group_selection_passed()))
    modal_show_pending <<- FALSE
    shiny.semantic::hide_modal(modal_id, session = session)
    shinyjs::runjs("$('.ui.dimmer.modals.transition').removeClass('visible active');")
  })
}

#' Age column of uploaded data
#'
#' `Age`, or else the first column named like an age group (`age`,
#' `age_group`, `AgeGrp`, `AgeStart`, ignoring case, `_`, `.` and spaces), as
#' the modules accept them.
#'
#' @param df Uploaded data.
#' @return Column name, or `NULL` when there is none.
#' @noRd
upload_age_column <- function(df) {
  age_column_name(names(df))
}

#' Age column among column names (see [upload_age_column()])
#' @noRd
age_column_name <- function(nms) {
  if ("Age" %in% nms) {
    return("Age")
  }
  key <- gsub("[_. ]", "", tolower(nms))
  for (alias in c("age", "agegroup", "agegrp", "agestart")) {
    hit <- which(key == alias)
    if (length(hit) > 0) return(nms[hit[1]])
  }
  NULL
}

#' Do the grouping columns identify each row, together with the age?
#'
#' Each group must hold each age once (as `ODAPbackend:::check_groupid()`
#' checks, which needs a column named exactly `Age`); the age column can have
#' any of the names of [upload_age_column()].
#'
#' @param data Data with a `.id` column.
#' @return `TRUE` or `FALSE`.
#' @noRd
groups_identify_rows <- function(data) {
  stopifnot(".id" %in% names(data))
  age_col <- upload_age_column(data)
  if (is.null(age_col)) {
    return(FALSE)
  }
  data <- as.data.frame(data)
  anyDuplicated(data[, c(".id", age_col)]) == 0
}
