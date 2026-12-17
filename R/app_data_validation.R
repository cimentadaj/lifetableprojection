#' Data Input and Validation Module
#'
#' This module contains functions for reading, validating, and rendering data.

#' Read Data from Uploaded File
#'
#' Reads and returns data from the uploaded CSV or Excel file in Shiny.
#'
#' @param input Shiny input object containing the file input.
#' @param i18n Translator object for internationalization
#' @return Data frame read from the uploaded CSV or Excel file.
#' @importFrom shiny req
#' @export
readData <- function(input, i18n = NULL) {
  req(input$file1)
  read_uploaded_file(input$file1$datapath, input$file1$name)
}

#' Read an uploaded CSV or Excel file
#'
#' Excel files (`.xlsx`, `.xls`) are read from their first sheet with an age
#' column (see [upload_age_column()]), or their first sheet when none has
#' one, so a workbook whose table follows a sheet of notes still reads; the
#' sheet read and the number of sheets are kept in the `sheet` and `sheets`
#' attributes. CSV files may use commas, or semicolons with decimal commas as
#' French and Spanish versions of Excel save them. Column names are made
#' syntactic as `read.csv()` does, so the same table gives the same columns
#' in either format, and Excel date cells become `YYYY-MM-DD` text.
#'
#' @param path Path of the file on disk.
#' @param name Original file name, whose extension sets the format (Shiny
#'   stores uploads under a temporary name).
#' @return Data frame.
#' @noRd
read_uploaded_file <- function(path, name = basename(path)) {
  ext <- tolower(tools::file_ext(name))
  if (ext %in% c("xlsx", "xls")) {
    sheets <- readxl::excel_sheets(path)
    sheet <- sheets[1]
    if (length(sheets) > 1) {
      for (candidate in sheets) {
        header <- names(readxl::read_excel(path, sheet = candidate, n_max = 0, .name_repair = "minimal"))
        if (!is.null(age_column_name(make.names(header, unique = TRUE)))) {
          sheet <- candidate
          break
        }
      }
    }
    df <- as.data.frame(readxl::read_excel(path, sheet = sheet, .name_repair = "minimal"))
    is_date <- vapply(df, function(x) inherits(x, c("POSIXt", "Date")), logical(1))
    df[is_date] <- lapply(df[is_date], function(x) format(as.Date(x), "%Y-%m-%d"))
    names(df) <- make.names(names(df), unique = TRUE)
    attr(df, "sheet") <- sheet
    attr(df, "sheets") <- length(sheets)
    return(df)
  }
  first <- readLines(path, n = 1, warn = FALSE, encoding = "UTF-8")
  semicolons <- length(first) == 1 &&
    lengths(regmatches(first, gregexpr(";", first, fixed = TRUE))) >
      lengths(regmatches(first, gregexpr(",", first, fixed = TRUE)))
  if (semicolons) utils::read.csv2(path) else utils::read.csv(path)
}

#' Validate Uploaded Data
#'
#' Validates the uploaded data using specific criteria.
#'
#' @param data Data frame to be validated.
#' @param i18n Translator object for internationalization
#' @return Data frame containing validation results.
#' @importFrom ODAPbackend check_data
#' @export
validateData <- function(data, i18n) {
  check_data(data)
}

#' Validate ODAP Population Data
#'
#' Validates ODAP population data using ODAP-specific criteria.
#'
#' @param data Data frame to be validated (must contain Age and pop columns).
#' @param i18n Translator object for internationalization
#' @return Data frame containing validation results.
#' @export
validateData_opag <- function(data, i18n) {
  ODAPbackend::check_data_opag(data)
}

#' Validate Generic Data (Column-Agnostic)
#'
#' Generic validation for modules that accept any numeric column (heaping, smoothing, graduation).
#' Only requires Age column and at least one numeric value column.
#'
#' @param data Data frame to be validated (must contain Age and at least one numeric column).
#' @param i18n Translator object for internationalization
#' @return Data frame containing validation results.
#' @export
validateData_generic <- function(data, i18n) {
  ODAPbackend::check_data_generic(data)
}

#' Render Data Table
#'
#' Creates a read-only handsontable UI component for displaying data.
#'
#' @param data Data frame to be displayed in the table.
#' @param i18n Translator object for internationalization
#' @return Shiny UI component for data table.
#' @importFrom rhandsontable rhandsontable
#' @importFrom utils head
#' @importFrom stats setNames
#' @export
renderDataTable <- function(data, i18n) {
  data <- data[!names(data) %in% c(".id", ".id_label")]
  sample_df <- head(data)
  etc_df <- setNames(replicate(ncol(sample_df), "   ...", simplify = FALSE), names(sample_df))
  # No spreadsheet row numbers: the table only shows the expected layout
  rhandsontable(rbind(sample_df, as.data.frame(etc_df)), readOnly = TRUE, rowHeaders = NULL)
}

#' Display Validation Results
#'
#' Renders UI elements to display the results of data validation.
#'
#' @param results Data frame with validation results.
#' @param i18n Translator object for internationalization
#' @importFrom shiny wellPanel HTML
#' @importFrom tools toTitleCase
#' @export
displayValidationResults <- function(results, i18n) {
  if (is.null(results) || nrow(results) == 0) {
    return(NULL)
  }

  if (all(results$pass == "Pass")) {
    validation_message_ui(
      "positive", "check circle", i18n$t("All checks passed"),
      next_step = i18n$t("The data are ready to estimate: click Continue.")
    )
  } else {
    failed_checks <- results[results$pass != "Pass", ]
    # Translated when the message (or its title-case form, used by older
    # translation keys) has a translation, otherwise shown as written
    messages <- unique(vapply(failed_checks$message, function(msg) {
      translated <- translate_messages(msg, i18n)
      if (!identical(translated, msg)) return(translated)
      key <- toTitleCase(msg)
      translated <- suppressWarnings(i18n$t(key))
      if (!identical(translated, key)) translated else msg
    }, character(1), USE.NAMES = FALSE))
    validation_message_ui(
      "negative", "times circle", i18n$t("The data cannot be estimated yet"),
      items = data.frame(message = messages, groups = NA_character_, stringsAsFactors = FALSE),
      next_step = i18n$t("Correct the file and upload it again.")
    )
  }
}


#' Validate Data After Group Selection
#'
#' Validates data and updates UI elements after group selection.
#'
#' @param input Shiny input object
#' @param output Shiny output object
#' @param data_in Reactive value containing input data
#' @param group_selection_passed Reactive value indicating if group selection is complete
#' @param i18n Translator object for internationalization
#' @importFrom shiny observe renderUI div
#' @importFrom shiny.semantic action_button
#' @export
validate_data_after_group_selection <- function(input, output, data_in, group_selection_passed, i18n) {
  observe({
    if (group_selection_passed()) {
      check_results <- validate_data(data_in)

      output$validation_results <- renderUI({
        i18n <- usei18n_local()
        input$selected_language
        displayValidationResults(check_results(), i18n)
      })

      output$forward_step2 <- renderUI({
        i18n <- usei18n_local()
        input$selected_language

        if (all(check_results()$pass == "Pass")) {
          div(
            action_button("diagnostics", i18n$t("Diagnostics"), class = "ui blue button"),
            action_button("forward_step", i18n$t("Continue"), class = "ui blue button")
          )
        }
      })
    }
  })
}
