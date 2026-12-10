#' Adult Mortality from Orphanhood Backend
#'
#' Server-side helpers for the orphanhood module. They wrap
#' `MortIndEst::orphanhood_one()` (one census or survey, Timaeus 1992 as
#' implemented in IUSSP Tools for Demographic Estimation) and
#' `MortIndEst::orphanhood_two()` (two censuses or surveys: Timaeus,
#' Preston-Chen, or the Masquelier-Timaeus HIV/AIDS adaptation), which
#' estimate adult mortality (45q15 and 35q15) from the proportion of
#' respondents whose mother or father is alive.
#'
#' By default a run uses the one-parameter Brass logit fit against a standard
#' life table that this file builds and passes as `mlt_data_input`: either a
#' model life table of the chosen family and level, or a standard entered by
#' the user. The other fit interpolates, for each age group, between the
#' levels of a model life table family (`brass_logit = FALSE`). That needs
#' MortIndEst's built-in family lookup, which always selects the male tables,
#' also for maternal orphanhood, so for mothers the female tables are put in
#' their place while it runs (`with_female_model_tables()`).
#'
#' @name orphanhood_backend
#' @noRd
NULL

#' Model life table families available as standards
#' @noRd
ORPHANHOOD_FAMILIES <- c(
  "CD_West", "CD_North", "CD_South", "CD_East",
  "UN_General", "UN_Latin_American", "UN_Chilean", "UN_South_Asian", "UN_Far_Eastern"
)

#' Display names of the model life table families
#' @noRd
ORPHANHOOD_FAMILY_LABELS <- c(
  CD_West = "Coale-Demeny West", CD_North = "Coale-Demeny North",
  CD_South = "Coale-Demeny South", CD_East = "Coale-Demeny East",
  UN_General = "UN General", UN_Latin_American = "UN Latin American",
  UN_Chilean = "UN Chilean", UN_South_Asian = "UN South Asian",
  UN_Far_Eastern = "UN Far East Asian"
)

#' Two-census variants
#' @noRd
ORPHANHOOD_METHODS <- c("timaeus", "preston_chen", "masquelier_timaeus")

#' Display names of the two-census variants
#' @noRd
ORPHANHOOD_METHOD_LABELS <- c(
  timaeus = "Timaeus",
  preston_chen = "Preston-Chen",
  masquelier_timaeus = "Masquelier-Timaeus (HIV/AIDS)"
)

#' How the survival probabilities are fitted to a life table: the
#' one-parameter Brass logit against a standard, or interpolation between the
#' levels of a model life table family
#' @noRd
ORPHANHOOD_FITS <- c("brass", "levels")

#' Display names of the fits
#' @noRd
ORPHANHOOD_FIT_LABELS <- c(
  brass = "Brass logit with the standard",
  levels = "Interpolate between model life table levels"
)

#' Refusal of the level interpolation with a custom standard
#' @noRd
ORPHANHOOD_LEVELS_CUSTOM_MESSAGE <- "Interpolating between model life table levels needs a model life table family or the Spectrum HIV life tables. Use the Brass logit with a custom standard."

#' Messages with values (column names), as templates for translation
#' @noRd
ORPHANHOOD_MESSAGE_TEMPLATES <- c(
  "Missing required columns: %s. Provide Age and NotOrphaned (one census or survey), or Age, NotOrphaned1 and NotOrphaned2 (two censuses or surveys)",
  "Columns must be numeric: %s",
  "Missing values in columns: %s",
  "%s must be proportions above 0 and up to 1 (for example 0.95, not 95)",
  "%s must decline with age: give the proportion of respondents whose parent is alive, not the proportion orphaned",
  "%s (mean age at childbearing) must be between 15 and 50: one value per group, or one per age group",
  "%s must be a single decimal year (for example 1997.8) in each group",
  "%s must take a single value within each group"
)

#' Ages of a user-entered standard life table
#' @noRd
ORPHANHOOD_STANDARD_AGES <- seq(15, 85, 5)

#' Packages the Spectrum HIV life tables need on the search path:
#' `rms::rcs()`, DemoTools' life table functions, and MortIndEst itself for
#' its `mods.r` data set (lazy-loaded data, only visible when attached)
#' @noRd
ORPHANHOOD_SPECTRUM_PACKAGES <- c("rms", "DemoTools", "MortIndEst")

#' Give MortIndEst's Spectrum model HIV prevalence and ART in percent
#'
#' MortIndEst's `predictNQX()` builds the Spectrum HIV life tables from a
#' model fitted on HIV prevalence and ART coverage in percent, but
#' `orphanhood_one()` and `orphanhood_two()` pass it the proportions they
#' receive. They need those proportions too: the HIV adjustment of the
#' proportions not orphaned uses them as proportions. So while `expr` runs,
#' `predictNQX()` multiplies its `hiv` and `art` arguments by 100, and
#' everything else still sees proportions. The original function is put back
#' when `expr` finishes, also on error.
#'
#' @param expr Expression that calls MortIndEst's orphanhood functions.
#' @param active `FALSE` to run `expr` unchanged.
#' @return The value of `expr`.
#' @noRd
with_spectrum_percentages <- function(expr, active = TRUE) {
  ns <- asNamespace("MortIndEst")
  original <- get("predictNQX", envir = ns)
  if (!active || isTRUE(attr(original, "percent_inputs"))) {
    return(expr)
  }
  in_percent <- function(...) {
    args <- list(...)
    args$hiv <- args$hiv * 100
    args$art <- args$art * 100
    # Only the arguments given are passed on: predictNQX() tests missing(am)
    do.call(original, args)
  }
  attr(in_percent, "percent_inputs") <- TRUE
  utils::assignInNamespace("predictNQX", in_percent, ns = "MortIndEst")
  on.exit(utils::assignInNamespace("predictNQX", original, ns = "MortIndEst"), add = TRUE)
  expr
}

#' Give MortIndEst's built-in family lookup the female model life tables
#'
#' `orphanhood_one()` and `orphanhood_two()` (Timaeus and Preston-Chen) filter
#' `MortCast::MLTlookup` with `sex == ifelse(sex == "f", 2, 1)`, where `sex`
#' is the column, so they always take the male tables. While `expr` runs, the
#' lookup holds only the female tables, labelled as male, so mothers get
#' female tables. The original lookup is put back when `expr` finishes, also
#' on error. Not for Masquelier-Timaeus, which already selects the female
#' tables.
#'
#' @param expr Expression that calls MortIndEst's orphanhood functions.
#' @param active `FALSE` to run `expr` unchanged.
#' @return The value of `expr`.
#' @noRd
with_female_model_tables <- function(expr, active = TRUE) {
  if (!active) {
    return(expr)
  }
  lazydata <- .getNamespaceInfo(asNamespace("MortCast"), "lazydata")
  original <- get("MLTlookup", envir = lazydata)
  female <- original[original$sex == 2, , drop = FALSE]
  female$sex[] <- 1
  assign("MLTlookup", female, envir = lazydata)
  on.exit(assign("MLTlookup", original, envir = lazydata), add = TRUE)
  expr
}

#' Series of the HIV table used by the Masquelier-Timaeus method
#' @noRd
ORPHANHOOD_HIV_SERIES <- c("HIVPrev", "ART", "PMTCT")

#' An empty HIV series table (calendar years in rows)
#'
#' @param rows Number of empty rows.
#' @return Data frame with `Year`, `HIVPrev`, `ART` and `PMTCT`, all `NA`.
#' @noRd
orphanhood_blank_hiv_series <- function(rows = 25) {
  data.frame(
    Year = rep(NA_real_, rows),
    HIVPrev = rep(NA_real_, rows),
    ART = rep(NA_real_, rows),
    PMTCT = rep(NA_real_, rows)
  )
}

#' Check the HIV series of the Masquelier-Timaeus method
#'
#' Each series (HIV prevalence among women 15-49, ART coverage, PMTCT
#' coverage) needs at least one value with its year. Blank cells are allowed:
#' each series uses the rows where it has a value.
#'
#' @param series Data frame with `Year`, `HIVPrev`, `ART` and `PMTCT`.
#' @return Character vector of problems (empty when the series are usable).
#' @noRd
check_orphanhood_hiv_series <- function(series) {
  if (is.null(series) || !all(c("Year", ORPHANHOOD_HIV_SERIES) %in% names(series))) {
    return("The HIV series need the columns Year, HIVPrev, ART and PMTCT")
  }
  year <- orphanhood_num(series$Year)
  problems <- character(0)
  for (col in ORPHANHOOD_HIV_SERIES) {
    value <- orphanhood_num(series[[col]])
    if (!any(!is.na(value) & !is.na(year))) {
      problems <- c(problems, sprintf("Enter at least one year with a value for %s in the HIV series", col))
    }
  }
  values <- unlist(lapply(ORPHANHOOD_HIV_SERIES, function(col) orphanhood_num(series[[col]])))
  if (any(!is.na(values) & (values < 0 | values > 1))) {
    problems <- c(problems, "HIV series values must be proportions between 0 and 1 (for example 0.23, not 23)")
  }
  used <- !is.na(year) | Reduce(`|`, lapply(ORPHANHOOD_HIV_SERIES, function(col) !is.na(orphanhood_num(series[[col]]))))
  if (any(used & (is.na(year) | year < 1900 | year > 2100))) {
    problems <- c(problems, "Every row of the HIV series with a value needs a year between 1900 and 2100")
  }
  if (anyDuplicated(year[!is.na(year)])) {
    problems <- c(problems, "Each year can appear only once in the HIV series")
  }
  problems
}

#' One series of the HIV table in the form MortIndEst expects
#'
#' @param series HIV series table.
#' @param col Series column.
#' @return A single number when the series has one value, otherwise a
#'   `data.frame(year, value)` sorted by year (interpolated by MortIndEst).
#' @noRd
orphanhood_hiv_series_input <- function(series, col) {
  year <- orphanhood_num(series$Year)
  value <- orphanhood_num(series[[col]])
  keep <- !is.na(year) & !is.na(value)
  out <- data.frame(year = year[keep], value = value[keep])
  out <- out[order(out$year), , drop = FALSE]
  if (nrow(out) == 1) out$value else out
}

#' Check the inputs of the Spectrum HIV model life tables
#'
#' @param spectrum List with `prev` (two observations only), `art` and `q5`.
#' @param two `TRUE` for two observations, which need `prev`.
#' @return Character vector of problems (empty when the inputs are usable).
#' @noRd
check_orphanhood_spectrum <- function(spectrum, two = FALSE) {
  valid <- function(x, low, high, open = FALSE) {
    x <- suppressWarnings(as.numeric(x))
    length(x) == 1 && !is.na(x) && (if (open) x > low && x < high else x >= low && x <= high)
  }
  problems <- character(0)
  if (two && !valid(spectrum$prev, 0, 1)) {
    problems <- c(problems, "Enter the HIV prevalence among adults as a proportion between 0 and 1")
  }
  if (!valid(spectrum$art, 0, 1)) {
    problems <- c(problems, "Enter the ART coverage as a proportion between 0 and 1")
  }
  if (!valid(spectrum$q5, 0, 1, open = TRUE)) {
    problems <- c(problems, "Enter 5q0 as a probability between 0 and 1 (for example 0.08)")
  }
  problems
}

#' Life expectancy level of the model life table with a given 5q0
#'
#' @param family Model life table family.
#' @param maternal `TRUE` for female tables, `FALSE` for male tables.
#' @param q5 Probability of dying before age 5 (between 0 and 1).
#' @return The e0 level (on the 2.5-year grid) whose 5q0 is closest to `q5`.
#' @noRd
orphanhood_e0_from_q5 <- function(family, maternal, q5) {
  q5 <- suppressWarnings(as.numeric(q5))
  if (length(q5) != 1 || is.na(q5) || q5 <= 0 || q5 >= 1) {
    stop("5q0 must be a probability between 0 and 1 (for example 0.08)")
  }
  if (!family %in% ORPHANHOOD_FAMILIES) {
    stop(sprintf("Unknown model life table family '%s'", family))
  }
  mlt <- MortCast::MLTlookup
  sex_code <- if (isTRUE(maternal)) 2 else 1
  sub <- mlt[mlt$type == family & mlt$sex == sex_code & mlt$e0 <= 100, ]
  levels <- sort(unique(sub$e0))
  q5_levels <- vapply(levels, function(e0) {
    lx <- sub$lx[sub$e0 == e0]
    age <- sub$age[sub$e0 == e0]
    1 - lx[age == 5] / lx[age == 0]
  }, numeric(1))
  levels[which.min(abs(q5_levels - q5))]
}

#' Standardise orphanhood input columns
#'
#' Matches column names ignoring case, `_`, `.` and spaces. Besides the
#' standard names (`Age`, `NotOrphaned`, `NotOrphaned1`, `NotOrphaned2`,
#' `Date`, `Date1`, `Date2`, `MAC`, `MAC1`, `MAC2`, `HIVPrev`), a file may
#' hold both parents of one census or survey:
#'
#' * proportions with the mother and the father alive, `NotOrphanedMother`
#'   and `NotOrphanedFather` (or `prop_mother_alive`, `prop_father_alive`),
#'   or the counts they come from (`mother_alive` and `mother_not_alive`,
#'   `father_alive` and `father_not_alive`);
#' * the mean ages of mothers and of fathers at childbearing, `MACMother` and
#'   `MACFather`;
#' * with two censuses or surveys, `NotOrphanedMother1` and
#'   `NotOrphanedMother2`, `NotOrphanedFather1` and `NotOrphanedFather2`.
#'
#' With `maternal` given, the proportions (and the mean age at childbearing)
#' of that parent become `NotOrphaned` (and `MAC`), and the age groups without
#' them are dropped (paternal estimates usually stop at younger ages). Ages
#' given as labels (`5-9`, `<5`, `95+`) become their lower bound, `AgeStart`
#' or `age_group` columns are read as `Age`, `CensusDate` as `Date`, and
#' `Total` rows are dropped, as are respondents aged 50 and over with one
#' census or survey (the method does not use them).
#'
#' @param data Data frame of orphanhood data.
#' @param maternal `TRUE` or `FALSE` to take the proportions of the mother or
#'   of the father from a file with both, or `NULL` to leave them as they are.
#' @return Data frame with standard column names, keeping all other columns.
#' @noRd
prepare_orphanhood_input <- function(data, maternal = NULL) {
  data <- as.data.frame(data)
  key <- gsub("[_. ]", "", tolower(names(data)))
  # Aliases in order of preference: AgeStart (numbers) before age_group
  aliases <- list(
    Age = c("age", "agestart", "agegroup", "agegrp"),
    NotOrphaned = "notorphaned",
    NotOrphaned1 = "notorphaned1",
    NotOrphaned2 = "notorphaned2",
    NotOrphanedMother = c("notorphanedmother", "propmotheralive", "proportionmotheralive"),
    NotOrphanedFather = c("notorphanedfather", "propfatheralive", "proportionfatheralive"),
    NotOrphanedMother1 = "notorphanedmother1",
    NotOrphanedMother2 = "notorphanedmother2",
    NotOrphanedFather1 = "notorphanedfather1",
    NotOrphanedFather2 = "notorphanedfather2",
    MotherAlive = "motheralive",
    MotherNotAlive = c("mothernotalive", "motherdead"),
    FatherAlive = "fatheralive",
    FatherNotAlive = c("fathernotalive", "fatherdead"),
    Date = c("date", "censusdate", "surveydate"),
    Date1 = "date1",
    Date2 = "date2",
    MAC = "mac",
    MAC1 = "mac1",
    MAC2 = "mac2",
    MACMother = c("macmother", "macmaternal"),
    MACFather = c("macfather", "macpaternal"),
    HIVPrev = "hivprev"
  )
  for (std in names(aliases)) {
    if (std %in% names(data)) next
    for (alias in aliases[[std]]) {
      hit <- which(key == alias)
      if (length(hit) > 0) {
        names(data)[hit[1]] <- std
        break
      }
    }
  }
  if ("NotOrphaned2" %in% names(data) && !"NotOrphaned1" %in% names(data) &&
      "NotOrphaned" %in% names(data)) {
    names(data)[names(data) == "NotOrphaned"] <- "NotOrphaned1"
  }

  # Counts of respondents whose parent is alive and not alive
  for (parent in c("Mother", "Father")) {
    prop_col <- paste0("NotOrphaned", parent)
    alive <- paste0(parent, "Alive")
    not_alive <- paste0(parent, "NotAlive")
    if (!prop_col %in% names(data) && all(c(alive, not_alive) %in% names(data))) {
      a <- orphanhood_num(data[[alive]])
      n <- orphanhood_num(data[[not_alive]])
      data[[prop_col]] <- ifelse(a + n > 0, a / (a + n), NA_real_)
    }
  }

  if ("Age" %in% names(data) && !is.numeric(data$Age)) {
    data <- data[!is_total_age_label(data$Age), , drop = FALSE]
    start <- age_label_start(data$Age)
    # Labels that are not ages stay as they are, for validation to report
    if (!anyNA(start[!is.na(data$Age)])) data$Age <- start
  }

  # The one-census method has coefficients for respondents aged 5-9 to 45-49
  # only: older age groups, where few parents survive and proportions often
  # reach zero, are not used
  if (orphanhood_observations(data) == 1 && "Age" %in% names(data)) {
    age <- orphanhood_num(data$Age)
    # Ages that are all 50 or over are wrong, not unused: validation says so
    if (any(!is.na(age) & age < 50)) {
      data <- data[is.na(age) | age < 50, , drop = FALSE]
    }
  }

  # One parent of a file with both
  if (!is.null(maternal) && length(orphanhood_parent_columns(data)) > 0) {
    parent <- if (isTRUE(maternal)) "Mother" else "Father"
    one <- paste0("NotOrphaned", parent)
    two <- paste0("NotOrphaned", parent, 1:2)
    if (all(two %in% names(data))) {
      data$NotOrphaned1 <- data[[two[1]]]
      data$NotOrphaned2 <- data[[two[2]]]
      keep <- !is.na(orphanhood_num(data$NotOrphaned1)) | !is.na(orphanhood_num(data$NotOrphaned2))
      data <- data[keep, , drop = FALSE]
    } else if (one %in% names(data)) {
      data$NotOrphaned <- data[[one]]
      data <- data[!is.na(orphanhood_num(data$NotOrphaned)), , drop = FALSE]
    }
    mac_col <- paste0("MAC", parent)
    if (!"MAC" %in% names(data) && mac_col %in% names(data)) data$MAC <- data[[mac_col]]
  }
  rownames(data) <- NULL
  data
}

#' Parents whose proportions not orphaned the data hold
#'
#' @param data Data passed through `prepare_orphanhood_input()`.
#' @return `c("maternal", "paternal")` when the data hold a generic
#'   `NotOrphaned` (or two observations) or both parents, otherwise the one
#'   parent they hold.
#' @noRd
orphanhood_parents_available <- function(data) {
  parents <- orphanhood_parent_columns(data)
  if (length(parents) != 1) {
    return(c("maternal", "paternal"))
  }
  if (parents == "Mother") "maternal" else "paternal"
}

#' Number of observations (censuses or surveys) in orphanhood data
#'
#' @param data Data frame already passed through `prepare_orphanhood_input()`.
#' @return `2` when the data hold a `NotOrphaned2` column (or one per
#'   parent), `1` otherwise.
#' @noRd
orphanhood_observations <- function(data) {
  two <- c("NotOrphaned2", "NotOrphanedMother2", "NotOrphanedFather2")
  if (any(two %in% names(data))) 2L else 1L
}

#' Build one validation row in the app's standard format
#' @noRd
orphanhood_check_row <- function(check, failed, message) {
  data.frame(
    check = check,
    message = if (isTRUE(failed)) message else NA_character_,
    pass = if (isTRUE(failed)) "Fail" else "Pass",
    stringsAsFactors = FALSE
  )
}

#' Numeric values of a column, `NA` where the value is not a number
#' @noRd
orphanhood_num <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}

#' Validate one group of orphanhood data
#' @noRd
check_orphanhood_group <- function(df) {
  obs <- orphanhood_observations(df)
  prop_cols <- if (obs == 2) c("NotOrphaned1", "NotOrphaned2") else "NotOrphaned"
  required <- c("Age", prop_cols)
  missing_cols <- setdiff(required, names(df))
  has_cols <- length(missing_cols) == 0

  rows <- list(orphanhood_check_row(
    "check required columns",
    !has_cols,
    paste0(
      "Missing required columns: ", paste(missing_cols, collapse = ", "),
      ". Provide Age and NotOrphaned (one census or survey), or Age, NotOrphaned1 and NotOrphaned2 (two censuses or surveys)"
    )
  ))
  if (!has_cols) {
    return(do.call(rbind, rows))
  }

  vals <- lapply(df[required], orphanhood_num)
  non_numeric <- vapply(required, function(col) {
    any(is.na(vals[[col]]) & !is.na(df[[col]]) & nzchar(trimws(as.character(df[[col]]))))
  }, logical(1))
  rows[[length(rows) + 1]] <- orphanhood_check_row(
    "check numeric columns",
    any(non_numeric),
    paste0("Columns must be numeric: ", paste(required[non_numeric], collapse = ", "))
  )

  has_na <- vapply(vals, function(x) any(is.na(x)), logical(1))
  rows[[length(rows) + 1]] <- orphanhood_check_row(
    "check missing values",
    any(has_na),
    paste0("Missing values in columns: ", paste(required[has_na], collapse = ", "))
  )

  age <- sort(vals$Age)
  ages_ok <- length(age) > 0 && !anyNA(age) &&
    all(age %% 5 == 0) && !anyDuplicated(age) &&
    all(diff(age) == 5) && sum(age >= 5 & age <= 45) >= 3
  rows[[length(rows) + 1]] <- orphanhood_check_row(
    "check age groups",
    !ages_ok,
    "Age must hold consecutive five-year groups of respondents (lower bounds 0, 5, 10, ...), each once, including at least three groups between 5 and 45"
  )

  props <- unlist(vals[prop_cols])
  rows[[length(rows) + 1]] <- orphanhood_check_row(
    "check proportions",
    any(!is.na(props) & (props <= 0 | props > 1)),
    paste0(
      paste(prop_cols, collapse = ", "),
      " must be proportions above 0 and up to 1 (for example 0.95, not 95)"
    )
  )

  # The proportion with a living parent falls with the age of the respondent.
  # A proportion that ends higher than it starts is usually the proportion
  # orphaned, or the age groups are in the wrong order.
  ordered <- order(vals$Age)
  rising <- vapply(prop_cols, function(col) {
    p <- vals[[col]][ordered]
    p <- p[!is.na(p)]
    length(p) >= 2 && p[length(p)] >= p[1]
  }, logical(1))
  rows[[length(rows) + 1]] <- orphanhood_check_row(
    "check proportions decline with age",
    any(rising),
    paste0(
      paste(prop_cols[rising], collapse = ", "),
      " must decline with age: give the proportion of respondents whose parent is alive, not the proportion orphaned"
    )
  )

  # Optional columns are checked only when present
  mac_cols <- intersect(if (obs == 2) c("MAC", "MAC1", "MAC2") else "MAC", names(df))
  for (col in mac_cols) {
    v <- stats::na.omit(orphanhood_num(df[[col]]))
    rows[[length(rows) + 1]] <- orphanhood_check_row(
      paste("check", col),
      length(v) == 0 || any(v < 15 | v > 50),
      sprintf("%s (mean age at childbearing) must be between 15 and 50: one value per group, or one per age group", col)
    )
  }

  date_cols <- intersect(if (obs == 2) c("Date1", "Date2") else "Date", names(df))
  dates <- list()
  for (col in date_cols) {
    v <- unique(stats::na.omit(orphanhood_num(df[[col]])))
    dates[[col]] <- v
    rows[[length(rows) + 1]] <- orphanhood_check_row(
      paste("check", col),
      length(v) != 1 || v < 1900 || v > 2100,
      sprintf("%s must be a single decimal year (for example 1997.8) in each group", col)
    )
  }
  if (all(c("Date1", "Date2") %in% names(dates)) &&
      length(dates$Date1) == 1 && length(dates$Date2) == 1) {
    rows[[length(rows) + 1]] <- orphanhood_check_row(
      "check date order",
      dates$Date2 <= dates$Date1,
      "Date2 must be later than Date1"
    )
  }

  if ("HIVPrev" %in% names(df)) {
    hiv <- orphanhood_num(df$HIVPrev)
    rows[[length(rows) + 1]] <- orphanhood_check_row(
      "check HIVPrev",
      obs == 2 || any(is.na(hiv)) || any(hiv < 0 | hiv > 1),
      if (obs == 2) {
        "The HIV adjustment (HIVPrev) is available only for one census or survey"
      } else {
        "HIVPrev must be a proportion between 0 and 1 in every age group"
      }
    )
  }

  do.call(rbind, rows)
}

#' Validate orphanhood input data
#'
#' Runs all checks per group (`.id`) and returns the standard validation table
#' used by the shared data context.
#'
#' @param data Data frame of orphanhood data, optionally with `.id`.
#' @return Data frame with columns `check`, `message` and `pass`.
#' @noRd
check_data_orphanhood <- function(data) {
  base <- prepare_orphanhood_input(data)
  # A file with both parents is checked for each of them
  parents <- orphanhood_parent_columns(base)
  versions <- if (length(parents) == 0) {
    list(base)
  } else {
    lapply(parents, function(parent) prepare_orphanhood_input(data, maternal = parent == "Mother"))
  }
  do.call(rbind, lapply(versions, function(df) {
    if (!".id" %in% names(df)) {
      df$.id <- "all"
    }
    split_data <- split(df, df$.id)
    do.call(rbind, lapply(names(split_data), function(id) {
      rows <- check_orphanhood_group(split_data[[id]])
      rows$.id <- id
      rows
    }))
  }))
}

#' Parents with their own proportions not orphaned in the data
#'
#' @param data Data passed through `prepare_orphanhood_input()`.
#' @return `"Mother"` and/or `"Father"`, or `character(0)` when the data use
#'   `NotOrphaned` (or `NotOrphaned1` and `NotOrphaned2`).
#' @noRd
orphanhood_parent_columns <- function(data) {
  has <- names(data)
  if (any(c("NotOrphaned", "NotOrphaned1", "NotOrphaned2") %in% has)) {
    return(character(0))
  }
  held <- vapply(c("Mother", "Father"), function(parent) {
    paste0("NotOrphaned", parent) %in% has || all(paste0("NotOrphaned", parent, 1:2) %in% has)
  }, logical(1))
  c("Mother", "Father")[held]
}

#' Message for a group without proportions for the chosen parent
#' @noRd
ORPHANHOOD_NO_PARENT_MESSAGE <- "This group has no proportions not orphaned for the chosen parent"

#' Messages when the data hold the other parent only
#' @noRd
ORPHANHOOD_PARENT_MESSAGES <- c(
  maternal = "Your data give the proportions with the father alive only: choose the father as the parent",
  paternal = "Your data give the proportions with the mother alive only: choose the mother as the parent"
)

#' Validate Orphanhood Data
#'
#' Wrapper used by the shared data context of the orphanhood module.
#'
#' @param data Data frame to be validated.
#' @param i18n Translator object for internationalization.
#' @return Data frame containing validation results.
#' @noRd
validateData_orphanhood <- function(data, i18n) {
  check_data_orphanhood(data)
}

#' Snap a life expectancy to the levels of the model life tables
#'
#' @param e0 Life expectancy at birth.
#' @return The nearest level on the 2.5-year grid between 20 and 100.
#' @noRd
orphanhood_snap_e0 <- function(e0) {
  e0 <- suppressWarnings(as.numeric(e0))
  if (length(e0) != 1 || is.na(e0)) {
    stop("The life expectancy of the standard must be a number")
  }
  min(max(round(e0 / 2.5) * 2.5, 20), 100)
}

#' Model life table used as the Brass logit standard
#'
#' @param family Model life table family (one of `ORPHANHOOD_FAMILIES`).
#' @param maternal `TRUE` for maternal orphanhood (female tables), `FALSE` for
#'   paternal orphanhood (male tables).
#' @param e0 Life expectancy at birth of the standard; snapped to the
#'   available levels.
#' @return Data frame with `age` (0 to 100) and `lx` (survivors out of 1).
#' @noRd
orphanhood_model_standard <- function(family, maternal, e0) {
  if (!family %in% ORPHANHOOD_FAMILIES) {
    stop(sprintf(
      "Unknown model life table family '%s'. Choose one of: %s",
      family, paste(ORPHANHOOD_FAMILIES, collapse = ", ")
    ))
  }
  level <- orphanhood_snap_e0(e0)
  sex_code <- if (isTRUE(maternal)) 2 else 1
  mlt <- MortCast::MLTlookup
  keep <- mlt$type == family & mlt$sex == sex_code & mlt$e0 == level & mlt$age <= 100
  out <- data.frame(age = mlt$age[keep], lx = mlt$lx[keep] / 1e5)
  out[order(out$age), , drop = FALSE]
}

#' Check a user-entered standard life table
#'
#' @param standard Data frame with `age` and `lx`.
#' @return Character vector of problems (empty when the standard is usable).
#' @noRd
check_orphanhood_standard <- function(standard) {
  if (is.null(standard) || !all(c("age", "lx") %in% names(standard))) {
    return("The custom standard needs columns age and lx")
  }
  age <- orphanhood_num(standard$age)
  lx <- orphanhood_num(standard$lx)
  problems <- character(0)
  if (!isTRUE(all(ORPHANHOOD_STANDARD_AGES %in% age))) {
    problems <- c(problems, "The custom standard must cover ages 15 to 85 in five-year steps")
  }
  lx <- lx[order(age)]
  if (anyNA(lx)) {
    problems <- c(problems, "Enter lx for every age of the custom standard")
  } else if (any(lx <= 0 | lx > 1)) {
    problems <- c(problems, "Custom standard lx values must be survivors out of 1 (between 0 and 1)")
  } else if (any(diff(lx) > 0)) {
    problems <- c(problems, "Custom standard lx values must not increase with age")
  }
  problems
}

#' One value per group: from a data column when present, otherwise a fallback
#'
#' @param df Data for one group.
#' @param cols Candidate columns, in order of preference.
#' @param fallback Value used when none of the columns holds a value.
#' @param what Description used in the error message.
#' @noRd
orphanhood_group_value <- function(df, cols, fallback, what) {
  for (col in intersect(cols, names(df))) {
    vals <- unique(stats::na.omit(orphanhood_num(df[[col]])))
    if (length(vals) > 1) {
      stop(sprintf("%s must take a single value within each group", col))
    }
    if (length(vals) == 1) {
      return(vals)
    }
  }
  fallback <- if (is.null(fallback)) NA_real_ else suppressWarnings(as.numeric(fallback))
  if (length(fallback) != 1 || is.na(fallback)) {
    stop(sprintf("A %s is required", what))
  }
  fallback
}

#' Mean age at childbearing for one group
#'
#' A MAC column may hold one value for the whole group or one value per age
#' group of respondents (as in the Masquelier-Timaeus examples); blank cells
#' are allowed in the second case.
#'
#' @param df Data for one group, sorted by age.
#' @param cols Candidate columns, in order of preference.
#' @param fallback Value used when none of the columns holds a value.
#' @return A single number, or one number (possibly `NA`) per row of `df`.
#' @noRd
orphanhood_group_mac <- function(df, cols, fallback) {
  for (col in intersect(cols, names(df))) {
    vals <- orphanhood_num(df[[col]])
    distinct <- unique(stats::na.omit(vals))
    if (length(distinct) == 1) {
      return(distinct)
    }
    if (length(distinct) > 1) {
      return(vals)
    }
  }
  orphanhood_group_value(df, character(0), fallback, "mean age at childbearing")
}

#' Estimate adult mortality from orphanhood for a single group
#'
#' @param df Data frame for one group (already standardised).
#' @param maternal `TRUE` for maternal orphanhood, `FALSE` for paternal.
#' @param method Two-census variant (`"timaeus"` or `"preston_chen"`); ignored
#'   for one census or survey.
#' @param standard Standard life table (`age`, `lx`) for the Brass logit fit.
#' @param mac Mean age at childbearing, used when the data hold no MAC column.
#' @param date_obs Decimal year of the census or survey (one observation),
#'   used when the data hold no Date column.
#' @param date1,date2 Decimal years of the two observations, used when the
#'   data hold no Date1 / Date2 columns.
#' @param hiv_vert_transm,hiv_fert_ratio,hiv_prop_partner HIV adjustment
#'   parameters, used when the data hold an HIVPrev column.
#' @param hiv_series HIV series table (`Year`, `HIVPrev`, `ART`, `PMTCT`) for
#'   the Masquelier-Timaeus method.
#' @param hiv_period How period HIV and ART covariates are evaluated in the
#'   Masquelier-Timaeus method: `"midpoint"` or `"average"`.
#' @param spectrum `NULL`, or a list (`prev`, `art`, `q5`, `e0`) to use the
#'   Spectrum HIV model life tables instead of `standard`.
#' @param fit `"brass"` (one-parameter Brass logit against `standard` or the
#'   Spectrum table at level `spectrum$e0`) or `"levels"` (interpolate between
#'   the levels of `family`, or of the Spectrum tables).
#' @param family Model life table family interpolated with `fit = "levels"`.
#' @return List with `estimates` (one row per age group of respondents), `lx`
#'   (fitted life tables) and, for Masquelier-Timaeus, `hiv_adjustment`.
#' @noRd
orphanhood_estimate_group <- function(df,
                                      maternal = TRUE,
                                      method = "timaeus",
                                      standard,
                                      mac = NULL,
                                      date_obs = NULL,
                                      date1 = NULL,
                                      date2 = NULL,
                                      hiv_vert_transm = 1 / 3,
                                      hiv_fert_ratio = 3 / 4,
                                      hiv_prop_partner = 1 / 2,
                                      hiv_series = NULL,
                                      hiv_period = "midpoint",
                                      spectrum = NULL,
                                      fit = "brass",
                                      family = NULL) {
  df <- df[order(orphanhood_num(df$Age)), , drop = FALSE]
  age <- orphanhood_num(df$Age)
  obs <- orphanhood_observations(df)
  std <- if (is.null(standard)) NULL else {
    data.frame(age = orphanhood_num(standard$age), lx = orphanhood_num(standard$lx))
  }
  levels <- identical(fit, "levels")
  if (levels && is.null(spectrum) && is.null(family)) {
    stop(ORPHANHOOD_LEVELS_CUSTOM_MESSAGE)
  }
  # The model life tables used without a standard (built-in lookup)
  set_tables <- function(args) {
    if (levels && is.null(spectrum)) {
      args$mlt_family <- family
    } else if (is.null(spectrum)) {
      args$mlt_data_input <- std
    }
    args
  }
  call_mortindest <- function(fun, args, masquelier = FALSE) {
    with_mortindest_deps(
      with_spectrum_percentages(
        with_female_model_tables(
          # Rows with implausible values are flagged below, so the NaN
          # warnings they raise inside MortIndEst are not needed.
          suppressWarnings(suppressMessages(do.call(fun, args))),
          active = levels && is.null(spectrum) && maternal && !masquelier
        ),
        active = !is.null(spectrum)
      ),
      extra = if (is.null(spectrum)) character(0) else ORPHANHOOD_SPECTRUM_PACKAGES
    )
  }

  if (obs == 1) {
    date_obs <- orphanhood_group_value(df, "Date", date_obs, "date of observation")
    mac <- orphanhood_group_mac(df, "MAC", mac)
    hiv <- if ("HIVPrev" %in% names(df)) orphanhood_num(df$HIVPrev) else NULL
    args <- list(
      prop_not_orphan = orphanhood_num(df$NotOrphaned),
      age = age,
      maternal = maternal,
      mac = mac,
      date = date_obs,
      brass_logit = !levels,
      HIV_vert_transm = hiv_vert_transm,
      HIV_fert_ratio = hiv_fert_ratio,
      HIV_prop_partner = hiv_prop_partner,
      verbose = FALSE
    )
    args <- set_tables(args)
    if (is.null(spectrum)) {
      args$HIV_prev_antenatal <- if (!is.null(hiv) && maternal) hiv
      args$HIV_prev <- if (!is.null(hiv) && !maternal) hiv
    } else {
      # Spectrum model life tables built from HIV prevalence (HIVPrev, by age
      # group of respondents), ART coverage and 5q0
      if (is.null(hiv)) {
        stop("The Spectrum HIV life tables need an HIVPrev column (HIV prevalence by age group)")
      }
      args$brass_logit_e0 <- spectrum$e0
      args$brass_logit_5q0 <- rep(spectrum$q5, length(age))
      args$HIV_prev <- hiv
      args$HIV_art <- rep(spectrum$art, length(age))
    }
    res <- call_mortindest(MortIndEst::orphanhood_one, args)
    index <- as.data.frame(res$adult_mort_index)
    ref_date <- index$time_location
  } else {
    date1 <- orphanhood_group_value(df, "Date1", date1, "date of the first observation")
    date2 <- orphanhood_group_value(df, "Date2", date2, "date of the second observation")
    if (date2 <= date1) {
      stop("The second observation must be later than the first")
    }
    mac1 <- orphanhood_group_mac(df, c("MAC1", "MAC"), mac)
    mac2 <- orphanhood_group_mac(df, c("MAC2", "MAC"), mac)
    if (identical(method, "timaeus") && !all(c(15, 20) %in% age)) {
      stop("The Timaeus two-census method needs respondents aged 15-19 and 20-24")
    }
    masquelier <- identical(method, "masquelier_timaeus")
    if (masquelier && !maternal) {
      stop("The Masquelier-Timaeus method is for maternal orphanhood only")
    }
    if (masquelier && !is.null(spectrum)) {
      stop("Use a model life table or a custom standard with the Masquelier-Timaeus method")
    }
    args <- list(
      prop1_not_orphan = orphanhood_num(df$NotOrphaned1),
      prop2_not_orphan = orphanhood_num(df$NotOrphaned2),
      age1 = age,
      age2 = age,
      date1 = date1,
      date2 = date2,
      maternal = maternal,
      method = method,
      mac1 = mac1,
      mac2 = mac2,
      brass_logit = !levels,
      HIV_period_covariates = hiv_period,
      verbose = FALSE
    )
    args <- set_tables(args)
    if (!is.null(spectrum)) {
      # Spectrum model life tables for the period between the observations
      args$brass_logit_e0 <- spectrum$e0
      args$HIV_prev <- spectrum$prev
      args$HIV_art <- spectrum$art
      args$HIV_5q0 <- spectrum$q5
    }
    if (masquelier) {
      args$HIV_prev <- orphanhood_hiv_series_input(hiv_series, "HIVPrev")
      args$HIV_art <- orphanhood_hiv_series_input(hiv_series, "ART")
      args$HIV_pmtct <- orphanhood_hiv_series_input(hiv_series, "PMTCT")
    }
    res <- call_mortindest(MortIndEst::orphanhood_two, args, masquelier = masquelier)
    index <- as.data.frame(res$adult_mort_index)
    # Two-census estimates refer to the period between the observations
    ref_date <- rep((date1 + date2) / 2, nrow(index))
  }

  if (nrow(index) == 0) {
    stop("The method returned no estimates for these age groups")
  }
  plausible <- is.finite(index$q15_45) & index$q15_45 > 0 & index$q15_45 < 1 &
    is.finite(index$q15_35) & index$q15_35 > 0 & index$q15_35 < 1
  if (!any(plausible)) {
    stop("No plausible estimates: 45q15 fell outside 0-1 in every age group. Check that the proportions not orphaned are proportions that decline with age")
  }

  estimates <- data.frame(
    Age = index$age,
    age_label = paste0(index$age, "-", index$age + 4),
    q15_45 = index$q15_45,
    q15_35 = index$q15_35,
    ref_date = ref_date,
    plausible = plausible,
    stringsAsFactors = FALSE
  )
  if (obs == 1) {
    estimates$years_before <- date_obs - estimates$ref_date
  } else {
    estimates$years_between <- rep(date2 - date1, nrow(estimates))
  }

  lx_est <- as.data.frame(res$lx_estimates)
  lx <- data.frame(
    Age = lx_est$age,
    age_mlt = lx_est$age_mlt,
    lx = lx_est$lx_interp,
    stringsAsFactors = FALSE
  )
  lx <- lx[!is.na(lx$lx), , drop = FALSE]

  out <- list(estimates = estimates, lx = lx)
  if (obs == 2 && identical(method, "masquelier_timaeus")) {
    # Proportions before and after the HIV adjustment, and the conditional
    # maternal survival p(25, n) they give
    p25 <- as.data.frame(res$p25_estimates)
    out$hiv_adjustment <- data.frame(
      Age = p25$age,
      NotOrphaned1 = p25$prop_not_orphanone,
      NotOrphaned2 = p25$prop_not_orphantwo,
      NotOrphaned1_adjusted = p25$prop_not_orphan_hiv_adjone,
      NotOrphaned2_adjusted = p25$prop_not_orphan_hiv_adjtwo,
      HIV_birth1 = p25$HIV_birthone,
      HIV_birth2 = p25$HIV_birthtwo,
      p25_n = p25$p25_n,
      stringsAsFactors = FALSE
    )
  }
  out
}

#' Estimate adult mortality from orphanhood for all groups
#'
#' Splits the data by `.id`, applies the method to each group and keeps going
#' when a single group fails.
#'
#' @param data Data frame with `Age` and `NotOrphaned` (one observation) or
#'   `NotOrphaned1` and `NotOrphaned2` (two observations), optional `Date`,
#'   `Date1`, `Date2`, `MAC`, `MAC1`, `MAC2` and `HIVPrev` columns, and
#'   optionally `.id` / `.id_label`.
#' @param maternal `TRUE` (default) for maternal orphanhood, `FALSE` for
#'   paternal orphanhood.
#' @param method Two-census variant: `"timaeus"` (default) or
#'   `"preston_chen"`. Ignored for one census or survey.
#' @param family Model life table family of the standard.
#' @param std_e0 Life expectancy at birth of the standard model life table.
#' @param standard Optional user-entered standard: data frame with `age`
#'   (15 to 85 by 5) and `lx` (survivors out of 1). When given, `family` and
#'   `std_e0` are not used.
#' @param mac Mean age at childbearing for groups without a MAC column.
#' @param date_obs,date1,date2 Decimal years of observation for groups
#'   without date columns.
#' @param hiv_vert_transm,hiv_fert_ratio,hiv_prop_partner HIV adjustment
#'   parameters (Timaeus and Nunn 1997), used when the data hold `HIVPrev`.
#' @param std_q5 Optional 5q0 of the standard: when given, the level of the
#'   model life table is the one with the closest 5q0 and `std_e0` is not
#'   used.
#' @param hiv_series HIV series table (`Year`, `HIVPrev`, `ART`, `PMTCT`;
#'   proportions by calendar year) for the Masquelier-Timaeus method. The same
#'   series is used for every group.
#' @param hiv_period `"midpoint"` (default) or `"average"`: how period HIV and
#'   ART covariates are evaluated in the Masquelier-Timaeus method.
#' @param spectrum `NULL`, or a list with `art` (ART coverage), `q5` (5q0) and,
#'   for two observations, `prev` (HIV prevalence among adults) to use the
#'   Spectrum HIV model life tables (Stover et al. 2012) instead of a standard.
#'   With one observation the HIV prevalence by age group comes from the
#'   HIVPrev column. The level is chosen by `std_e0`.
#' @param fit `"brass"` (default): one-parameter Brass logit against the
#'   standard. `"levels"`: for each age group, interpolate between the levels
#'   of the model life table `family` (or of the Spectrum tables); no standard
#'   level is used, and it cannot be combined with a custom `standard`.
#' @param progress Optional function called as `progress(done, total)` after
#'   each group, to show a progress bar.
#' @return List with `estimates` (all groups, with `.id`), `lx` (fitted life
#'   tables), `standard` (the standard life table used), `hiv_adjustment`
#'   (Masquelier-Timaeus only), `group_errors` (data frame of `.id` and
#'   `message`) and `params`.
#' @noRd
run_orphanhood <- function(data,
                           maternal = TRUE,
                           method = "timaeus",
                           family = "CD_West",
                           std_e0 = 60,
                           standard = NULL,
                           mac = NULL,
                           date_obs = NULL,
                           date1 = NULL,
                           date2 = NULL,
                           hiv_vert_transm = 1 / 3,
                           hiv_fert_ratio = 3 / 4,
                           hiv_prop_partner = 1 / 2,
                           std_q5 = NULL,
                           hiv_series = NULL,
                           hiv_period = "midpoint",
                           spectrum = NULL,
                           fit = "brass",
                           progress = NULL) {
  if (!method %in% ORPHANHOOD_METHODS) {
    stop(sprintf(
      "Unknown two-census method '%s'. Choose one of: %s",
      method, paste(ORPHANHOOD_METHODS, collapse = ", ")
    ))
  }
  maternal <- isTRUE(maternal)
  hiv_period <- match.arg(hiv_period, c("midpoint", "average"))
  fit <- match.arg(fit, ORPHANHOOD_FITS)
  levels <- identical(fit, "levels")
  if (levels && !is.null(standard) && is.null(spectrum)) {
    stop(ORPHANHOOD_LEVELS_CUSTOM_MESSAGE)
  }

  if (!is.null(spectrum)) {
    problems <- check_orphanhood_spectrum(spectrum, two = FALSE)
    if (length(problems) > 0) {
      stop(paste(problems, collapse = "; "))
    }
    std_e0 <- orphanhood_snap_e0(std_e0)
    std_q5 <- NULL
    spectrum <- list(
      prev = if (is.null(spectrum$prev)) NULL else as.numeric(spectrum$prev),
      art = as.numeric(spectrum$art), q5 = as.numeric(spectrum$q5), e0 = std_e0
    )
    std <- NULL
    standard <- NULL
  } else if (levels) {
    # Each age group finds its own level of the family: no standard
    if (!family %in% ORPHANHOOD_FAMILIES) {
      stop(sprintf(
        "Unknown model life table family '%s'. Choose one of: %s",
        family, paste(ORPHANHOOD_FAMILIES, collapse = ", ")
      ))
    }
    std <- NULL
    std_q5 <- NULL
  } else if (is.null(standard)) {
    std_e0 <- if (is.null(std_q5)) {
      orphanhood_snap_e0(std_e0)
    } else {
      orphanhood_e0_from_q5(family, maternal, std_q5)
    }
    std <- orphanhood_model_standard(family, maternal, std_e0)
  } else {
    problems <- check_orphanhood_standard(standard)
    if (length(problems) > 0) {
      stop(paste(problems, collapse = "; "))
    }
    std <- data.frame(age = orphanhood_num(standard$age), lx = orphanhood_num(standard$lx))
    std <- std[order(std$age), , drop = FALSE]
  }

  parents <- orphanhood_parent_columns(prepare_orphanhood_input(data))
  wanted <- if (maternal) "Mother" else "Father"
  if (length(parents) > 0 && !wanted %in% parents) {
    stop(ORPHANHOOD_PARENT_MESSAGES[[if (maternal) "maternal" else "paternal"]])
  }
  ids_before <- if (".id" %in% names(data)) unique(as.character(data$.id)) else character(0)
  data <- prepare_orphanhood_input(data, maternal = maternal)
  obs <- orphanhood_observations(data)
  if (!is.null(spectrum) && obs == 2) {
    problems <- check_orphanhood_spectrum(spectrum, two = TRUE)
    if (length(problems) > 0) {
      stop(paste(problems, collapse = "; "))
    }
  }
  masquelier <- obs == 2 && identical(method, "masquelier_timaeus")
  if (masquelier) {
    if (!maternal) {
      stop("The Masquelier-Timaeus method is for maternal orphanhood only")
    }
    if (!is.null(spectrum)) {
      stop("Use a model life table or a custom standard with the Masquelier-Timaeus method")
    }
    problems <- check_orphanhood_hiv_series(hiv_series)
    if (length(problems) > 0) {
      stop(paste(problems, collapse = "; "))
    }
    hiv_series <- as.data.frame(hiv_series)[, c("Year", ORPHANHOOD_HIV_SERIES)]
    hiv_series[] <- lapply(hiv_series, orphanhood_num)
    hiv_series <- hiv_series[rowSums(!is.na(hiv_series)) > 0, , drop = FALSE]
    hiv_series <- hiv_series[order(hiv_series$Year), , drop = FALSE]
    rownames(hiv_series) <- NULL
  }
  by_group <- run_by_group(
    data,
    orphanhood_estimate_group,
    maternal = maternal, method = method, standard = std,
    mac = mac, date_obs = date_obs, date1 = date1, date2 = date2,
    hiv_vert_transm = hiv_vert_transm, hiv_fert_ratio = hiv_fert_ratio,
    hiv_prop_partner = hiv_prop_partner,
    hiv_series = if (masquelier) hiv_series else NULL,
    hiv_period = hiv_period,
    spectrum = spectrum,
    fit = fit,
    family = if (levels && is.null(spectrum)) family else NULL,
    check = check_orphanhood_group,
    progress = progress
  )
  # Groups without any proportion for the chosen parent were dropped
  group_errors <- by_group[["group_errors"]]
  lost <- setdiff(ids_before, unique(as.character(data$.id)))
  if (length(lost) > 0) {
    group_errors <- rbind(group_errors, data.frame(
      .id = lost, message = ORPHANHOOD_NO_PARENT_MESSAGE, stringsAsFactors = FALSE
    ))
  }

  hiv <- obs == 1 && "HIVPrev" %in% names(data)
  list(
    estimates = by_group[["estimates"]],
    lx = by_group[["lx"]],
    standard = std,
    hiv_adjustment = by_group[["hiv_adjustment"]],
    group_errors = group_errors,
    params = list(
      observations = obs,
      maternal = maternal,
      method = if (obs == 2) method else NA_character_,
      standard_type = if (!is.null(spectrum)) "spectrum" else if (is.null(standard)) "model" else "custom",
      fit = fit,
      family = if (is.null(standard) && is.null(spectrum)) family else NA_character_,
      std_e0 = if (is.null(standard) && !levels) std_e0 else NA_real_,
      std_q5 = if (is.null(standard) && !levels && !is.null(std_q5)) as.numeric(std_q5) else NA_real_,
      spectrum_prev = if (!is.null(spectrum) && obs == 2) spectrum$prev else NA_real_,
      spectrum_art = if (!is.null(spectrum)) spectrum$art else NA_real_,
      spectrum_q5 = if (!is.null(spectrum)) spectrum$q5 else NA_real_,
      mac = mac,
      date_obs = if (obs == 1) date_obs else NULL,
      date1 = if (obs == 2) date1 else NULL,
      date2 = if (obs == 2) date2 else NULL,
      hiv = hiv,
      hiv_vert_transm = if (hiv) hiv_vert_transm else NA_real_,
      hiv_fert_ratio = if (hiv) hiv_fert_ratio else NA_real_,
      hiv_prop_partner = if (hiv && !maternal) hiv_prop_partner else NA_real_,
      masquelier = masquelier,
      hiv_series = if (masquelier) hiv_series else NULL,
      hiv_period = if (masquelier) hiv_period else NA_character_
    )
  )
}

#' Settings behind an orphanhood run, for display
#'
#' @param params Parameters of a run (`run_orphanhood()$params`).
#' @return Data frame with `label`, `value` and `translate_value` (English; the
#'   module translates the labels, and the values flagged in
#'   `translate_value`), one row per setting that applies to the run.
#' @noRd
orphanhood_settings_items <- function(params) {
  two <- identical(as.integer(params$observations), 2L)
  item <- function(label, value, translate = FALSE) {
    data.frame(label = label, value = value, translate_value = translate,
               stringsAsFactors = FALSE)
  }
  data_value <- function(x) {
    if (is.null(x) || length(x) == 0 || all(is.na(x))) NULL else format(round(as.numeric(x), 2))
  }
  items <- list(
    item("Parent", if (isTRUE(params$maternal)) "Mother" else "Father", TRUE)
  )
  if (two) {
    items[[length(items) + 1]] <- item(
      "Method", unname(ORPHANHOOD_METHOD_LABELS[params$method]),
      identical(params$method, "masquelier_timaeus")
    )
  }
  levels <- identical(params$fit, "levels")
  # A custom standard is always fitted with the Brass logit
  fit_item <- item(
    "Fitting method", unname(ORPHANHOOD_FIT_LABELS[if (levels) "levels" else "brass"]), TRUE
  )
  if (identical(params$standard_type, "custom")) {
    items[[length(items) + 1]] <- item("Standard", "Custom standard", TRUE)
  } else if (identical(params$standard_type, "spectrum")) {
    items[[length(items) + 1]] <- item("Standard", "HIV model life tables (Spectrum)", TRUE)
    items[[length(items) + 1]] <- fit_item
    if (!levels) {
      items[[length(items) + 1]] <- item("Life expectancy at birth of the standard", format(params$std_e0))
    }
    if (!is.null(params$spectrum_prev) && !all(is.na(params$spectrum_prev))) {
      items[[length(items) + 1]] <- item("HIV prevalence among adults", format(params$spectrum_prev))
    }
    items[[length(items) + 1]] <- item("ART coverage", format(params$spectrum_art))
    items[[length(items) + 1]] <- item("5q0", format(params$spectrum_q5))
  } else {
    level <- if (is.null(params$std_q5) || all(is.na(params$std_q5))) {
      sprintf("e0 = %s", format(params$std_e0))
    } else {
      sprintf("e0 = %s (5q0 = %s)", format(params$std_e0), format(params$std_q5))
    }
    items[[length(items) + 1]] <- item("Standard", unname(ORPHANHOOD_FAMILY_LABELS[params$family]), TRUE)
    items[[length(items) + 1]] <- fit_item
    if (!levels) {
      items[[length(items) + 1]] <- item("Level of the standard", level)
    }
  }
  mac <- data_value(params$mac)
  items[[length(items) + 1]] <- item(
    "Mean age at childbearing", mac %||% "MAC column of your data", is.null(mac)
  )
  if (two) {
    d1 <- data_value(params$date1)
    d2 <- data_value(params$date2)
    items[[length(items) + 1]] <- item(
      "Dates of observation",
      if (is.null(d1) || is.null(d2)) "Date1 and Date2 columns of your data" else paste(d1, "/", d2),
      is.null(d1) || is.null(d2)
    )
  } else {
    d <- data_value(params$date_obs)
    items[[length(items) + 1]] <- item(
      "Date of observation", d %||% "Date column of your data", is.null(d)
    )
  }
  if (isTRUE(params$hiv)) {
    items[[length(items) + 1]] <- item("HIV adjustment", "Yes", TRUE)
  }
  if (isTRUE(params$masquelier)) {
    items[[length(items) + 1]] <- item(
      "Period HIV and ART covariates",
      if (identical(params$hiv_period, "average")) "Average of the two dates" else "Midpoint",
      TRUE
    )
  }
  do.call(rbind, items)
}

#' Have the controls moved away from the settings of the last run?
#'
#' Only settings that affect the run are compared. A `NULL` control value (a
#' control that is being re-rendered, e.g. after a language switch, or one that
#' is hidden because the data carry the value) counts as unchanged.
#'
#' @param params Parameters of the last run (`run_orphanhood()$params`).
#' @param current List with the current control values: `parent`
#'   (`"maternal"` / `"paternal"`), `method`, `standard_type`, `fit`, `family`,
#'   `std_level` (`"e0"` / `"q5"`), `std_e0`, `std_q5`, `mac`, `date_obs`,
#'   `date1`, `date2`, `hiv_vert_transm`, `hiv_fert_ratio`, `hiv_prop_partner`,
#'   `hiv_series`, `hiv_period`, `spectrum_prev`, `spectrum_art` and
#'   `spectrum_q5`.
#' @return `TRUE` when the shown results no longer match the controls.
#' @noRd
orphanhood_settings_changed <- function(params, current) {
  differs <- function(old, new) {
    !is.null(new) && !identical(as.character(old), as.character(new))
  }
  differs_num <- function(old, new) {
    !is.null(new) && !is.null(old) && !all(is.na(old)) &&
      !isTRUE(all.equal(as.numeric(old), as.numeric(new)))
  }
  two <- identical(as.integer(params$observations), 2L)
  fit <- params$fit %||% "brass"
  levels <- identical(fit, "levels")
  model <- identical(params$standard_type, "model")
  spectrum <- identical(params$standard_type, "spectrum")
  # With the level interpolation, the level of the standard is not used
  model_level <- model && !levels
  spectrum_level <- spectrum && !levels
  parent <- if (isTRUE(params$maternal)) "maternal" else "paternal"
  by_q5 <- !is.null(params$std_q5) && !all(is.na(params$std_q5))
  level_now <- current$std_level
  e0_now <- if (is.null(current$std_e0)) NULL else tryCatch(orphanhood_snap_e0(current$std_e0), error = function(e) NA)
  masquelier <- isTRUE(params$masquelier)
  # Only rows with a value count, so empty rows added to the table do not
  # mark the results as out of date
  series_key <- function(x) {
    if (is.null(x)) return(NULL)
    x <- as.data.frame(x)[, c("Year", ORPHANHOOD_HIV_SERIES)]
    x[] <- lapply(x, orphanhood_num)
    x <- x[rowSums(!is.na(x)) > 0, , drop = FALSE]
    paste(apply(x[order(x$Year), , drop = FALSE], 1, paste, collapse = ","), collapse = ";")
  }

  differs(parent, current$parent) ||
    (two && differs(params$method, current$method)) ||
    differs(params$standard_type, current$standard_type) ||
    (!identical(params$standard_type, "custom") && differs(fit, current$fit)) ||
    (model && differs(params$family, current$family)) ||
    (model_level && !is.null(level_now) && !identical(level_now, if (by_q5) "q5" else "e0")) ||
    (model_level && !by_q5 && !identical(level_now, "q5") && differs_num(params$std_e0, e0_now)) ||
    (model_level && by_q5 && !identical(level_now, "e0") && differs_num(params$std_q5, current$std_q5)) ||
    (spectrum_level && differs_num(params$std_e0, e0_now)) ||
    (spectrum && two && differs_num(params$spectrum_prev, current$spectrum_prev)) ||
    (spectrum && differs_num(params$spectrum_art, current$spectrum_art)) ||
    (spectrum && differs_num(params$spectrum_q5, current$spectrum_q5)) ||
    (masquelier && differs(params$hiv_period, current$hiv_period)) ||
    (masquelier && !is.null(current$hiv_series) &&
       !identical(series_key(params$hiv_series), series_key(current$hiv_series))) ||
    differs_num(params$mac, current$mac) ||
    (!two && differs_num(params$date_obs, current$date_obs)) ||
    (two && differs_num(params$date1, current$date1)) ||
    (two && differs_num(params$date2, current$date2)) ||
    (isTRUE(params$hiv) && differs_num(params$hiv_vert_transm, current$hiv_vert_transm)) ||
    (isTRUE(params$hiv) && differs_num(params$hiv_fert_ratio, current$hiv_fert_ratio)) ||
    (isTRUE(params$hiv) && !isTRUE(params$maternal) &&
       differs_num(params$hiv_prop_partner, current$hiv_prop_partner))
}

#' Diagnostic notes for one group of orphanhood estimates
#'
#' @param estimates Estimates for a single group (rows of
#'   `run_orphanhood()$estimates`).
#' @param params Parameters of the run.
#' @param input_ages Age groups of respondents in the input data for the group.
#' @param input_props List of the proportions not orphaned in the input data
#'   for the group (one vector per observation), ordered by age.
#' @return Character vector of plain-language notes (English; translated by
#'   the caller).
#' @noRd
orphanhood_diagnostics <- function(estimates, params, input_ages = NULL, input_props = NULL) {
  if (is.null(estimates) || nrow(estimates) == 0) {
    return(character(0))
  }
  notes <- character(0)
  if (any(estimates$Age < 15)) {
    notes <- c(notes, "Estimates from respondents under age 15 are less robust than those from respondents aged 15 and over: someone else usually answers for children, and adoption and fostering affect how the parent's survival is reported (adoption effect). Prefer the estimates from ages 15 and over.")
  }
  if (!isTRUE(params$maternal)) {
    notes <- c(notes, "Paternal orphanhood estimates are less reliable than maternal ones, because fathers' ages at the birth of their children vary more.")
  }
  if (identical(as.integer(params$observations), 1L)) {
    notes <- c(notes, "Estimates from older respondents refer to more distant dates; the chart places each estimate at the date it refers to.")
  } else {
    notes <- c(notes, "Two-census estimates describe mortality between the two observations; they are placed at the midpoint of that period.")
  }
  if (identical(params$standard_type, "spectrum")) {
    notes <- c(notes, "The life tables come from the Spectrum HIV model (Stover et al. 2012), given HIV prevalence, ART coverage and 5q0.")
  }
  if (isTRUE(params$masquelier)) {
    notes <- c(notes, "Proportions not orphaned were adjusted for HIV/AIDS, PMTCT and ART with the Masquelier-Timaeus method; the same HIV series is used for every group.")
    gap <- if ("years_between" %in% names(estimates)) estimates$years_between[1] else NA
    if (!is.na(gap) && (gap < 3 || gap >= 11)) {
      notes <- c(notes, "The Masquelier-Timaeus method is meant for observations 3 to 10 years apart.")
    }
  }
  if (!is.null(input_ages)) {
    unused <- setdiff(stats::na.omit(orphanhood_num(input_ages)), estimates$Age)
    if (length(unused) > 0) {
      notes <- c(notes, if (identical(as.integer(params$observations), 1L)) {
        "Some age groups in your data give no estimate: the method only covers certain ages of respondents (for one census, 5-9 to 45-49 for maternal and 5-9 to 35-39 for paternal orphanhood)."
      } else {
        "Some age groups in your data give no estimate: the two-census methods only cover certain ages of respondents."
      })
    }
  }
  if (!is.null(input_props)) {
    rises <- vapply(input_props, function(p) {
      p <- orphanhood_num(p)
      p <- p[!is.na(p)]
      any(diff(p) > 0)
    }, logical(1))
    if (any(rises)) {
      notes <- c(notes, "The proportions not orphaned rise between some consecutive age groups; check your data for those ages.")
    }
  }
  if (any(!estimates$plausible)) {
    notes <- c(notes, "Some estimates fall outside the range 0 to 1 and are left out of the chart; check the proportions not orphaned for those ages.")
  }
  if (isTRUE(params$hiv)) {
    notes <- c(notes, "Proportions not orphaned were adjusted for HIV/AIDS (Timaeus and Nunn 1997) using the HIVPrev column.")
  }
  notes
}

#' Plot orphanhood estimates
#'
#' One census or survey: 45q15 against the date each estimate refers to.
#' Two censuses or surveys: 45q15 by age group of respondents (all estimates
#' refer to the same period).
#'
#' @param estimates Estimates for a single group.
#' @param observations `1` or `2`.
#' @param title Plot title.
#' @param x_label,y_label Axis labels.
#' @param hover_labels Words used in the hover text (`respondents`, `date`),
#'   so the module can pass them translated.
#' @return A ggplot object.
#' @noRd
orphanhood_plot <- function(estimates,
                            observations = 1,
                            title = "Adult mortality estimates",
                            x_label = "Reference date",
                            y_label = "Probability of dying between 15 and 60, 45q15",
                            hover_labels = list(respondents = "Respondents", date = "Date")) {
  # geom_path joins the points in the order of the rows (age of respondents);
  # geom_line would join them in date order, which zigzags because the dates
  # of the oldest groups are not monotone.
  estimates <- estimates[estimates$plausible, , drop = FALSE]
  estimates <- estimates[order(estimates$Age), , drop = FALSE]
  estimates$hover <- sprintf(
    "%s %s<br>45q15 = %.4f<br>35q15 = %.4f<br>%s = %.1f",
    hover_labels$respondents, estimates$age_label, estimates$q15_45, estimates$q15_35,
    hover_labels$date, estimates$ref_date
  )
  q_range <- diff(range(estimates$q15_45, na.rm = TRUE))
  label_nudge <- if (is.finite(q_range) && q_range > 0) 0.06 * q_range else 0.005
  if (identical(as.integer(observations), 2L)) {
    estimates$x <- factor(estimates$age_label, levels = estimates$age_label[order(estimates$Age)])
    p <- ggplot2::ggplot(
      estimates,
      ggplot2::aes(x = .data$x, y = .data$q15_45, text = .data$hover)
    )
  } else {
    p <- ggplot2::ggplot(
      estimates,
      ggplot2::aes(x = .data$ref_date, y = .data$q15_45, text = .data$hover)
    ) +
      ggplot2::geom_text(
        ggplot2::aes(label = .data$age_label),
        nudge_y = label_nudge, size = 3.5, color = "#1b1c1d"
      )
  }
  p +
    ggplot2::geom_path(ggplot2::aes(group = 1), color = "#1b6ec2", linewidth = 0.8) +
    ggplot2::geom_point(color = "#1b6ec2", size = 3) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.15))) +
    ggplot2::labs(title = title, x = x_label, y = y_label) +
    ggplot2::theme_minimal(base_size = 13)
}
