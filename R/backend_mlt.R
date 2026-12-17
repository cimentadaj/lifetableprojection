#' Model Life Tables Backend
#'
#' Server-side helpers for the model life tables module (T8). They build
#' Coale-Demeny and United Nations model life tables by single year of age,
#' as MortPak's MATCH (one indicator) and COMBIN (child and adult mortality)
#' do, using Sara Hertog's R implementation (R/vendor_mortpak_mlt.R) on the
#' single-age tables of `MortCast::MLT1Ylookup`. The abridged table is derived
#' from the single-age one with `DemoTools::lt_single2abridged()`, so both
#' share the same life table.
#'
#' @name mlt_backend
#' @noRd
NULL

#' Methods
#' @noRd
MLT_METHODS <- c(
  match = "One indicator (MATCH)",
  combin = "Child and adult mortality (COMBIN)"
)

#' Model life table families of `MortCast::MLT1Ylookup`
#' @noRd
MLT_FAMILIES <- c(
  "CD_West", "CD_North", "CD_South", "CD_East",
  "UN_General", "UN_Latin_American", "UN_Chilean", "UN_South_Asian", "UN_Far_Eastern"
)

#' Display names of the families (the same as the other modules)
#' @noRd
MLT_FAMILY_LABELS <- c(
  CD_West = "Coale-Demeny West", CD_North = "Coale-Demeny North",
  CD_South = "Coale-Demeny South", CD_East = "Coale-Demeny East",
  UN_General = "UN General", UN_Latin_American = "UN Latin American",
  UN_Chilean = "UN Chilean", UN_South_Asian = "UN South Asian",
  UN_Far_Eastern = "UN Far East Asian"
)

#' Indicators a model life table can be matched on (codes are the ones of the
#' MortPak functions)
#' @noRd
MLT_INDICATORS <- c(
  e0 = "Life expectancy at birth, e0",
  `1q0` = "Infant mortality, 1q0",
  `5q0` = "Under-five mortality, 5q0",
  `45q15` = "Adult mortality, 45q15",
  `35q15` = "Adult mortality, 35q15"
)

#' Adult mortality indicators COMBIN can use
#' @noRd
MLT_ADULT_INDICATORS <- c("45q15", "35q15")

#' Sexes (the MortPak tables are by sex only: there is no both-sexes table)
#' @noRd
MLT_SEX_LABELS <- c(female = "Female", male = "Male")

#' Default open age group of the output tables
#' @noRd
MLT_DEFAULT_OPEN_AGE <- 110

#' Cache of the indicator values of every level of each family and sex
#' @noRd
mlt_cache <- new.env(parent = emptyenv())

#' Code of a sex for the MortPak functions
#' @noRd
mlt_sex_code <- function(sex) {
  if (!sex %in% names(MLT_SEX_LABELS)) {
    stop("sex should be 'female' or 'male'")
  }
  if (identical(sex, "female")) "f" else "m"
}

#' Indicators of a life table: e0, 1q0, 5q0, 45q15 and 35q15
#'
#' @param lt Life table with `Age`, `lx` and `ex` (single or abridged ages).
#' @return Named numeric vector.
#' @noRd
mlt_indicators <- function(lt) {
  l <- function(a) lt$lx[lt$Age == a][1]
  c(
    e0 = lt$ex[lt$Age == 0][1],
    `1q0` = 1 - l(1) / l(0),
    `5q0` = 1 - l(5) / l(0),
    `45q15` = 1 - l(60) / l(15),
    `35q15` = 1 - l(50) / l(15)
  )
}

#' Indicator values of every level of a family and sex
#'
#' The e0 of each level is recomputed with `DemoTools::lt_single_mx()`, as
#' the MATCH function does, so the range matches what it can reach.
#'
#' @return Data frame with one row per level and one column per indicator.
#' @noRd
mlt_levels <- function(family, sex) {
  key <- paste(family, sex)
  if (!is.null(mlt_cache[[key]])) {
    return(mlt_cache[[key]])
  }
  lookup <- MortCast::MLT1Ylookup
  lookup <- as.data.frame(lookup[lookup$type == family & lookup$sex == if (identical(sex, "female")) 2 else 1, ])
  region <- if (startsWith(family, "CD_")) tolower(substr(family, 4, 4)) else "w"
  levels <- lapply(split(lookup, lookup$e0), function(d) {
    d <- d[order(d$age), ]
    lt <- DemoTools::lt_single_mx(nMx = d$mx, Age = d$age, Sex = mlt_sex_code(sex),
                                  a0rule = "cd", region = region)
    l <- function(a) d$lx[d$age == a]
    data.frame(
      e0 = lt$ex[1],
      `1q0` = 1 - l(1) / 1e5,
      `5q0` = 1 - l(5) / 1e5,
      `45q15` = 1 - l(60) / l(15),
      `35q15` = 1 - l(50) / l(15),
      check.names = FALSE
    )
  })
  levels <- do.call(rbind, levels)
  rownames(levels) <- NULL
  mlt_cache[[key]] <- levels
  levels
}

#' Model life tables of a family and sex ordered by an indicator, for MATCH
#'
#' The first part of `lt_model_cdun_match_single()` (vendored unchanged in
#' vendor_mortpak_mlt.R): the level of every model life table on the
#' indicator, sorted by level and age. It depends only on the family, sex
#' and indicator, yet the vendored function recomputes it for each table (for
#' e0 it builds all 39 life tables of the family each time), so it is
#' computed once here and kept in `mlt_cache`.
#'
#' @return List with `mlts` (levels and m(x) by age), `lvls` (the levels)
#'   and `region` (of the Coale-Demeny family, for `DemoTools`).
#' @noRd
mlt_match_levels <- function(type, Sex, indicator, a0rule = "cd") {
  key <- paste("match", type, Sex, indicator, a0rule)
  if (!is.null(mlt_cache[[key]])) {
    return(mlt_cache[[key]])
  }
  sexcode <- ifelse(Sex == "m", 1, ifelse(Sex == "f", 2, NA))
  MLTlookup <- MortCast::MLT1Ylookup
  MLTlookup <- as.data.frame(MLTlookup[MLTlookup$type == type & MLTlookup$sex == sexcode, ])
  MLTlookup$index <- MLTlookup$e0
  region <- "w"
  if (tolower(substr(type, 1, 2)) == "cd") {
    region <- tolower(substr(type, 4, 4))
  }
  if (indicator == "e0") {
    mlts <- MLTlookup[, c("type", "sex", "index", "age", "mx")]
    mlts$level <- NA
    for (level0 in unique(mlts$index)) {
      mlts$level[mlts$index == level0] <- DemoTools::lt_single_mx(
        nMx = mlts$mx[mlts$index == level0], Age = mlts$age[mlts$index == level0],
        Sex = Sex, a0rule = a0rule, region = region
      )$ex[1]
    }
  } else if (indicator %in% c("1q0", "5q0")) {
    age <- if (indicator == "1q0") 1 else 5
    mlts <- MLTlookup[MLTlookup$age == age, c("type", "sex", "index", "lx")]
    mlts$level <- 1 - (mlts$lx / 100000)
    mlts <- merge(MLTlookup, mlts[, c("type", "sex", "index", "level")], by = c("type", "sex", "index"))
  } else if (indicator %in% c("35q15", "45q15")) {
    upper <- if (indicator == "45q15") 60 else 50
    mlts <- MLTlookup[MLTlookup$age %in% c(15, upper), c("type", "sex", "index", "age", "lx")]
    mlts <- stats::reshape(mlts, direction = "wide", timevar = "age",
                           idvar = c("type", "sex", "index"), sep = "_")
    mlts$level <- 1 - (mlts[[paste0("lx_", upper)]] / mlts$lx_15)
    mlts <- merge(MLTlookup, mlts[, c("type", "sex", "index", "level")], by = c("type", "sex", "index"))
  } else {
    stop(sprintf("indicator should be one of: %s", paste(names(MLT_INDICATORS), collapse = ", ")))
  }
  mlts <- mlts[order(mlts$level, mlts$age), ]
  out <- list(mlts = mlts, lvls = unique(mlts$level), region = region)
  mlt_cache[[key]] <- out
  out
}

#' Tolerance of MATCH on each indicator: how far the indicator of the table
#' built may be from the value asked for
#' @noRd
MLT_MATCH_TOLERANCE <- c(e0 = 1e-6, `1q0` = 1e-9, `5q0` = 1e-9, `45q15` = 1e-9, `35q15` = 1e-9)

#' The two model life tables whose levels bracket a value, for MATCH
#'
#' @return List with `mx` (a two-column matrix of m(x) by age: the lower and
#'   the higher level), `levels` (their two levels) and `region`.
#' @noRd
mlt_match_bracket <- function(type, Sex, indicator, value, a0rule = "cd") {
  levels <- mlt_match_levels(type, Sex, indicator, a0rule)
  mlts <- levels$mlts
  lvls <- levels$lvls
  iord <- which.min(abs(value - lvls))
  lower <- ifelse(lvls[iord] <= value, iord, iord - 1)
  higher <- lower + 1
  if (lower == length(lvls)) {
    higher <- lower
    lower <- lower - 1
  }
  mlt_match <- mlts[mlts$level %in% c(lvls[c(lower, higher)]), c("level", "age", "mx")]
  mlt_match <- stats::reshape(mlt_match, direction = "wide", timevar = "level",
                              idvar = "age", sep = "_")
  list(mx = as.matrix(mlt_match[, 2:3]), levels = lvls[c(lower, higher)], region = levels$region)
}

#' Single-age model life table matching one indicator (MATCH)
#'
#' Same arguments and result as the vendored `lt_model_cdun_match_single()`,
#' and the same model: the two model life tables whose levels bracket the
#' value, interpolated in log m(x). The vendored function places the value
#' between the two levels linearly, so the table it builds misses the value
#' (by up to 0.1 years of e0, or 2% of 45q15). Here the interpolation weight
#' is solved for, so that the indicator of the table built equals the value,
#' as MortPak's MATCH does. The levels come from `mlt_match_levels()`, so a
#' file of thousands of tables does not recompute them for each one.
#'
#' @param tol Tolerance on the indicator (default `MLT_MATCH_TOLERANCE`).
#' @noRd
mlt_match_single <- function(type, indicator, value, radix = 1e+05, a0rule = "cd", Sex = "m",
                             IMR = NA, mod = TRUE, SRB = 1.05, OAnew = 130,
                             tol = MLT_MATCH_TOLERANCE[[indicator]]) {
  mlt_match_solve(type, indicator, value, radix = radix, a0rule = a0rule, Sex = Sex, IMR = IMR,
                  mod = mod, SRB = SRB, OAnew = OAnew, tol = tol)$table
}

#' MATCH, with the interpolation weight it found
#'
#' @return List with `table` (the life table), `weight` (the interpolation
#'   weight, 0 at the lower level and 1 at the higher) and `levels` (the two
#'   levels).
#' @noRd
mlt_match_solve <- function(type, indicator, value, radix = 1e+05, a0rule = "cd", Sex = "m",
                            IMR = NA, mod = TRUE, SRB = 1.05, OAnew = 130,
                            tol = MLT_MATCH_TOLERANCE[[indicator]]) {
  bracket <- mlt_match_bracket(type, Sex, indicator, value, a0rule)
  build <- function(p) {
    mx_hat <- exp((1.0 - p) * log(bracket$mx[, 1]) + p * log(bracket$mx[, 2]))
    DemoTools::lt_single_mx(nMx = mx_hat, Sex = Sex, a0rule = a0rule, OAG = TRUE, OAnew = OAnew,
                            radix = radix, region = bracket$region, IMR = IMR, mod = mod, SRB = SRB)
  }
  tables <- list()
  p <- mlt_match_weight(
    function(p) {
      lt <- build(p)
      tables[[as.character(p)]] <<- lt
      mlt_indicators(lt)[[indicator]] - value
    },
    f0 = bracket$levels[1] - value, f1 = bracket$levels[2] - value, tol = tol
  )
  list(table = tables[[as.character(p)]] %||% build(p), weight = p, levels = bracket$levels)
}

#' Value to give the vendored MortPak functions so that their MATCH builds
#' the table that matches `value`
#'
#' The vendored `lt_model_cdun_match_single()` (which the vendored COMBIN
#' calls for the adult ages) places its value between the two levels
#' linearly. Giving it the level at the weight `mlt_match_solve()` found makes
#' it build the table whose indicator equals `value`.
#' @noRd
mlt_match_vendor_value <- function(type, indicator, value, Sex) {
  solved <- mlt_match_solve(type, indicator, value, Sex = Sex)
  solved$levels[1] + solved$weight * (solved$levels[2] - solved$levels[1])
}

#' Interpolation weight between two model life tables that gives the value
#'
#' Regula falsi (Illinois variant) on `[0, 1]`: the indicator is almost
#' linear in the weight, so it takes two or three life tables. The levels are
#' the indicator of the two tables themselves (`f(0)` and `f(1)`), so the
#' value is always between them.
#'
#' @param f Function of the weight: indicator of the table minus the value.
#' @param f0,f1 `f(0)` and `f(1)`.
#' @param tol Tolerance on `f`.
#' @return The weight, between 0 and 1.
#' @noRd
mlt_match_weight <- function(f, f0, f1, tol, max_iter = 50) {
  if (abs(f0) <= tol) return(0)
  if (abs(f1) <= tol) return(1)
  if (sign(f0) == sign(f1)) {
    stop("The value is not between the levels of the two model life tables")
  }
  a <- 0
  b <- 1
  fa <- f0
  fb <- f1
  side <- 0
  for (i in seq_len(max_iter)) {
    p <- (a * fb - b * fa) / (fb - fa)
    fp <- f(p)
    if (abs(fp) <= tol) {
      return(p)
    }
    if (sign(fp) == sign(fb)) {
      b <- p
      fb <- fp
      if (side == -1) fa <- fa / 2
      side <- -1
    } else {
      a <- p
      fa <- fp
      if (side == 1) fb <- fb / 2
      side <- 1
    }
  }
  p
}

#' Range of an indicator in a family and sex
#' @noRd
mlt_range <- function(family, sex, indicator) {
  range(mlt_levels(family, sex)[[indicator]])
}

#' Stop with a readable message when a value is outside the family's range
#' @noRd
mlt_check_value <- function(family, sex, indicator, value) {
  if (is.null(value) || length(value) != 1 || is.na(value)) {
    stop(sprintf("A value of %s is required", indicator))
  }
  rng <- mlt_range(family, sex, indicator)
  if (value < rng[1] || value > rng[2]) {
    digits <- if (identical(indicator, "e0")) 1 else 4
    stop(sprintf(
      "%s = %s is outside the range of this model life table family for this sex (%s to %s)",
      indicator, format(value),
      format(round(rng[1], digits), nsmall = digits), format(round(rng[2], digits), nsmall = digits)
    ))
  }
  invisible(TRUE)
}

#' Stop when a life table is not a valid one (probabilities outside 0-1 or
#' survivors that increase with age)
#' @noRd
mlt_check_table <- function(lt) {
  q <- lt$nqx[-nrow(lt)]
  if (anyNA(lt$lx) || any(q < 0 | q > 1, na.rm = TRUE) || any(diff(lt$lx) > 1e-8)) {
    stop("The values given do not fit together: they give a life table with probabilities of dying outside 0-1. Check that the child and adult mortality values are consistent")
  }
  invisible(TRUE)
}

#' Keep the values COMBIN spliced in its single-age table
#'
#' The vendored COMBIN splices an abridged table (1q0 and 4q1 from the values
#' given, 5q5 and 5q10 from BESTFT, and from age 15 the table matching the
#' adult value) and graduates it to single ages with
#' `DemoTools::lt_abridged2single()`, which does not keep the abridged
#' probabilities: 45q15 moves by up to 0.004 and 5q0 by 0.001. MortPak's
#' COMBIN keeps them. Here m(x) is scaled within each age group 1-4 (when 5q0
#' is given) and 15-19 to 75-79 so that the probabilities of dying in the
#' group are again the spliced ones; the graduated pattern within each group
#' stays. From age 80 the vendored table is kept (its old ages are
#' extrapolated).
#'
#' @param single Single-age table from `lt_model_cdun_combin_single()`.
#' @param family,sex_code Family and sex (`"f"` / `"m"`).
#' @param q1,q5 1q0 and 5q0 (`q5` may be `NULL`).
#' @param adult_indicator,adult_value Adult indicator and value.
#' @return The single-age life table.
#' @noRd
mlt_combin_calibrate <- function(single, family, sex_code, q1, q5, adult_indicator, adult_value) {
  single <- as.data.frame(single)
  adult <- mlt_match_single(type = family, Sex = sex_code, indicator = adult_indicator,
                            value = adult_value, OAnew = 130)
  adult <- DemoTools::lt_single2abridged(lx = adult$lx, nLx = adult$nLx, ex = adult$ex)
  starts <- seq(15, 75, 5)
  width <- rep(5, length(starts))
  target <- adult$nqx[match(starts, adult$Age)]
  if (!is.null(q5)) {
    starts <- c(1, starts)
    width <- c(4, width)
    target <- c(1 - (1 - q5) / (1 - q1), target)
  }
  mx <- single$nMx
  for (j in seq_along(starts)) {
    idx <- which(single$Age >= starts[j] & single$Age < starts[j] + width[j])
    if (length(idx) != width[j] || anyNA(mx[idx]) || any(mx[idx] <= 0)) next
    # lt_single_mx() takes q(x) = m(x) / (1 + m(x) / 2) above age 0
    gap <- function(k) 1 - prod((1 - k * mx[idx] / 2) / (1 + k * mx[idx] / 2)) - target[j]
    upper <- 1.999 / max(mx[idx])
    if (!is.finite(target[j]) || gap(upper) < 0) next
    mx[idx] <- mx[idx] * stats::uniroot(gap, c(1e-6, upper), tol = 1e-12)$root
  }
  region <- if (startsWith(family, "CD_")) tolower(substr(family, 4, 4)) else "w"
  as.data.frame(DemoTools::lt_single_mx(
    nMx = mx, Age = single$Age, Sex = sex_code, a0rule = "cd", region = region, IMR = q1,
    mod = TRUE, SRB = 1.05, OAG = TRUE
  ))
}

#' Build one model life table
#'
#' @param family One of `MLT_FAMILIES`.
#' @param sex `"female"` or `"male"`.
#' @param method `"match"` (one indicator) or `"combin"` (child and adult
#'   mortality).
#' @param indicator For `"match"`: the indicator matched, one of
#'   `names(MLT_INDICATORS)`.
#' @param value For `"match"`: its value.
#' @param q1,q5 For `"combin"`: 1q0 and 5q0 (at least one).
#' @param adult_indicator,adult_value For `"combin"`: `"45q15"` or `"35q15"`
#'   and its value.
#' @param open_age Open age group of the output tables.
#' @return List with `single` (single-age life table), `abridged` (abridged
#'   life table derived from it) and `achieved` (its e0, 1q0, 5q0, 45q15 and
#'   35q15).
#' @noRd
mlt_table <- function(family, sex, method = "match", indicator = "e0", value = NULL,
                      q1 = NULL, q5 = NULL, adult_indicator = "45q15", adult_value = NULL,
                      open_age = MLT_DEFAULT_OPEN_AGE) {
  if (!family %in% MLT_FAMILIES) {
    stop(sprintf("Model family should be one of: %s", paste(MLT_FAMILIES, collapse = ", ")))
  }
  sex_code <- mlt_sex_code(sex)
  if (identical(method, "match")) {
    if (!indicator %in% names(MLT_INDICATORS)) {
      stop(sprintf("indicator should be one of: %s", paste(names(MLT_INDICATORS), collapse = ", ")))
    }
    mlt_check_value(family, sex, indicator, value)
    single <- mlt_match_single(
      type = family, Sex = sex_code, indicator = indicator, value = value, OAnew = open_age
    )
  } else if (identical(method, "combin")) {
    if (!adult_indicator %in% MLT_ADULT_INDICATORS) {
      stop("The adult mortality indicator should be 45q15 or 35q15")
    }
    if (is.null(q1) && is.null(q5)) {
      stop("Give 1q0, 5q0 or both")
    }
    if (!is.null(q1) && !is.null(q5) && !(q1 < q5)) {
      stop("1q0 must be lower than 5q0")
    }
    mlt_check_value(family, sex, adult_indicator, adult_value)
    if (!is.null(q5)) mlt_check_value(family, sex, "5q0", q5)
    if (!is.null(q1)) mlt_check_value(family, sex, "1q0", q1)
    # The vendored COMBIN matches the adult value, and with 5q0 alone gets
    # 1q0 from a table matching 5q0, with the vendored MATCH, which misses
    # its value (see mlt_match_single()). Both are done exactly here.
    if (is.null(q1)) {
      q1 <- mlt_match_single(type = family, Sex = sex_code, indicator = "5q0", value = q5)$nqx[1]
    }
    single <- lt_model_cdun_combin_single(
      type = family, Sex = sex_code, q1 = q1, q5 = q5 %||% NA,
      indicator_adult = adult_indicator,
      value_adult = mlt_match_vendor_value(family, adult_indicator, adult_value, sex_code),
      OAnew = open_age
    )
    single <- mlt_combin_calibrate(single, family, sex_code, q1, q5, adult_indicator, adult_value)
  } else {
    stop("method should be 'match' or 'combin'")
  }
  single <- as.data.frame(single)
  mlt_check_table(single)
  abridged <- as.data.frame(DemoTools::lt_single2abridged(lx = single$lx, nLx = single$nLx, ex = single$ex))
  rownames(abridged) <- NULL
  list(single = single, abridged = abridged, achieved = mlt_indicators(single))
}

#' Example value of each indicator (pre-filled in the input table)
#' @noRd
MLT_DEFAULT_VALUES <- c(e0 = 60, `1q0` = 0.05, `5q0` = 0.08, `45q15` = 0.2, `35q15` = 0.12)

#' What the chart can show
#' @noRd
MLT_PLOT_MEASURES <- c(
  nMx = "Death rate, m(x) (log scale)",
  nqx = "Probability of dying, q(x) (log scale)",
  lx = "Survivors, l(x)"
)

#' Messages with values, as templates for translation
#' @noRd
MLT_MESSAGE_TEMPLATES <- c(
  "%s = %s is outside the range of this model life table family for this sex (%s to %s)",
  "%s is outside the range of this model life table family for this sex (%s to %s)",
  "A value of %s is required",
  "Your file has no %s column (for example %s)"
)

#' Most life tables drawn together on the chart
#' @noRd
MLT_MAX_PLOTTED <- 12

#' Line colours for charts with one line per table or family
#'
#' Starts with the blue of the single-series charts; 12 colours, one per
#' table that can be plotted at once (`MLT_MAX_PLOTTED`).
#' @noRd
CHART_PALETTE <- c("#1b6ec2", "#e07b39", "#2a9d8f", "#8e5ec4", "#d1495b", "#6c8a1f",
                   "#c28e0e", "#4a6fa5", "#b05f8c", "#3c8d5a", "#7a6a58", "#5b9bd5")

#' Column names read as each indicator in an uploaded file
#'
#' Compared ignoring case, `_`, `.` and spaces (`q0_5` is `q05`); `X1q0` is
#' how `1q0` reads from a CSV file.
#' @noRd
MLT_UPLOAD_ALIASES <- list(
  e0 = c("e0", "ex0", "lifeexpectancy", "lifeexpectancyatbirth"),
  `1q0` = c("1q0", "x1q0", "q0", "q1", "q01", "imr"),
  `5q0` = c("5q0", "x5q0", "q5", "q05", "u5mr"),
  `45q15` = c("45q15", "x45q15", "q1560", "q1545", "q4515"),
  `35q15` = c("35q15", "x35q15", "q1550", "q1535", "q3515")
)

#' Indicator columns of an uploaded file
#'
#' @param df Uploaded data.
#' @return Named character vector: the column of each indicator found, named
#'   by indicator (`e0`, `1q0`, `5q0`, `45q15`, `35q15`).
#' @noRd
mlt_upload_columns <- function(df) {
  key <- gsub("[_. ]", "", tolower(names(df)))
  found <- vapply(MLT_UPLOAD_ALIASES, function(aliases) {
    hit <- which(key %in% aliases)
    if (length(hit) == 0) NA_character_ else names(df)[hit[1]]
  }, character(1))
  found[!is.na(found)]
}

#' Life tables to build from an uploaded file
#'
#' One row per life table: a Sex column (Female or Male, f / m, or the UN
#' codes 1 male and 2 female), the indicator columns the method needs, and
#' any other columns, which name the tables (for example district and year).
#' Columns that hold one value only, and number codes that repeat a name
#' column (`district_code` beside `district_name`), are left out of the names.
#'
#' @param df Uploaded data (`read_uploaded_file()`).
#' @param method `"match"` or `"combin"`.
#' @param indicator Indicator of MATCH.
#' @param adult_indicator Adult indicator of COMBIN.
#' @return List with `requests` (as `run_mlt()` takes them: `Name`, `Sex`
#'   codes, `value` or `q1`, `q5` and `adult`), `name_columns` and
#'   `value_columns` (indicator = column).
#' @noRd
mlt_requests_from_upload <- function(df, method = "match", indicator = "e0",
                                     adult_indicator = "45q15") {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  # Rows left empty at the end of a spreadsheet are skipped
  empty <- if (nrow(df) == 0) logical(0) else {
    apply(df, 1, function(r) all(is.na(r) | !nzchar(trimws(as.character(r)))))
  }
  df <- df[!empty, , drop = FALSE]
  key <- gsub("[_. ]", "", tolower(names(df)))
  sex_col <- names(df)[match(c("sex", "sexid", "sexname"), key)]
  sex_col <- sex_col[!is.na(sex_col)][1]
  if (is.na(sex_col)) {
    stop("Your file needs a Sex column (Female or Male)")
  }
  found <- mlt_upload_columns(df)
  wanted <- if (identical(method, "combin")) c("1q0", "5q0", adult_indicator) else indicator
  examples <- vapply(wanted, function(w) paste(MLT_UPLOAD_ALIASES[[w]][1:2], collapse = ", "), character(1))
  if (identical(method, "combin")) {
    if (!adult_indicator %in% names(found)) {
      stop(sprintf("Your file has no %s column (for example %s)", adult_indicator, examples[[adult_indicator]]))
    }
    if (!any(c("1q0", "5q0") %in% names(found))) {
      stop(sprintf("Your file has no %s column (for example %s)", "1q0 / 5q0", "1q0, 5q0, q5"))
    }
  } else if (!indicator %in% names(found)) {
    stop(sprintf("Your file has no %s column (for example %s)", indicator, examples[[indicator]]))
  }

  # Columns that name the tables
  candidates <- setdiff(names(df), c(sex_col, found))
  if (nrow(df) > 1) {
    candidates <- candidates[vapply(candidates, function(col) length(unique(df[[col]])) > 1, logical(1))]
  }
  text_cols <- candidates[!vapply(df[candidates], is.numeric, logical(1))]
  codes <- vapply(candidates, function(col) {
    is.numeric(df[[col]]) && any(vapply(text_cols, function(tc) {
      length(unique(paste(df[[col]], df[[tc]]))) == length(unique(df[[col]])) &&
        length(unique(df[[col]])) == length(unique(df[[tc]]))
    }, logical(1)))
  }, logical(1))
  name_cols <- candidates[!codes]
  names_out <- if (length(name_cols) == 0) {
    paste("Table", seq_len(nrow(df)))
  } else {
    do.call(paste, c(lapply(df[name_cols], function(x) trimws(as.character(x))), sep = " - "))
  }

  # Tables are told apart by name: with both sexes under one name, the sex is
  # added to it
  if (anyDuplicated(names_out)) {
    names_out <- paste(names_out, trimws(as.character(df[[sex_col]])), sep = " - ")
  }

  sex_raw <- trimws(as.character(df[[sex_col]]))
  sex_raw[sex_raw == "1"] <- "male"
  sex_raw[sex_raw == "2"] <- "female"
  requests <- data.frame(Name = names_out, Sex = mlt_sex_from_input(sex_raw), stringsAsFactors = FALSE)
  value <- function(ind) if (ind %in% names(found)) mlt_parse_number(df[[found[[ind]]]]) else rep(NA_real_, nrow(df))
  if (identical(method, "combin")) {
    requests$q1 <- value("1q0")
    requests$q5 <- value("5q0")
    requests$adult <- value(adult_indicator)
  } else {
    requests$value <- value(indicator)
  }
  used <- found[names(found) %in% wanted]
  list(requests = requests, name_columns = name_cols, value_columns = used)
}

#' Sex code from what was typed in the input table
#'
#' @param x Values of the Sex column: female / male, f / m, or their labels in
#'   the selected language (`labels`).
#' @param labels Named vector of the translated labels (`female`, `male`).
#' @return `"female"`, `"male"` or `NA`.
#' @noRd
mlt_sex_from_input <- function(x, labels = MLT_SEX_LABELS) {
  v <- tolower(trimws(as.character(x)))
  out <- rep(NA_character_, length(v))
  for (code in names(MLT_SEX_LABELS)) {
    accepted <- tolower(c(code, substr(code, 1, 1), MLT_SEX_LABELS[[code]], labels[[code]]))
    out[v %in% accepted] <- code
  }
  out
}

#' Fewest COMBIN tables built with several cores
#'
#' Below it, starting the worker processes costs more than it saves.
#' @noRd
MLT_PARALLEL_MIN_ROWS <- 50

#' Cores used to build many COMBIN model life tables at once
#'
#' The option `lifetableprojection.mlt_cores` or the environment variable
#' `ODAP_MLT_CORES` sets the number; otherwise all CPUs but one, at most 8,
#' so the server keeps a CPU for other users. CPUs, not physical cores: a
#' cloud server of 8 virtual CPUs often reports 4 physical cores, and 7
#' workers on it build COMBIN faster than 3. Always 1 on Windows, where
#' processes cannot be forked.
#' @return Integer, at least 1.
#' @noRd
mlt_cores <- function() {
  if (.Platform$OS.type == "windows") {
    return(1L)
  }
  set <- suppressWarnings(as.integer(getOption("lifetableprojection.mlt_cores", Sys.getenv("ODAP_MLT_CORES", ""))))
  if (length(set) == 1 && !is.na(set) && set >= 1) {
    return(set)
  }
  found <- parallel::detectCores()
  if (is.na(found)) found <- 2L
  as.integer(max(1L, min(8L, found - 1L)))
}

#' Fill the caches the model life tables read, before forking workers
#'
#' A forked worker starts from a copy of this process, so what it caches is
#' lost when it ends: without this each worker would rebuild the levels of
#' the family for every batch.
#' @noRd
mlt_warm_cache <- function(sexes, method, family, indicator) {
  if (!family %in% MLT_FAMILIES) {
    return(invisible(NULL))
  }
  for (sex in intersect(unique(as.character(sexes)), names(MLT_SEX_LABELS))) {
    mlt_levels(family, sex)
    if (identical(method, "match") && indicator %in% names(MLT_INDICATORS)) {
      mlt_match_levels(family, mlt_sex_code(sex), indicator)
    }
  }
  invisible(NULL)
}

#' lapply() over forked processes
#'
#' A worker that dies (for example out of memory) returns an error object
#' instead of a result: its rows are then built in this process.
#' @noRd
mlt_parallel_lapply <- function(x, fun, cores) {
  out <- parallel::mclapply(x, fun, mc.cores = cores, mc.preschedule = TRUE)
  lost <- vapply(out, function(r) is.null(r) || inherits(r, "try-error"), logical(1))
  if (any(lost)) {
    out[lost] <- lapply(x[lost], fun)
  }
  out
}

#' Build the model life tables listed in the input table
#'
#' Each row of `requests` is one life table; a row that fails is reported and
#' the others are still built.
#'
#' @param requests Data frame with `Name`, `Sex` (`"female"` / `"male"`) and,
#'   for MATCH, `value`; for COMBIN, `q1`, `q5` and `adult`.
#' @param method `"match"` or `"combin"`.
#' @param family One of `MLT_FAMILIES`.
#' @param indicator For MATCH, the indicator of `value`.
#' @param adult_indicator For COMBIN, `"45q15"` or `"35q15"`.
#' @param open_age Open age group of the output tables.
#' @param progress Optional function called as `progress(done, total)` while
#'   the tables are built, about a hundred times, to show a progress bar.
#' @param cores Processes that build COMBIN tables at once (`mlt_cores()`).
#'   MATCH, and runs of fewer than `MLT_PARALLEL_MIN_ROWS` tables, use one:
#'   a MATCH table takes about 2 ms, less than the workers cost to start.
#' @return List with `summary` (one row per table built: what was asked and
#'   the indicators achieved), `single` and `abridged` (the life tables, with
#'   `Name` and `Sex`), `failed` (`Name` and `message` of the rows that could
#'   not be built; not called `errors`, which `result$error` would partially
#'   match) and `params`.
#' @noRd
run_mlt <- function(requests, method = "match", family = "CD_West", indicator = "e0",
                    adult_indicator = "45q15", open_age = MLT_DEFAULT_OPEN_AGE,
                    progress = NULL, cores = mlt_cores()) {
  if (!method %in% names(MLT_METHODS)) {
    stop("method should be 'match' or 'combin'")
  }
  num <- function(x) suppressWarnings(as.numeric(x))
  requests <- as.data.frame(requests, stringsAsFactors = FALSE)
  value_cols <- if (identical(method, "match")) "value" else c("q1", "q5", "adult")
  for (col in setdiff(c("Name", "Sex", value_cols), names(requests))) requests[[col]] <- NA
  # Rows left empty (e.g. added and not filled) are skipped
  empty <- vapply(seq_len(nrow(requests)), function(i) {
    all(is.na(num(unlist(requests[i, value_cols])))) &&
      (is.na(requests$Name[i]) || !nzchar(trimws(requests$Name[i])))
  }, logical(1))
  requests <- requests[!empty, , drop = FALSE]
  if (nrow(requests) == 0) {
    stop("Add at least one life table to the table")
  }
  names_in <- trimws(as.character(requests$Name))
  names_in[is.na(names_in) | !nzchar(names_in)] <- paste("Table", which(is.na(names_in) | !nzchar(names_in)))
  requests$Name <- make.unique(names_in, sep = " ")

  # One life table: its summary row and tables, or why it failed
  build_one <- function(i) {
    row <- requests[i, ]
    res <- tryCatch({
      sex <- as.character(row$Sex)
      if (is.na(sex) || !sex %in% names(MLT_SEX_LABELS)) {
        stop("Sex must be Female or Male")
      }
      opt <- function(x) { x <- num(x); if (length(x) == 0 || is.na(x)) NULL else x }
      if (identical(method, "match")) {
        mlt_table(family, sex, "match", indicator, num(row$value), open_age = open_age)
      } else {
        mlt_table(family, sex, "combin", q1 = opt(row$q1), q5 = opt(row$q5),
                  adult_indicator = adult_indicator, adult_value = num(row$adult), open_age = open_age)
      }
    }, error = function(e) e)
    if (inherits(res, "error")) {
      return(list(failed = data.frame(Name = row$Name, message = conditionMessage(res),
                                      stringsAsFactors = FALSE)))
    }
    asked <- if (identical(method, "match")) {
      stats::setNames(list(num(row$value)), indicator)
    } else {
      stats::setNames(list(num(row$q1), num(row$q5), num(row$adult)), c("1q0", "5q0", adult_indicator))
    }
    list(
      summary = data.frame(
        Name = row$Name, Sex = row$Sex, family = family, method = method,
        asked = paste(sprintf("%s = %s", names(asked), vapply(asked, function(v) if (is.na(v)) "-" else format(v), "")),
                      collapse = ", "),
        e0 = res$achieved[["e0"]], q1 = res$achieved[["1q0"]], q5 = res$achieved[["5q0"]],
        q45_15 = res$achieved[["45q15"]], q35_15 = res$achieved[["35q15"]],
        stringsAsFactors = FALSE
      ),
      single = cbind(Name = row$Name, Sex = row$Sex, res$single, stringsAsFactors = FALSE),
      abridged = cbind(Name = row$Name, Sex = row$Sex, res$abridged, stringsAsFactors = FALSE)
    )
  }

  total <- nrow(requests)
  if (total < MLT_PARALLEL_MIN_ROWS || !identical(method, "combin")) cores <- 1L
  if (cores > 1) {
    # Workers start from a copy of this process: fill the caches once here
    mlt_warm_cache(requests$Sex, method, family, indicator)
  }
  # Batches of rows, built at once by the cores; the progress bar moves
  # after each one. Each batch starts new workers, so each worker gets at
  # least 20 tables (about 2 s of COMBIN): smaller batches lose time
  batch <- max(if (cores > 1) cores * 20 else 1, ceiling(total / 100))
  built <- vector("list", total)
  for (first in seq(1, total, by = batch)) {
    if (!is.null(progress)) progress(first - 1, total)
    rows <- first:min(total, first + batch - 1)
    built[rows] <- if (cores > 1) mlt_parallel_lapply(rows, build_one, cores) else lapply(rows, build_one)
  }
  if (!is.null(progress)) progress(total, total)
  # bind_rows: rbind() of 15,000 tables takes seconds, bind_rows a fraction
  bind <- function(x) {
    x <- Filter(Negate(is.null), x)
    if (length(x) == 0) return(NULL)
    out <- as.data.frame(dplyr::bind_rows(x))
    rownames(out) <- NULL
    out
  }
  part <- function(name) lapply(built, `[[`, name)
  list(
    summary = bind(part("summary")),
    single = bind(part("single")),
    abridged = bind(part("abridged")),
    failed = bind(part("failed")) %||% data.frame(Name = character(0), message = character(0)),
    params = list(method = method, family = family,
                  indicator = if (identical(method, "match")) indicator else NULL,
                  adult_indicator = if (identical(method, "combin")) adult_indicator else NULL,
                  open_age = open_age)
  )
}

#' Settings behind a model life table run, for display
#' @noRd
mlt_settings_items <- function(params) {
  item <- function(label, value, translate = FALSE) {
    data.frame(label = label, value = value, translate_value = translate, stringsAsFactors = FALSE)
  }
  items <- rbind(
    item("Method", MLT_METHODS[[params$method]], TRUE),
    item("Model life table family", MLT_FAMILY_LABELS[[params$family]], TRUE)
  )
  if (identical(params$method, "match")) {
    items <- rbind(items, item("Indicator", MLT_INDICATORS[[params$indicator]], TRUE))
  } else {
    items <- rbind(items, item("Adult mortality indicator", params$adult_indicator))
  }
  rbind(items, item("Open age group", paste0(params$open_age, "+")))
}

#' Plot model life tables by single year of age
#'
#' @param single Single-age life tables (`run_mlt()$single`).
#' @param measure One of `names(MLT_PLOT_MEASURES)`.
#' @param title,x_label,y_label Plot texts.
#' @param age_label Word for "Age" in the hover text.
#' @return A ggplot object with one line per life table.
#' @noRd
mlt_plot <- function(single, measure = "nMx", title = "Model life tables", x_label = "Age",
                     y_label = MLT_PLOT_MEASURES[[measure]], age_label = "Age") {
  if (!measure %in% names(MLT_PLOT_MEASURES)) measure <- "nMx"
  d <- single
  # The open age group has q = 1 and is left out of the chart
  d <- d[d$Age < max(d$Age), , drop = FALSE]
  d$value <- d[[measure]]
  d$hover <- sprintf("%s<br>%s = %d<br>%s = %s", d$Name, age_label, as.integer(d$Age),
                     measure, formatC(d$value, digits = 5, format = "g"))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$Age, y = .data$value, color = .data$Name,
                                       group = .data$Name, text = .data$hover)) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::labs(title = title, x = x_label, y = y_label, color = NULL) +
    ggplot2::scale_colour_manual(values = rep_len(CHART_PALETTE, length(unique(d$Name)))) +
    ggplot2::theme_minimal(base_size = 13)
  if (measure %in% c("nMx", "nqx")) {
    p <- p + ggplot2::scale_y_log10()
  }
  p
}
