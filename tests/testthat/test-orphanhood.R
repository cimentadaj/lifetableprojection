# Reference cases are the examples of MortIndEst::orphanhood_one() and
# orphanhood_two(), taken from the IUSSP Tools for Demographic Estimation
# spreadsheets ("AM_Orphanhood_OneCensus_Basic - Iraq_v2.xlsx",
# "AM_Orphanhood_OneCensus_AIDS Kenya_v2.xlsx").

# Standard life tables used by the IUSSP spreadsheets
iussp_standard <- data.frame(
  age = seq(15, 85, 5),
  lx = c(0.8868, 0.8763, 0.8621, 0.8467, 0.8296, 0.8094, 0.7845, 0.7527,
         0.7096, 0.6515, 0.5724, 0.4700, 0.3443, 0.2101, 0.0962)
)
iussp_standard_aids <- data.frame(
  age = seq(15, 85, 5),
  lx = c(0.8847, 0.8603, 0.8173, 0.7677, 0.7247, 0.6913, 0.6645, 0.6281,
         0.5783, 0.5110, 0.4225, 0.3149, 0.2012, 0.1021, 0.0377)
)

# Iraq 1997, maternal orphanhood of male respondents
iraq <- data.frame(
  Age = seq(5, 45, 5),
  NotOrphaned = c(0.9918, 0.9819, 0.9665, 0.9415, 0.9005, 0.8374, 0.7678, 0.6380, 0.4941)
)
iraq_published_45q15 <- c(0.072, 0.085, 0.096, 0.110, 0.126, 0.143, 0.137, 0.159, 0.167)

# Kenya 1999, maternal orphanhood with antenatal HIV prevalence
kenya <- data.frame(
  Age = seq(5, 45, 5),
  NotOrphaned = c(0.9732, 0.9560, 0.9336, 0.9080, 0.8771, 0.8244, 0.7691, 0.6685, 0.5653),
  HIVPrev = c(0.07, 0.01, rep(0, 7))
)
kenya_published_45q15 <- c(0.368, 0.179, 0.183, 0.189, 0.183, 0.185, 0.165, 0.161, 0.139)

# Panama 1977 and 1980, maternal orphanhood (Preston-Chen example)
panama <- data.frame(
  Age = seq(0, 40, 5),
  NotOrphaned1 = c(.9960, .9844, .9753, .9556, .9195, .8908, .8157, .7618, .6166),
  NotOrphaned2 = c(.9949, .9903, .9794, .9608, .9316, .8967, .8450, .7746, .6781)
)

failed_checks <- function(res) res$check[res$pass == "Fail"]

# Published values are rounded to 3 decimals: compare in absolute terms.
expect_close <- function(actual, expected, tol = 0.0015) {
  expect_equal(length(actual), length(expected))
  expect_lt(max(abs(actual - expected)), tol)
}

test_that("Iraq 1997 reproduces the published IUSSP 45q15", {
  res <- run_orphanhood(iraq, maternal = TRUE, standard = iussp_standard,
                        mac = 28.2807464, date_obs = 1997.79)
  expect_equal(nrow(res$group_errors), 0)
  expect_equal(res$estimates$Age, seq(5, 45, 5))
  expect_close(res$estimates$q15_45, iraq_published_45q15)
  expect_true(all(res$estimates$ref_date < 1997.79))
  expect_equal(res$estimates$years_before, 1997.79 - res$estimates$ref_date)
  expect_true(all(res$estimates$q15_35 < res$estimates$q15_45))
})

test_that("Kenya 1999 HIV adjustment reproduces the published IUSSP 45q15", {
  res <- run_orphanhood(kenya, maternal = TRUE, standard = iussp_standard_aids,
                        mac = 26.75048387, date_obs = 1999.64,
                        hiv_vert_transm = 1 / 3, hiv_fert_ratio = 3 / 4)
  expect_equal(nrow(res$group_errors), 0)
  expect_true(res$params$hiv)
  expect_lt(max(abs(res$estimates$q15_45 / kenya_published_45q15 - 1)), 0.005)
  # Without the adjustment the youngest respondents give much lower mortality
  plain <- run_orphanhood(kenya[, c("Age", "NotOrphaned")], standard = iussp_standard_aids,
                          mac = 26.75048387, date_obs = 1999.64)
  expect_lt(plain$estimates$q15_45[1], res$estimates$q15_45[1])
})

test_that("the bundled samples pass validation and run", {
  read_sample <- function(file) {
    utils::read.csv(system.file("extdata", file, package = "lifetableprojection"))
  }
  one <- read_sample("orphanhood_sample.csv")
  two <- read_sample("orphanhood_sample_two.csv")
  hiv <- read_sample("orphanhood_sample_hiv.csv")
  for (sample in list(one, two, hiv)) {
    expect_true(all(check_data_orphanhood(sample)$pass == "Pass"))
  }
  # Dates and mean ages at childbearing come from the files
  res_one <- run_orphanhood(one, standard = iussp_standard)
  expect_close(res_one$estimates$q15_45, iraq_published_45q15)
  res_two <- run_orphanhood(two, method = "preston_chen")
  expect_equal(nrow(res_two$group_errors), 0)
  expect_equal(res_two$params$observations, 2L)
  res_hiv <- run_orphanhood(hiv, standard = iussp_standard_aids)
  expect_lt(max(abs(res_hiv$estimates$q15_45 / kenya_published_45q15 - 1)), 0.005)
})

test_that("the model standard uses female tables for mothers and male tables for fathers", {
  female <- orphanhood_model_standard("CD_West", maternal = TRUE, e0 = 60)
  male <- orphanhood_model_standard("CD_West", maternal = FALSE, e0 = 60)
  mlt <- MortCast::MLTlookup
  expect_equal(female$lx, mlt$lx[mlt$type == "CD_West" & mlt$sex == 2 & mlt$e0 == 60 & mlt$age <= 100] / 1e5)
  expect_equal(male$lx, mlt$lx[mlt$type == "CD_West" & mlt$sex == 1 & mlt$e0 == 60 & mlt$age <= 100] / 1e5)
  expect_equal(range(female$age), c(0, 100))

  res <- run_orphanhood(iraq, maternal = TRUE, family = "CD_West", std_e0 = 60,
                        mac = 28.28, date_obs = 1997.79)
  direct <- with_mortindest_deps(MortIndEst::orphanhood_one(
    prop_not_orphan = iraq$NotOrphaned, age = iraq$Age, maternal = TRUE, mac = 28.28,
    date = 1997.79, mlt_data_input = female, brass_logit = TRUE, verbose = FALSE
  ))
  expect_equal(res$estimates$q15_45, direct$adult_mort_index$q15_45)
})

test_that("MortIndEst's built-in families still use male tables for mothers", {
  # The wrapper builds the standard itself because orphanhood_one() filters
  # MortCast::MLTlookup with `sex == ifelse(sex == "f", 2, 1)`, where `sex`
  # is the column, so it always selects the male tables. If this test fails,
  # MortIndEst has been fixed: the built-in lookup and the wrapper now agree.
  builtin <- with_mortindest_deps(MortIndEst::orphanhood_one(
    prop_not_orphan = iraq$NotOrphaned, age = iraq$Age, maternal = TRUE, mac = 28.28,
    date = 1997.79, mlt_family = "CD_West", brass_logit = TRUE, brass_logit_e0 = 60,
    verbose = FALSE
  ))$adult_mort_index$q15_45
  male_standard <- with_mortindest_deps(MortIndEst::orphanhood_one(
    prop_not_orphan = iraq$NotOrphaned, age = iraq$Age, maternal = TRUE, mac = 28.28,
    date = 1997.79, mlt_data_input = orphanhood_model_standard("CD_West", FALSE, 60),
    brass_logit = TRUE, verbose = FALSE
  ))$adult_mort_index$q15_45
  expect_equal(builtin, male_standard)
})

test_that("the level of the standard snaps to the model life table grid", {
  expect_equal(orphanhood_snap_e0(61), 60)
  expect_equal(orphanhood_snap_e0(61.3), 62.5)
  expect_equal(orphanhood_snap_e0(10), 20)
  expect_equal(orphanhood_snap_e0(200), 100)
  expect_error(orphanhood_snap_e0("abc"), "must be a number")
  res <- run_orphanhood(iraq, std_e0 = 61, mac = 28.28, date_obs = 1997.79)
  expect_equal(res$params$std_e0, 60)
  expect_error(run_orphanhood(iraq, family = "Nowhere", mac = 28, date_obs = 2000),
               "Unknown model life table family")
})

test_that("paternal orphanhood gives estimates for respondents aged 5 to 35", {
  res <- run_orphanhood(iraq, maternal = FALSE, mac = 33, date_obs = 1997.79)
  expect_equal(nrow(res$group_errors), 0)
  expect_equal(res$estimates$Age, seq(5, 35, 5))
  expect_false(res$params$maternal)
  notes <- orphanhood_diagnostics(res$estimates, res$params, iraq$Age)
  expect_true(any(grepl("Paternal orphanhood", notes)))
  expect_true(any(grepl("give no estimate", notes)))
})

test_that("two censuses: Timaeus and Preston-Chen run and refer to the midpoint", {
  for (method in c("timaeus", "preston_chen")) {
    res <- run_orphanhood(panama, method = method, mac = 27, date1 = 1977.5, date2 = 1980.36)
    expect_equal(nrow(res$group_errors), 0)
    expect_equal(res$params$method, method)
    expect_true(all(res$estimates$ref_date == (1977.5 + 1980.36) / 2))
    expect_true(all(res$estimates$plausible))
    expect_false("years_before" %in% names(res$estimates))
  }
  timaeus <- run_orphanhood(panama, method = "timaeus", mac = 27, date1 = 1977.5, date2 = 1980.36)
  expect_equal(timaeus$estimates$Age, seq(20, 40, 5))
  expect_error(run_orphanhood(panama, method = "other", mac = 27, date1 = 1977, date2 = 1980),
               "Unknown two-census method")
})

test_that("two censuses: Salomons 1986-1999 paternal example is unchanged", {
  # Package example (no published values): guards against changes in the
  # wrapper or in MortIndEst.
  salomons <- data.frame(
    Age = seq(5, 40, 5),
    NotOrphaned1 = c(0.9644, 0.9340, 0.8862, 0.8088, 0.7060, 0.5812, 0.4620, 0.3317),
    NotOrphaned2 = c(0.9710, 0.9454, 0.9071, 0.8493, 0.7717, 0.6568, 0.5375, 0.3891)
  )
  res <- run_orphanhood(salomons, maternal = FALSE, method = "timaeus",
                        standard = iussp_standard, mac = 34.08,
                        date1 = 1986.9, date2 = 1999.9)
  expect_equal(res$estimates$Age, seq(20, 35, 5))
  expect_equal(round(res$estimates$q15_45, 3), c(0.185, 0.196, 0.198, 0.196))
})

test_that("the Timaeus two-census method asks for respondents aged 15 to 24", {
  res <- run_orphanhood(panama[panama$Age >= 20, ], method = "timaeus", mac = 27,
                        date1 = 1977.5, date2 = 1980.36)
  expect_null(res$estimates)
  expect_match(res$group_errors$message, "aged 15-19 and 20-24")
})

test_that("validation passes on clean data and has the standard format", {
  res <- check_data_orphanhood(iraq)
  expect_named(res, c("check", "message", "pass", ".id"))
  expect_true(all(res$pass == "Pass"))
  expect_true(all(check_data_orphanhood(panama)$pass == "Pass"))
})

test_that("validation flags missing columns for one and two observations", {
  res <- check_data_orphanhood(iraq[, "Age", drop = FALSE])
  expect_equal(failed_checks(res), "check required columns")
  expect_match(res$message[res$pass == "Fail"], "NotOrphaned")
  res <- check_data_orphanhood(panama[, c("Age", "NotOrphaned2")])
  expect_match(res$message[res$pass == "Fail"], "NotOrphaned1")
})

test_that("validation flags non-numeric and missing values", {
  bad <- iraq
  bad$NotOrphaned <- as.character(bad$NotOrphaned)
  bad$NotOrphaned[3] <- "n/a"
  expect_true(all(c("check numeric columns", "check missing values") %in%
                    failed_checks(check_data_orphanhood(bad))))
  bad <- iraq
  bad$NotOrphaned[2] <- NA
  expect_equal(failed_checks(check_data_orphanhood(bad)), "check missing values")
})

test_that("validation flags bad age groups", {
  expect_true("check age groups" %in% failed_checks(check_data_orphanhood(iraq[-4, ])))
  expect_true("check age groups" %in% failed_checks(check_data_orphanhood(rbind(iraq, iraq[9, ]))))
  expect_true("check age groups" %in% failed_checks(check_data_orphanhood(transform(iraq, Age = Age + 1))))
  expect_true("check age groups" %in% failed_checks(check_data_orphanhood(iraq[1:2, ])))
  expect_true("check age groups" %in% failed_checks(check_data_orphanhood(transform(iraq, Age = Age + 50))))
})

test_that("validation flags proportions given as percentages or zero", {
  pct <- transform(iraq, NotOrphaned = NotOrphaned * 100)
  res <- check_data_orphanhood(pct)
  expect_equal(failed_checks(res), "check proportions")
  expect_match(res$message[res$pass == "Fail"], "not 95")
  zero <- iraq
  zero$NotOrphaned[9] <- 0
  expect_equal(failed_checks(check_data_orphanhood(zero)), "check proportions")
})

test_that("validation checks optional MAC, Date and HIVPrev columns", {
  expect_equal(failed_checks(check_data_orphanhood(transform(iraq, MAC = 70))), "check MAC")
  # One MAC per age group is allowed (blank cells too); out of range is not
  expect_true(all(check_data_orphanhood(transform(iraq, MAC = 27 + Age / 100))$pass == "Pass"))
  expect_equal(failed_checks(check_data_orphanhood(transform(iraq, MAC = c(NA, 27, 27, 28, 28, 28, 29, 29, 60)))),
               "check MAC")
  expect_equal(failed_checks(check_data_orphanhood(transform(iraq, MAC = NA))), "check MAC")
  expect_equal(failed_checks(check_data_orphanhood(transform(iraq, Date = 1890))), "check Date")
  expect_equal(failed_checks(check_data_orphanhood(transform(panama, Date1 = 1980, Date2 = 1977))),
               "check date order")
  expect_equal(failed_checks(check_data_orphanhood(transform(kenya, HIVPrev = HIVPrev * 100))),
               "check HIVPrev")
  res <- check_data_orphanhood(transform(panama, HIVPrev = 0.01))
  expect_equal(failed_checks(res), "check HIVPrev")
  expect_match(res$message[res$pass == "Fail"], "only for one census")
  expect_true(all(check_data_orphanhood(transform(iraq, MAC = 28, Date = 1997.8))$pass == "Pass"))
})

test_that("column names are matched ignoring case, underscores and dots", {
  renamed <- iraq
  names(renamed) <- c("age", "not_orphaned")
  expect_true(all(check_data_orphanhood(renamed)$pass == "Pass"))
  res <- run_orphanhood(renamed, standard = iussp_standard, mac = 28.2807464, date_obs = 1997.79)
  expect_close(res$estimates$q15_45, iraq_published_45q15)
  # NotOrphaned + NotOrphaned2 is read as two observations
  two <- panama
  names(two) <- c("Age", "NotOrphaned", "Not.Orphaned2")
  prepared <- prepare_orphanhood_input(two)
  expect_true(all(c("NotOrphaned1", "NotOrphaned2") %in% names(prepared)))
  expect_equal(orphanhood_observations(prepared), 2L)
})

test_that("grouped input keeps .id and a broken group does not stop the others", {
  path <- testthat::test_path("fixtures", "orphanhood_two_regions.csv")
  data <- utils::read.csv(path)
  data$.id <- ifelse(data$Region == "North", 1L, 2L)
  data$.id_label <- data$Region
  expect_true(all(check_data_orphanhood(data)$pass == "Pass"))
  res <- run_orphanhood(data, standard = iussp_standard)
  expect_equal(nrow(res$group_errors), 0)
  expect_equal(sort(unique(res$estimates$.id)), c(1L, 2L))
  expect_equal(unique(res$estimates$.id_label[res$estimates$.id == 2]), "South")
  # Dates and MAC differ by region
  expect_close(res$estimates$q15_45[res$estimates$.id == 1], iraq_published_45q15, tol = 0.002)
  north_date <- max(res$estimates$ref_date[res$estimates$.id == 1] + res$estimates$years_before[res$estimates$.id == 1])
  south_date <- max(res$estimates$ref_date[res$estimates$.id == 2] + res$estimates$years_before[res$estimates$.id == 2])
  expect_equal(c(north_date, south_date), c(1997.79, 1998.5))
  expect_true(all(c(".id", "Age", "age_mlt", "lx") %in% names(res$lx)))

  broken <- data
  broken$NotOrphaned[broken$.id == 2][3] <- 1.5
  res <- run_orphanhood(broken, standard = iussp_standard)
  expect_equal(unique(res$estimates$.id), 1L)
  expect_equal(res$group_errors$.id, "2")
  expect_match(res$group_errors$message, "proportions")
})

test_that("Date and MAC columns override the controls; missing values are errors", {
  with_cols <- transform(iraq, Date = 2001, MAC = 28.2807464)
  res <- run_orphanhood(with_cols, standard = iussp_standard, mac = 35, date_obs = 1990)
  expect_equal(max(res$estimates$ref_date + res$estimates$years_before), 2001)
  expect_close(res$estimates$q15_45, iraq_published_45q15)

  res <- run_orphanhood(iraq, mac = 28, date_obs = NULL)
  expect_match(res$group_errors$message, "date of observation is required")
  res <- run_orphanhood(iraq, mac = NULL, date_obs = 2000)
  expect_match(res$group_errors$message, "mean age at childbearing is required")
  res <- run_orphanhood(panama, mac = 27, date1 = 1977.5, date2 = NULL)
  expect_match(res$group_errors$message, "second observation is required")
  res <- run_orphanhood(panama, mac = 27, date1 = 1980, date2 = 1977)
  expect_match(res$group_errors$message, "later than the first")
})

test_that("proportions that do not decline with age are refused", {
  # Usually the proportion orphaned entered instead of not orphaned
  orphaned <- transform(iraq, NotOrphaned = 1 - NotOrphaned)
  res <- check_data_orphanhood(orphaned)
  expect_equal(failed_checks(res), "check proportions decline with age")
  expect_match(res$message[res$pass == "Fail"], "not the proportion orphaned")
  flat <- data.frame(Age = seq(5, 45, 5), NotOrphaned = rep(0.2, 9))
  expect_equal(failed_checks(check_data_orphanhood(flat)), "check proportions decline with age")
  res <- run_orphanhood(flat, mac = 28, date_obs = 2000)
  expect_null(res$estimates)
  expect_match(res$group_errors$message, "must decline with age")
  two <- panama
  two$NotOrphaned2 <- rev(two$NotOrphaned2)
  res <- check_data_orphanhood(two)
  expect_match(res$message[res$pass == "Fail"], "^NotOrphaned2 must decline")
  # A small rise between two age groups is only a diagnostic note
  bumpy <- iraq
  bumpy$NotOrphaned[3] <- 0.9850
  expect_true(all(check_data_orphanhood(bumpy)$pass == "Pass"))
  out <- run_orphanhood(bumpy, mac = 28, date_obs = 1997.79)
  notes <- orphanhood_diagnostics(out$estimates, out$params, bumpy$Age, list(bumpy$NotOrphaned))
  expect_true(any(grepl("rise between some consecutive age groups", notes)))
  expect_false(any(grepl("rise between", orphanhood_diagnostics(out$estimates, out$params, iraq$Age,
                                                                 list(iraq$NotOrphaned)))))
})

test_that("a custom standard is checked before running", {
  expect_length(check_orphanhood_standard(iussp_standard), 0)
  short <- iussp_standard[1:10, ]
  expect_match(check_orphanhood_standard(short), "ages 15 to 85")
  blank <- transform(iussp_standard, lx = replace(lx, 3, NA))
  expect_match(check_orphanhood_standard(blank), "Enter lx")
  pct <- transform(iussp_standard, lx = lx * 100)
  expect_match(check_orphanhood_standard(pct), "between 0 and 1")
  rising <- transform(iussp_standard, lx = rev(lx))
  expect_match(check_orphanhood_standard(rising), "must not increase")
  expect_error(run_orphanhood(iraq, standard = blank, mac = 28, date_obs = 2000), "Enter lx")
})

test_that("settings summary lists what the run used", {
  one <- run_orphanhood(iraq, mac = 28.28, date_obs = 1997.79, std_e0 = 62.5)$params
  items <- orphanhood_settings_items(one)
  expect_equal(items$label, c("Parent", "Standard", "Fitting method", "Level of the standard",
                              "Mean age at childbearing", "Date of observation"))
  expect_equal(items$value[1:4], c("Mother", "Coale-Demeny West", "Brass logit with the standard", "e0 = 62.5"))
  expect_equal(items$translate_value, c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE))

  two <- run_orphanhood(panama, maternal = FALSE, method = "preston_chen", standard = iussp_standard,
                        mac = 33, date1 = 1977.5, date2 = 1980.36)$params
  items <- orphanhood_settings_items(two)
  expect_equal(items$label, c("Parent", "Method", "Standard", "Mean age at childbearing", "Dates of observation"))
  expect_equal(items$value, c("Father", "Preston-Chen", "Custom standard", "33", "1977.5 / 1980.36"))

  from_data <- run_orphanhood(transform(kenya, Date = 1999.64, MAC = 26.75), standard = iussp_standard_aids)$params
  items <- orphanhood_settings_items(from_data)
  expect_equal(items$value[items$label == "Date of observation"], "Date column of your data")
  expect_equal(items$value[items$label == "Mean age at childbearing"], "MAC column of your data")
  expect_equal(items$value[items$label == "HIV adjustment"], "Yes")
})

test_that("changed settings are detected only when they affect the run", {
  params <- run_orphanhood(iraq, mac = 28, date_obs = 1997.8, std_e0 = 60)$params
  same <- list(parent = "maternal", method = "preston_chen", standard_type = "model",
               family = "CD_West", std_e0 = 61, mac = 28, date_obs = 1997.8,
               hiv_vert_transm = 0.5)
  # Method and HIV parameters do not apply to one census without HIVPrev;
  # 61 snaps to the same level as 60.
  expect_false(orphanhood_settings_changed(params, same))
  expect_false(orphanhood_settings_changed(params, list()))
  expect_true(orphanhood_settings_changed(params, modifyList(same, list(parent = "paternal"))))
  expect_true(orphanhood_settings_changed(params, modifyList(same, list(family = "UN_General"))))
  expect_true(orphanhood_settings_changed(params, modifyList(same, list(std_e0 = 65))))
  expect_true(orphanhood_settings_changed(params, modifyList(same, list(mac = 30))))
  expect_true(orphanhood_settings_changed(params, modifyList(same, list(date_obs = 2000))))
  expect_true(orphanhood_settings_changed(params, modifyList(same, list(standard_type = "custom"))))

  two <- run_orphanhood(panama, method = "timaeus", mac = 27, date1 = 1977.5, date2 = 1980.36)$params
  now <- list(parent = "maternal", method = "timaeus", standard_type = "model", family = "CD_West",
              std_e0 = 60, mac = 27, date1 = 1977.5, date2 = 1980.36, date_obs = 1990)
  expect_false(orphanhood_settings_changed(two, now))
  expect_true(orphanhood_settings_changed(two, modifyList(now, list(method = "preston_chen"))))
  expect_true(orphanhood_settings_changed(two, modifyList(now, list(date2 = 1981))))

  # Values taken from the data: the hidden controls are NULL
  cols <- run_orphanhood(transform(iraq, Date = 1997.8, MAC = 28))$params
  expect_false(orphanhood_settings_changed(cols, list(parent = "maternal", standard_type = "model",
                                                      family = "CD_West", std_e0 = 60)))
})

test_that("diagnostics flag HIV adjustment and implausible estimates", {
  res <- run_orphanhood(kenya, standard = iussp_standard_aids, mac = 26.75, date_obs = 1999.64)
  notes <- orphanhood_diagnostics(res$estimates, res$params, kenya$Age)
  expect_true(any(grepl("adoption effect", notes)))
  expect_true(any(grepl("ages 15 and over", notes)))
  expect_true(any(grepl("HIV/AIDS", notes)))
  expect_false(any(grepl("give no estimate", notes)))
  est <- res$estimates
  est$plausible[2] <- FALSE
  expect_true(any(grepl("outside the range 0 to 1", orphanhood_diagnostics(est, res$params))))
  two <- run_orphanhood(panama, mac = 27, date1 = 1977.5, date2 = 1980.36)
  expect_true(any(grepl("midpoint", orphanhood_diagnostics(two$estimates, two$params))))
  two_notes <- orphanhood_diagnostics(two$estimates, two$params, panama$Age)
  expect_true(any(grepl("two-census methods only cover", two_notes)))
  expect_false(any(grepl("for one census", two_notes)))
  # Timaeus two-census estimates start at respondents aged 20-24
  expect_false(any(grepl("adoption effect", two_notes)))
  expect_length(orphanhood_diagnostics(NULL, res$params), 0)
})

test_that("plots are built for one and two observations", {
  one <- run_orphanhood(iraq, mac = 28.28, date_obs = 1997.79)
  p1 <- orphanhood_plot(one$estimates, observations = 1)
  expect_s3_class(p1, "ggplot")
  expect_true(is.numeric(ggplot2::ggplot_build(p1)$data[[1]]$x))
  two <- run_orphanhood(panama, mac = 27, date1 = 1977.5, date2 = 1980.36)
  p2 <- orphanhood_plot(two$estimates, observations = 2)
  expect_s3_class(p2, "ggplot")
  expect_s3_class(plotly::ggplotly(p2), "plotly")
  # Implausible estimates are left out of the chart
  est <- one$estimates
  est$plausible[1] <- FALSE
  expect_equal(nrow(orphanhood_plot(est)$data), nrow(est) - 1)
})

test_that("successful results never partially match an `error` element", {
  res <- run_orphanhood(iraq, mac = 28.28, date_obs = 1997.79)
  expect_null(res$error)
  expect_false(any(startsWith(names(res), "error")))
})

test_that("MortIndEst calls leave the search path as they found it", {
  before <- search()
  out <- with_mortindest_deps("package:dplyr" %in% search())
  expect_true(out)
  expect_equal(search(), before)
})

test_that("module is registered and its UI builds", {
  i18n <- usei18n_local()
  mods <- get_app_modules(i18n)
  expect_true("orphanhood" %in% names(mods))
  expect_identical(mods$orphanhood$server_fun, orphanhood_module_server)
  html <- as.character(orphanhood_module_ui(i18n))
  for (id in c("orphanhood_module_page", "orphanhood-file1", "orphanhood-orphanhood_plot",
               "orphanhood-orphanhood_table", "orphanhood-custom_standard",
               "orphanhood-orphanhood_controls", "orphanhood-orphanhood_hiv_ui")) {
    expect_match(html, id, fixed = TRUE)
  }
  # The custom standard table shows only when that standard is chosen
  expect_match(html, "input.standard_type == &#39;custom&#39;", fixed = TRUE)
})

test_that("every string the module translates has French and Spanish", {
  tr <- jsonlite::fromJSON(app_sys("extdata", "translation.json"))$translation
  src <- testthat::test_path("..", "..", "R", "mod_orphanhood.R")
  skip_if_not(file.exists(src), "package sources not available")
  code <- paste(readLines(src, warn = FALSE), collapse = "\n")
  literals <- regmatches(code, gregexpr('i18n\\$t\\("((?:[^"\\\\]|\\\\.)*)"\\)', code, perl = TRUE))[[1]]
  literals <- sub('^i18n\\$t\\("', "", sub('"\\)$', "", literals))
  literals <- gsub("\\\\u2190", "←", literals)

  # Strings built in the backend and translated by the module
  params <- run_orphanhood(transform(kenya, Date = 1999.64, MAC = 26.75), maternal = FALSE,
                           standard = iussp_standard_aids)$params
  two <- run_orphanhood(panama, method = "preston_chen", mac = 27, date1 = 1977, date2 = 1980)$params
  items <- rbind(orphanhood_settings_items(params), orphanhood_settings_items(two),
                 orphanhood_settings_items(modifyList(two, list(date1 = NULL))))
  est <- data.frame(Age = c(5, 20), plausible = FALSE)
  notes <- c(
    orphanhood_diagnostics(est, params, c(0, 20), list(c(0.9, 0.95))),
    orphanhood_diagnostics(est, two, c(0, 20))
  )
  problems <- c(
    check_orphanhood_standard(NULL),
    check_orphanhood_standard(iussp_standard[1:3, ]),
    check_orphanhood_standard(transform(iussp_standard, lx = lx * 10)),
    check_orphanhood_standard(transform(iussp_standard, lx = rev(lx)))
  )
  # Masquelier-Timaeus settings, notes and HIV series problems
  sa <- utils::read.csv(system.file("extdata", "orphanhood_sample_sa.csv", package = "lifetableprojection"))
  series <- utils::read.csv(system.file("extdata", "orphanhood_sample_sa_hiv_series.csv", package = "lifetableprojection"))
  mt <- run_orphanhood(transform(sa, Date2 = 2008.5), method = "masquelier_timaeus", hiv_series = series)
  mt_avg <- modifyList(mt$params, list(hiv_period = "average"))
  items <- rbind(items, orphanhood_settings_items(mt$params), orphanhood_settings_items(mt_avg))
  notes <- c(notes, orphanhood_diagnostics(mt$estimates, mt$params))
  bad_series <- series
  bad_series$HIVPrev[1] <- 5
  bad_series$Year[2] <- bad_series$Year[1]
  bad_series$Year[3] <- NA
  problems <- c(
    problems,
    check_orphanhood_hiv_series(NULL),
    check_orphanhood_hiv_series(orphanhood_blank_hiv_series()),
    check_orphanhood_hiv_series(bad_series),
    "The Masquelier-Timaeus method is for maternal orphanhood only",
    "Use a model life table or a custom standard with the Masquelier-Timaeus method",
    "The Spectrum HIV life tables need an HIVPrev column (HIV prevalence by age group)",
    check_orphanhood_spectrum(list(prev = NA, art = NA, q5 = NA), two = TRUE)
  )
  # Spectrum settings and note
  spec <- run_orphanhood(panama, mac = 27, date1 = 1977.5, date2 = 1980.36,
                         spectrum = list(prev = 0.05, art = 0.1, q5 = 0.08))
  items <- rbind(items, orphanhood_settings_items(spec$params))
  notes <- c(notes, orphanhood_diagnostics(spec$estimates, spec$params))
  wanted <- unique(c(literals, items$label, items$value[items$translate_value], notes, problems))
  missing <- setdiff(wanted, tr$en)
  expect_equal(missing, character(0))
  hits <- tr[tr$en %in% wanted, ]
  expect_true(all(nzchar(hits$fr) & nzchar(hits$es)))
  expect_gt(length(wanted), 100)
})

test_that("controls overridden by the data or not applying are not used", {
  input <- list(parent = "maternal", method = "preston_chen", standard_type = "model",
                family = "UN_General", std_e0 = 65, mac = 27, date_obs = 2020,
                date1 = 2010, date2 = 2020, hiv_vert_transm = 0.3,
                hiv_fert_ratio = 0.7, hiv_prop_partner = 0.4)
  one <- orphanhood_control_values(input, transform(iraq, MAC = 28, Date = 1997.79))
  expect_null(one$mac)
  expect_null(one$date_obs)
  expect_null(one$method)
  expect_null(one$hiv_vert_transm)
  expect_equal(one$family, "UN_General")

  plain <- orphanhood_control_values(input, iraq)
  expect_equal(c(plain$mac, plain$date_obs), c(27, 2020))
  expect_null(plain$date1)

  two <- orphanhood_control_values(input, transform(panama, Date1 = 1977.5))
  expect_equal(two$method, "preston_chen")
  expect_null(two$date1)
  expect_equal(two$date2, 2020)
  expect_null(two$date_obs)

  hiv <- orphanhood_control_values(modifyList(input, list(parent = "paternal", standard_type = "custom")), kenya)
  expect_equal(c(hiv$hiv_vert_transm, hiv$hiv_fert_ratio, hiv$hiv_prop_partner), c(0.3, 0.7, 0.4))
  expect_null(hiv$family)
  expect_null(hiv$std_e0)
  expect_equal(orphanhood_control_values(input, NULL)$date_obs, 2020)

  # Standard level from 5q0, and the HIV series only for Masquelier-Timaeus
  q5 <- orphanhood_control_values(modifyList(input, list(std_level = "q5", std_q5 = 0.07)), iraq)
  expect_equal(q5$std_q5, 0.07)
  expect_null(q5$std_e0)
  series <- orphanhood_blank_hiv_series(2)
  mt_input <- modifyList(input, list(method = "masquelier_timaeus", hiv_period = "average"))
  mt <- orphanhood_control_values(mt_input, panama, series)
  expect_equal(mt$hiv_series, series)
  expect_equal(mt$hiv_period, "average")
  expect_null(orphanhood_control_values(mt_input, iraq, series)$hiv_series)
  expect_null(orphanhood_control_values(input, panama, series)$hiv_series)
})

test_that("analysis info text documents the run parameters", {
  one <- run_orphanhood(kenya, maternal = FALSE, standard = iussp_standard_aids, mac = 33,
                        date_obs = 1999.64, hiv_prop_partner = 0.4)$params
  txt <- orphanhood_info_text(one)
  expect_match(txt, "orphanhood_one", fixed = TRUE)
  expect_match(txt, "Parent: Father")
  expect_match(txt, "Standard: Custom standard")
  expect_match(txt, "whose partner is infected: 0.4")
  expect_match(txt, "years_before")
  two <- run_orphanhood(panama, method = "timaeus", mac = 27, date1 = 1977.5, date2 = 1980.36)$params
  txt <- orphanhood_info_text(two, n_groups = 2)
  expect_match(txt, "orphanhood_two", fixed = TRUE)
  expect_match(txt, "Method: Timaeus")
  expect_match(txt, "Dates of observation: 1977.5 / 1980.36")
  expect_match(txt, "Number of Groups: 2")
  expect_false(grepl("years_before", txt))
})

# South Africa 2007 and 2016, maternal orphanhood with HIV series
# (MortIndEst example replicating the Masquelier-Timaeus workbook)
read_extdata <- function(file) {
  utils::read.csv(system.file("extdata", file, package = "lifetableprojection"))
}
sa_p25_paper <- c(0.927425, 0.884010, 0.843594, 0.814588, 0.773862, 0.735641, 0.711444, 0.687329)

test_that("Masquelier-Timaeus reproduces the workbook p25 for South Africa", {
  sa <- read_extdata("orphanhood_sample_sa.csv")
  series <- read_extdata("orphanhood_sample_sa_hiv_series.csv")
  expect_true(all(check_data_orphanhood(sa)$pass == "Pass"))
  expect_length(check_orphanhood_hiv_series(series), 0)
  res <- run_orphanhood(sa, method = "masquelier_timaeus", hiv_series = series)
  expect_equal(nrow(res$group_errors), 0)
  expect_true(res$params$masquelier)
  expect_close(res$hiv_adjustment$p25_n, sa_p25_paper, tol = 0.001)
  expect_equal(res$estimates$Age, seq(5, 40, 5))
  expect_true(all(res$estimates$plausible))
  expect_equal(unique(res$estimates$years_between), 2016.2732 - 2007.1205)
  # The adjustment lowers the youngest proportions, where HIV exposure at birth
  # was highest, and leaves the oldest unchanged
  adj <- res$hiv_adjustment
  expect_lt(adj$NotOrphaned2_adjusted[1], adj$NotOrphaned2[1])
  expect_equal(adj$NotOrphaned1_adjusted[8], adj$NotOrphaned1[8])
  # Mortality is far higher than without the HIV adjustment? Compare with Timaeus
  plain <- run_orphanhood(sa[sa$Age >= 0, ], method = "timaeus")
  expect_equal(nrow(plain$group_errors), 0)
  expect_false(isTRUE(plain$params$masquelier))
  expect_null(plain$hiv_adjustment)
})

test_that("Masquelier-Timaeus checks the parent and the HIV series", {
  sa <- read_extdata("orphanhood_sample_sa.csv")
  series <- read_extdata("orphanhood_sample_sa_hiv_series.csv")
  # The sample holds mothers only, so the father is refused before the method
  expect_error(run_orphanhood(sa, maternal = FALSE, method = "masquelier_timaeus", hiv_series = series),
               "mother alive only")
  generic <- sa
  names(generic) <- sub("NotOrphanedMother", "NotOrphaned", names(generic))
  expect_error(run_orphanhood(generic, maternal = FALSE, method = "masquelier_timaeus", hiv_series = series),
               "maternal orphanhood only")
  expect_error(run_orphanhood(sa, method = "masquelier_timaeus", hiv_series = orphanhood_blank_hiv_series()),
               "Enter at least one year with a value for HIVPrev")
  expect_length(check_orphanhood_hiv_series(orphanhood_blank_hiv_series()), 3)
  expect_match(check_orphanhood_hiv_series(NULL), "need the columns")
  pct <- transform(series, HIVPrev = HIVPrev * 100)
  expect_match(check_orphanhood_hiv_series(pct), "not 23")
  no_year <- series
  no_year$Year[3] <- NA
  expect_match(check_orphanhood_hiv_series(no_year), "needs a year")
  dup <- series
  dup$Year[2] <- dup$Year[1]
  expect_match(check_orphanhood_hiv_series(dup), "only once")
  # The series are ignored for one census, Timaeus and Preston-Chen
  res <- run_orphanhood(sa, method = "preston_chen", hiv_series = orphanhood_blank_hiv_series())
  expect_equal(nrow(res$group_errors), 0)
  expect_false(res$params$masquelier)
})

test_that("an HIV series with one value is passed as a constant", {
  series <- read_extdata("orphanhood_sample_sa_hiv_series.csv")
  expect_s3_class(orphanhood_hiv_series_input(series, "HIVPrev"), "data.frame")
  expect_equal(nrow(orphanhood_hiv_series_input(series, "ART")), 3)
  one_art <- series
  one_art$ART <- NA
  one_art$ART[19] <- 0.45
  expect_equal(orphanhood_hiv_series_input(one_art, "ART"), 0.45)
  sa <- read_extdata("orphanhood_sample_sa.csv")
  res <- run_orphanhood(sa, method = "masquelier_timaeus", hiv_series = one_art)
  expect_equal(nrow(res$group_errors), 0)
  # Blank rows and unsorted years are cleaned up in the stored series
  messy <- rbind(orphanhood_blank_hiv_series(2), series[nrow(series):1, ])
  res2 <- run_orphanhood(sa, method = "masquelier_timaeus", hiv_series = messy)
  expect_equal(res2$params$hiv_series$Year, sort(series$Year))
  expect_equal(res2$estimates$q15_45,
               run_orphanhood(sa, method = "masquelier_timaeus", hiv_series = series)$estimates$q15_45)
})

test_that("Masquelier-Timaeus runs per group and keeps the HIV adjustment by group", {
  sa <- read_extdata("orphanhood_sample_sa.csv")
  series <- read_extdata("orphanhood_sample_sa_hiv_series.csv")
  two <- rbind(transform(sa, .id = 1L, .id_label = "A"),
               transform(sa, NotOrphanedMother2 = NotOrphanedMother2 - 0.01, .id = 2L, .id_label = "B"))
  res <- run_orphanhood(two, method = "masquelier_timaeus", hiv_series = series, hiv_period = "average")
  expect_equal(nrow(res$group_errors), 0)
  expect_equal(sort(unique(res$hiv_adjustment$.id)), c(1L, 2L))
  expect_equal(res$params$hiv_period, "average")
  expect_false(isTRUE(all.equal(res$estimates$q15_45[res$estimates$.id == 1],
                                res$estimates$q15_45[res$estimates$.id == 2])))
  expect_error(run_orphanhood(two, method = "masquelier_timaeus", hiv_series = series, hiv_period = "x"))
})

test_that("Masquelier-Timaeus settings, diagnostics and info text", {
  sa <- read_extdata("orphanhood_sample_sa.csv")
  series <- read_extdata("orphanhood_sample_sa_hiv_series.csv")
  params <- run_orphanhood(sa, method = "masquelier_timaeus", hiv_series = series)$params
  items <- orphanhood_settings_items(params)
  expect_equal(items$value[items$label == "Method"], "Masquelier-Timaeus (HIV/AIDS)")
  expect_true(items$translate_value[items$label == "Method"])
  expect_equal(items$value[items$label == "Period HIV and ART covariates"], "Midpoint")
  expect_equal(items$value[items$label == "Mean age at childbearing"], "MAC column of your data")

  now <- list(parent = "maternal", method = "masquelier_timaeus", standard_type = "model",
              family = "CD_West", std_level = "e0", std_e0 = 60, hiv_series = series,
              hiv_period = "midpoint")
  expect_false(orphanhood_settings_changed(params, now))
  # Empty rows added to the table do not count as a change
  padded <- now
  padded$hiv_series <- rbind(series, orphanhood_blank_hiv_series(3))
  expect_false(orphanhood_settings_changed(params, padded))
  edited <- now
  edited$hiv_series$ART[19] <- 0.5
  expect_true(orphanhood_settings_changed(params, edited))
  expect_true(orphanhood_settings_changed(params, modifyList(now, list(hiv_period = "average"))))

  res <- run_orphanhood(sa, method = "masquelier_timaeus", hiv_series = series)
  notes <- orphanhood_diagnostics(res$estimates, res$params, sa$Age)
  expect_true(any(grepl("Masquelier-Timaeus method; the same HIV series", notes)))
  expect_false(any(grepl("3 to 10 years apart", notes)))
  close_dates <- transform(sa, Date2 = 2008.5)
  res_close <- run_orphanhood(close_dates, method = "masquelier_timaeus", hiv_series = series)
  expect_true(any(grepl("3 to 10 years apart",
                        orphanhood_diagnostics(res_close$estimates, res_close$params))))

  txt <- orphanhood_info_text(params)
  expect_match(txt, "orphanhood_hiv_series.csv", fixed = TRUE)
  expect_match(txt, "Method: Masquelier-Timaeus (HIV/AIDS)", fixed = TRUE)
  expect_match(txt, "years_between", fixed = TRUE)
})

test_that("the level of the standard can come from 5q0", {
  e0 <- orphanhood_e0_from_q5("CD_West", maternal = TRUE, q5 = 0.08)
  std <- orphanhood_model_standard("CD_West", TRUE, e0)
  q5 <- 1 - std$lx[std$age == 5]
  # No other level is closer
  others <- vapply(seq(20, 100, 2.5), function(level) {
    s <- orphanhood_model_standard("CD_West", TRUE, level)
    abs(1 - s$lx[s$age == 5] - 0.08)
  }, numeric(1))
  expect_equal(abs(q5 - 0.08), min(others))
  # Male tables give a different level for the same 5q0
  expect_true(orphanhood_e0_from_q5("CD_West", maternal = FALSE, q5 = 0.08) <= e0)
  expect_error(orphanhood_e0_from_q5("CD_West", TRUE, 8), "between 0 and 1")

  res <- run_orphanhood(iraq, std_q5 = 0.08, std_e0 = 30, mac = 28.28, date_obs = 1997.79)
  expect_equal(res$params$std_e0, e0)
  expect_equal(res$params$std_q5, 0.08)
  items <- orphanhood_settings_items(res$params)
  expect_match(items$value[items$label == "Level of the standard"], "(5q0 = 0.08)", fixed = TRUE)
  now <- list(parent = "maternal", standard_type = "model", family = "CD_West",
              std_level = "q5", std_q5 = 0.08, mac = 28.28, date_obs = 1997.79)
  expect_false(orphanhood_settings_changed(res$params, now))
  expect_true(orphanhood_settings_changed(res$params, modifyList(now, list(std_q5 = 0.1))))
  expect_true(orphanhood_settings_changed(res$params, modifyList(now, list(std_level = "e0", std_e0 = e0))))
})

# Interpolation between model life table levels (MortIndEst's brass_logit = FALSE)

# How far a fitted lx is from the closest mix of two levels of a family
# (the interpolation mixes two levels of the same table, at every age)
family_mix_error <- function(lx, ages, family, sex_code) {
  mlt <- MortCast::MLTlookup
  mlt <- mlt[mlt$type == family & mlt$sex == sex_code, ]
  tables <- lapply(split(mlt, mlt$e0), function(t) t$lx[match(ages, t$age)] / 1e5)
  best <- Inf
  for (i in seq_along(tables)) {
    for (j in seq_along(tables)) {
      if (j <= i) next
      a <- tables[[i]]
      b <- tables[[j]]
      w <- sum((lx - b) * (a - b)) / sum((a - b)^2)
      best <- min(best, max(abs(lx - (b + w * (a - b)))))
    }
  }
  best
}

expect_family_tables <- function(res, family, female) {
  expect_equal(nrow(res$group_errors), 0)
  for (age in unique(res$lx$Age)) {
    t <- res$lx[res$lx$Age == age, ]
    own <- family_mix_error(t$lx, t$age_mlt, family, if (female) 2 else 1)
    other <- family_mix_error(t$lx, t$age_mlt, family, if (female) 1 else 2)
    expect_lt(own, 1e-8)
    expect_gt(other, 1e-3)
  }
}

test_that("the level interpolation uses female tables for mothers and male tables for fathers", {
  lookup <- MortCast::MLTlookup
  mothers <- run_orphanhood(iraq, mac = 28.28, date_obs = 1997.79, family = "CD_West", fit = "levels")
  expect_family_tables(mothers, "CD_West", female = TRUE)
  expect_null(mothers$standard)
  fathers <- run_orphanhood(iraq, maternal = FALSE, mac = 33, date_obs = 1997.79,
                            family = "UN_General", fit = "levels")
  expect_family_tables(fathers, "UN_General", female = FALSE)
  for (method in c("timaeus", "preston_chen")) {
    two <- run_orphanhood(panama, method = method, mac = 27, date1 = 1977.5, date2 = 1980.36,
                          family = "CD_South", fit = "levels")
    expect_family_tables(two, "CD_South", female = TRUE)
  }
  # Masquelier-Timaeus selects the female tables itself
  sa <- read_extdata("orphanhood_sample_sa.csv")
  series <- read_extdata("orphanhood_sample_sa_hiv_series.csv")
  masq <- run_orphanhood(sa, method = "masquelier_timaeus", hiv_series = series, fit = "levels")
  expect_family_tables(masq, "CD_West", female = TRUE)
  # The lookup is put back, also after an error
  expect_identical(MortCast::MLTlookup, lookup)
  expect_error(with_female_model_tables(stop("inside")), "inside")
  expect_identical(MortCast::MLTlookup, lookup)
  expect_true(all(with_female_model_tables(MortCast::MLTlookup$sex) == 1))

  # It differs from the Brass logit, which is still the default
  brass <- run_orphanhood(iraq, mac = 28.28, date_obs = 1997.79, family = "CD_West")
  expect_equal(brass$params$fit, "brass")
  expect_false(isTRUE(all.equal(brass$estimates$q15_45, mothers$estimates$q15_45)))
  # The Spectrum tables can be interpolated too
  kenya_prev <- transform(kenya, HIVPrev = c(0.07, 0.08, 0.08, 0.07, 0.05, 0.03, 0.02, 0.01, 0.01))
  spectrum <- run_orphanhood(kenya_prev, mac = 26.75, date_obs = 1999.64,
                             spectrum = list(art = 0.2, q5 = 0.11), fit = "levels")
  expect_equal(nrow(spectrum$group_errors), 0)
  expect_true(any(spectrum$estimates$plausible))
  # ... where the level of the standard plays no part
  other_e0 <- run_orphanhood(kenya_prev, mac = 26.75, date_obs = 1999.64, std_e0 = 70,
                             spectrum = list(art = 0.2, q5 = 0.11), fit = "levels")
  expect_equal(other_e0$estimates$q15_45, spectrum$estimates$q15_45)
  # The Spectrum levels span 45q15 from 0.1 to 0.9: an estimate below them is
  # extrapolated, and one outside 0-1 is flagged rather than shown
  spec_two <- run_orphanhood(panama, method = "timaeus", mac = 27, date1 = 1977.5, date2 = 1980.36,
                             spectrum = list(prev = 0.05, art = 0.1, q5 = 0.08), fit = "levels")
  expect_equal(nrow(spec_two$group_errors), 0)
  bad <- spec_two$estimates$q15_45 <= 0 | spec_two$estimates$q15_45 >= 1
  expect_false(any(spec_two$estimates$plausible[bad]))
  # A custom standard has no levels
  expect_error(run_orphanhood(iraq, mac = 28.28, date_obs = 1997.79, standard = iussp_standard,
                              fit = "levels"), "needs a model life table family", fixed = TRUE)
})

test_that("level interpolation settings, change detection and info text", {
  p <- run_orphanhood(iraq, mac = 28.28, date_obs = 1997.79, family = "CD_West", std_e0 = 70,
                      fit = "levels")$params
  expect_equal(p$fit, "levels")
  expect_true(is.na(p$std_e0))
  items <- orphanhood_settings_items(p)
  expect_equal(items$value[items$label == "Fitting method"], "Interpolate between model life table levels")
  expect_false("Level of the standard" %in% items$label)
  expect_match(orphanhood_info_text(p), "interpolation between the two levels", fixed = TRUE)
  brass_items <- orphanhood_settings_items(run_orphanhood(iraq, mac = 28.28, date_obs = 1997.79)$params)
  expect_equal(brass_items$value[brass_items$label == "Fitting method"], "Brass logit with the standard")
  expect_true("Level of the standard" %in% brass_items$label)

  now <- list(parent = "maternal", standard_type = "model", fit = "levels", family = "CD_West",
              mac = 28.28, date_obs = 1997.79)
  expect_false(orphanhood_settings_changed(p, now))
  expect_true(orphanhood_settings_changed(p, modifyList(now, list(fit = "brass"))))
  expect_true(orphanhood_settings_changed(p, modifyList(now, list(family = "CD_North"))))
  # The level of the standard is not used, so changing it changes nothing
  expect_false(orphanhood_settings_changed(p, modifyList(now, list(std_level = "e0", std_e0 = 50))))

  # The controls send no level of the standard with the interpolation
  input <- list(parent = "maternal", standard_type = "model", fit = "levels", family = "CD_West",
                std_level = "e0", std_e0 = 50, mac = 28, date_obs = 1997)
  values <- orphanhood_control_values(input, iraq)
  expect_equal(values$fit, "levels")
  expect_null(values$std_e0)
  expect_null(values$std_level)
  custom <- orphanhood_control_values(modifyList(input, list(standard_type = "custom")), iraq)
  expect_null(custom$fit)
})

test_that("a MAC per age group is used for every method", {
  per_age <- transform(iraq, MAC = 27 + Age / 50)
  res <- run_orphanhood(per_age, standard = iussp_standard, date_obs = 1997.79)
  expect_equal(nrow(res$group_errors), 0)
  same <- run_orphanhood(transform(iraq, MAC = 28), standard = iussp_standard, date_obs = 1997.79)
  expect_false(isTRUE(all.equal(res$estimates$q15_45, same$estimates$q15_45)))
  two <- transform(panama, MAC = c(NA, 26:33))
  for (method in c("timaeus", "preston_chen")) {
    out <- run_orphanhood(two, method = method, date1 = 1977.5, date2 = 1980.36)
    expect_equal(nrow(out$group_errors), 0)
  }
})

# Spectrum HIV model life tables (MortIndEst's second HIV option)
kenya_general <- data.frame(
  Age = seq(5, 45, 5),
  NotOrphaned = kenya$NotOrphaned,
  HIVPrev = c(0.07, 0.08, 0.08, 0.07, 0.05, 0.03, 0.02, 0.01, 0.01)
)

test_that("one census with Spectrum life tables matches MortIndEst", {
  before <- search()
  res <- run_orphanhood(kenya_general, mac = 26.75, date_obs = 1999.64, std_e0 = 55,
                        spectrum = list(art = 0, q5 = 0.11))
  expect_equal(search(), before)
  expect_equal(nrow(res$group_errors), 0)
  expect_null(res$standard)
  expect_equal(res$params$standard_type, "spectrum")
  direct <- with_mortindest_deps(with_spectrum_percentages(MortIndEst::orphanhood_one(
    prop_not_orphan = kenya_general$NotOrphaned, age = kenya_general$Age, mac = 26.75,
    maternal = TRUE, date = 1999.64, brass_logit = TRUE, brass_logit_e0 = 55,
    HIV_prev = kenya_general$HIVPrev, HIV_art = rep(0, 9), brass_logit_5q0 = rep(0.11, 9),
    verbose = FALSE
  )), extra = ORPHANHOOD_SPECTRUM_PACKAGES)
  expect_equal(res$estimates$q15_45, direct$adult_mort_index$q15_45)
  expect_equal(search(), before)

  paternal <- run_orphanhood(kenya_general, maternal = FALSE, mac = 33, date_obs = 1999.64,
                             spectrum = list(art = 0.2, q5 = 0.08), hiv_prop_partner = 0.5)
  expect_equal(nrow(paternal$group_errors), 0)
  expect_equal(paternal$estimates$Age, seq(5, 35, 5))

  # Spectrum needs the HIVPrev column with one census
  no_hiv <- run_orphanhood(iraq, mac = 28, date_obs = 1997.79, spectrum = list(art = 0, q5 = 0.1))
  expect_match(no_hiv$group_errors$message, "need an HIVPrev column")
})

test_that("two censuses with Spectrum life tables: Timaeus and Preston-Chen", {
  spec <- list(prev = 0.05, art = 0.1, q5 = 0.08)
  for (method in c("timaeus", "preston_chen")) {
    res <- run_orphanhood(panama, method = method, mac = 27, date1 = 1977.5, date2 = 1980.36,
                          spectrum = spec)
    expect_equal(nrow(res$group_errors), 0)
    expect_true(all(res$estimates$plausible))
    expect_equal(res$params$spectrum_prev, 0.05)
  }
  # Higher HIV prevalence in the model gives higher adult mortality
  low <- run_orphanhood(panama, mac = 27, date1 = 1977.5, date2 = 1980.36, spectrum = spec)
  high <- run_orphanhood(panama, mac = 27, date1 = 1977.5, date2 = 1980.36,
                         spectrum = modifyList(spec, list(prev = 0.2)))
  expect_false(isTRUE(all.equal(low$estimates$q15_45, high$estimates$q15_45)))

  expect_error(run_orphanhood(panama, mac = 27, date1 = 1977.5, date2 = 1980.36,
                              spectrum = list(art = 0.1, q5 = 0.08)), "HIV prevalence among adults")
  sa <- utils::read.csv(system.file("extdata", "orphanhood_sample_sa.csv", package = "lifetableprojection"))
  series <- utils::read.csv(system.file("extdata", "orphanhood_sample_sa_hiv_series.csv", package = "lifetableprojection"))
  expect_error(run_orphanhood(sa, method = "masquelier_timaeus", hiv_series = series, spectrum = spec),
               "model life table or a custom standard")
})

test_that("the Spectrum life tables get HIV prevalence and ART in percent", {
  skip_if_not_installed("rms")
  ns <- asNamespace("MortIndEst")
  original <- get("predictNQX", envir = ns)
  model <- function(fun, hiv, art) {
    unlist(with_mortindest_deps(
      fun("female", cm = 0.08, am = 0.4, hiv = hiv, art = art, adult = "q45"),
      extra = ORPHANHOOD_SPECTRUM_PACKAGES
    ))
  }
  # The model is fitted on percentages: 0.05 and 5 give different tables.
  # If MortIndEst starts converting itself, this fails and the app must stop.
  expect_false(isTRUE(all.equal(model(original, 0.05, 0.1), model(original, 5, 10))))
  converted <- with_spectrum_percentages(model(ns$predictNQX, 0.05, 0.1))
  expect_equal(converted, model(original, 5, 10))
  expect_identical(get("predictNQX", envir = ns), original)
  expect_equal(with_spectrum_percentages(model(ns$predictNQX, 5, 10), active = FALSE),
               model(original, 5, 10))
  expect_error(with_spectrum_percentages(stop("inside")), "inside")
  expect_identical(get("predictNQX", envir = ns), original)

  # What the model receives from each Spectrum path
  seen <- new.env()
  recorder <- function(...) {
    args <- list(...)
    seen$hiv <- c(seen$hiv, args$hiv)
    seen$art <- c(seen$art, args$art)
    do.call(original, args)
  }
  utils::assignInNamespace("predictNQX", recorder, ns = "MortIndEst")
  on.exit(utils::assignInNamespace("predictNQX", original, ns = "MortIndEst"), add = TRUE)
  record <- function(...) {
    rm(list = ls(seen), envir = seen)
    res <- run_orphanhood(...)
    expect_equal(nrow(res$group_errors), 0)
    list(hiv = sort(unique(seen$hiv)), art = unique(seen$art))
  }
  one <- record(kenya_general, mac = 26.75, date_obs = 1999.64, std_e0 = 55,
                spectrum = list(art = 0.2, q5 = 0.11))
  expect_equal(one$hiv, sort(unique(kenya_general$HIVPrev)) * 100)
  expect_equal(one$art, 20)
  for (method in c("timaeus", "preston_chen")) {
    two <- record(panama, method = method, mac = 27, date1 = 1977.5, date2 = 1980.36,
                  spectrum = list(prev = 0.05, art = 0.1, q5 = 0.08))
    expect_equal(two$hiv, 5)
    expect_equal(two$art, 10)
  }
  utils::assignInNamespace("predictNQX", original, ns = "MortIndEst")

  # The HIV adjustment of the proportions not orphaned still uses proportions:
  # only the life tables change
  direct <- function(convert) {
    with_mortindest_deps(with_spectrum_percentages(MortIndEst::orphanhood_one(
      prop_not_orphan = kenya_general$NotOrphaned, age = kenya_general$Age, mac = 26.75,
      maternal = TRUE, date = 1999.64, brass_logit = TRUE, brass_logit_e0 = 55,
      HIV_prev = kenya_general$HIVPrev, HIV_art = rep(0.2, 9), brass_logit_5q0 = rep(0.11, 9),
      verbose = FALSE
    ), active = convert), extra = ORPHANHOOD_SPECTRUM_PACKAGES)
  }
  in_percent <- direct(TRUE)
  as_given <- direct(FALSE)
  expect_equal(in_percent$lx_estimates$prop_not_orphan, as_given$lx_estimates$prop_not_orphan)
  expect_lt(max(in_percent$lx_estimates$prop_not_orphan), 1)
  expect_false(isTRUE(all.equal(in_percent$adult_mort_index$q15_45, as_given$adult_mort_index$q15_45)))
})

test_that("Spectrum inputs are checked", {
  expect_length(check_orphanhood_spectrum(list(art = 0.1, q5 = 0.08)), 0)
  expect_length(check_orphanhood_spectrum(list(art = 0.1, q5 = 0.08), two = TRUE), 1)
  expect_match(check_orphanhood_spectrum(list(art = 10, q5 = 0.08)), "ART coverage")
  expect_match(check_orphanhood_spectrum(list(art = 0.1, q5 = 1)), "5q0")
  expect_error(run_orphanhood(kenya_general, mac = 26.75, date_obs = 1999.64,
                              spectrum = list(art = NA, q5 = 0.1)), "ART coverage")
})

test_that("Spectrum settings, change detection, notes and info text", {
  one <- run_orphanhood(kenya_general, mac = 26.75, date_obs = 1999.64, std_e0 = 55,
                        spectrum = list(art = 0, q5 = 0.11))$params
  items <- orphanhood_settings_items(one)
  expect_equal(items$value[items$label == "Standard"], "HIV model life tables (Spectrum)")
  expect_equal(items$value[items$label == "ART coverage"], "0")
  expect_equal(items$value[items$label == "5q0"], "0.11")
  expect_false("HIV prevalence among adults" %in% items$label)
  two <- run_orphanhood(panama, mac = 27, date1 = 1977.5, date2 = 1980.36,
                        spectrum = list(prev = 0.05, art = 0.1, q5 = 0.08))$params
  expect_equal(orphanhood_settings_items(two)$value[orphanhood_settings_items(two)$label == "HIV prevalence among adults"], "0.05")

  now <- list(parent = "maternal", standard_type = "spectrum", std_e0 = 55,
              spectrum_art = 0, spectrum_q5 = 0.11, mac = 26.75, date_obs = 1999.64)
  expect_false(orphanhood_settings_changed(one, now))
  expect_true(orphanhood_settings_changed(one, modifyList(now, list(spectrum_q5 = 0.12))))
  expect_true(orphanhood_settings_changed(one, modifyList(now, list(spectrum_art = 0.3))))
  expect_true(orphanhood_settings_changed(one, modifyList(now, list(std_e0 = 65))))
  expect_true(orphanhood_settings_changed(one, modifyList(now, list(standard_type = "model"))))
  now2 <- list(parent = "maternal", method = "timaeus", standard_type = "spectrum", std_e0 = 60,
               spectrum_prev = 0.05, spectrum_art = 0.1, spectrum_q5 = 0.08,
               mac = 27, date1 = 1977.5, date2 = 1980.36)
  expect_false(orphanhood_settings_changed(two, now2))
  expect_true(orphanhood_settings_changed(two, modifyList(now2, list(spectrum_prev = 0.1))))

  res <- run_orphanhood(kenya_general, mac = 26.75, date_obs = 1999.64,
                        spectrum = list(art = 0, q5 = 0.11))
  expect_true(any(grepl("Spectrum HIV model", orphanhood_diagnostics(res$estimates, res$params))))
  expect_match(orphanhood_info_text(res$params), "Spectrum HIV model", fixed = TRUE)
  expect_false(grepl("orphanhood_standard.csv", orphanhood_info_text(res$params), fixed = TRUE))

  input <- list(parent = "maternal", method = "timaeus", standard_type = "spectrum",
                family = "UN_General", std_e0 = 55, spectrum_prev = 0.05, spectrum_art = 0.1,
                spectrum_q5 = 0.08, std_level = "q5", std_q5 = 0.2)
  v1 <- orphanhood_control_values(input, kenya_general)
  expect_null(v1$spectrum_prev)
  expect_equal(c(v1$std_e0, v1$spectrum_art, v1$spectrum_q5), c(55, 0.1, 0.08))
  expect_null(v1$family)
  expect_null(v1$std_q5)
  expect_equal(orphanhood_control_values(input, panama)$spectrum_prev, 0.05)
})

# IUSSP "AM_Orphanhood_OneCensus_Basic - Iraq_v2.xlsx": maternal and paternal
# orphanhood of male respondents, Iraq 1997, with the template's own
# standard (UN General, e0 = 60) and its 30q30 and time locations
iraq_both <- utils::read.csv(test_path("fixtures", "iussp_iraq_1997_orphanhood.csv"))
iraq_standard <- utils::read.csv(test_path("fixtures", "iussp_iraq_standard.csv"))
iraq_q30_30 <- function(res) {
  vapply(res$estimates$Age, function(a) {
    lx <- res$lx[res$lx$Age == a, ]
    1 - lx$lx[lx$age_mlt == 60] / lx$lx[lx$age_mlt == 30]
  }, numeric(1))
}

test_that("Iraq 1997 reproduces the IUSSP template for mothers and for fathers", {
  input <- iraq_both[, c("Age", "NotOrphanedMother", "NotOrphanedFather")]
  input$MACMother <- 28.2807464
  input$MACFather <- 33.5064507
  for (maternal in c(TRUE, FALSE)) {
    res <- run_orphanhood(input, maternal = maternal, standard = iraq_standard, date_obs = 1997.789)
    expect_equal(nrow(res$group_errors), 0)
    parent <- if (maternal) "mother" else "father"
    ref <- iraq_both[!is.na(iraq_both[[paste0("q30_30_", parent)]]), ]
    m <- match(ref$Age, res$estimates$Age)
    expect_false(anyNA(m))
    # The parent's own proportions and mean age at childbearing are used
    expect_lt(max(abs(iraq_q30_30(res)[m] - ref[[paste0("q30_30_", parent)]])), 2e-4, label = parent)
    dated <- !is.na(ref[[paste0("date_", parent)]])
    expect_lt(max(abs(res$estimates$ref_date[m][dated] - ref[[paste0("date_", parent)]][dated])), 1e-3, label = parent)
  }
  # Fathers have no 45-49 value: that age group is dropped for them only
  father <- run_orphanhood(input, maternal = FALSE, standard = iraq_standard, date_obs = 1997.789)
  expect_false(45 %in% father$estimates$Age)
  expect_true(45 %in% run_orphanhood(input, standard = iraq_standard, date_obs = 1997.789)$estimates$Age)
})

test_that("the Iraq sample holds both parents and gives each its own estimates", {
  sample <- read_extdata("orphanhood_sample.csv")
  expect_equal(orphanhood_parents_available(prepare_orphanhood_input(sample)), c("maternal", "paternal"))
  mother <- run_orphanhood(sample, maternal = TRUE, standard = iraq_standard)
  father <- run_orphanhood(sample, maternal = FALSE, standard = iraq_standard)
  expect_equal(nrow(mother$group_errors) + nrow(father$group_errors), 0)
  expect_lt(max(abs(iraq_q30_30(father) - iraq_both$q30_30_father[match(father$estimates$Age, iraq_both$Age)]), na.rm = TRUE), 0.003)
  expect_lt(max(abs(iraq_q30_30(mother) - iraq_both$q30_30_mother[match(mother$estimates$Age, iraq_both$Age)])), 0.002)
  # Mean age at childbearing of each parent, from the data
  input <- list(parent = "paternal", mac = 27)
  expect_null(orphanhood_control_values(input, sample)$mac)
  # Samples of mothers only offer only the mother
  for (file in c("orphanhood_sample_hiv.csv", "orphanhood_sample_two.csv", "orphanhood_sample_sa.csv")) {
    expect_equal(orphanhood_parents_available(prepare_orphanhood_input(read_extdata(file))), "maternal", label = file)
  }
  expect_error(run_orphanhood(read_extdata("orphanhood_sample_hiv.csv"), maternal = FALSE), "mother alive only")
})

test_that("census tabulations upload as they are: counts, labels, Total rows, older ages", {
  tab <- data.frame(
    district = "A", CensusDate = 1997.79,
    age_group = c("<5", paste0(seq(5, 85, 5), "-", seq(9, 89, 5)), "90+", "Total"),
    stringsAsFactors = FALSE
  )
  n <- nrow(tab)
  p_mother <- c(0.998, iraq_both$NotOrphanedMother, seq(0.4, 0.01, length.out = n - 11), 0.9)
  p_father <- c(0.99, iraq_both$NotOrphanedFather[1:8], 0.2, seq(0.15, 0, length.out = n - 11), 0.8)
  tab$mother_alive <- round(p_mother * 1e5)
  tab$mother_not_alive <- 1e5 - tab$mother_alive
  tab$prop_father_alive <- p_father
  prepared <- prepare_orphanhood_input(tab, maternal = TRUE)
  # 0-4 to 45-49 kept, 50+ and Total dropped
  expect_equal(prepared$Age, seq(0, 45, 5))
  expect_equal(prepared$NotOrphaned, round(p_mother[1:10] * 1e5) / 1e5)
  expect_true("Date" %in% names(prepared))
  expect_equal(prepare_orphanhood_input(tab, maternal = FALSE)$NotOrphaned, p_father[1:10])
  # A zero proportion at 85-89 does not stop the fathers: that age is not used
  expect_true(all(check_data_orphanhood(tab)$pass == "Pass"))
  for (maternal in c(TRUE, FALSE)) {
    res <- run_orphanhood(tab, maternal = maternal, mac = if (maternal) 28.28 else 33.5)
    expect_equal(nrow(res$group_errors), 0)
    expect_equal(res$params$date_obs %||% 1997.79, 1997.79)
  }
})

test_that("a file with one parent refuses the other, and groups without it are reported", {
  mothers <- iraq_both[, c("Age", "NotOrphanedMother")]
  expect_equal(orphanhood_parents_available(prepare_orphanhood_input(mothers)), "maternal")
  expect_error(run_orphanhood(mothers, maternal = FALSE, mac = 33, date_obs = 1997.8), "mother alive only")
  fathers <- iraq_both[, c("Age", "NotOrphanedFather")]
  expect_error(run_orphanhood(fathers, maternal = TRUE, mac = 28, date_obs = 1997.8), "father alive only")
  # A group without fathers' values is reported, the others are estimated
  both <- rbind(transform(iraq_both[, c("Age", "NotOrphanedMother", "NotOrphanedFather")], .id = 1L),
                transform(iraq_both[, c("Age", "NotOrphanedMother", "NotOrphanedFather")], NotOrphanedFather = NA, .id = 2L))
  res <- run_orphanhood(both, maternal = FALSE, mac = 33.5, date_obs = 1997.8)
  expect_equal(unique(res$estimates$.id), 1L)
  expect_equal(res$group_errors$.id, "2")
  expect_equal(res$group_errors$message, ORPHANHOOD_NO_PARENT_MESSAGE)
  # Validation checks each parent of a file with both
  bad <- transform(iraq_both[, c("Age", "NotOrphanedMother", "NotOrphanedFather")], NotOrphanedFather = NotOrphanedFather * 100)
  expect_true(any(check_data_orphanhood(bad)$pass == "Fail"))
  tr <- jsonlite::fromJSON(app_sys("extdata", "translation.json"))$translation
  msgs <- c(unname(ORPHANHOOD_PARENT_MESSAGES), ORPHANHOOD_NO_PARENT_MESSAGE)
  expect_equal(setdiff(msgs, tr$en), character(0))
})

test_that("the run reports progress for each group and gives the same estimates", {
  two <- rbind(transform(iraq, .id = 1L), transform(iraq, .id = 2L, NotOrphaned = NotOrphaned * 0.99))
  done <- integer(0)
  args <- list(two, family = "CD_West", fit = "levels", mac = 28.28, date_obs = 1997.79)
  res <- do.call(run_orphanhood, c(args, progress = function(d, total) done <<- c(done, d)))
  expect_equal(done, 1:2)
  expect_equal(res$estimates, do.call(run_orphanhood, args)$estimates)
})
