# Orphanhood on the Uganda tabulations (see helper-uganda.R)

test_that("Uganda censuses: both parents upload as they are and give the reference time locations", {
  dir <- uganda_path("orphanhood")
  census <- read_uploaded_file(file.path(dir, "UGA_2024_Census_Parental_Survival.xlsx"))
  ipums <- read_uploaded_file(file.path(dir, "UGA_IPUMS_Census_Parental_Survival.xlsx"))
  ref <- read_uploaded_file(file.path(dir, "orphanhood_one_lx_estimates_uganda.xlsx"))
  ref <- unique(ref[!is.na(ref$type), c("Year", "parent", "sex", "mac", "age", "proportion_alive", "time_location")])
  sexes <- c(b = "Both sexes", f = "Female", m = "Male")
  for (year in c(1991, 2002, 2014, 2024)) {
    src <- if (year == 2024) census else ipums[ipums$Year == year, ]
    for (parent in c("mother", "father")) {
      for (sx in names(sexes)) {
        label <- paste(year, parent, sx)
        r <- ref[ref$Year == year & ref$parent == parent & ref$sex == sx, ]
        d <- src[src$district_code == 0 & src$sex == sexes[[sx]], ]
        # The reference mean age at childbearing of that parent and census
        res <- run_orphanhood(d, maternal = parent == "mother", mac = r$mac[1])
        expect_equal(nrow(res$group_errors), 0, label = label)
        expect_setequal(res$estimates$Age, r$age)
        m <- match(res$estimates$Age, r$age)
        expect_lt(max(abs(res$estimates$ref_date - r$time_location[m])), 1e-8, label = label)
        used <- prepare_orphanhood_input(d, maternal = parent == "mother")
        expect_lt(max(abs(used$NotOrphaned[match(r$age, used$Age)] - r$proportion_alive)), 1e-12, label = label)
      }
    }
  }
})

test_that("Uganda censuses: every district, sex and census validates and runs for both parents", {
  dir <- uganda_path("orphanhood")
  census <- read_uploaded_file(file.path(dir, "UGA_2024_Census_Parental_Survival.xlsx"))
  census$.id <- as.integer(factor(paste(census$district_code, census$sex)))
  expect_true(all(check_data_orphanhood(census)$pass == "Pass"))
  for (maternal in c(TRUE, FALSE)) {
    res <- run_orphanhood(census, maternal = maternal, mac = if (maternal) 28.282 else 31.877)
    expect_equal(nrow(res$group_errors), 0)
    expect_equal(length(unique(res$estimates$.id)), length(unique(census$.id)))
  }
  ipums <- read_uploaded_file(file.path(dir, "UGA_IPUMS_Census_Parental_Survival.xlsx"))
  ipums$.id <- as.integer(factor(paste(ipums$district_code, ipums$Year, ipums$sex)))
  expect_true(all(check_data_orphanhood(ipums)$pass == "Pass"))
})

test_that("Uganda 2024: fathers match the reference with both fits; the reference used male tables for mothers", {
  dir <- uganda_path("orphanhood")
  census <- read_uploaded_file(file.path(dir, "UGA_2024_Census_Parental_Survival.xlsx"))
  ref <- read_uploaded_file(file.path(dir, "orphanhood_one_lx_estimates_uganda.xlsx"))
  ref <- ref[!is.na(ref$type) & ref$Year == 2024 & ref$district_code == 0 & ref$sex == "b", ]
  d <- census[census$district_code == 0 & census$sex == "Both sexes", ]
  q45 <- function(x) {
    vapply(split(x, x$age), function(t) 1 - t$lx_interp[t$age_mlt == 60] / t$lx_interp[t$age_mlt == 15], numeric(1))
  }
  for (family in ORPHANHOOD_FAMILIES) {
    for (fit in c("brass", "levels")) {
      r <- ref[ref$type == family & ref$brass_logit == (fit == "brass"), ]
      fathers <- r[r$parent == "father", ]
      res <- run_orphanhood(d, maternal = FALSE, mac = fathers$mac[1], date_obs = 2024.36,
                            family = family, std_e0 = fathers$e0[1], fit = fit)
      expected <- q45(fathers)
      got <- res$estimates$q15_45[match(as.numeric(names(expected)), res$estimates$Age)]
      expect_lt(max(abs(got - expected)), 1e-8, label = paste("fathers", family, fit))
    }
  }
  # Mothers: the reference came from MortIndEst's built-in lookup, which takes
  # the male tables; the app uses the female ones
  mothers <- ref[ref$type == "CD_West" & !ref$brass_logit & ref$parent == "mother", ]
  used <- prepare_orphanhood_input(d, maternal = TRUE)
  builtin <- with_mortindest_deps(MortIndEst::orphanhood_one(
    prop_not_orphan = used$NotOrphaned, age = used$Age, maternal = TRUE, mac = mothers$mac[1],
    date = 2024.36, mlt_family = "CD_West", brass_logit = FALSE, verbose = FALSE
  ))$adult_mort_index
  expected <- q45(mothers)
  expect_lt(max(abs(builtin$q15_45[match(as.numeric(names(expected)), builtin$age)] - expected)), 1e-8)
  app <- run_orphanhood(d, maternal = TRUE, mac = mothers$mac[1], date_obs = 2024.36,
                        family = "CD_West", fit = "levels")
  expect_gt(max(abs(app$estimates$q15_45[match(as.numeric(names(expected)), app$estimates$Age)] - expected)), 0.01)
})
