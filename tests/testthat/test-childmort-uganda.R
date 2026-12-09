# Child mortality on the Uganda tabulations (see helper-uganda.R)

uganda_sex <- c(female = "Female", male = "Male", both = "Both sexes")

test_that("Uganda 2024 census: the tabulation uploads as it is and gives the reference estimates", {
  dir <- uganda_path("CEBCS_2024_census")
  # As uploaded: age_group labels with Total rows, women, sex, CEB, CS, CD
  tab <- read_uploaded_file(file.path(dir, "0_UGA_2024_Census_CEBCS.xlsx"))
  # Grouped by district and sex, as chosen in the grouping dialog
  tab$.id <- as.integer(factor(paste(tab$district_code, tab$sex)))
  expect_true(all(check_data_childmort(tab)$pass == "Pass"))
  elapsed <- system.time(
    res <- run_childmort(tab, variant = "trussell", mlt_model = "North", date_obs = 2024.36)
  )[["elapsed"]]
  expect_equal(nrow(res$group_errors), 0)
  expect_equal(length(unique(res$estimates$.id)), 147 * 3)
  # All 441 groups in seconds, not minutes
  expect_lt(elapsed, 60)

  # q(x) and t: the reference estimates (CD North), every district and sex
  est <- res$estimates
  district <- tab$district_code[match(est$.id, tab$.id)]
  nqx <- utils::read.csv(file.path(dir, "2_UGA_2024_Census_CEBCS_nqx.csv"))
  m <- match(paste(district, uganda_sex[est$sex], est$x),
             paste(nqx$subLocID, nqx$Sex, nqx$age.child))
  expect_false(anyNA(m))
  expect_lt(max(abs(est$qx - nqx$qx[m])), 1e-10)
  expect_lt(max(abs(est$t_years - nqx$tx[m])), 1e-10)
  expect_lt(max(abs(est$date_t - nqx$Reference.Date[m])), 1e-4)

  # 1q0, 4q1 and 5q0 (per 1,000 in the reference file), women aged 20-49
  ind <- read_uploaded_file(file.path(dir, "3_UGA_2024_Census_CEBCS_5q0.xlsx"))
  names(ind)[grepl("^Years.Preceding", names(ind))] <- "age_group"
  cols <- c("Infant Mortality Rate (IMR)" = "q0", "Child mortality (4q1)" = "q1_4",
            "Under-five mortality rate" = "q0_5")
  ind_sex <- c(female = "Female", male = "Male", both = "Total")
  for (indicator in names(cols)) {
    z <- ind[ind$Indicator == indicator, ]
    k <- match(paste(district, ind_sex[est$sex], est$age_label),
               paste(z$subLocID, z$Sex, z$age_group))
    diff <- abs(est[[cols[[indicator]]]] - z$Estimates[k] / 1000)
    by_sex <- est$sex != "both" & !is.na(k)
    expect_gt(sum(by_sex), 147 * 2 * 6 - 1)
    expect_lt(max(diff[by_sex]), 1e-4, label = indicator)
    # Both sexes differ more (up to 7e-4): the reference combines the female
    # and male tables in some other way. Not the sex ratio at birth: 1.04 and
    # 1.05 give the same maximum differences
    expect_lt(max(diff[est$sex == "both" & !is.na(k)]), 1e-3, label = paste(indicator, "both"))
  }
})

test_that("Uganda IPUMS censuses: groups with more surviving than born children are refused", {
  dir <- uganda_path("CEBCS_IPUMS")
  # As uploaded: averages per woman P and survm, age labels, Year as a
  # decimal date, Sex as Both sexes / Female / Male
  ip <- read_uploaded_file(file.path(dir, "1_UGA_IPUMS_Census_CEBCS_export.xlsx"))
  ip$.id <- as.integer(factor(paste(ip$subLocID, ip$Series.Year, ip$Sex)))
  res <- run_childmort(ip, variant = "trussell", mlt_model = "North")
  nqx <- utils::read.csv(file.path(dir, "2_UGA_IPUMS_Census_CEBCS_nqx.csv"))
  group_of <- function(d) paste(d$subLocID, d$Series.Year, d$Sex)
  # survm and P come from different numbers of women: where survm > P,
  # the reference estimates are negative; the app refuses those groups instead
  refused <- unique(group_of(ip[ip$.id %in% as.integer(res$group_errors$.id), ]))
  negative <- unique(group_of(nqx[nqx$qx < 0, ]))
  expect_setequal(refused, negative)
  expect_true(all(res$group_errors$message ==
                    "Children surviving cannot exceed children ever born. Check that both refer to the same women"))
  # The other groups give the reference estimates
  est <- res$estimates
  g <- ip[match(est$.id, ip$.id), ]
  m <- match(paste(group_of(g), est$x), paste(group_of(nqx), nqx$age.child))
  expect_false(anyNA(m))
  expect_lt(max(abs(est$qx - nqx$qx[m])), 1e-10)
  expect_lt(max(abs(est$date_t - nqx$Reference.Date[m])), 1e-6)
})
