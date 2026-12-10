# Uganda, IPUMS samples of the 1991, 2002 and 2014 censuses on common district
# boundaries: population by age and sex for 1991-2002 and 2002-2014, for the
# country and 146 districts. Not public: see helper-uganda.R.

uganda_intercensal <- function() {
  d <- utils::read.csv(uganda_path("intercensal", "UGA_IPUMS_Intercensal.csv"))
  d$.id <- paste(d$district_name, d$Period, d$Sex, sep = " | ")
  d
}

test_that("Uganda districts: the census file is accepted as received", {
  d <- uganda_intercensal()
  # Ages 0, 1, 5, 10, ...: 0 and 1-4 are added into 0-4
  expect_true(all(c(0, 1, 5) %in% d$Age))
  checks <- check_data_intercensal(d)
  expect_equal(length(unique(checks$.id)), 584)
  # Only three small areas are refused: no population at ages below 75
  failed <- checks[checks$pass == "Fail", ]
  expect_equal(length(unique(failed$.id)), 3)
  expect_true(all(failed$check == "check populations"))
})

test_that("Uganda districts: national and sparse districts run, as on five-year groups", {
  d <- uganda_intercensal()
  national <- unique(d$.id[d$district_code == 0])
  # Districts whose oldest ages are empty in one census
  sparse <- c("Kalangala | 2002-2014 | male", "Nakaseke | 1991-2002 | female")
  res <- run_intercensal(d[d$.id %in% c(national, sparse), ], method = "match", family = "CD_West")
  expect_equal(nrow(res$group_errors), 0)
  expect_setequal(unique(res$summary$.id), c(national, sparse))
  pooled <- res$notes[grepl("were added into one open age group", res$notes$note), ]
  expect_setequal(pooled$.id, sparse)
  # The national groups equal a run on the same data in five-year groups
  five <- d[d$.id %in% national, ]
  five$Age[five$Age == 1] <- 0
  five <- stats::aggregate(cbind(Pop1, Pop2) ~ .id + Age + Date1 + Date2 + Sex, five, sum)
  ref <- run_intercensal(five, method = "match", family = "CD_West")
  got <- res$summary[res$summary$.id %in% national, ]
  expect_equal(got$median_e0[order(got$.id)], ref$summary$median_e0[order(ref$summary$.id)])
  expect_equal(got$q15_45[order(got$.id)], ref$summary$q15_45[order(ref$summary$.id)])
})
