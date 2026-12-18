# The app hands odap_opag() an nLx built from WPP data it loads once, instead
# of letting odap_opag() reload the WPP data on every run. The results must be
# the same as odap_opag() building the nLx itself.

skip_on_cran()
skip_if_not_installed("wpp2024")

odap_pop <- function(five_year = FALSE) {
  d <- utils::read.csv(system.file("extdata", "odap_sample.csv", package = "lifetableprojection"))
  d <- d[, c("Age", "pop")]
  if (five_year) {
    d$Age <- pmin(floor(d$Age / 5) * 5, 100)
    d <- stats::aggregate(pop ~ Age, data = d, FUN = sum)
  }
  d
}

run_odap <- function(data, nLx, sex, year = 2020) {
  suppressWarnings(suppressMessages(ODAPbackend::odap_opag(
    data_in = data, Age_fit = c(60, 70), AgeInt_fit = c(10, 10), Redistribute_from = 80,
    OAnew = 100, method = "mono", nLx = nLx, name = "Argentina",
    country_code = 32, year = year, sex = sex
  )))
}

test_that("The cached nLx gives the same redistribution as odap_opag() on its own", {
  for (case in list(list(five = FALSE, sex = "M"), list(five = TRUE, sex = "F"))) {
    data <- odap_pop(case$five)
    own <- run_odap(data, NULL, case$sex)
    cached <- run_odap(data, odap_wpp_nlx("Argentina", 32, 2020, case$sex), case$sex)
    expect_identical(cached$data_out, own$data_out)
  }
})

test_that("The WPP data are loaded once and each nLx is kept", {
  odap_wpp_nlx("Argentina", 32, 2020, "M")
  took <- system.time(odap_wpp_nlx("Argentina", 32, 2015, "F"))[["elapsed"]]
  expect_lt(took, 5)
  took_again <- system.time(odap_wpp_nlx("Argentina", 32, 2015, "F"))[["elapsed"]]
  expect_lt(took_again, 0.1)
})

test_that("Data with their own nLx, or a missing country, keep the old path", {
  expect_null(odap_nlx_for(data.frame(Age = 0:1, pop = 1:2, nLx = 1:2), "Argentina", 32, 2020, "M"))
  expect_null(odap_nlx_for(data.frame(Age = 0:1, pop = 1:2), NULL, NULL, 2020, "M"))
  expect_s3_class(odap_nlx_for(data.frame(Age = 0:1, pop = 1:2), "Argentina", 32, 2020, "M"), "data.frame")
})
