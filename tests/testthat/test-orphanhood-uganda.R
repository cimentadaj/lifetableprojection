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
