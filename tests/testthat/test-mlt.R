# Model life tables (T8): MATCH and COMBIN on MortCast's single-age tables,
# through the MortPak implementation in R/vendor_mortpak_mlt.R. The last
# tests compare them with MortPak's own MATCH and COMBIN output (T10).

mlt_level_near <- function(family, sex, e0) {
  lk <- as.data.frame(MortCast::MLT1Ylookup)
  d <- lk[lk$type == family & lk$sex == if (identical(sex, "female")) 2 else 1, ]
  d <- d[d$e0 == d$e0[which.min(abs(d$e0 - e0))], ]
  d[order(d$age), ]
}

test_that("MATCH on a tabulated level's own 5q0 returns that level (family and sex mapping)", {
  for (family in c("CD_West", "UN_South_Asian")) {
    for (sex in c("female", "male")) {
      level <- mlt_level_near(family, sex, 60)
      q5 <- 1 - level$lx[level$age == 5] / 1e5
      res <- mlt_table(family, sex, "match", "5q0", q5)
      expect_lt(max(abs(res$single$nMx[1:101] - level$mx[1:101])), 1e-12, label = paste(family, sex))
    }
  }
  # Female and male tables differ
  f <- mlt_table("CD_West", "female", "match", "e0", 60)
  m <- mlt_table("CD_West", "male", "match", "e0", 60)
  expect_false(isTRUE(all.equal(f$achieved[["45q15"]], m$achieved[["45q15"]])))
})

test_that("MATCH reaches the value asked for, on every indicator", {
  for (indicator in names(MLT_INDICATORS)) {
    rng <- mlt_range("UN_General", "male", indicator)
    value <- rng[1] + 0.4 * diff(rng)
    res <- mlt_table("UN_General", "male", "match", indicator, value)
    expect_lte(abs(res$achieved[[indicator]] - value), MLT_MATCH_TOLERANCE[[indicator]], label = indicator)
  }
})

test_that("matching on e0, or on that table's 5q0 or 45q15, gives the same table", {
  a <- mlt_table("CD_West", "female", "match", "e0", 63.4)
  b <- mlt_table("CD_West", "female", "match", "5q0", a$achieved[["5q0"]])
  c <- mlt_table("CD_West", "female", "match", "45q15", a$achieved[["45q15"]])
  expect_lt(abs(b$achieved[["e0"]] - a$achieved[["e0"]]), 1e-6)
  expect_lt(abs(c$achieved[["e0"]] - a$achieved[["e0"]]), 1e-6)
})

test_that("COMBIN fed the child and adult values of a MATCH table rebuilds it", {
  for (family in c("CD_West", "UN_General")) {
    m <- mlt_table(family, "male", "match", "e0", 58)
    cb <- mlt_table(family, "male", "combin", q1 = m$achieved[["1q0"]], q5 = m$achieved[["5q0"]],
                    adult_indicator = "45q15", adult_value = m$achieved[["45q15"]])
    expect_lt(abs(cb$achieved[["e0"]] - m$achieved[["e0"]]), 0.05, label = family)
    expect_lt(max(abs(cb$single$lx - m$single$lx)) / 1e5, 0.001, label = family)
  }
})

test_that("COMBIN works with 1q0, 5q0 or both, and keeps the values given", {
  run <- function(...) mlt_table("UN_Latin_American", "female", "combin", adult_indicator = "35q15",
                                 adult_value = 0.12, ...)
  q1_only <- run(q1 = 0.05)
  q5_only <- run(q5 = 0.08)
  both <- run(q1 = 0.05, q5 = 0.08)
  expect_lt(abs(q1_only$achieved[["1q0"]] - 0.05), 1e-9)
  expect_lt(abs(q5_only$achieved[["5q0"]] - 0.08), 1e-9)
  expect_lt(abs(both$achieved[["1q0"]] - 0.05), 1e-9)
  expect_lt(abs(both$achieved[["5q0"]] - 0.08), 1e-9)
  for (res in list(q1_only, q5_only, both)) {
    expect_lt(abs(res$achieved[["35q15"]] - 0.12), 1e-8)
  }
})

test_that("single-age and abridged tables agree", {
  res <- mlt_table("CD_South", "female", "match", "5q0", 0.12)
  expect_equal(res$single$Age, 0:110)
  expect_equal(res$abridged$Age, c(0, 1, seq(5, 110, 5)))
  for (age in c(0, 1, 5, 15, 50, 60)) {
    expect_equal(res$abridged$lx[res$abridged$Age == age], res$single$lx[res$single$Age == age])
  }
  expect_equal(res$abridged$ex[1], res$single$ex[1])
  expect_equal(mlt_indicators(res$abridged), mlt_indicators(res$single))
  # The open age group can be changed
  expect_equal(max(mlt_table("CD_South", "female", "match", "5q0", 0.12, open_age = 100)$single$Age), 100)
})

test_that("values outside a family's range, both sexes and inconsistent inputs are refused", {
  expect_error(mlt_table("CD_West", "female", "match", "e0", 15), "outside the range of this model life table family")
  expect_error(mlt_table("CD_West", "female", "match", "e0", 120), "19.9 to 114.8")
  expect_error(mlt_table("CD_West", "female", "match", "5q0", 0.9), "outside the range")
  expect_error(mlt_table("CD_West", "both", "match", "e0", 60), "'female' or 'male'")
  expect_error(mlt_table("CD_West", "female", "match", "e0", NA), "is required")
  expect_error(mlt_table("Brass", "female", "match", "e0", 60), "Model family")
  expect_error(mlt_table("CD_West", "female", "match", "4q1", 0.1), "indicator should be")
  expect_error(mlt_table("CD_West", "female", "combin", adult_value = 0.2), "Give 1q0, 5q0 or both")
  expect_error(mlt_table("CD_West", "female", "combin", q1 = 0.08, q5 = 0.05, adult_value = 0.2), "lower than 5q0")
  expect_error(mlt_table("CD_West", "female", "combin", q1 = 0.05, adult_indicator = "e0", adult_value = 60), "45q15 or 35q15")
  expect_error(mlt_table("CD_West", "female", "combin", q1 = 0.05, adult_value = 0.95), "outside the range")
  # The range check reads every level; ranges are cached per family and sex
  expect_equal(round(mlt_range("CD_West", "female", "e0"), 1), c(19.9, 114.8))
})

test_that("an invalid life table is refused", {
  lt <- mlt_table("CD_West", "female", "match", "e0", 60)$single
  bad <- lt
  bad$nqx[10] <- -0.1
  expect_error(mlt_check_table(bad), "probabilities of dying outside 0-1")
  bad <- lt
  bad$lx[20] <- bad$lx[19] + 10
  expect_error(mlt_check_table(bad), "outside 0-1")
  expect_silent(mlt_check_table(lt))
})

test_that("run_mlt builds each row, reports the failing ones and names blank rows", {
  req <- data.frame(
    Name = c("A", "", "C", NA, "A"),
    Sex = c("female", "male", "female", NA, "male"),
    value = c(60, 55, 150, NA, 65),
    stringsAsFactors = FALSE
  )
  res <- run_mlt(req)
  # The empty fourth row is skipped; names are made unique
  expect_equal(res$summary$Name, c("A", "Table 2", "A 1"))
  expect_equal(res$failed$Name, "C")
  expect_match(res$failed$message, "^e0 = 150 is outside the range")
  expect_equal(nrow(res$single), 3 * 111)
  expect_equal(nrow(res$abridged), 3 * 24)
  expect_equal(res$summary$e0, c(60, 55, 65), tolerance = 0.002)
  expect_equal(res$summary$asked[1], "e0 = 60")
  expect_error(run_mlt(data.frame(Name = NA, Sex = NA, value = NA)), "Add at least one life table")
  # Sex must be known
  bad_sex <- run_mlt(data.frame(Name = "x", Sex = NA, value = 60))
  expect_null(bad_sex$summary)
  expect_equal(bad_sex$failed$message, "Sex must be Female or Male")
  # COMBIN with one child value missing
  cb <- run_mlt(data.frame(Name = "c", Sex = "male", q1 = 0.05, q5 = NA, adult = 0.2),
                method = "combin", family = "UN_General")
  expect_equal(cb$summary$asked, "1q0 = 0.05, 5q0 = -, 45q15 = 0.2")
  expect_lt(abs(cb$summary$q1 - 0.05), 1e-4)
  expect_equal(cb$params$adult_indicator, "45q15")
  expect_null(cb$params$indicator)
})

test_that("the input table is read back whatever the language and headers", {
  shown <- data.frame(Nom = c("a", "b", "c"), Sexe = c("Femme", "Homme", "?"), `5q0` = c("0.1", "x", NA),
                      check.names = FALSE, stringsAsFactors = FALSE)
  req <- mlt_requests_from_table(shown, "match", c(female = "Femme", male = "Homme"))
  expect_equal(names(req), c("Name", "Sex", "value"))
  expect_equal(req$Sex, c("female", "male", NA))
  expect_equal(req$value, c(0.1, NA, NA))
  expect_equal(mlt_sex_from_input(c("F", "male", "Mujer", "Hombre"), c(female = "Mujer", male = "Hombre")),
               c("female", "male", "female", "male"))
  # COMBIN tables have three value columns; a short table is padded
  short <- mlt_requests_from_table(data.frame(a = "x", b = "f", c = 0.05), "combin")
  expect_equal(names(short), c("Name", "Sex", "q1", "q5", "adult"))
  expect_true(is.na(short$adult))
})

test_that("the starting table keeps names and sexes when the indicator changes", {
  start <- mlt_default_requests("match")
  expect_equal(start$value, c(60, 60))
  edited <- transform(start, Name = c("Uganda F", "Uganda M"), value = c(63, 58))
  q5 <- mlt_default_requests("match", "5q0", previous = edited)
  expect_equal(q5$Name, c("Uganda F", "Uganda M"))
  expect_equal(q5$value, c(0.08, 0.08))
  cb <- mlt_default_requests("combin", adult_indicator = "35q15", previous = edited)
  expect_equal(names(cb), c("Name", "Sex", "q1", "q5", "adult"))
  expect_equal(cb$adult, c(0.12, 0.12))
})

test_that("plot, settings and info text describe the run", {
  res <- run_mlt(data.frame(Name = c("a", "b"), Sex = c("female", "male"), value = c(0.05, 0.08)),
                 indicator = "5q0", family = "UN_South_Asian", open_age = 100)
  for (measure in names(MLT_PLOT_MEASURES)) {
    p <- mlt_plot(res$single, measure)
    expect_s3_class(p, "ggplot")
    expect_equal(max(p$data$Age), 99)
  }
  items <- mlt_settings_items(res$params)
  expect_equal(items$value, c("One indicator (MATCH)", "UN South Asian", "Under-five mortality, 5q0", "100+"))
  txt <- mlt_info_text(res$params, 2)
  expect_match(txt, "Model life table family: UN South Asian", fixed = TRUE)
  expect_match(txt, "Number of life tables: 2", fixed = TRUE)
  expect_match(txt, "sarahertog/MortpakAbacusLegacyMLT", fixed = TRUE)
})

test_that("module is registered and its UI builds", {
  i18n <- usei18n_local()
  mods <- get_app_modules(i18n)
  expect_true("mlt" %in% names(mods))
  expect_identical(mods$mlt$server_fun, mlt_module_server)
  html <- as.character(mlt_module_ui(i18n))
  for (id in c("mlt_module_page", "mlt-mlt_input_table", "mlt-mlt_plot", "mlt-mlt_summary_table",
               "mlt-mlt_life_table", "mlt-results_container")) {
    expect_match(html, id, fixed = TRUE)
  }
  # No file upload in this module
  expect_false(grepl("mlt-file1", html, fixed = TRUE))
})

test_that("every string the module shows has French and Spanish", {
  tr <- jsonlite::fromJSON(app_sys("extdata", "translation.json"))$translation
  src <- testthat::test_path("..", "..", "R", "mod_mlt.R")
  skip_if_not(file.exists(src), "package sources not available")
  code <- paste(readLines(src, warn = FALSE), collapse = "\n")
  literals <- regmatches(code, gregexpr('i18n\\$t\\("((?:[^"\\\\]|\\\\.)*)"\\)', code, perl = TRUE))[[1]]
  literals <- sub('^i18n\\$t\\("', "", sub('"\\)$', "", literals))
  literals <- gsub("\\\\u2190", "←", literals)
  items <- rbind(
    mlt_settings_items(list(method = "match", family = "CD_West", indicator = "e0", open_age = 110)),
    mlt_settings_items(list(method = "combin", family = "UN_General", adult_indicator = "45q15", open_age = 110))
  )
  wanted <- unique(c(literals, unname(MLT_METHODS), unname(MLT_INDICATORS), unname(MLT_PLOT_MEASURES),
                     unname(MLT_SEX_LABELS), unname(MLT_FAMILY_LABELS), items$label,
                     items$value[items$translate_value]))
  expect_equal(setdiff(wanted, tr$en), character(0))
  hits <- tr[tr$en %in% wanted, ]
  expect_true(all(nzchar(hits$fr) & nzchar(hits$es)))
  # Run-time messages, through their templates
  messages <- c(
    run_mlt(data.frame(Name = "x", Sex = "female", value = 150))$failed$message,
    run_mlt(data.frame(Name = "x", Sex = "female", value = NA_real_))$failed$message,
    "Sex must be Female or Male", "Add at least one life table to the table", "Give 1q0, 5q0 or both",
    "1q0 must be lower than 5q0", "The adult mortality indicator should be 45q15 or 35q15",
    "The values given do not fit together: they give a life table with probabilities of dying outside 0-1. Check that the child and adult mortality values are consistent",
    "A value of e0 is required"
  )
  messages <- unique(stats::na.omit(messages))
  for (lang in c("fr", "es")) {
    i18n <- usei18n_local()
    i18n$set_translation_language(lang)
    translated <- suppressWarnings(translate_messages(messages, i18n, MLT_MESSAGE_TEMPLATES))
    expect_equal(messages[translated == messages], character(0), label = lang)
  }
})

test_that("successful results never partially match an `error` element", {
  res <- run_mlt(data.frame(Name = "a", Sex = "female", value = 60))
  expect_null(res$error)
  expect_null(res[["error", exact = FALSE]])
})

test_that("the info tab labels follow the language", {
  src <- testthat::test_path("..", "..", "R", "mod_mlt.R")
  skip_if_not(file.exists(src), "package sources not available")
  code <- paste(readLines(src, warn = FALSE), collapse = "\n")
  expect_match(code, "output$info_tab_upload_label <- shiny::renderUI", fixed = TRUE)
  expect_match(code, "output$info_tab_docs_label <- shiny::renderUI", fixed = TRUE)
})

test_that("low mortality is reached too, for MATCH and COMBIN", {
  cases <- list(c("e0", 80), c("e0", 85), c("5q0", 0.004), c("1q0", 0.003), c("45q15", 0.05), c("35q15", 0.02))
  for (family in c("CD_West", "UN_Far_Eastern")) {
    for (sex in c("female", "male")) {
      for (case in cases) {
        value <- as.numeric(case[2])
        res <- expect_silent(mlt_table(family, sex, "match", case[1], value))
        expect_lte(abs(res$achieved[[case[1]]] - value), MLT_MATCH_TOLERANCE[[case[1]]],
                   label = paste(family, sex, case[1]))
      }
      cb <- mlt_table(family, sex, "combin", q1 = 0.003, q5 = 0.004, adult_indicator = "45q15", adult_value = 0.05)
      expect_lt(abs(cb$achieved[["45q15"]] - 0.05), 1e-8, label = paste(family, sex, "COMBIN"))
      expect_gt(cb$achieved[["e0"]], 78)
    }
  }
})

test_that("the open age group does not change the indicators", {
  base <- mlt_table("CD_West", "female", "match", "e0", 70)
  for (open_age in c(85, 100, 130)) {
    res <- mlt_table("CD_West", "female", "match", "e0", 70, open_age = open_age)
    expect_equal(max(res$single$Age), open_age)
    expect_equal(max(res$abridged$Age), open_age)
    expect_equal(res$achieved, base$achieved, tolerance = 1e-6)
    cb <- mlt_table("CD_West", "female", "combin", q1 = 0.03, q5 = 0.04, adult_value = 0.15, open_age = open_age)
    expect_equal(max(cb$abridged$Age), open_age)
  }
})

test_that("pasted numbers with a decimal comma are read", {
  expect_equal(mlt_parse_number(c("0,05", "0.05", " 63,4 ", "1,234,5", "x", NA, 60)),
               c(0.05, 0.05, 63.4, NA, NA, NA, 60))
  req <- mlt_requests_from_table(data.frame(n = "a", s = "Female", v = "0,08"), "match")
  expect_equal(req$value, 0.08)
})

# Upload of a file of life tables to build (mlt_requests_from_upload)

mlt_upload_example <- data.frame(
  LocID = 800,
  district_code = rep(c(0, 101), each = 4),
  district_name = rep(c("Uganda", "Kalangala"), each = 4),
  Sex = rep(c("Female", "Male"), 4),
  Year = rep(c(2000, 2000, 2010, 2010), 2),
  e0 = c(48.1, 45.2, 58.3, 54.9, 50.2, 47.0, 60.1, 56.4),
  q5 = c(0.15, 0.17, 0.09, 0.10, 0.14, 0.16, 0.08, 0.09),
  q1560 = c(0.45, 0.52, 0.33, 0.40, 0.42, 0.50, 0.31, 0.38),
  stringsAsFactors = FALSE
)

test_that("an uploaded file gives one life table per row, named by its other columns", {
  expect_equal(mlt_upload_columns(mlt_upload_example), c(e0 = "e0", `5q0` = "q5", `45q15` = "q1560"))
  up <- mlt_requests_from_upload(mlt_upload_example, "match", "e0")
  # LocID holds one value and district_code repeats district_name: left out
  expect_equal(up$name_columns, c("district_name", "Year"))
  expect_equal(up$value_columns, c(e0 = "e0"))
  # Both sexes share each name, so the sex is added to it
  expect_equal(up$requests$Name[1:2], c("Uganda - 2000 - Female", "Uganda - 2000 - Male"))
  expect_equal(up$requests$Sex, rep(c("female", "male"), 4))
  expect_equal(up$requests$value, mlt_upload_example$e0)
  res <- run_mlt(up$requests, "match", "CD_West", "e0")
  expect_equal(nrow(res$failed), 0)
  expect_equal(nrow(res$summary), 8)
  expect_lt(max(abs(res$summary$e0 - mlt_upload_example$e0)), 1e-6)
  # The same values typed in the table give the same tables
  typed <- run_mlt(data.frame(Name = up$requests$Name, Sex = up$requests$Sex, value = up$requests$value),
                   "match", "CD_West", "e0")
  expect_equal(typed$summary, res$summary)
})

test_that("an uploaded file feeds COMBIN, and other indicators of MATCH", {
  q5 <- mlt_requests_from_upload(mlt_upload_example, "match", "5q0")
  expect_equal(q5$requests$value, mlt_upload_example$q5)
  combin <- mlt_requests_from_upload(mlt_upload_example, "combin", adult_indicator = "45q15")
  expect_equal(combin$value_columns, c(`5q0` = "q5", `45q15` = "q1560"))
  expect_true(all(is.na(combin$requests$q1)))
  res <- run_mlt(combin$requests, "combin", "CD_West", adult_indicator = "45q15")
  expect_equal(nrow(res$failed), 0)
  expect_lt(max(abs(res$summary$q5 - mlt_upload_example$q5)), 0.005)
  expect_lt(max(abs(res$summary$q45_15 - mlt_upload_example$q1560)), 0.005)
})

test_that("an uploaded file says what is missing", {
  expect_error(mlt_requests_from_upload(mlt_upload_example, "match", "35q15"),
               "Your file has no 35q15 column (for example 35q15, x35q15)", fixed = TRUE)
  expect_error(mlt_requests_from_upload(mlt_upload_example[, c("district_name", "Sex", "e0")], "combin"),
               "no 45q15 column")
  expect_error(mlt_requests_from_upload(mlt_upload_example[, -4], "match", "e0"), "needs a Sex column")
  # No limit on the rows: a file of 2,500 tables is read whole
  big <- mlt_upload_example[rep(seq_len(nrow(mlt_upload_example)), length.out = 2500), ]
  expect_equal(nrow(mlt_requests_from_upload(big, "match", "e0")$requests), 2500)
  # Both sexes together cannot be built: those rows are reported, the others built
  total <- transform(mlt_upload_example, Sex = ifelse(seq_along(Sex) == 1, "Total", Sex))
  res <- run_mlt(mlt_requests_from_upload(total, "match", "e0")$requests, "match", "CD_West", "e0")
  expect_equal(nrow(res$failed), 1)
  expect_equal(res$failed$message, "Sex must be Female or Male")
  # UN sex codes, an Excel file, and the 1q0 name a CSV gives
  coded <- transform(mlt_upload_example, Sex = ifelse(Sex == "Male", 1, 2))
  expect_equal(mlt_requests_from_upload(coded, "match", "e0")$requests$Sex, rep(c("female", "male"), 4))
  xlsx <- write_test_xlsx(mlt_upload_example, tempfile(fileext = ".xlsx"))
  expect_equal(mlt_requests_from_upload(read_uploaded_file(xlsx), "match", "e0")$requests,
               mlt_requests_from_upload(mlt_upload_example, "match", "e0")$requests)
  expect_equal(names(mlt_upload_columns(data.frame(X1q0 = 0.05, Sex = "Male"))), "1q0")
  tr <- jsonlite::fromJSON(app_sys("extdata", "translation.json"))$translation
  expect_equal(setdiff(c(MLT_MESSAGE_TEMPLATES, "Your file needs a Sex column (Female or Male)"), tr$en), character(0))
})

test_that("Uganda districts: the e0, 5q0 and 45q15 files build MATCH and COMBIN tables", {
  dir <- uganda_path("MLT")
  e0 <- read_uploaded_file(file.path(dir, "UGA_districts_e0.xlsx"))
  q5 <- read_uploaded_file(file.path(dir, "UGA_district_q0_5.xlsx"))
  q45 <- read_uploaded_file(file.path(dir, "UGA_district_q1560.xlsx"))
  # The whole file is read: one table per row, named by district and year
  whole <- mlt_requests_from_upload(e0, "match", "e0")
  expect_equal(nrow(whole$requests), 15288)
  expect_equal(whole$name_columns, c("district_name", "Year"))
  expect_false(anyDuplicated(whole$requests$Name) > 0)
  national <- mlt_requests_from_upload(e0[e0$district_code == 0, ], "match", "e0")
  expect_equal(national$name_columns, "Year")
  res <- run_mlt(national$requests, "match", "CD_North", "e0")
  expect_equal(nrow(res$failed), 0)
  expect_lt(max(abs(res$summary$e0 - national$requests$value)), 1e-6)
  # 5q0 by sex; the Total rows (both sexes) are reported as not built
  child <- mlt_requests_from_upload(q5[q5$district_code == 0, ], "match", "5q0")
  res5 <- run_mlt(child$requests, "match", "CD_North", "5q0")
  expect_equal(nrow(res5$failed), sum(q5$district_code == 0 & q5$Sex == "Total"))
  expect_lt(max(abs(res5$summary$q5 - child$requests$value[!is.na(child$requests$Sex)])), 1e-8)
  # COMBIN on the two files merged by district, sex and year
  both <- merge(q5[q5$district_code %in% c(0, 101) & q5$Sex != "Total", c("district_name", "Sex", "Year", "q5")],
                q45[, c("district_name", "Sex", "Year", "q1560")], by = c("district_name", "Sex", "Year"))
  combin <- mlt_requests_from_upload(both, "combin", adult_indicator = "45q15")
  resc <- run_mlt(combin$requests, "combin", "CD_North", adult_indicator = "45q15")
  expect_gt(nrow(resc$summary), 100)
  built <- match(resc$summary$Name, combin$requests$Name)
  expect_lt(max(abs(resc$summary$q5 - combin$requests$q5[built])), 1e-8)
  expect_lt(max(abs(resc$summary$q45_15 - combin$requests$adult[built])), 1e-8)
})

test_that("many tables that could not be built are listed once per reason", {
  en <- usei18n_local()
  few <- data.frame(Name = c("A", "B"), message = "Sex must be Female or Male")
  expect_equal(mlt_failed_lines(few, en), c("A: Sex must be Female or Male", "B: Sex must be Female or Male"))
  many <- data.frame(Name = paste("Area", 1:40), message = rep(c("Sex must be Female or Male", "A value of e0 is required"), c(38, 2)))
  lines <- mlt_failed_lines(many, en)
  expect_equal(lines, c("Sex must be Female or Male (38 tables, e.g. Area 1; Area 2; Area 3)",
                        "A value of e0 is required (Area 39; Area 40)"))
  # Values outside the range: one line per indicator and range, not per value
  out <- data.frame(Name = paste("D", 1:12),
                    message = sprintf("45q15 = %.4f is outside the range of this model life table family for this sex (0.0000 to %s)",
                                      0.80 + (1:12) / 100, rep(c("0.7105", "0.6832"), c(9, 3))))
  expect_equal(mlt_failed_lines(out, en), c(
    "45q15 is outside the range of this model life table family for this sex (0.0000 to 0.7105) (9 tables, e.g. D 1; D 2; D 3)",
    "45q15 is outside the range of this model life table family for this sex (0.0000 to 0.6832) (D 10; D 11; D 12)"
  ))
  fr <- usei18n_local(); fr$set_translation_language("fr")
  expect_match(mlt_failed_lines(out, fr)[1], "^45q15 sort de la plage de cette famille de tables types pour ce sexe \\(0.0000 à 0.7105\\)")
})

test_that("MATCH hits the value on every family, sex and indicator, across the range", {
  for (family in MLT_FAMILIES) {
    for (sex in c("f", "m")) {
      for (indicator in names(MLT_INDICATORS)) {
        rng <- mlt_range(family, if (sex == "f") "female" else "male", indicator)
        lvls <- mlt_match_levels(family, sex, indicator)$lvls
        # Both ends of the range, inside it, on a model life table's level and
        # halfway between two levels
        values <- c(rng, rng[1] + diff(rng) * c(0.001, 0.37, 0.999), lvls[5], mean(lvls[10:11]))
        for (open_age in c(85, 130)) {
          for (value in values) {
            label <- paste(family, sex, indicator, value, open_age)
            solved <- mlt_match_solve(type = family, Sex = sex, indicator = indicator, value = value, OAnew = open_age)
            expect_lte(abs(mlt_indicators(solved$table)[[indicator]] - value),
                       MLT_MATCH_TOLERANCE[[indicator]], label = label)
            expect_true(solved$weight >= 0 && solved$weight <= 1, label = label)
            expect_equal(max(solved$table$Age), open_age, label = label)
          }
        }
      }
    }
  }
})

test_that("the vendored MATCH builds the same table when given the solved level", {
  # COMBIN calls the vendored MATCH for the adult ages, with this value
  for (family in c("CD_North", "UN_General")) {
    for (sex in c("f", "m")) {
      for (indicator in c("45q15", "35q15", "5q0")) {
        rng <- mlt_range(family, if (sex == "f") "female" else "male", indicator)
        value <- rng[1] + 0.37 * diff(rng)
        vendor_value <- mlt_match_vendor_value(family, indicator, value, sex)
        expect_false(isTRUE(all.equal(vendor_value, value)))
        vendored <- lt_model_cdun_match_single(type = family, Sex = sex, indicator = indicator,
                                               value = vendor_value, OAnew = 130)
        ours <- mlt_match_single(type = family, Sex = sex, indicator = indicator, value = value, OAnew = 130)
        expect_lt(abs(mlt_indicators(vendored)[[indicator]] - value), 1e-8, label = paste(family, sex, indicator))
        expect_lt(max(abs(vendored$lx - ours$lx)), 1e-6, label = paste(family, sex, indicator))
      }
    }
  }
})

test_that("COMBIN keeps its graduated pattern and changes only ages 1-4 and 15-79", {
  for (family in c("CD_North", "UN_General")) {
    sex <- if (identical(family, "CD_North")) "m" else "f"
    raw <- as.data.frame(lt_model_cdun_combin_single(
      type = family, Sex = sex, q1 = 0.06, q5 = 0.09, indicator_adult = "45q15",
      value_adult = mlt_match_vendor_value(family, "45q15", 0.3, sex), OAnew = 110
    ))
    cal <- mlt_combin_calibrate(raw, family, sex, 0.06, 0.09, "45q15", 0.3)
    ratio <- cal$nMx / raw$nMx
    changed <- raw$Age %in% c(1:4, 15:79)
    expect_equal(ratio[!changed], rep(1, sum(!changed)), tolerance = 1e-12, label = family)
    expect_lt(max(abs(ratio[changed] - 1)), 0.02, label = family)
    # One factor per age group: the shape within each group is the graduated one
    groups <- split(ratio[changed], c(rep(1, 4), rep(2:14, each = 5)))
    expect_true(all(vapply(groups, function(g) diff(range(g)) < 1e-12, logical(1))), label = family)
    expect_lt(abs(mlt_indicators(cal)[["45q15"]] - 0.3), 1e-9)
    expect_lt(abs(mlt_indicators(cal)[["5q0"]] - 0.09), 1e-12)
  }
})

test_that("MATCH and COMBIN agree with MortPak's own output", {
  # MortPak MATCH and COMBIN output for WPP 2024 life tables of 2015: MATCH on
  # male e0 and on female 45q15 (Coale-Demeny West), COMBIN for a high and a
  # low mortality country. MortPak works with abridged tables of its own; the
  # app builds single-age tables from MortCast's, so the matched values are
  # the same and the rest of the table differs a little.
  ref <- utils::read.csv(testthat::test_path("fixtures", "mortpak_mlt_reference.csv"), check.names = FALSE)
  ages <- c(0, 1, seq(5, 80, 5))
  for (i in seq_len(nrow(ref))) {
    r <- ref[i, ]
    label <- paste(r$case, r$method, r$sex)
    res <- if (r$method == "match") {
      mlt_table(r$family, r$sex, "match", r$indicator, r$value)
    } else {
      mlt_table(r$family, r$sex, "combin", q1 = r$in_1q0, q5 = r$in_5q0,
                adult_indicator = "45q15", adult_value = r$in_45q15)
    }
    q <- unname(unlist(r[paste0("qx_", ages)]))
    e <- unname(unlist(r[paste0("ex_", ages)]))
    l <- cumprod(c(1, 1 - q))
    mortpak <- c(e0 = e[1], `1q0` = q[1], `5q0` = 1 - l[3], `45q15` = 1 - l[ages == 60] / l[ages == 15])
    got <- res$achieved[names(mortpak)]
    ab <- res$abridged[match(ages, res$abridged$Age), ]
    if (r$method == "match") {
      # The value matched, as MortPak (whose own e0 is within 1e-5 of the value)
      expect_lt(abs(got[[r$indicator]] - mortpak[[r$indicator]]), 1e-4, label = label)
      expect_lt(max(abs(got[c("1q0", "5q0", "45q15")] - mortpak[c("1q0", "5q0", "45q15")])), 2e-4, label = label)
      expect_lt(abs(got[["e0"]] - mortpak[["e0"]]), 0.06, label = label)
      expect_lt(max(abs(ab$nqx / q - 1)), 0.015, label = label)
      expect_lt(max(abs(ab$ex - e)), 0.06, label = label)
    } else {
      # The values given are kept, as MortPak does; ages 5-14 (from BESTFT)
      # differ most, by up to 0.6%
      expect_lt(max(abs(got[c("1q0", "5q0", "45q15")] - c(r$in_1q0, r$in_5q0, r$in_45q15))), 1e-8, label = label)
      expect_lt(abs(got[["e0"]] - mortpak[["e0"]]), 0.02, label = label)
      expect_lt(max(abs(ab$nqx / q - 1)), 0.01, label = label)
      expect_lt(max(abs(ab$ex - e)), 0.02, label = label)
    }
  }
})

test_that("building many tables reports its progress", {
  req <- data.frame(Name = paste("t", 1:250), Sex = rep(c("female", "male"), 125),
                    value = seq(40, 70, length.out = 250))
  calls <- list()
  res <- run_mlt(req, "match", "CD_West", "e0",
                 progress = function(done, total) calls[[length(calls) + 1]] <<- c(done, total))
  done <- vapply(calls, `[`, numeric(1), 1)
  expect_equal(done[1], 0)
  expect_equal(utils::tail(done, 1), 250)
  expect_true(all(diff(done) > 0))
  expect_true(all(vapply(calls, `[`, numeric(1), 2) == 250))
  expect_lte(length(calls), 101)
  expect_equal(nrow(res$summary), 250)
  expect_lt(max(abs(res$summary$e0 - req$value)), 1e-6)
  # The tables are bound as before: a data frame, rows numbered from 1
  expect_s3_class(res$single, "data.frame")
  expect_false(inherits(res$single, "tbl_df"))
  expect_equal(rownames(res$single)[1:3], c("1", "2", "3"))
  expect_equal(nrow(res$single), 250 * 111)
})

test_that("several cores build the same tables as one, in the same order", {
  skip_on_os("windows")
  n <- 64
  req <- data.frame(
    Name = paste("Area", seq_len(n)),
    Sex = rep(c("female", "male"), n / 2),
    q1 = NA,
    q5 = seq(0.05, 0.2, length.out = n),
    adult = seq(0.15, 0.4, length.out = n),
    stringsAsFactors = FALSE
  )
  # Rows that fail: both sexes, and adult mortality outside the family
  req$Sex[3] <- "Total"
  req$adult[10] <- 0.95
  one <- run_mlt(req, "combin", "CD_West", adult_indicator = "45q15", cores = 1)
  calls <- 0
  four <- run_mlt(req, "combin", "CD_West", adult_indicator = "45q15", cores = 4,
                  progress = function(done, total) calls <<- calls + 1)
  for (part in c("summary", "single", "abridged", "failed")) {
    expect_identical(four[[part]], one[[part]], label = part)
  }
  expect_equal(nrow(four$failed), 2)
  expect_equal(nrow(four$summary), n - 2)
  expect_gt(calls, 1)
  # MATCH is built in this process whatever the cores: forking costs more
  req_e0 <- data.frame(Name = paste("t", 1:60), Sex = rep(c("female", "male"), 30),
                       value = seq(30, 80, length.out = 60))
  forked <- FALSE
  testthat::local_mocked_bindings(mlt_parallel_lapply = function(...) { forked <<- TRUE; lapply(...) })
  expect_identical(run_mlt(req_e0, "match", "UN_General", "e0", cores = 3)$single,
                   run_mlt(req_e0, "match", "UN_General", "e0", cores = 1)$single)
  expect_false(forked)
})

test_that("the number of cores can be set and is at least one", {
  old <- options(lifetableprojection.mlt_cores = 3)
  on.exit(options(old), add = TRUE)
  expect_equal(mlt_cores(), 3L)
  options(lifetableprojection.mlt_cores = NULL)
  if (!nzchar(Sys.getenv("ODAP_MLT_CORES"))) {
    n <- mlt_cores()
    expect_true(n >= 1 && n <= 8)
  }
  # Too few tables to be worth the workers: built in this process
  small <- data.frame(Name = c("a", "b"), Sex = c("female", "male"), value = c(50, 60))
  expect_equal(nrow(run_mlt(small, "match", "CD_West", "e0", cores = 8)$summary), 2)
})
