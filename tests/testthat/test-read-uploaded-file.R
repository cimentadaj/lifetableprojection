# Uploads in CSV or Excel format (read_uploaded_file, handle_file_upload)

upload_sample <- data.frame(
  `Age group` = c("15-19", "20-24", "Total"),
  Women = c(2695, 2095, 4790),
  PropDead = c(0.0718, 0.0494, NA),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

test_that("a CSV file reads as read.csv reads it", {
  path <- tempfile(fileext = ".csv")
  utils::write.csv(upload_sample, path, row.names = FALSE)
  df <- read_uploaded_file(path)
  expect_equal(df, utils::read.csv(path))
  expect_named(df, c("Age.group", "Women", "PropDead"))
})

test_that("a semicolon CSV with decimal commas reads as numbers", {
  path <- tempfile(fileext = ".csv")
  writeLines(c("Age;Women;PropDead", "15;2695;0,0718", "20;2095;0,0494"), path)
  df <- read_uploaded_file(path)
  expect_named(df, c("Age", "Women", "PropDead"))
  expect_equal(df$PropDead, c(0.0718, 0.0494))
  expect_equal(df$Women, c(2695, 2095))
})

test_that("an Excel file reads its first sheet with the same columns as the CSV", {
  csv <- tempfile(fileext = ".csv")
  utils::write.csv(upload_sample, csv, row.names = FALSE)
  xlsx <- write_test_xlsx(upload_sample, tempfile(fileext = ".xlsx"))
  df <- read_uploaded_file(xlsx)
  expect_equal(df, utils::read.csv(csv), ignore_attr = TRUE)
  # The format comes from the original file name, as Shiny stores uploads
  # under a temporary name
  tmp <- tempfile()
  file.copy(xlsx, tmp)
  expect_equal(read_uploaded_file(tmp, name = "census.XLSX"), df)
})

test_that("an unreadable file gives NULL instead of an error", {
  path <- tempfile(fileext = ".xlsx")
  writeLines("not a spreadsheet", path)
  input <- list(file1 = list(datapath = path, name = "broken.xlsx"))
  expect_null(handle_file_upload(input, usei18n_local()))
  tr <- jsonlite::fromJSON(app_sys("extdata", "translation.json"))$translation
  expect_true("Could not read the file: %s. Upload a CSV or Excel (.xlsx) file" %in% tr$en)
})

test_that("a workbook is read from its first sheet with an age column", {
  notes <- data.frame(`Inputs for child mortality` = c("source: UN Manual X", "Panama 1976"), check.names = FALSE)
  table <- data.frame(Sex = "male", Age = seq(15, 45, 5), Women = 1:7)
  xlsx <- write_test_xlsx(list(input = notes, ODAP = table, other = table), tempfile(fileext = ".xlsx"))
  df <- read_uploaded_file(xlsx)
  expect_named(df, c("Sex", "Age", "Women"))
  expect_equal(attr(df, "sheet"), "ODAP")
  expect_equal(attr(df, "sheets"), 3)
  # Without an age column anywhere, the first sheet
  only_notes <- write_test_xlsx(list(a = notes, b = data.frame(e0 = 60)), tempfile(fileext = ".xlsx"))
  expect_equal(attr(read_uploaded_file(only_notes), "sheet"), "a")
  # The data handed to the module carry no such attributes
  input <- list(file1 = list(datapath = xlsx, name = "panama.xlsx"))
  out <- handle_file_upload(input, usei18n_local())
  expect_null(attr(out, "sheet"))
  expect_equal(nrow(out), 7)
})
