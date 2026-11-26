# Validation of grouped uploads: failed groups are named and skipped, the
# others can be estimated (validation_can_continue, validation_failure_lines)

panama_cm <- data.frame(
  Age = seq(15, 45, 5),
  Women = c(2695, 2095, 1828, 1605, 1362, 1128, 930),
  CEB = c(278, 1380, 2395, 3097, 3444, 3274, 2682),
  CD = c(24, 77, 172, 236, 348, 394, 354)
)

grouped <- function(n_bad, n_good) {
  bad <- transform(panama_cm, CD = CEB + 1)
  rbind(
    do.call(rbind, lapply(seq_len(n_bad), function(i) transform(bad, .id = i, .id_label = paste("Bad", i)))),
    do.call(rbind, lapply(seq_len(n_good), function(i) transform(panama_cm, .id = n_bad + i, .id_label = paste("Good", i))))
  )
}

test_that("validation results say which group each check is about", {
  res <- check_data_childmort(grouped(1, 1))
  expect_true(".id" %in% names(res))
  expect_setequal(unique(res$.id), c("1", "2"))
  expect_true(".id" %in% names(check_data_orphanhood(utils::read.csv(app_sys("extdata", "orphanhood_sample.csv")))))
  expect_true(".id" %in% names(check_data_intercensal(utils::read.csv(app_sys("extdata", "intercensal_sample_panama.csv")))))
})

test_that("the analysis can go on when at least one group passes", {
  expect_true(validation_can_continue(check_data_childmort(panama_cm)))
  expect_true(validation_can_continue(check_data_childmort(grouped(2, 1))))
  expect_false(validation_can_continue(check_data_childmort(grouped(2, 0))))
  # Without groups, a failed check stops the analysis
  expect_false(validation_can_continue(check_data_childmort(transform(panama_cm, CD = CEB + 1))))
  expect_true(validation_can_continue(NULL))
  groups <- validation_groups(check_data_childmort(grouped(2, 1)))
  expect_equal(groups$failed, c("1", "2"))
  expect_equal(groups$passed, "3")
})

test_that("each failed message is listed once, with its groups", {
  en <- usei18n_local()
  data <- grouped(5, 1)
  res <- check_data_childmort(data)
  labels <- stats::setNames(unique(data$.id_label), unique(data$.id))
  lines <- validation_failure_lines(res, en, CHILDMORT_MESSAGE_TEMPLATES, labels)
  expect_length(lines, 1)
  expect_equal(lines, "Children dead cannot exceed children ever born (5 groups, e.g. Bad 1; Bad 2; Bad 3)")
  two <- validation_failure_lines(check_data_childmort(grouped(2, 1)), en, CHILDMORT_MESSAGE_TEMPLATES, labels)
  expect_equal(two, "Children dead cannot exceed children ever born (Bad 1; Bad 2)")
  # A single group: the message alone
  single <- validation_failure_lines(check_data_childmort(transform(panama_cm, CD = CEB + 1)), en, CHILDMORT_MESSAGE_TEMPLATES)
  expect_equal(single, "Children dead cannot exceed children ever born")
  fr <- usei18n_local()
  fr$set_translation_language("fr")
  fr_line <- validation_failure_lines(res, fr, CHILDMORT_MESSAGE_TEMPLATES, labels)
  expect_match(fr_line, "5 groupes, par ex.", fixed = TRUE)
  # The table lists only the failed checks, by group
  tbl <- translated_validation_table(res, en, CHILDMORT_MESSAGE_TEMPLATES, labels)
  expect_equal(names(tbl)[1], "Group")
  expect_equal(nrow(tbl), 5)
  expect_true(all(tbl$Result == "Fail"))
  expect_equal(names(translated_validation_table(check_data_childmort(panama_cm), en, CHILDMORT_MESSAGE_TEMPLATES)),
               c("Check", "Message", "Result"))
})
