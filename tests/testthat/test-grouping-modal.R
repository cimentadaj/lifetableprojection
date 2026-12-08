two_regions <- data.frame(
  Region = rep(c("North", "South"), each = 3),
  Age = rep(c(0, 1, 5), 2),
  Deaths = 1:6
)

# A minimal module that wires handle_group_selection_modal() to reactive values
# the test can inspect.
grouping_test_module <- function(id, df) {
  shiny::moduleServer(id, function(input, output, session) {
    data <- shiny::reactiveVal(df)
    passed <- shiny::reactiveVal(FALSE)
    vars <- shiny::reactiveVal(character(0))
    handle_group_selection_modal(input, output, session, data, passed, vars,
                                 usei18n_local())
  })
}

modal_error_text <- function(output) {
  paste(as.character(output$modal_error_message$html), collapse = "")
}

test_that("Confirm without columns or the no-grouping tick is refused", {
  shiny::testServer(grouping_test_module, args = list(df = two_regions), {
    session$setInputs(id_columns = NULL, skip_grouping = FALSE)
    session$setInputs(confirm_column_selection = 1)
    expect_false(passed())
    expect_false(".id" %in% names(data()))
    expect_match(modal_error_text(output), "Select at least one grouping column")
  })
})

test_that("Confirm with a grouping column tags one group per region", {
  shiny::testServer(grouping_test_module, args = list(df = two_regions), {
    session$setInputs(id_columns = "Region", skip_grouping = FALSE)
    session$setInputs(confirm_column_selection = 1)
    expect_true(passed())
    expect_equal(length(unique(data()$.id)), 2)
    expect_equal(vars(), "Region")
  })
})

test_that("Ticking no grouping still puts all rows in one group", {
  shiny::testServer(grouping_test_module, args = list(df = two_regions[1:3, ]), {
    session$setInputs(id_columns = NULL, skip_grouping = TRUE)
    session$setInputs(confirm_column_selection = 1)
    expect_true(passed())
    expect_equal(unique(data()$.id), 1L)
  })
})

# Same as grouping_test_module() but with the upload counter that
# create_shared_data_context() passes as `show_trigger`.
grouping_trigger_module <- function(id, df) {
  shiny::moduleServer(id, function(input, output, session) {
    data <- shiny::reactiveVal(df)
    passed <- shiny::reactiveVal(FALSE)
    vars <- shiny::reactiveVal(character(0))
    uploads <- shiny::reactiveVal(1)
    handle_group_selection_modal(input, output, session, data, passed, vars,
                                 usei18n_local(), show_trigger = uploads)
  })
}

test_that("re-uploading the same file after Cancel asks for the modal again", {
  shiny::testServer(grouping_trigger_module, args = list(df = two_regions), {
    session$flushReact()
    session$setInputs(cancel_column_selection = 1)
    # Identical data: only the upload counter changes.
    data(two_regions)
    expect_output({
      uploads(uploads() + 1)
      session$flushReact()
    }, "show request registered")
  })
})

test_that("a new upload does not reopen the modal once grouping is confirmed", {
  shiny::testServer(grouping_trigger_module, args = list(df = two_regions), {
    session$setInputs(id_columns = "Region", skip_grouping = FALSE)
    session$setInputs(confirm_column_selection = 1)
    expect_true(passed())
    out <- capture.output({
      uploads(uploads() + 1)
      session$flushReact()
    })
    expect_false(any(grepl("show request registered", out)))
  })
})

test_that("the modal does not autofocus the column search box", {
  # Autofocus opens the column menu over the "No grouping" checkbox.
  shiny::testServer(grouping_test_module, args = list(df = two_regions), {
    session$flushReact()
    html <- paste(as.character(output$modal_ui$html), collapse = "")
    expect_match(html, "column_selection_modal", fixed = TRUE)
    expect_match(html, "modal('setting', 'autofocus', false)", fixed = TRUE)
  })
})

test_that("grouping columns are checked against the age column, whatever its name", {
  tab <- data.frame(district = rep(c("A", "B"), each = 6),
                    sex = rep(rep(c("female", "male"), each = 3), 2),
                    age_group = rep(c("15-19", "20-24", "Total"), 4))
  by_district <- ODAPbackend:::create_groupid(tab, "district")
  by_both <- ODAPbackend:::create_groupid(tab, c("district", "sex"))
  expect_false(groups_identify_rows(by_district))
  expect_true(groups_identify_rows(by_both))
  # Same answer as ODAPbackend's check when the column is named Age
  named <- by_both
  names(named)[names(named) == "age_group"] <- "Age"
  expect_equal(groups_identify_rows(named), ODAPbackend:::check_groupid(named))
  expect_equal(upload_age_column(data.frame(AgeStart = 1, age_group = 1)), "age_group")
  expect_null(upload_age_column(data.frame(x = 1)))
  expect_false(groups_identify_rows(transform(by_both, age_group = NULL)))
})

test_that("group dropdowns with many values can be searched", {
  data <- data.frame(
    District = rep(sprintf("District %02d", 1:20), each = 2),
    Sex = rep(c("Female", "Male"), 20)
  )
  dropdowns <- shiny::isolate(setup_grouping_dropdowns(
    shiny::reactive(c("District", "Sex")), shiny::reactive(data)
  )())
  classes <- vapply(dropdowns, function(d) {
    html <- as.character(d)
    regmatches(html, regexpr('class="ui [^"]*dropdown', html))
  }, character(1))
  expect_match(classes[1], "search selection")
  expect_false(grepl("search", classes[2]))
})
