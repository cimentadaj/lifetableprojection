# mod_simple_module_server() re-runs a module when the group changes after a
# run, so the results always belong to the group in the dropdown.

two_groups <- data.frame(.id = c(1, 1, 2, 2), Age = c(0, 1, 0, 1), Deaths = c(10, 5, 20, 8))

# A small module whose run() only sees the selected group, like smoothing.
rerun_module <- function(id, rerun = TRUE) {
  runs <- shiny::reactiveVal(list())
  mod_simple_module_server(id, list(
    rerun_on_group_change = rerun,
    setup = function(input, output, session, i18n) {
      data <- shiny::reactiveVal(two_groups)
      group <- shiny::reactiveVal(1)
      list(data = data, active_group_id = group, set_group = group, set_data = data, runs = runs)
    },
    run = function(shared, params, input, i18n) {
      df <- shared$data()
      gid <- shared$active_group_id()
      list(group = gid, total = sum(df$Deaths[df$.id == gid]))
    },
    render = function(result, output, shared, input, i18n) {
      shared$runs(c(shared$runs(), list(result)))
    }
  ))
  runs
}

test_that("Picking another group after a run shows that group's results", {
  shiny::testServer(rerun_module, args = list(rerun = TRUE), {
    session$setInputs(run_analysis = 1)
    expect_equal(length(shared$runs()), 1)
    expect_equal(shared$runs()[[1]]$total, 15)

    shared$set_group(2)
    session$flushReact()
    expect_equal(length(shared$runs()), 2)
    expect_equal(shared$runs()[[2]]$group, 2)
    expect_equal(shared$runs()[[2]]$total, 28)
  })
})

test_that("No run happens before the Run button is pressed", {
  shiny::testServer(rerun_module, args = list(rerun = TRUE), {
    shared$set_group(2)
    session$flushReact()
    expect_equal(length(shared$runs()), 0)
  })
})

test_that("New data waits for the Run button", {
  shiny::testServer(rerun_module, args = list(rerun = TRUE), {
    session$setInputs(run_analysis = 1)
    new_data <- two_groups
    new_data$Deaths <- new_data$Deaths * 2
    shared$set_data(new_data)
    shared$set_group(2)
    session$flushReact()
    expect_equal(length(shared$runs()), 1)
  })
})

test_that("Modules that did not ask for it are not re-run", {
  shiny::testServer(rerun_module, args = list(rerun = FALSE), {
    session$setInputs(run_analysis = 1)
    shared$set_group(2)
    session$flushReact()
    expect_equal(length(shared$runs()), 1)
  })
})

test_that("Heaping, smoothing and graduation ask for the re-run", {
  for (server in list(heaping_module_server, smoothing_module_server, graduation_module_server)) {
    expect_true(any(grepl("rerun_on_group_change = TRUE", deparse(server), fixed = TRUE)))
  }
})
