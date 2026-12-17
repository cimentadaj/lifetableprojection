test_that("grouping dropdowns open on the total group when there is one", {
  expect_equal(default_group_value("Sex", c("Female", "Male", "Total")), "Total")
  expect_equal(default_group_value("sex", c("f", "m", "b")), "b")
  expect_equal(default_group_value("Sex", c(" Both sexes", "Female")), " Both sexes")
  expect_equal(default_group_value("Region", c("North", "Total", "South")), "Total")
  expect_equal(default_group_value("Region", c("North", "South")), "North")
  # Short codes count as totals for a Sex column only
  expect_equal(default_group_value("Region", c("A", "B", "T")), "A")
})
