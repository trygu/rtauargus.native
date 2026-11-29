test_that("metadata progress can be suppressed without changing the result", {
  data(enterprise_template, envir = environment())
  args <- list(
    data = enterprise_template,
    indicator_column = "INDICATOR",
    spanning_var_tot = list(ACTIVITY = "BTSXO_S94", NUMBER_EMPL = "_T",
                            LEGAL_FORM = "_T"),
    field_columns = "TIME_PERIOD"
  )
  expect_message(result <- do.call(format_template, args), "treating the field")
  expect_output(quiet <- suppressMessages(do.call(format_template, args)), NA)
  expect_equal(quiet, result)
})

test_that("cluster progress can be suppressed", {
  data(metadata_pizza_lettuce, envir = environment())
  metadata <- wide_to_long(metadata_pizza_lettuce)
  hierarchies <- identify_hrc(metadata)
  expect_output(result <- suppressMessages(split_in_clusters(hierarchies)), NA)
  expect_type(result, "list")
})

test_that("unachievable dimension limits use suppressible diagnostics", {
  data(datatest1, envir = environment())
  totals <- setNames(rep("Total", 4), c("A10", "treff", "type_distrib", "cj"))
  expect_output(result <- suppressMessages(reduce_dims(
    dfs = datatest1, dfs_name = "diagnostic", totcode = totals, limit = 1,
    nb_tab_option = "smart", verbose = FALSE, sep_dir = FALSE
  )), NA)
  expect_type(result, "list")
})
