test_that("run_dml exists", {
  expect_true(is.function(run_dml))
})

test_that("mr_ivw exists", {
    expect_true(is.function(mr_ivw))
})

test_that("run_all_mr exists", {
    expect_true(is.function(run_all_mr))
})

test_that("generate_report exists", {
    expect_true(is.function(generate_report))
})

test_that("bootstrap_dml exists", {
    expect_true(is.function(bootstrap_dml))
})