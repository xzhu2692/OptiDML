test_that("function registry works", {

    x <- function_registry()

    expect_true(is.data.frame(x))

    expect_true("Function" %in% names(x))

    expect_true("run_dml" %in% x$Function)
})

test_that("OptiDML config works", {

    cfg <- optidml_config()

    expect_true(is.list(cfg))

    expect_equal(cfg$F_threshold, 10)
})
