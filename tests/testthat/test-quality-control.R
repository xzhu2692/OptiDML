test_that("input validation accepts example data", {

    dat <- example_harmonised_data(20)

    expect_true(
        isTRUE(validate_input(dat))
    )
})

test_that("memory report works", {

    dat <- example_harmonised_data(20)

    x <- memory_report(dat)

    expect_true(is.data.frame(x))
    expect_true("ObjectSizeMB" %in% names(x))
})
