
test_that("project registry works", {

    x <- project_case_registry()

    expect_true(is.data.frame(x))
    expect_equal(nrow(x), 4)
})

test_that("validation report works", {

    x <- project_validation_report()

    expect_true(is.data.frame(x))
})

