test_that("radial transform works", {

    dat <- example_harmonised_data(50)

    x <- radial_transform(dat)

    expect_true(
        is.data.frame(x)
    )

    expect_true(
        "bx" %in% names(x)
    )
})

test_that("outlier summary works", {

    dat <- example_harmonised_data(50)

    x <- outlier_summary(dat)

    expect_true(
        is.list(x)
    )

    expect_true(
        "influence" %in% names(x)
    )
})
