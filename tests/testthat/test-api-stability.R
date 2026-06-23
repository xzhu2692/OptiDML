test_that("API overview works", {

    x <- api_overview()

    expect_true(
        is.data.frame(x)
    )

    expect_true(
        "Family" %in% names(x)
    )
})

test_that("example harmonised data works", {

    x <- example_harmonised_data(20)

    expect_equal(
        nrow(x),
        20
    )

    expect_true(
        all(
            c(
                "beta.exposure",
                "beta.outcome",
                "se.exposure"
            ) %in% names(x)
        )
    )
})
