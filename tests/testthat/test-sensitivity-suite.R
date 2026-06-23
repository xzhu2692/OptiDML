test_that("Cochran Q works", {

    beta <- rnorm(20)
    se <- runif(20, 0.01, 0.1)

    x <- cochrans_q(beta, se)

    expect_true(
        is.list(x)
    )

    expect_true(
        "Q" %in% names(x)
    )
})

test_that("sensitivity report works", {

    dat <- example_harmonised_data(50)

    x <- sensitivity_report(dat)

    expect_true(
        is.list(x)
    )

    expect_true(
        "confidence_score" %in% names(x)
    )
})
