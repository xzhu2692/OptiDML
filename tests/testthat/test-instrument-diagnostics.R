test_that("F statistics work", {

    dat <- example_harmonised_data(50)

    x <- calculate_f_statistics(dat)

    expect_true(
        "F_statistic" %in% names(x)
    )
})

test_that("instrument report works", {

    dat <- example_harmonised_data(50)

    rep <- instrument_report(dat)

    expect_true(
        is.list(rep)
    )

    expect_true(
        "quality_score" %in% names(rep)
    )
})
