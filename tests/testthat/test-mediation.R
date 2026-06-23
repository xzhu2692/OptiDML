test_that("mediation effect works", {

    fit <- mediation_effect(
        beta_xm = 0.3,
        beta_my = 0.5,
        beta_xy = 0.4
    )

    expect_true(
        is.list(fit)
    )

    expect_true(
        "indirect" %in% names(fit)
    )
})

test_that("mediation summary and plot work", {

    fit <- mediation_effect(
        beta_xm = 0.3,
        beta_my = 0.5,
        beta_xy = 0.4
    )

    s <- mediation_summary(
        fit,
        mediator_name = "BMI"
    )

    expect_true(
        is.data.frame(s)
    )

    p <- plot_mediation(
        fit,
        mediator_name = "BMI"
    )

    expect_s3_class(
        p,
        "ggplot"
    )
})
