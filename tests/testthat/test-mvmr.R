test_that("MVMR IVW works", {

    set.seed(1)

    bx <- matrix(
        rnorm(60),
        nrow = 30,
        ncol = 2
    )

    by <- rnorm(30)

    se <- runif(
        30,
        0.01,
        0.1
    )

    fit <- mvmr_ivw(
        bx,
        by,
        se
    )

    expect_true(
        is.list(fit)
    )

    expect_equal(
        length(fit$estimate),
        2
    )
})

test_that("MVMR summary and plot work", {

    fit <- list(
        estimate = c(0.1, -0.2),
        se = c(0.03, 0.04)
    )

    s <- mvmr_summary(fit)

    expect_true(
        is.data.frame(s)
    )

    p <- plot_mvmr(
        fit,
        exposure_names = c("Exposure A", "Exposure B")
    )

    expect_s3_class(
        p,
        "ggplot"
    )
})
