test_that("Bayesian network MR works", {

    edges <- data.frame(
        from = c("Exposure", "Mediator"),
        to = c("Mediator", "Outcome"),
        estimate = c(0.2, 0.3),
        se = c(0.05, 0.07)
    )

    x <- bayesian_network_mr(edges)

    expect_true(is.data.frame(x))
    expect_true("posterior_mean" %in% names(x))
})

test_that("multi-step mediation works", {

    paths <- data.frame(
        path = c("Exposure", "Mediator", "Outcome"),
        effect = c(0.2, 0.3, 0.4)
    )

    x <- multistep_mediation_summary(paths)

    expect_true(is.data.frame(x))
    expect_true("IndirectEffect" %in% names(x))
})
