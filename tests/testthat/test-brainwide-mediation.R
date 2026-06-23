test_that("brainwide mediation works", {

    x <- data.frame(
        Mediator = paste0("IDP",1:20),
        BetaXM = rnorm(20)
    )

    y <- data.frame(
        Mediator = paste0("IDP",1:20),
        BetaMY = rnorm(20)
    )

    res <- brainwide_mediation_scan(
        x,
        y
    )

    expect_true(
        is.data.frame(res)
    )

    expect_true(
        "IndirectEffect" %in% names(res)
    )
})
