test_that("network MR works", {

    edges <- data.frame(
        from = c(
            "Exposure",
            "Mediator"
        ),
        to = c(
            "Mediator",
            "Outcome"
        )
    )

    g <- network_mr(
        edges
    )

    expect_true(
        inherits(
            g,
            "igraph"
        )
    )
})

test_that("network adjacency works", {

    edges <- data.frame(
        from = c(
            "Exposure",
            "Mediator"
        ),
        to = c(
            "Mediator",
            "Outcome"
        )
    )

    g <- network_mr(
        edges
    )

    a <- network_adjacency(
        g
    )

    expect_true(
        is.matrix(a)
    )
})
