test_that("performance benchmark works", {

    x <- performance_benchmark(
        sizes = c(20, 30)
    )

    expect_true(is.data.frame(x))
    expect_true("RuntimeSeconds" %in% names(x))
})

test_that("large-scale readiness works", {

    x <- data.frame(
        N = c(20, 30),
        RuntimeSeconds = c(1, 2)
    )

    res <- large_scale_readiness(x)

    expect_true(is.list(res))
    expect_true("readiness_score" %in% names(res))
})
