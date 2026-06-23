test_that("spatial causal mapping works", {

    dat <- data.frame(
        region = c("A", "A", "B", "B"),
        Score = c(1, 2, 3, 4)
    )

    x <- spatial_causal_mapping(dat)

    expect_true(is.data.frame(x))
    expect_true("CausalScore" %in% names(x))
})

test_that("multimodal engine combines inputs", {

    x <- data.frame(
        Feature = "A",
        Estimate = 0.1,
        SE = 0.01,
        P = 0.05
    )

    res <- multimodal_causal_engine(imaging = x)

    expect_true(is.data.frame(res))
    expect_true("Modality" %in% names(res))
})
