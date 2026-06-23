test_that("spatial mediation atlas works", {

    spatial_results <- data.frame(
        Region = c(
            "RegionA",
            "RegionB",
            "RegionC"
        ),
        Mediator = c(
            "Gene1",
            "Gene2",
            "Gene3"
        ),
        IndirectEffect = c(
            0.2,
            -0.3,
            0.1
        )
    )

    atlas <- spatial_mediation_atlas(
        spatial_results
    )

    expect_true(
        is.list(atlas)
    )

    expect_true(
        "regions" %in% names(atlas)
    )

    expect_true(
        "top_signals" %in% names(atlas)
    )
})
