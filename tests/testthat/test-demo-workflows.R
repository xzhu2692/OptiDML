test_that("demo basic workflow runs", {

    res <- demo_basic_workflow()

    expect_true(is.list(res))
    expect_true("model" %in% names(res))
    expect_true("results" %in% names(res))
})

test_that("demo disease atlas runs", {

    atlas <- demo_disease_atlas()

    expect_true(is.list(atlas))
    expect_true("screen" %in% names(atlas))
})

test_that("demo spatial atlas runs", {

    atlas <- demo_spatial_atlas()

    expect_true(is.list(atlas))
    expect_true("region_layer" %in% names(atlas))
})
