test_that("release checklist works", {

    x <- release_checklist()

    expect_true(is.data.frame(x))
    expect_true("Item" %in% names(x))
})

test_that("API freeze works", {

    x <- api_freeze()

    expect_true(is.data.frame(x))
    expect_true("Frozen" %in% names(x))
})
