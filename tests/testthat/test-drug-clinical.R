test_that("drug discovery demo runs", {

    obj <- demo_drug_discovery()

    expect_true(is.list(obj))
    expect_true("targets" %in% names(obj))
})

test_that("clinical prioritization demo runs", {

    obj <- demo_clinical_prioritization()

    expect_true(is.list(obj))
    expect_true("trial_readiness" %in% names(obj))
    expect_true("translational_priority" %in% names(obj))
})
