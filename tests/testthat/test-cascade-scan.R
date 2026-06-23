test_that("protein-brain-disease cascade scan works", {

    protein_to_brain <- data.frame(
        Mediator = paste0("IDP", 1:10),
        BetaPB = rnorm(10)
    )

    brain_to_disease <- data.frame(
        Mediator = paste0("IDP", 1:10),
        BetaBD = rnorm(10)
    )

    res <- protein_brain_disease_scan(
        protein_to_brain,
        brain_to_disease
    )

    expect_true(
        is.data.frame(res)
    )

    expect_true(
        "CascadeEffect" %in% names(res)
    )
})

test_that("microbiome cascade scan works", {

    microbiome_to_metabolite <- data.frame(
        Mediator = paste0("Met", 1:10),
        BetaMM = rnorm(10)
    )

    metabolite_to_disease <- data.frame(
        Mediator = paste0("Met", 1:10),
        BetaMD = rnorm(10)
    )

    res <- microbiome_cascade_scan(
        microbiome_to_metabolite,
        metabolite_to_disease
    )

    expect_true(
        is.data.frame(res)
    )

    expect_true(
        "CascadeEffect" %in% names(res)
    )
})

test_that("cascade priority and plot work", {

    dat <- data.frame(
        Mediator = paste0("M", 1:10),
        CascadeEffect = rnorm(10),
        P = runif(10, 0.001, 0.05)
    )

    scored <- cascade_priority_score(dat)

    expect_true(
        "PriorityScore" %in% names(scored)
    )

    p <- plot_cascade_scan(scored)

    expect_s3_class(
        p,
        "ggplot"
    )
})
