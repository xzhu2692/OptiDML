test_that("single-cell mediation scan works", {

    exposure_to_celltype <- data.frame(
        CellType = c(
            "T_cell",
            "B_cell",
            "Macrophage"
        ),
        BetaXC = c(
            0.2,
            -0.1,
            0.3
        )
    )

    celltype_to_outcome <- data.frame(
        CellType = c(
            "T_cell",
            "B_cell",
            "Macrophage"
        ),
        BetaCY = c(
            0.4,
            0.2,
            -0.5
        )
    )

    res <- singlecell_mediation_scan(
        exposure_to_celltype,
        celltype_to_outcome
    )

    expect_true(
        is.data.frame(res)
    )

    expect_true(
        "IndirectEffect" %in% names(res)
    )
})

test_that("cell communication scan works", {

    lr <- data.frame(
        Ligand = c("L1", "L2"),
        Receptor = c("R1", "R2"),
        Effect = c(0.5, -0.2)
    )

    res <- cell_communication_scan(lr)

    expect_true(
        is.data.frame(res)
    )

    expect_true(
        "CommunicationScore" %in% names(res)
    )
})
