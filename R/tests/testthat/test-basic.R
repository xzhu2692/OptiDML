test_that("run_dml exists", {

    expect_true(
        is.function(run_dml)
    )

})

test_that("read_gwas_vcf exists", {

    expect_true(
        is.function(read_gwas_vcf)
    )

})

test_that("mr_ivw exists", {

    expect_true(
        is.function(mr_ivw)
    )

})