library(OptiDML)

test_that("IVW returns estimate",{

data <- data.frame(

beta.exposure=c(
0.1,
0.2,
0.3
),

beta.outcome=c(
0.05,
0.08,
0.12
),

se.outcome=c(
0.02,
0.02,
0.03
)

)

res <- mr_ivw(data)

expect_true(

is.numeric(
res$estimate
)

)

expect_true(

!is.na(
res$p
)

)

})
