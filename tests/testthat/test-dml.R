library(OptiDML)

test_that(
"DML runs",
{

data <- data.frame(

beta.exposure=rnorm(100),

beta.outcome=rnorm(100),

se.exposure=runif(100),

af.exposure=runif(100),

F_statistic=runif(100,10,30)

)

fit <- run_dml(data)

expect_true(

inherits(
fit,
"optidml_result"
)

)

}
)
