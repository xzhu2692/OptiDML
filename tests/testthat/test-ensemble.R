test_that(

"ensemble works",

{

data<-

data.frame(

beta.exposure=rnorm(200),

beta.outcome=rnorm(200),

se.exposure=runif(200),

af.exposure=runif(200)

)

res<-

run_dml(

data,

learner="ensemble"

)

expect_true(

inherits(

res,

"optidml_result"

)

)

}
)
