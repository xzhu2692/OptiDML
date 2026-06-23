# OptiDML User Guide

## 1. Basic workflow

```r
library(OptiDML)

dat <- example_harmonised_data(100)
fit <- run_dml(dat)
print(fit)
```

## 2. Classical MR

```r
mr_ivw(dat)
mr_egger(dat)
run_all_mr(dat)
```

## 3. Sensitivity analysis

```r
sensitivity_report(dat)
outlier_summary(dat)
robust_mr_report(dat)
```

## 4. Mediation MR

```r
med <- mediation_effect(0.3, 0.5, 0.4)
mediation_summary(med)
plot_mediation(med)
```

## 5. Multivariable MR

```r
bx <- matrix(rnorm(100), ncol = 2)
by <- rnorm(50)
se <- runif(50, 0.01, 0.1)
fit <- mvmr_ivw(bx, by, se)
mvmr_summary(fit)
```

## 6. Disease atlas

```r
atlas <- demo_disease_atlas()
plot_disease_causal_atlas(atlas)
```

## 7. Spatial causal atlas

```r
spatial <- demo_spatial_atlas()
names(spatial)
```
