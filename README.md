# OptiDML

OptiDML is an R package for optimized double machine learning and Mendelian randomization.

## Core features

- Classical Mendelian randomization
- Double machine learning
- Ensemble DML
- Bayesian uncertainty
- MR sensitivity analysis
- Multivariable MR
- Mediation MR
- Network MR
- Brain-wide and omics-wide mediation scan
- Multi-omics and spatial-omics causal discovery
- Disease causal atlas
- Drug target discovery
- Clinical trial prioritization
- Automated manuscript and submission support

## Installation
```r
remotes::install_github("xzhu2692/OptiDML")
```

## Quick start

```r
library(OptiDML)

dat <- example_harmonised_data(50)
fit <- run_dml(dat)
fit
```

## Sensitivity analysis

```r
sensitivity_report(dat)
```

## Mediation analysis

```r
med <- mediation_effect(
  beta_xm = 0.3,
  beta_my = 0.5,
  beta_xy = 0.4
)

mediation_summary(med, mediator_name = "BMI")
```

## Citation

If you use OptiDML, please cite the software and the associated manuscript.
