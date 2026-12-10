# Helper function for benchmarking for sensitivity parameters

Helper function that returns parameter estimates for an omitted variable
with specified relative confounding strength to an observed covariate
(or set of covariates)

## Usage

``` r
benchmark_parameters(
  weights,
  weights_benchmark,
  k_sigma = 1,
  k_rho = 1,
  Y,
  Z,
  sigma2,
  estimand = "ATT"
)
```

## Arguments

- weights:

  Vector of estimated weights

- weights_benchmark:

  Vector of estimated weights, omitting the covariate (or set of
  covariates) being used to benchmark

- k_sigma:

  Relative ability of omitted confounder to explain variation in the
  true weights. If `k_sigma > 1`, then we expect the omitted confounder
  to explain more variation in the true weights than the benchmarked
  covariate(s). If `k_sigma < 1`, then we expect the omitted confounder
  to explain less of the variation in the true weights than the
  benchmarked covariate(s). Default is set to 1.

- k_rho:

  Relative correlation of omitted confounder with the outcome. If
  `k_rho > 1`, then we expect the omitted confounder to be more
  correlated with the outcome than the benchmarked covariate(s). If
  `k_rho < 1`, then we expect the omitted confounder to be less
  correlated with the outcome than the benchmarked covariate(s). Default
  is set to 1.

- Y:

  Vector of outcomes

- Z:

  Vector of treatment assignment (Only necessary if `estimand = "PATE"`
  in order to estimate covariances)

- sigma2:

  Estimated variance of the outcome (i.e., stats::var(Y) for
  obervational setting; stats::var(tau) for generalization setting)

- estimand:

  String specifying the estimand of interest. Valid inputs are "PATE",
  "Augmented", "ATT", or "Survey".

## Value

`data.frame` containing estimated parameter values for a confounder with
specified relative confounder strength to an observed covariate (or set
of covariates), as well as the estimated bias from such an omitted
confounder.

## Examples

``` r
data(jtpa_women)
site_name <- "NE"
df_site <- jtpa_women[which(jtpa_women$site == site_name), ]
df_else <- jtpa_women[which(jtpa_women$site != site_name), ]

# Estimate unweighted estimator:
model_dim <- estimatr::lm_robust(Y ~ T, data = df_site)
PATE <- coef(lm(Y ~ T, data = df_else))[2]
DiM <- coef(model_dim)[2]
# Generate weights using observed covariates:
df_all <- jtpa_women
df_all$S <- ifelse(jtpa_women$site == "NE", 1, 0)
model_ps <- WeightIt::weightit(
  (1 - S) ~ . - site - T - Y, 
  data = df_all, method = "ebal", estimand = "ATT"
)
weights <- model_ps$weights[df_all$S == 1]
# Estimate IPW model:
model_ipw <- estimatr::lm_robust(Y ~ T, data = df_site, weights = weights)
ipw <- coef(model_ipw)[2]
# Estimate bound for var(tau):
vartau <- var(df_site$Y[df_site$T == 1]) - var(df_site$Y[df_site$T == 0])
RV <- robustness_value(estimate = ipw, b_star = 0, sigma2 = vartau, weights = weights)

# Select weighting variables:
weighting_vars <- names(df_all)[which(!names(df_all) %in% c("site", "S", "Y", "T"))]

# Run benchmarking:
df_benchmark <- run_benchmarking(
  weighting_vars = weighting_vars,
  data = df_all[, -1],
  treatment = "T", outcome = "Y", selection = "S",
  estimate = ipw,
  RV = RV, sigma2 = vartau,
  estimand = "PATE"
)

print(df_benchmark)
#>   variable R2_benchmark rho_benchmark    bias    MRCS k_sigma_min k_rho_min
#> 1 prevearn         0.04         -0.22 -114.97  -11.80        1.47     -1.12
#> 2      age         0.06         -0.09  -55.43  -24.48        1.02     -2.83
#> 3  married         0.11          0.00   -2.50 -541.77        0.56    -86.34
#> 4   hrwage         0.05          0.02   13.54  100.22        1.22     10.49
#> 5    black         0.20         -0.03  -33.08  -41.02        0.30     -9.49
#> 6 hispanic         0.14         -0.06  -62.61  -21.67        0.44     -3.95
#> 7  hsorged         0.12          0.10   95.08   14.27        0.52      2.39
#> 8 yrs_educ         0.00         -0.06   -5.18 -261.99       60.11     -3.81
```
