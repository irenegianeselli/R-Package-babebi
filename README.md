# babebi

`babebi` is an R package for analytical Bayesian estimation and Monte Carlo validation in small-\(N\) repeated-measures designs with two time points and two raters. The package is intended for applications in which sample size is limited and the observed outcome may be affected by rater-specific bias. In its current version, `babebi` implements a transparent and deliberately constrained workflow: user-supplied data are provided in long format, internally standardised into a common structure, used to extract design parameters from the observed dataset, analysed through an analytical Bayesian model based on pre-post difference scores, and, when requested, evaluated through Monte Carlo validation calibrated on the observed design.

Inference is based on linear models with rater effects entered as covariates. Posterior summaries are obtained from the asymptotic normal posterior under an improper flat prior, and Bayes factors are approximated using a BIC-based approach.

## Installation

You can install the package from a local source tarball or from the project directory.

# install.packages("babebi_0.1.0.tar.gz", repos = NULL, type = "source")
library(babebi)

# Data requirements

The current implementation is intentionally restricted to a fully observed repeated-measures design with exactly two time points and two raters. Each subject must contribute one observation for every subject × time × rater combination, and the observed outcome must be numeric.

babebi expects data in long format. Each row must represent one subject, one time point, and one rater. A minimal valid dataset is shown below.

dat <- data.frame(
  id = rep(1:4, each = 4),
  time = rep(c("pre", "pre", "post", "post"), times = 4),
  rater = rep(c("r1", "r2"), times = 8),
  y = c(
    3.0, 3.2, 3.8, 4.0,
    2.9, 3.1, 3.5, 3.7,
    3.4, 3.6, 4.0, 4.1,
    3.1, 3.3, 3.9, 4.0
  )
)

# Main workflow

The recommended entry point is babebi. This function fits the analytical Bayesian model and, if requested, performs Monte Carlo validation on the observed design.

res <- babebi(
  data = dat,
  id = id,
  time = time,
  rater = rater,
  outcome = y,
  time_order = c("pre", "post"),
  rater_order = c("r1", "r2"),
  validate = TRUE,
  R = 100,
  n_draws = 500,
  seed = 123
)

The returned object is a named list with three components:

1. res$fit, containing the analytical Bayesian fit;
2. res$validation, containing Monte Carlo validation results when validate = TRUE;
3. res$call, containing the original function call.

You can inspect the returned object directly: names(res).

# Inspecting the fitted model

The fitted model is stored in res$fit and can be inspected with the standard methods implemented in the package.

print(res$fit)
summary(res$fit)
plot(res$fit)

The main quantities returned by the fit object are:

1. beta_hat, the estimated pre-post effect for the reference rater;
2. gamma_hat, the estimated discrepancy associated with the second rater;
3. ci_low and ci_high, the lower and upper bounds of the 95% credible interval for beta;
4. p_pos, the posterior probability that beta > 0;
5. bf10, the approximate Bayes factor in favour of the alternative model.

These quantities can also be extracted directly: res$fit$beta_hat, res$fit$gamma_hat, res$fit$ci_low, res$fit$ci_high, res$fit$p_pos, res$fit$bf10.

# Inspecting Monte Carlo validation

If validation is requested, the Monte Carlo output is stored in res$validation.

print(res$validation)

The main validation metrics are:

1. bias, the mean estimation bias across Monte Carlo repetitions;
2. rmse, the root mean squared error;
3. coverage, the empirical coverage of the 95% credible interval;
4. ppos_mean, the mean posterior probability that beta > 0;
5. bf_mean, the mean Bayes factor across repetitions.

These quantities can also be extracted directly: res$validation$bias, res$validation$rmse, res$validation$coverage, res$validation$ppos_mean, res$validation$bf_mean

# Fitting without validation

If only the analytical Bayesian fit is needed, Monte Carlo validation can be skipped by setting validate = FALSE.

res_fit_only <- babebi(
  data = dat,
  id = id,
  time = time,
  rater = rater,
  outcome = y,
  time_order = c("pre", "post"),
  rater_order = c("r1", "r2"),
  validate = FALSE,
  n_draws = 500,
  seed = 123
)

print(res_fit_only$fit)
res_fit_only$validation

In this case, res_fit_only$validation is NULL.

# Lower-level functions

Although babebi is the recommended entry point, the package also exposes two lower-level public functions for users who prefer a more explicit workflow.

fit_model fits the analytical Bayesian model directly.

fit <- fit_model(
  data = dat,
  id = id,
  time = time,
  rater = rater,
  outcome = y,
  time_order = c("pre", "post"),
  rater_order = c("r1", "r2"),
  n_draws = 500,
  seed = 123
)

print(fit)
summary(fit)
plot(fit)

montecarlo_from_data performs Monte Carlo validation calibrated on the observed dataset.

mc <- montecarlo_from_data(
  data = dat,
  id = id,
  time = time,
  rater = rater,
  outcome = y,
  time_order = c("pre", "post"),
  rater_order = c("r1", "r2"),
  R = 100,
  seed = 123
)

print(mc)

# Scope and limitations

The current implementation is intentionally restricted to a narrow and transparent workflow. At present, babebi does not support more than two time points, more than two raters, partially observed repeated-measures designs, or more general multilevel model structures. These constraints are deliberate and reflect the current validated scope of the package.

# Reproducibility

The main workflow function and the lower-level public functions all accept a seed argument, allowing reproducible posterior sampling and reproducible Monte Carlo validation.

# Project context

babebi was developed within ministerially funded projects on educational and psycho-educational interventions (MUR, PROBEN Call, Decree No. 1159/2023; project PROBEN_0000004 – 4Ch4WB, CUP I53C24001340001).

# Authors

Irene Gianeselli, Free University of Bozen-Bolzano
Andrea Bosco, University of Bari Aldo Moro
Demis Basso, Free University of Bozen-Bolzano

