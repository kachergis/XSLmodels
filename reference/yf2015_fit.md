# Fit Yurovsky & Frank's (2015) models by maximum likelihood

Fits one of the models of
[`yf2015_predict()`](https://www.kachergis.com/XSLmodels/reference/yf2015_predict.md)
to Experiments 1 and/or 2 of
[yurovsky_frank2015](https://www.kachergis.com/XSLmodels/reference/yurovsky_frank2015.md),
and scores its predictions for every condition in `data`, fitted or not.
The paper fit Experiment 1 and predicted Experiment 2 from those
parameters (the default here).

## Usage

``` r
yf2015_fit(
  data = XSLmodels::yurovsky_frank2015$exp12,
  model = c("integrated", "accumulation", "single_referent"),
  experiments = 1,
  new_label_scale = 1/4,
  n_starts = 10,
  seed = NULL
)
```

## Arguments

- data:

  Test trials in the format of `yurovsky_frank2015$exp12`.

- model:

  `"integrated"`, `"accumulation"` or `"single_referent"`.

- experiments:

  Which experiments in `data` to fit (default 1).

- new_label_scale:

  Passed to
  [`yf2015_predict()`](https://www.kachergis.com/XSLmodels/reference/yf2015_predict.md).

- n_starts:

  Number of random starting points.

- seed:

  Optional random seed for the starting points.

## Value

A list with

- `model`, `params` (named estimates), `loglik`, `k` (number of
  parameters), `n_obs` (number of binomial counts), `aic`, `bic`;

- `conditions`: every Referents x Interval x Trial type condition in
  `data`, with `n` (participants), `observed` (proportion choosing the
  repeated referent), `predicted`, and `fitted` (whether the condition
  contains fitted data);

- `r2`: squared correlation of observed and predicted condition means
  over the fitted conditions (`fitted`) and over all of them (`all`).

## Details

The observations are binomial counts: for each participant and trial
type, how many of their test trials (4) chose the repeated referent. The
log-likelihood includes the binomial coefficients, and BIC uses the
number of these counts as its \\n\\, as in the paper (2392 for
Experiment 1). Parameters are optimized on unbounded scales (logit
\\\sigma\\, log \\\lambda\\ and \\\gamma\\) by Nelder-Mead from
`n_starts` random starts, then polished by BFGS, keeping memory
strengths and choice probabilities within \[0, 1\] on the fitted trials.

**Comparison with the paper.** The paper's Table 3 reports the mean Stan
`lp__` (log posterior up to a constant, which omits the binomial
coefficients and adds Jacobian terms) as "Log Likelihood", and its BIC
is computed from it, so neither is on this function's scale. In
addition, the original fitting code passed Stan the participants'
condition indices transposed (the data of the condition with \\i\\-th
interval and \\j\\-th number of referents were scored as the condition
with the \\i\\-th number of referents and \\j\\-th interval), so its
parameter estimates and likelihoods are for mislabelled data. Its
\\r^2\\s, which were computed against correctly labelled data, are
nonetheless about the same as those from fitting the correct data
(integrated: E1 .95, E1+2 .97 vs. .95 and .98). See
`data-raw/YurovskyFrank2015/PROVENANCE.md`.

Condition means pool Experiments 1 and 2 (their Same trials are the same
condition), as in the paper.

## See also

[`yf2015_predict()`](https://www.kachergis.com/XSLmodels/reference/yf2015_predict.md),
[yurovsky_frank2015](https://www.kachergis.com/XSLmodels/reference/yurovsky_frank2015.md)

## Examples

``` r
# \donttest{
fits <- lapply(c("accumulation", "single_referent", "integrated"),
               function(m) yf2015_fit(model = m, seed = 1))
sapply(fits, function(f) c(loglik = f$loglik, bic = f$bic, f$r2))
#>                 [,1]          [,2]          [,3]
#> loglik -4157.1786107 -3560.2148417 -3085.4531512
#> bic     8329.9169917  7135.9894537  6194.2459578
#> fitted     0.3192178     0.8346416     0.9510377
#> all        0.6725015     0.7716670     0.9751387
fits[[3]]$params
#>     sigma    lambda     gamma 
#> 0.5672856 0.1679777 1.6205027 
# }
```
