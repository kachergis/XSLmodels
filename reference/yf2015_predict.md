# Predictions of Yurovsky & Frank's (2015) models

The probability that a learner chooses the repeated referent on a test
trial of Yurovsky & Frank's (2015) paradigm (see
[yurovsky_frank2015](https://www.kachergis.com/XSLmodels/reference/yurovsky_frank2015.md)),
under the paper's Integrated model or either of its special cases.

## Usage

``` r
yf2015_predict(
  params,
  conditions,
  model = c("integrated", "accumulation", "single_referent"),
  new_label_scale = 1/4
)
```

## Arguments

- params:

  A named list or vector: `sigma`, `lambda` and `gamma` for the
  integrated model, `lambda` and `gamma` for the others (extra elements
  are ignored).

- conditions:

  A data frame with columns `n_referents`, `interval` (trials from
  exposure to test, 1 = back-to-back) and `trial_type` (`"Same"`,
  `"Switch"` or `"New Label"`), e.g. `yurovsky_frank2015$exp12`.

- model:

  `"integrated"`, `"accumulation"` or `"single_referent"`.

- new_label_scale:

  The factor scaling Switch-trial memory strength on New Label trials
  (1/4 in the original code).

## Value

`conditions` with added columns `strength` (\\M\\) and `p_repeated` (the
probability of choosing the repeated referent).

## Details

On a word's exposure trial the learner attends to its hypothesized
referent (the object it chose) with weight \\\sigma\\ and to each of the
other \\N - 1\\ objects with weight \\(1 - \sigma) / (N - 1)\\, where
\\N\\ is the number of referents. Memory for a word-object pairing
decays as a power function of the interval \\t\\ to the test trial, so
the repeated referent's memory strength is \$\$M = \gamma \\ w \\
t^{-\lambda},\$\$ where \\w\\ is its attention weight: \\\sigma\\ on
Same trials, \\(1 - \sigma) / (N - 1)\\ on Switch trials. The learner
retrieves the remembered referent with probability \\M\\ and otherwise
guesses among the \\N\\ objects on the test trial, so
\$\$P(\mathrm{repeated}) = M + (1 - M) / N.\$\$

- `"integrated"` has free \\\sigma\\, \\\lambda\\ and \\\gamma\\.

- `"accumulation"` (statistical accumulation) attends to all objects
  equally, \\\sigma = 1 / N\\.

- `"single_referent"` (single-referent tracking) attends only to its
  hypothesis, \\\sigma = 1\\, so it is at chance on Switch trials.

**New Label trials** (Experiment 2) are not described in the paper. The
original code models them by scaling the Switch-trial strength by 1/4
(`new_label_scale`) and subtracting it from chance: \\P = (1 - M) / N -
M\\, so that learners avoid an object they associate with another word.
Experiment 2 is only predicted, not fit, in the paper, so this choice
affects its reported E1+2 \\r^2\\ but no parameter estimate.

`M` must stay within \[0, 1\] (and so must the New Label probability);
the original Stan models enforced this as a constraint.
`yf2015_predict()` returns whatever the formulas give;
[`yf2015_fit()`](https://www.kachergis.com/XSLmodels/reference/yf2015_fit.md)
keeps to the valid region.

## References

Yurovsky, D., & Frank, M. C. (2015). An integrative account of
constraints on cross-situational learning. *Cognition*, 145, 53-62.
[doi:10.1016/j.cognition.2015.07.013](https://doi.org/10.1016/j.cognition.2015.07.013)

## See also

[`yf2015_fit()`](https://www.kachergis.com/XSLmodels/reference/yf2015_fit.md),
[yurovsky_frank2015](https://www.kachergis.com/XSLmodels/reference/yurovsky_frank2015.md)

## Examples

``` r
grid <- expand.grid(n_referents = c(2, 3, 4, 8), interval = c(1, 2, 4, 8),
                    trial_type = c("Same", "Switch", "New Label"))
pred <- yf2015_predict(list(sigma = .57, lambda = .17, gamma = 1.62), grid)
head(pred)
#>   n_referents interval trial_type  strength p_repeated
#> 1           2        1       Same 0.9234000  0.9617000
#> 2           3        1       Same 0.9234000  0.9489333
#> 3           4        1       Same 0.9234000  0.9425500
#> 4           8        1       Same 0.9234000  0.9329750
#> 5           2        2       Same 0.8207573  0.9103787
#> 6           3        2       Same 0.8207573  0.8805049

# The special cases are the integrated model at sigma = 1/N and sigma = 1
all.equal(
  yf2015_predict(list(lambda = .2, gamma = 1), grid, "single_referent")$p_repeated,
  yf2015_predict(list(sigma = 1, lambda = .2, gamma = 1), grid)$p_repeated
)
#> [1] TRUE
```
