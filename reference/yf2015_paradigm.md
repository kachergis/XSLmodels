# The trial-level model on Yurovsky & Frank's (2015) paradigm

Runs a
[`yf2015()`](https://www.kachergis.com/XSLmodels/reference/yf2015.md)
model through the test trials of Yurovsky & Frank's (2015) experiments
(see
[yurovsky_frank2015](https://www.kachergis.com/XSLmodels/reference/yurovsky_frank2015.md)),
conditioning on the learner's guess on each exposure trial as the
experiments do. Because Same, Switch and the Experiment 3 trial types
are defined relative to that guess, the predictions are exact, not
simulated.

## Usage

``` r
yf2015_paradigm(model, conditions)
```

## Arguments

- model:

  A
  [`yf2015()`](https://www.kachergis.com/XSLmodels/reference/yf2015.md)
  model.

- conditions:

  A data frame with columns `n_referents` and `trial_type`, plus
  `interval` (trials from exposure to test) for Experiment 1-2 trial
  types. `trial_type` is `"Same"`, `"Switch"` or `"New Label"`
  (Experiments 1-2), or `"Same vs. Same"`, `"Same vs. Switch"`,
  `"Switch vs. Same"` or `"Switch vs. Switch"` (Experiment 3: target vs.
  competitor).

## Value

`conditions` with added columns `p_target`, the probability of choosing
the object from the tested word's exposure trial (the repeated referent
in Experiments 1-2, the correct target in Experiment 3), and
`p_competitor`, the probability of choosing Experiment 3's competitor
(`NA` for Experiments 1-2).

## Details

- **Experiments 1 and 2.** Word A is heard with `n_referents` objects
  and the learner hypothesizes one; `interval` trials later, A (Same,
  Switch) or a novel word (New Label) is heard with one of those objects
  (the hypothesis on Same trials, another on Switch and New Label
  trials) among `n_referents - 1` novel ones.

- **Experiment 3.** Word A, then word B, are each heard with
  `n_referents` objects; on the next trial A is heard with one of A's
  objects (the target) and one of B's (the competitor), each of which
  was or was not the learner's hypothesis, plus `n_referents - 2` novel
  objects.

With `mu = 0` the Same and Switch predictions equal
[`yf2015_predict()`](https://www.kachergis.com/XSLmodels/reference/yf2015_predict.md)'s
Integrated model (while every strength is at most 1), New Label trials
are at chance, and Experiment 3's competitor has no effect. With
`mu > 0` learners avoid a familiar object for a new word (New Label
trials) and an object they associate with another word (Experiment 3's
competitors), and more so for objects they hypothesized.

The model's `sampling` setting doesn't matter here: the exposure guess
is conditioned on.

## See also

[`yf2015()`](https://www.kachergis.com/XSLmodels/reference/yf2015.md),
[`yf2015_predict()`](https://www.kachergis.com/XSLmodels/reference/yf2015_predict.md)

## Examples

``` r
mod <- yf2015(sigma = .57, lambda = .17, gamma = 1.62, mu = 1)
yf2015_paradigm(mod, data.frame(n_referents = 4, interval = 2,
                                trial_type = c("Same", "Switch", "New Label")))
#>   n_referents interval trial_type  p_target p_competitor
#> 1           4        2       Same 0.8655680           NA
#> 2           4        2     Switch 0.4047920           NA
#> 3           4        2  New Label 0.2133245           NA
yf2015_paradigm(mod, data.frame(n_referents = 2,
                                trial_type = c("Switch vs. Same", "Switch vs. Switch")))
#>   n_referents        trial_type  p_target p_competitor
#> 1           2   Switch vs. Same 0.8917425    0.1082575
#> 2           2 Switch vs. Switch 0.8733480    0.1266520
```
