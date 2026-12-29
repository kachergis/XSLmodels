# Yurovsky & Frank (2015) multiple-referent tracking experiments

Trial-level data from the three experiments of Yurovsky & Frank (2015),
*An integrative account of constraints on cross-situational learning*,
Cognition, 145, 53-62
([doi:10.1016/j.cognition.2015.07.013](https://doi.org/10.1016/j.cognition.2015.07.013)
), from <https://github.com/dyurovsky/XSIT-MIN>. Adults on Mechanical
Turk heard each of 8 novel words twice. On a word's first (exposure)
trial they saw several novel objects and guessed its referent; its
second (test) trial came some trials later and contained one object from
the exposure trial among novel ones: the one they chose (Same), one they
didn't (Switch), or one they didn't with a new word (New Label).
Above-chance choices on Switch trials show that learners remember more
than their single hypothesis.

## Usage

``` r
yurovsky_frank2015
```

## Format

A list of two tibbles.

`exp12`: Experiments 1 and 2, one row per test trial (15,992), 8 per
participant (4 Same and 4 Switch or New Label):

- experiment:

  1 (Same and Switch trials; 1196 participants) or 2 (Same and New Label
  trials; 803 participants).

- subject:

  Participant ID (unique across experiments).

- n_referents:

  Objects per trial: 2, 3, 4 or 8 (between subjects).

- interval:

  Trials from a word's exposure trial to its test trial: 1
  (back-to-back), 2, 4 or 8 (between subjects). One more than the number
  of intervening trials, as in the paper's analyses and model.

- trial_type:

  `Same`, `Switch` or `New Label`.

- item:

  The word (1-8).

- trial:

  The test trial's position in the session.

- chose_repeated:

  Whether the participant chose the object repeated from the exposure
  trial (the correct choice on Same and Switch trials; the original
  `correct` column).

- rt:

  Response time (ms).

`exp3`: Experiment 3 (the paper's Appendix), one row per test trial
(1892). Each test trial for a word A showed one of A's exposure-trial
objects (the target) and one of the intervening word B's (the
competitor), plus 2 novel objects in the 4-referent condition:

- subject:

  Participant ID.

- n_referents:

  2 or 4 (between subjects).

- trial_type:

  Target vs. competitor: e.g. `Switch vs. Same`, a target the
  participant did not choose for A against a competitor they did choose
  for B.

- target, competitor:

  `Same` (chosen on its exposure trial) or `Switch` (not chosen).

- item:

  The word.

- correct:

  Chose the target.

- familiar:

  Chose the competitor.

- rt:

  Response time (ms).

- in_both_conditions:

  One of 8 workers who took both the 2- and the 4-referent version. The
  paper reports 231 4-referent participants, not the 239 here, so it
  presumably meant to exclude their 4-referent session; they are kept,
  as in its analyses.

## Source

<https://github.com/dyurovsky/XSIT-MIN> (`data/`); see
`data-raw/add_yurovsky_frank2015.R` and
`data-raw/YurovskyFrank2015/PROVENANCE.md`, which also reports a
reproduction of the paper's analyses.

## Details

Unlike the package's other datasets these are not
[xslData](https://www.kachergis.com/XSLmodels/reference/xslData-class.md)
objects: which object reappears depends on each participant's own guess,
and each word is tested at a fixed interval during training rather than
in a final test. Model them with the paper's closed-form models,
[`yf2015_predict()`](https://www.kachergis.com/XSLmodels/reference/yf2015_predict.md)
and
[`yf2015_fit()`](https://www.kachergis.com/XSLmodels/reference/yf2015_fit.md),
or run the trial-level
[`yf2015()`](https://www.kachergis.com/XSLmodels/reference/yf2015.md)
model through the paradigm with
[`yf2015_paradigm()`](https://www.kachergis.com/XSLmodels/reference/yf2015_paradigm.md).
Registered in
[xsl_holdout_datasets](https://www.kachergis.com/XSLmodels/reference/xsl_holdout_datasets.md)
as not scorable by
[`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md).

## See also

[`yf2015_fit()`](https://www.kachergis.com/XSLmodels/reference/yf2015_fit.md),
[`yf2015_predict()`](https://www.kachergis.com/XSLmodels/reference/yf2015_predict.md),
[`yf2015_paradigm()`](https://www.kachergis.com/XSLmodels/reference/yf2015_paradigm.md)

## Examples

``` r
d <- yurovsky_frank2015$exp12
# proportion choosing the repeated referent, by condition
with(d, tapply(chose_repeated, list(n_referents, trial_type), mean))
#>        Same    Switch New Label
#> 2 0.8916828 0.7443182 0.3062201
#> 3 0.8599010 0.6258333 0.2402439
#> 4 0.8359375 0.4510309 0.2010582
#> 8 0.7550302 0.2011785 0.0937500
```
