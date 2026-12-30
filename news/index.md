# Changelog

## XSLmodels (development version)

### New features

- Per-learner scoring of stochastic models:
  `xslControl(scoring = "per_learner")`. Each of the `n_sim` simulated
  learners answers the test alone, and
  [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)’s
  prediction is the mean of their choice probabilities, as for a sample
  of participants. A learner with no strength for any of an item’s
  alternatives guesses uniformly.
  - The default, `scoring = "summed"`, is unchanged: it applies choice
    to the learners’ summed associations, which weights learners by
    strength and drops learners who know none of the alternatives. On
    the filtering conditions (`filt*`),
    [`propose_but_verify()`](https://www.kachergis.com/XSLmodels/reference/propose_but_verify.md)
    and
    [`guess_and_test()`](https://www.kachergis.com/XSLmodels/reference/guess_and_test.md)
    then predict perfect accuracy on every item, because only learners
    whose hypothesis is on display count.
  - It applies on every scoring path: with and without a `test`,
    multi-block designs, `ch_dec` and `phi`, and both likelihood
    objectives, which use the mean choice distribution.
    [`xsl_fit()`](https://www.kachergis.com/XSLmodels/reference/xsl_fit.md)
    and the group and cross-validated fitting functions take it through
    `control`. Deterministic models give identical results under either
    setting.
  - [`softmax_rl()`](https://www.kachergis.com/XSLmodels/reference/softmax_rl.md)’s
    learners choose by the softmax rule, with inverse temperature
    `beta`, that they learn with. Summed scoring uses Luce choice for
    this model and ignores `beta` at test. Custom models can do the same
    by naming their inverse temperature in
    [`xslMod()`](https://www.kachergis.com/XSLmodels/reference/xslMod-class.md)’s
    new `softmax_param`.
  - Learners are scored as they are simulated, so their matrices are
    never all in memory at once.
  - [`choice_probabilities()`](https://www.kachergis.com/XSLmodels/reference/choice_probabilities.md)
    accepts a list of simulated learners’ matrices and averages their
    choice probabilities.
- New dataset `yurovsky_frank2015`: trial-level data from the three
  experiments of Yurovsky & Frank (2015, *Cognition*), in which adults
  guess a novel word’s referent among 2-8 objects and are tested 1-8
  trials later with the object they chose (Same), one they did not
  choose (Switch), or one they did not choose with a new word (New
  Label). Experiments 1 and 2 have 1999 participants; Experiment 3 (the
  paper’s Appendix) has 465. Which object is tested depends on each
  participant’s own guess, so the data are tibbles rather than
  `xslData`, registered in `xsl_holdout_datasets` as not scorable by
  [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md).
  See `data-raw/add_yurovsky_frank2015.R`.
- New
  [`yf2015_predict()`](https://www.kachergis.com/XSLmodels/reference/yf2015_predict.md)
  and
  [`yf2015_fit()`](https://www.kachergis.com/XSLmodels/reference/yf2015_fit.md):
  the paper’s Integrated model of attention and memory in
  cross-situational learning, and its two special cases, statistical
  accumulation and single-referent tracking.
  [`yf2015_fit()`](https://www.kachergis.com/XSLmodels/reference/yf2015_fit.md)
  fits them by maximum likelihood, by default to Experiment 1, and
  scores the predictions for every condition, as in the paper’s Table 3.
- New
  [`yf2015()`](https://www.kachergis.com/XSLmodels/reference/yf2015.md):
  a trial-by-trial version of the paper’s Integrated model that runs on
  any `xslData`. Each time a word is heard it picks a hypothesized
  referent and lays down memory traces with every object present,
  weighted by attention `sigma` to the hypothesis. Traces decay as a
  power function of time (`lambda`), and strength `gamma` scales them.
  With `sampling = FALSE` it encodes its expected traces, which is
  deterministic and fast enough for fitting. An optional
  mutual-exclusivity strength `mu` makes guesses avoid objects already
  associated with other words.
  - New
    [`yf2015_paradigm()`](https://www.kachergis.com/XSLmodels/reference/yf2015_paradigm.md)
    runs it through the paper’s experiments. With `mu = 0` it reproduces
    [`yf2015_predict()`](https://www.kachergis.com/XSLmodels/reference/yf2015_predict.md)’s
    Same and Switch predictions exactly. With `mu > 0` it also predicts
    below-chance New Label choices and Experiment 3’s competitor
    effects, which the paper’s model does not cover.
  - Two new registry entries fit it in mean-field mode: `yf2015`, with
    `mu` fixed at 0, and `yf2015_me`, with `mu` free.
- A remember-or-guess choice rule for any model: new
  [`remember_guess()`](https://www.kachergis.com/XSLmodels/reference/remember_guess.md).
  A learner recalls a referent with probability equal to its association
  strength, and otherwise guesses among the alternatives. Unlike Luce
  choice and softmax, it depends on the number of alternatives.
  [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
  uses it for a model whose parameters include
  `choice_rule = "remember_guess"` (and optionally `mu`), and
  [`get_perf()`](https://www.kachergis.com/XSLmodels/reference/get_perf.md),
  [`predict_referent()`](https://www.kachergis.com/XSLmodels/reference/predict_referent.md),
  [`mafc_test()`](https://www.kachergis.com/XSLmodels/reference/mafc_test.md)
  and
  [`choice_probabilities()`](https://www.kachergis.com/XSLmodels/reference/choice_probabilities.md)
  gain `rule` and `mu` arguments. Luce choice remains the default, so
  other models are unchanged.
- `data-raw/YurovskyFrank2015/PROVENANCE.md` reports a reproduction of
  the paper’s analyses. The statistics and Table 3 reproduce, but the
  original model-fitting code passed Stan the conditions transposed
  (each condition’s data was scored as the condition with its number of
  referents and interval swapped). Fit to correctly labelled data, the
  models’ r² values and ranking barely change, but the parameter
  estimates and likelihoods do: the integrated model has sigma = .57,
  lambda = .17, gamma = 1.62 (the transposed fit gives .60, .18, 1.50).
  [`yf2015_fit()`](https://www.kachergis.com/XSLmodels/reference/yf2015_fit.md)
  fits the correctly labelled data.

### Dataset changes

- Three conditions in `xsl_datasets` are corrected. **This changes fits
  of every model involving conditions 204, 224 and 225.** Their human
  data (`accuracy`, `response_matrix`, `n_subj`) are unchanged. See
  `data-raw/fix_204_224_225.R`.
  - `204` (3x4 +6o) now has a `test` offering objects 1-18 for each
    word. Models were scored among all 24 objects, including the 6 extra
    objects that have no word (19-24), but Kachergis & Yu (2013) report
    an 18AFC test, and none of the 360 human responses is to an extra
    object.
  - `224` (3x3): objects 10 and 12 were exchanged between trials 26 and
    36, so words 10 and 12 each appeared once without their object.
    Every trial now shows its words’ objects, as in the order file and
    in the conditions built from the same trials (214 and 218).
  - `225` (2x2): trial 32 showed object 13 with words 3 and 5. It is now
    object 3, as in the conditions built from the same trials (212, 213,
    216 and 217).
- The descriptions of `1olap3tr_contr`, `temp_cont_1olap2tr_contr` and
  `temp_cont_2olap2tr_contr` no longer say that they reorder the
  original 4x4 schedule, with which they share no trial. Their data are
  unchanged.

### Bug fixes

- [`get_perf()`](https://www.kachergis.com/XSLmodels/reference/get_perf.md),
  and so
  [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
  on data without a `test`, gave wrong accuracies when training contains
  more distinct words than objects, e.g. when only the first trials of
  an experiment are used, or on `rollins_corpus` and `fm_corpus`. Words
  beyond the last object were given another word’s association divided
  by their own total, which could exceed 1, sometimes with the warning
  “longer object length is not a multiple of shorter object length”.
  They now get 0, as under `rule = "remember_guess"`: their referent is
  not among the alternatives, so no choice is correct.
  - [`fazly()`](https://www.kachergis.com/XSLmodels/reference/fazly.md)
    with a `theta`,
    [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md)
    and
    [`softmax_rl()`](https://www.kachergis.com/XSLmodels/reference/softmax_rl.md)
    have the same fix for the accuracies they compute themselves, which
    [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
    returns in `responses`.
    [`softmax_rl()`](https://www.kachergis.com/XSLmodels/reference/softmax_rl.md)
    gave `NA`.
  - Results on data with at least as many objects as words, including
    every condition in `xsl_datasets`, are unchanged. So are association
    matrices, and the corpus F-scores computed from them.
- [`uncfam_sampling()`](https://www.kachergis.com/XSLmodels/reference/uncfam_sampling.md),
  and
  [`uncfam_general()`](https://www.kachergis.com/XSLmodels/reference/uncfam_general.md)
  with finite `K`, no longer stop with “missing value where TRUE/FALSE
  needed” when the training data contain only one distinct word,
  e.g. the first trials of an experiment with one word per trial. They
  also no longer stop when training contains several words but only one
  distinct object.
  [`uncfam_sampling()`](https://www.kachergis.com/XSLmodels/reference/uncfam_sampling.md)
  again gives the results it gave before it became a wrapper around
  [`uncfam_general()`](https://www.kachergis.com/XSLmodels/reference/uncfam_general.md)’s
  model (a regression in 0.5.0).
  - The rest of the family
    ([`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md),
    [`uncfam_gamma()`](https://www.kachergis.com/XSLmodels/reference/uncfam_gamma.md),
    [`uncfam_elimination()`](https://www.kachergis.com/XSLmodels/reference/uncfam_elimination.md),
    [`uncfam_attention()`](https://www.kachergis.com/XSLmodels/reference/uncfam_attention.md))
    shares the fix: one distinct object no longer stops them, and one
    distinct word no longer gives a “Recycling array of length 1”
    warning.
- [`pursuit()`](https://www.kachergis.com/XSLmodels/reference/pursuit.md)
  and
  [`uncfam_predictive()`](https://www.kachergis.com/XSLmodels/reference/uncfam_predictive.md)
  gave wrong results, without an error, when the training data contain
  only one distinct word.
  [`pursuit()`](https://www.kachergis.com/XSLmodels/reference/pursuit.md)
  always took the first object listed as the word’s first referent,
  instead of choosing at random among the equally good ones.
  [`uncfam_predictive()`](https://www.kachergis.com/XSLmodels/reference/uncfam_predictive.md)
  used the word’s uncertainty in place of each object’s, so it learned
  far too much per trial.
- [`pursuit()`](https://www.kachergis.com/XSLmodels/reference/pursuit.md),
  [`propose_but_verify()`](https://www.kachergis.com/XSLmodels/reference/propose_but_verify.md)
  and
  [`guess_and_test()`](https://www.kachergis.com/XSLmodels/reference/guess_and_test.md)
  no longer stop when a trial has several words and training contains
  only one distinct object.
- These three fixes change results only for training with one distinct
  word or one distinct object. Fits to `xsl_datasets` and
  `kachergis_priming` are unchanged.
- [`propose_but_verify()`](https://www.kachergis.com/XSLmodels/reference/propose_but_verify.md)
  proposed a new random referent on one-word trials even when it had
  just confirmed its hypothesis, so a learner could hold several
  hypotheses for a word. It now keeps and strengthens a confirmed
  hypothesis, as it already did on trials with several words, and holds
  at most one per word. **This changes
  [`propose_but_verify()`](https://www.kachergis.com/XSLmodels/reference/propose_but_verify.md)’s
  fits to `xsl_datasets`**, through its four conditions with one word
  per trial (`211`, `215`, `221` and `222`); its predictions for the
  other 43 are unchanged. Its results also change for other training
  with one-word trials, including `koehne2013`, `rollins_corpus` and
  `fm_corpus`. Earlier fits of this model should be rerun.

## XSLmodels 0.5.0

CRAN release: 2026-11-10

This release adds choice-level likelihood fitting, multi-block
(learning-trajectory) designs, the `kachergis_priming` trajectories,
[`uncfam_general()`](https://www.kachergis.com/XSLmodels/reference/uncfam_general.md),
which nests the
[`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md)
family, canonical options for
[`rescorla_wagner()`](https://www.kachergis.com/XSLmodels/reference/rescorla_wagner.md)
and
[`kalman_filter()`](https://www.kachergis.com/XSLmodels/reference/kalman_filter.md),
and a softmax choice rule for any model. It also corrects several
datasets and models, so **most results differ from 0.4.0**:

- Fits to `xsl_datasets` change for every model: its filtering,
  frequency / contextual-diversity and 4AFC conditions were corrected,
  two duplicate conditions were dropped, and the Suanda (2014) and
  Koehne (2013) condition means moved to held-out datasets (see Dataset
  changes). It now has 47 conditions, all with item-level accuracy and a
  `response_matrix`.
- The registry’s fitting bounds changed, so
  [`get_group_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_group_model_fit.md)
  and
  [`get_crossvalidated_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_crossvalidated_model_fit.md)
  search a different space.
- [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md)
  now follows Tilles & Fontanari (2013),
  [`rescorla_wagner()`](https://www.kachergis.com/XSLmodels/reference/rescorla_wagner.md)
  applies each object’s prediction error to that object (it had reduced
  to co-occurrence counting), and
  [`bayesian_decay()`](https://www.kachergis.com/XSLmodels/reference/bayesian_decay.md)
  applies its choice exponent on conditions with a test.

### New features

- [`rescorla_wagner()`](https://www.kachergis.com/XSLmodels/reference/rescorla_wagner.md)
  and
  [`kalman_filter()`](https://www.kachergis.com/XSLmodels/reference/kalman_filter.md)
  gain options that restore the canonical forms of these models. The
  defaults reproduce the current models exactly.
  - `outcomes = "all"` (both models) treats every object as an outcome
    on every trial, with target 1 (or lambda) if present and 0 if
    absent, as in Rescorla & Wagner (1972). A word’s associations with
    objects that are absent when it is heard then weaken: discriminative
    learning (Ramscar et al., 2010).
  - `cues = "objects"`
    ([`rescorla_wagner()`](https://www.kachergis.com/XSLmodels/reference/rescorla_wagner.md))
    reverses the direction of prediction, so objects predict words, as
    in Ramscar et al.’s (2010) feature-label ordering account.
  - `covariance = "full"`
    ([`kalman_filter()`](https://www.kachergis.com/XSLmodels/reference/kalman_filter.md))
    is the Kalman filter of the associative-learning literature (Dayan &
    Kakade, 2001; Kruschke, 2008). Each object has a weight vector over
    words with a full covariance, the present words share one prediction
    error, and co-present words’ weights become negatively correlated,
    giving backward blocking and explaining away. The default filter is
    one independent filter per word-object pair, which can’t make
    associations interact.
  - `phi` (both models) replaces Luce choice with a softmax choice rule
    with inverse temperature `phi`. Softmax is defined for the negative
    associations these models can learn.
- A softmax choice rule for any model:
  [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
  scores a model with a `phi` parameter by softmax over its (mean)
  associations, on every scoring path and in the likelihoods, as it
  already applies `ch_dec`. New
  [`softmax_weights()`](https://www.kachergis.com/XSLmodels/reference/softmax_weights.md)
  gives the weights, and
  [`choice_probabilities()`](https://www.kachergis.com/XSLmodels/reference/choice_probabilities.md)
  gains `phi`.
- Three new registry entries fit these variants with a softmax choice
  rule: `rescorla_wagner_softmax`, `rescorla_wagner_discriminative`
  (absent objects as outcomes) and `kalman_filter_full` (full
  covariance, absent objects as outcomes). Group-fit to `xsl_datasets`,
  each fits about as well as
  [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md)
  (weighted SSE .57, .61 and .56, against .56 for
  [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md)
  and 1.63 for
  [`baseline()`](https://www.kachergis.com/XSLmodels/reference/baseline.md)
  and the defaults under Luce choice). Softmax alone brings
  [`baseline()`](https://www.kachergis.com/XSLmodels/reference/baseline.md)
  to .88.
- Models can be fit and scored by choice-level likelihood rather than by
  SSE on accuracy.
  [`xslControl()`](https://www.kachergis.com/XSLmodels/reference/xslControl-class.md)
  gains `objective` and `lapse`.
  - `objective = "binomial"` scores how many participants got each test
    item right.
  - `objective = "multinomial"` scores which object each participant
    chose, using the full confusion matrices in `response_matrix`.
  - `lapse` (default .01, used only by the likelihoods) mixes in uniform
    guessing among an item’s alternatives, so a model that is certain
    doesn’t get an infinitely bad fit when someone chooses otherwise.
    Naming `"lapse"` in
    [`xsl_fit()`](https://www.kachergis.com/XSLmodels/reference/xsl_fit.md)’s
    `free` fits it, as does `fit_lapse = TRUE` in
    [`get_group_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_group_model_fit.md)
    and
    [`get_crossvalidated_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_crossvalidated_model_fit.md).
  - With a likelihood objective,
    [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
    returns each condition’s `loglik` and the total `loglik` and `nll`.
    [`xsl_fit()`](https://www.kachergis.com/XSLmodels/reference/xsl_fit.md)
    minimizes `nll` and reports `loglik`, `n_obs`, `k`, `aic` and `bic`.
    [`cross_validated_group_fits()`](https://www.kachergis.com/XSLmodels/reference/cross_validated_group_fits.md)
    adds in-sample and held-out `train_nll` and `test_nll`.
  - The default, `objective = "sse"`, is unchanged.
- [`choice_probabilities()`](https://www.kachergis.com/XSLmodels/reference/choice_probabilities.md)
  gives, for each test item, the alternatives offered, the model’s
  probability of choosing each, and how many participants chose each.
  The correct alternative’s probability is exactly the accuracy
  [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
  scores.
- Multi-block designs, in which the same training sequence is repeated
  with a test after each repetition (learning trajectories). An
  `xslData`‘s `accuracy` can now be a matrix with one row per block, and
  its `response_matrix` a list with one matrix per block.
  [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
  scores block `b` on a run trained on `b` repetitions of the sequence.
  This works for every model, including batch models and those without a
  `reps` loop, and with test specifications and both likelihood
  objectives. For every deterministic model with a `reps` loop, the
  result is exactly what continuous training records after each block.
  The fit’s `perf` has one row per block, `sse` and `loglik` sum over
  blocks, and `blocks` holds each block’s fit.
  [`choice_probabilities()`](https://www.kachergis.com/XSLmodels/reference/choice_probabilities.md)
  gains `block`. Each block is a separate run, so for stochastic models
  the blocks’ predictions come from independent simulated learners.
- New dataset `kachergis_priming`: three 4-block learning trajectories
  (164 participants), each studying one sequence four times with an
  18AFC test after each block. Two of the sequences are `xsl_datasets`
  conditions (`3_x8_369_4x4`, `freq369-3x3loCD`), with different
  participants; the third is the original 4x4 sequence. Registered in
  `xsl_holdout_datasets`. See `data-raw/add_kachergis_priming.R`.
- Every `xsl_datasets` condition now carries a `response_matrix`: for
  each test item, the number of participants choosing each object. This
  is the full confusion matrix behind `accuracy`, which it reproduces
  exactly, so models can be fit to which objects learners chose (e.g. by
  multinomial likelihood) rather than only to proportion correct. It is
  extracted from the raw response files (`data-raw/raw_responses.R`,
  `data-raw/fix_freqcd_add_responses.R`).
  `data-raw/extract_response_matrices.R` reports how each condition was
  matched to its raw data.
- Added
  [`uncfam_general()`](https://www.kachergis.com/XSLmodels/reference/uncfam_general.md),
  a single biased associative model that nests the
  [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md)
  family, so variants can be compared as nested models (fix or free
  parameters) rather than as separate functions. A pair’s share of the
  trial’s weight is `M^gamma * exp(B * (U(w) + U(o)))` (normalized over
  the trial), plus `eps` times elimination support, and the trial’s
  weight is scaled by `(relative object entropy)^kappa`; finite `K`
  replaces deterministic allocation with sampled attention. Its defaults
  reproduce
  [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md).
  Setting `gamma = 0`, `uncertainty = "novelty"`, a free `gamma`, a free
  `eps`, `kappa = 1` or a finite `K` reproduces, respectively,
  `uncfam(variant = "uncertainty-only")`, `uncfam(variant = "novelty")`,
  [`uncfam_gamma()`](https://www.kachergis.com/XSLmodels/reference/uncfam_gamma.md),
  [`uncfam_elimination()`](https://www.kachergis.com/XSLmodels/reference/uncfam_elimination.md),
  [`uncfam_attention()`](https://www.kachergis.com/XSLmodels/reference/uncfam_attention.md)
  and
  [`uncfam_sampling()`](https://www.kachergis.com/XSLmodels/reference/uncfam_sampling.md).
  Each reproduces the original exactly (to the last bit, and draw for
  draw for sampling) on all 47 `xsl_datasets` conditions; this is
  checked in `tests/testthat/test-uncfam_general.R`.
  [`uncfam_predictive()`](https://www.kachergis.com/XSLmodels/reference/uncfam_predictive.md)
  is not nested, since its prediction-error update is unnormalized.
  Registered in
  [`show_models()`](https://www.kachergis.com/XSLmodels/reference/show_models.md)/`xsl_model_registry()`,
  fitting `X, B, C, gamma, eps, kappa` with `K = Inf`. It also has an
  optional short-term trace: with `rho > 0`, every update also goes into
  a second matrix that decays by `Cs` per trial, and familiarity becomes
  `(M + rho * S)^gamma`, so recently strengthened pairings draw extra
  attention. Uncertainty, elimination and test performance still use
  `M`, and `rho = 0` (the default) is unchanged.
- [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md),
  [`uncfam_gamma()`](https://www.kachergis.com/XSLmodels/reference/uncfam_gamma.md),
  [`uncfam_elimination()`](https://www.kachergis.com/XSLmodels/reference/uncfam_elimination.md),
  [`uncfam_attention()`](https://www.kachergis.com/XSLmodels/reference/uncfam_attention.md)
  and
  [`uncfam_sampling()`](https://www.kachergis.com/XSLmodels/reference/uncfam_sampling.md)
  are now thin wrappers around
  [`uncfam_general()`](https://www.kachergis.com/XSLmodels/reference/uncfam_general.md)’s
  model, replacing about 450 lines of duplicated code. Their results are
  identical to the last bit, and draw for draw for
  [`uncfam_sampling()`](https://www.kachergis.com/XSLmodels/reference/uncfam_sampling.md).
  This was checked on all 47 `xsl_datasets` conditions over two training
  blocks and with a start matrix, and a stored reference
  (`tests/testthat/fixtures/uncfam_family_reference.rds`) keeps it
  checked. Their parameters, names and the registry are unchanged.
  - [`uncfam_sampling()`](https://www.kachergis.com/XSLmodels/reference/uncfam_sampling.md)
    now records performance after every training block (`control$reps`),
    like the rest of the family, rather than only after the last. It
    also now applies `control$test_noise`.
  - [`uncfam_general()`](https://www.kachergis.com/XSLmodels/reference/uncfam_general.md)
    now declares support for `control$start_matrix`, which it already
    used.
- [`xsl_fit()`](https://www.kachergis.com/XSLmodels/reference/xsl_fit.md),
  [`cross_validated_group_fits()`](https://www.kachergis.com/XSLmodels/reference/cross_validated_group_fits.md),
  [`get_group_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_group_model_fit.md)
  and
  [`get_crossvalidated_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_crossvalidated_model_fit.md)
  gain `n_restarts` and `seed`. `n_restarts` keeps the best of several
  DEoptim runs, and `$restarts` reports every run’s best SSE. Some
  models’ objectives have poor basins that single runs often land in:
  about a third of single runs for
  [`uncfam_predictive()`](https://www.kachergis.com/XSLmodels/reference/uncfam_predictive.md).
  The group and cross-validated helpers default to the model’s registry
  setting: 5 restarts for `uncfam_predictive`, 3 for `tilles`,
  otherwise 1. `seed` makes fits reproducible.
- [`update_params()`](https://www.kachergis.com/XSLmodels/reference/update_params.md)
  and the fitting functions accept `free`, the names of the parameters
  being fit, so any subset of a model’s parameters can be fit with the
  rest fixed. Previously only the leading parameters could be fit.
  Fitted `bestmem` is now named by parameter. Every registry entry names
  its free parameters.
- [`show_models()`](https://www.kachergis.com/XSLmodels/reference/show_models.md)
  now lists every model in the registry. This adds four variants used in
  the model comparison paper: `uncfam_novelty`,
  `uncfam_uncertainty_only`, `uncfam_strength` (familiarity only,
  `B = 0`) and `fazly_threshold`.

### Dataset changes

- The 12 filtering conditions in `xsl_datasets` (`filt*E_*L`; Kachergis,
  Yu, & Shiffrin, 2012) were scored wrongly, and held only half their
  tests. Each word co-occurs in training with both its own object and
  its partner’s object (e.g. w1 with o1 and o7). It was tested twice,
  once with the partner object absent (AtoA, measuring w1-o1) and once
  with its own object absent (AtoB, measuring w1-o7). `xsl_datasets`
  held only the AtoA accuracies, scored as a choice among all 12
  objects, so a model’s association with the absent partner object
  counted against it, and `filt0E_*` (symmetric pairs) was capped at .5.
  Each condition now has 24 test items scored by
  [`mafc_test()`](https://www.kachergis.com/XSLmodels/reference/mafc_test.md):
  the 12 AtoA items, then the 12 AtoB items. In the raw data, no
  participant ever chose the absent object on either test. Two
  participants in each `*_6L` condition had test codes shifted by 6, and
  are now excluded (`n_subj` 27 -\> 23; the stored 27 was a per-word
  count inflated by the miscoding), which changes those conditions’ AtoA
  accuracies slightly. **This changes all fits involving these
  conditions.** See `data-raw/fix_filtering_tests.R` and
  [`?xsl_datasets`](https://www.kachergis.com/XSLmodels/reference/xsl_datasets.md).
- The frequency / contextual-diversity conditions in `xsl_datasets` are
  rebuilt from the original analysis data
  (`data-raw/data/freqCD_item_data.Rdata`), giving exact accuracies and
  correct sample sizes. **This changes fits involving these
  conditions.**.
  - The stored accuracies were right, but `n_subj` had been attached to
    the wrong conditions. It is now 104 (was 26) for `freq369-3x3hiCD`,
    66 (62) for `freq369_36mx`, 40 (66) for `freq369_39mx` and 62 (40)
    for `cont_div6-12`.
  - `3_x8_369_4x4` and `freq369-3x3loCD` had been pooled with the first
    test block of the “priming” experiments. Those participants trained
    on the same sequences but were tested four times, and the pooled
    values could not be reproduced. Both conditions now hold only their
    original experiments: `n_subj` 30 (was 74) and 34 (was 102), with
    item accuracies changing by up to .27 and .51.
  - Two duplicate conditions are dropped, leaving 54 conditions (was 56;
    47 after the move below):
    - `orig_3x3` was condition `224` (same training, identical
      accuracies from the same 36 participants) with `n_subj` 104.
    - `orig_4x4`’s 26 original participants are a subset of condition
      `223`’s 77, and its training sequence differs from `223`’s only in
      words 4 and 16 trading places between trials 11 and 24.
  - See `data-raw/fix_freqcd_add_responses.R`.
- Two 4AFC conditions in `xsl_datasets` listed test alternatives that
  participants were not shown. **This changes fits of every model
  involving conditions 211 and 214.** See `data-raw/fix_4afc_tests.R`.
  - `214` (3x4 6/8 4AFC): 175 of its 648 human responses, on all 18
    words, were to objects not among the listed alternatives. All of
    them are among condition `213`’s alternatives for the same word (and
    no other condition’s), so 214’s participants were evidently tested
    with 213’s displays. 214’s `test` is now 213’s. Its `accuracy` and
    `response_matrix` are unchanged.
  - `211` (1x3 6/18 4AFC), word 17: the alternatives listed object 17
    twice and omitted foil 2, which participants chose; now
    `c(17, 16, 5, 2)`.
  - Every human response in `xsl_datasets` is now to one of its item’s
    listed alternatives (checked in `tests/testthat/test-data.R`).
- The Suanda, Mugwanya & Namy (2014) and Koehne, Trueswell &
  Gleitman (2013) conditions moved from `xsl_datasets` to new standalone
  held-out datasets, `suanda2014` and `koehne2013`, registered in
  `xsl_holdout_datasets`, as in the original CogSci bake-off. Only their
  condition-level mean accuracies are available, so they can’t inform
  item-level group or cross-validated fits; they’re for testing
  generalization of mean accuracy. `xsl_datasets` now has 47 conditions,
  all with item-level accuracy and a `response_matrix`. See
  `data-raw/move_condition_means_to_holdout.R`.
- `xslData`‘s validator now expects one `accuracy` value (and one
  `response_matrix` row) per test item, i.e. per test trial when `test`
  is given, rather than per word. The filtering conditions’ 24-item
  tests failed the old check.
- [`mafc_test()`](https://www.kachergis.com/XSLmodels/reference/mafc_test.md)
  (and `xslData` test specifications) accept an optional `correct`
  element giving each test trial’s correct object; it defaults to the
  tested word’s own object, as before.

### Bug fixes

- [`rescorla_wagner()`](https://www.kachergis.com/XSLmodels/reference/rescorla_wagner.md)
  applied each trial’s prediction errors to the wrong associations. The
  errors, one per present object, were added to the trial’s word x
  object submatrix as a vector, which R recycles down the columns, so
  word i received the error for the trial’s i-th object, for every
  object on the trial. Because training files list each trial’s words
  and objects in matching order, each word got its own referent’s error
  added equally to all the trial’s objects. Luce choice over its
  associations was then exactly its co-occurrence proportion, which is
  why
  [`rescorla_wagner()`](https://www.kachergis.com/XSLmodels/reference/rescorla_wagner.md)
  predicted the same accuracies as
  [`baseline()`](https://www.kachergis.com/XSLmodels/reference/baseline.md)
  in most designs. Each object’s error now goes to that object’s
  associations, matching a cell-by-cell implementation of Rescorla &
  Wagner (1972) (`tests/testthat/test-rescorla_wagner.R`), and cue
  competition works (e.g. blocking). **This changes all
  [`rescorla_wagner()`](https://www.kachergis.com/XSLmodels/reference/rescorla_wagner.md)
  results and fits.** Fit to `xsl_datasets`, the corrected model still
  ends up close to
  [`baseline()`](https://www.kachergis.com/XSLmodels/reference/baseline.md)
  (its learning rate goes to near 0, where it counts co-occurrences),
  because it learns only about objects present on a trial.
- **The registry’s fitting bounds now match the model comparison
  paper’s** (xsl-bakeoff `fits/v05/specs.R`), so
  [`get_group_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_group_model_fit.md)
  and
  [`get_crossvalidated_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_crossvalidated_model_fit.md)
  search the same space. **This changes their results.**.
  - The uncfam family: X in \[.001, 5\], B in \[.1, 15\] and C in \[.5,
    1\]. Previously X was in \[.01, .5\] and B in \[.8, 1\], which
    excluded
    [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md)’s
    own optimum (B ~ 14 on `xsl_datasets`).
  - [`fazly()`](https://www.kachergis.com/XSLmodels/reference/fazly.md):
    lambda in \[1e-10, 2\], beta in \[2, 20000\].
  - [`bayesian_decay()`](https://www.kachergis.com/XSLmodels/reference/bayesian_decay.md):
    each parameter in \[1e-5, 10\].
  - [`propose_but_verify()`](https://www.kachergis.com/XSLmodels/reference/propose_but_verify.md),
    [`guess_and_test()`](https://www.kachergis.com/XSLmodels/reference/guess_and_test.md)
    and
    [`pursuit()`](https://www.kachergis.com/XSLmodels/reference/pursuit.md):
    lower bounds just above 0.
  - [`rescorla_wagner()`](https://www.kachergis.com/XSLmodels/reference/rescorla_wagner.md)
    now fits `beta`, `C` and `lambda` with `alpha` fixed at 1, since
    `alpha` and `beta` only enter as a product.
- [`multi_sampling()`](https://www.kachergis.com/XSLmodels/reference/multi_sampling.md)’s
  registry bounds were attached to the wrong parameters. Its parameters
  are ordered (C, X, B, K), but the bounds were written for (X, B, C,
  K), so decay `C` was fit in \[.01, .5\].
- [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md)
  now follows Tilles & Fontanari (2013) in three places where it
  departed from the paper. It matches an independent, literal
  transcription of the paper’s eqs 1-13 and procedure
  (`tests/testthat/helper-tilles-literal.R`) to 1e-12 on all 47
  `xsl_datasets` conditions, including at the parameter bounds. **This
  changes all
  [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md)
  results and fits.**.
  - Eq 7’s `alpha` is recomputed before every trial for every word seen
    so far, as the paper’s procedure (p. 4) specifies. Words absent from
    a trial use it in eqs 12-13. They used to keep the `alpha` from the
    last trial they appeared on, and a word seen only on trial 1 kept
    `alpha_0`.
  - Eqs 1 and 2 count objects. The paper’s contexts have C words and C
    objects. In the conditions with more objects than words (19 of 47,
    `201`-`222`), eq 1 divided by the number of words and eq 2 by the
    number of new words, so a word’s associations summed to as much as
    3.95 rather than 1 (eq 10). When a new word appears with no new
    objects (73 trials in 15 conditions, where its referent was shown
    earlier as a foil), eq 2’s `b` share now goes to all of the trial’s
    objects; it used to be dropped.
  - When a word has no association with any of the objects that eq 5 (or
    eq 11) is proportional to, the flux is distributed evenly over them,
    as the paper first describes eq 5. It used to be dropped, so the
    word’s associations summed to less than 1 (in condition `206` at any
    parameters, and in most of the 3x4-type conditions at `b = 1`).
  - Every word’s associations now sum to 1 at all parameters in \[0,
    1\], bounds included, so `b = 1` and `x = alpha_0 = 1` no longer
    stop with “no associations left”.
  - At the v05 group-fit parameters (x = .129, b = .124, `alpha_0` =
    .9855), SSE over the 47 conditions is .6466 (.6399 with only the eq
    7 normalization fix below, .6125 before either), and model accuracy
    changes by up to .135 for a word. Refitting with v05’s settings
    gives SSE .6061 at x = .124, b = .129, `alpha_0` = .979, the same as
    with only the eq 7 fix (.6060).
- [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md)’s
  eq 7 now normalizes the entropy of a word’s associations to \[0, 1\],
  as Tilles & Fontanari (2013) specify, by dividing
  [`shannon_entropy()`](https://www.kachergis.com/XSLmodels/reference/shannon_entropy.md)
  (in bits) by `log2(n_o)` rather than by `log(n_o)` in nats. The
  mismatch came from the original 2013 implementation, so the published
  [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md)
  results ran on it too. **This changes all
  [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md)
  results and fits**, except at `alpha_0 = 1`, where eq 7’s alpha is 1
  whatever the entropy. Because alpha now stays in \[`alpha_0`, 1\],
  [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md)
  gives valid probabilities at every interior parameter vector. On all
  47 `xsl_datasets` conditions at 1682 parameter vectors, all 72944 runs
  with x, b and `alpha_0` in (0, 1) were valid, including the 23808 that
  had stopped with “associations became negative” (see below), and no
  association went negative even transiently. The only remaining stops
  were the boundary cases `b = 1` and `x = alpha_0 = 1`, which no longer
  occur (see above). At the v05 group-fit parameters (x = .129, b =
  .124, `alpha_0` = .985), SSE over the 47 conditions rises from .6125
  to .6399. Refitting gives .6060 at almost the same parameters (x =
  .129, b = .126, `alpha_0` = .979). When only one object has been seen,
  eq 7’s normalized entropy is now 0 instead of 0/0.
- [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md)
  no longer returns NaN, or fails with “missing value where TRUE/FALSE
  needed” inside
  [`shannon_entropy()`](https://www.kachergis.com/XSLmodels/reference/shannon_entropy.md),
  at small `alpha_0`. Instead it stops with a clear error,
  `tilles(): associations became negative by trial ...`. The cause is eq
  7, carried over from the original 2013 implementation: it normalizes
  entropy in bits (`log2`) by `log(n_o)` in nats. Its uncertainty term
  can then reach `1/log(2)` (about 1.44) rather than 1, so `alpha` falls
  below 0 when `alpha_0` is below about .31. Eqs 8-13 can then push
  associations negative, and the next eq 7 entropy of a negative row is
  NA.
  [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md)
  now stops when a word’s associations are negative at its next eq 7
  (where NaN used to start), or when final associations are negative
  (previously returned silently as negative probabilities). Separately,
  at the boundary values `b = 1` (a novel word appearing with no novel
  objects gets no association) and `x = alpha_0 = 1`, a word could be
  left with no associations, giving the same NA (no longer, see above);
  this stopped with
  `tilles(): word ... has no associations left by trial ...`. Every run
  that returned finite, nonnegative associations is unchanged, bit for
  bit. This was checked on all 47 `xsl_datasets` conditions at 553
  parameter vectors, including every one in the v05 refit’s error log.
  Fitting already scored errors and NA results as an infinitely bad fit,
  so fits change only where
  [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md)
  previously returned negative probabilities, which are now also scored
  as infinitely bad. The normalization itself is corrected in the entry
  above, so small `alpha_0` no longer causes this; the checks remain for
  parameters outside \[0, 1\] and for the boundary cases.
- [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md)
  no longer errors on training data with a single trial. Its trial loop
  was `for (t in 2:length(data$words))`, which for one trial is `2:1` =
  `c(2, 1)` and indexed a nonexistent second trial. Results with two or
  more trials are unchanged.
- [`bayesian_decay()`](https://www.kachergis.com/XSLmodels/reference/bayesian_decay.md)’s
  choice exponent `ch_dec` was ignored on conditions with a `test` (the
  4AFC conditions 211-214 and the 12 filtering conditions):
  [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
  applied it as a power choice rule only on the
  [`get_perf()`](https://www.kachergis.com/XSLmodels/reference/get_perf.md)
  path, while
  [`mafc_test()`](https://www.kachergis.com/XSLmodels/reference/mafc_test.md)
  scored test trials with plain Luce choice.
  [`predict_referent()`](https://www.kachergis.com/XSLmodels/reference/predict_referent.md)
  and
  [`mafc_test()`](https://www.kachergis.com/XSLmodels/reference/mafc_test.md)
  gain a `d` argument (the choice exponent; `NULL`, the default, leaves
  associations unchanged), and
  [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
  passes a model’s `ch_dec` to both paths. **This changes
  [`bayesian_decay()`](https://www.kachergis.com/XSLmodels/reference/bayesian_decay.md)
  fits involving any of these 16 conditions.** Models without `ch_dec`
  are unchanged, bit for bit.
- [`get_tp()`](https://www.kachergis.com/XSLmodels/reference/get_tp.md),
  [`get_fscore()`](https://www.kachergis.com/XSLmodels/reference/get_fscore.md),
  and so
  [`get_roc()`](https://www.kachergis.com/XSLmodels/reference/get_roc.md),
  [`plot_roc()`](https://www.kachergis.com/XSLmodels/reference/get_roc.md)
  and
  [`get_roc_max()`](https://www.kachergis.com/XSLmodels/reference/get_roc.md),
  read a gold lexicon’s numeric word and object ids as matrix positions
  rather than labels, scoring the wrong cells whenever a matrix’s labels
  weren’t 1..n in order (matrices from
  [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
  are, so its results were unaffected). They now index by label.
- [`get_roc()`](https://www.kachergis.com/XSLmodels/reference/get_roc.md)
  returned NA at every threshold (and
  [`get_roc_max()`](https://www.kachergis.com/XSLmodels/reference/get_roc.md)
  `-Inf`, with a warning) for a matrix with any all-zero row, a word
  with no associations, which models such as
  [`pursuit()`](https://www.kachergis.com/XSLmodels/reference/pursuit.md)
  and
  [`propose_but_verify()`](https://www.kachergis.com/XSLmodels/reference/propose_but_verify.md)
  often leave. Such a word now selects no referent.

## XSLmodels 0.4.0

CRAN release: 2026-10-18

### New Features

- Added
  [`uncfam_elimination()`](https://www.kachergis.com/XSLmodels/reference/uncfam_elimination.md),
  a variant of
  [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md)
  with learning by elimination (mutual exclusivity). Each on-trial
  pair’s mutual confidence `P(o|w) * P(w|o)` is computed from the
  current associations, and a pair gets *elimination support* to the
  extent that the trial’s other words and objects are already accounted
  for by each other. That support, weighted by a free parameter `eps`,
  is added to
  [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md)’s
  familiarity-and-uncertainty share of the trial’s associative weight
  before renormalizing; `eps = 0` reproduces
  [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md)
  exactly. In
  [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md),
  an already-known pair on a trial draws weight *away* from the trial’s
  other pairs; with elimination, knowing one word directs learning to
  the remaining word-object pairing. Motivated by the initial-accuracy
  experiment, where learners were more accurate on an initially
  mis-paired word the more of its study trials it shared with an
  initially accurate word. Registered in
  [`show_models()`](https://www.kachergis.com/XSLmodels/reference/show_models.md)/`xsl_model_registry()`
- Added
  [`uncfam_gamma()`](https://www.kachergis.com/XSLmodels/reference/uncfam_gamma.md),
  a variant of
  [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md)
  that decouples familiarity’s contribution to a trial’s attentional
  allocation from uncertainty’s.
  [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md)’s
  allocation weight is `exp(B * entropy) * assocs` – entropy gets a free
  exponent (`B`), but familiarity (`assocs`) enters linearly with an
  implicit weight of 1 and no free parameter of its own.
  [`uncfam_gamma()`](https://www.kachergis.com/XSLmodels/reference/uncfam_gamma.md)
  adds one parameter, `gamma`, raising familiarity to a free power
  instead (`assocs^gamma`); `gamma = 1` reproduces
  [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md)
  exactly. Cross-validated against all of `xsl_datasets`, it beats plain
  [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md)
  in every fold of a 5-fold split (mean test SSE 0.48 vs. 0.56), with a
  best-fit `gamma` around 0.3 (familiarity’s pull *dampens* with
  diminishing returns). A separate analysis fitting this same
  free-`gamma` substrate to active cross-situational word learning
  (learners choosing which items to see named next, rather than a fixed
  passive sequence) instead found a best-fit `gamma` around 2
  (amplified, not dampened) – see
  [`?uncfam_gamma`](https://www.kachergis.com/XSLmodels/reference/uncfam_gamma.md)
  for the full comparison
- Added
  [`minerva2()`](https://www.kachergis.com/XSLmodels/reference/minerva2.md),
  [`todam()`](https://www.kachergis.com/XSLmodels/reference/todam.md),
  and [`rem()`](https://www.kachergis.com/XSLmodels/reference/rem.md),
  three distributed/episodic memory models ported from standalone
  prototypes that predated this package (Hintzman’s MINERVA2, 1984/1986;
  Murdock’s TODAM, 1982; Shiffrin & Steyvers’ REM, 1997) and were never
  wired into it or tested. All three represent words/objects as random
  feature vectors rather than tallying a single word-by-object
  association, and turn their native similarity/odds score into a
  Luce-choice-ready matrix via an exponentiated (`X`-temperature) or
  likelihood-ratio-based choice rule so they plug into
  [`get_perf()`](https://www.kachergis.com/XSLmodels/reference/get_perf.md)/[`mafc_test()`](https://www.kachergis.com/XSLmodels/reference/mafc_test.md)
  like every other model here. Porting surfaced real bugs in the
  prototypes, fixed along the way (see each model’s `@details`/source
  comments):
  [`minerva2()`](https://www.kachergis.com/XSLmodels/reference/minerva2.md)‘s
  prototype compared a 2D echo-content vector against D-dim object
  vectors (silent recycling, not an error) instead of just the echo’s
  object half;
  [`todam()`](https://www.kachergis.com/XSLmodels/reference/todam.md)’s
  prototype computed trial-1 attention weights as `cos_sim(item, 0)` =
  NaN, poisoning memory from the first trial on, and both
  [`todam()`](https://www.kachergis.com/XSLmodels/reference/todam.md)
  prototypes called the long-removed `as.real()`;
  [`rem()`](https://www.kachergis.com/XSLmodels/reference/rem.md)’s
  prototype never actually implemented REM at all (it declared a
  geometric feature-vector generator but its model/test functions were
  an unmodified copy of the MINERVA2 prototype’s continuous-Gaussian
  code) –
  [`rem()`](https://www.kachergis.com/XSLmodels/reference/rem.md) here
  is a fresh adaptation of Shiffrin & Steyvers’ storage/odds equations
  to this package’s associative task. Benchmarking (see
  [`?minerva2`](https://www.kachergis.com/XSLmodels/reference/minerva2.md)/[`?todam`](https://www.kachergis.com/XSLmodels/reference/todam.md)/[`?rem`](https://www.kachergis.com/XSLmodels/reference/rem.md)
  performance notes) found
  [`rem()`](https://www.kachergis.com/XSLmodels/reference/rem.md)’s raw
  per-simulation likelihood-ratio odds span several orders of magnitude
  (a lucky match on one rare feature value can dominate), which would
  otherwise let a single lucky simulation hijack
  [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)’s
  sum-across-simulations aggregation;
  [`rem()`](https://www.kachergis.com/XSLmodels/reference/rem.md) now
  row-normalizes each simulation’s choice weights before returning them.
  All three are registered in
  [`show_models()`](https://www.kachergis.com/XSLmodels/reference/show_models.md)/`xsl_model_registry()`,
  fitting only their choice-rule temperature (`X`) or storage parameters
  (`g`, `u`, `c`) by default – `D`/`w` (feature-vector dimensionality)
  are fixed representational hyperparameters, not free cognitive
  parameters. Speed varies widely: on the full `xsl_datasets` (53
  conditions) at `n_sim = 500`,
  [`minerva2()`](https://www.kachergis.com/XSLmodels/reference/minerva2.md)
  takes ~30s,
  [`todam()`](https://www.kachergis.com/XSLmodels/reference/todam.md) ~8
  min, and
  [`rem()`](https://www.kachergis.com/XSLmodels/reference/rem.md) ~20
  min –
  [`todam()`](https://www.kachergis.com/XSLmodels/reference/todam.md)/[`rem()`](https://www.kachergis.com/XSLmodels/reference/rem.md)
  are impractical to
  [`xsl_fit()`](https://www.kachergis.com/XSLmodels/reference/xsl_fit.md)
  at full DEoptim settings (`NP = 100, itermax = 100` would be tens of
  thousands of evaluations) without sharply reducing
  `n_sim`/`NP`/`itermax`, as the package’s own fitting examples already
  do for slow models
- Added 3 more temporal-contiguity conditions to `xsl_datasets` from
  Kachergis, Yu, & Shiffrin (2009) – the same paper behind the existing
  `1_max_temp_spat_cont_orig`/`4_no_spat_orig_max_tc` conditions.
  `data-raw/XSL-dataset-fields.csv` documented 6 “overlap” conditions (3
  matched pairs of a control and non-control order at the same overlap
  degree) that were never pulled in; only the 3 control-order ones
  (`1olap3tr_contr`, `temp_cont_1olap2tr_contr`,
  `temp_cont_2olap2tr_contr`) have real subject-level accuracy data
  findable anywhere in the repo (in `data-raw/agg_data/x13_1-21.txt`,
  per `export_data.R`’s own comments mapping its generic condition
  labels to these named orders). The other 3 have order files but no
  discoverable human data, and are deliberately left out rather than
  guessed. See `data-raw/add_temporal_contiguity_overlap.R`
- Added a fifth standalone dataset, `benitez2020` (a named list of 7
  `xslData` objects, one per condition x age-group combination) from
  Benitez et al. (2020), “The temporal structure of naming events
  differentially affects children’s and adults’ cross-situational word
  learning” (data: osf.io/2hmxr).
  `data-raw/Benitez2020-rep/Benitez2020_XSLdata_extraction.R` already
  extracted training orders, 2AFC test trials, and response-count
  matrices from the raw OSF data but stopped short of building `xslData`
  objects (a literal `# ToDo` in the file); `data-raw/add_benitez2020.R`
  picks up from there. 8 symmetric word-object pairs, 12 training
  trials, 8-item 2AFC test; unlike the other standalone datasets, real
  per-word accuracy is recoverable directly from the provided response
  matrices (not just an overall mean) – structurally it could join
  `xsl_datasets` directly, but is kept standalone by choice, as held-out
  generalization-test data (see `xsl_holdout_datasets`)
- Added `xsl_holdout_datasets`, a registry of every dataset in the
  package that is *not* part of `xsl_datasets` and therefore never seen
  by
  [`get_group_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_group_model_fit.md)/[`get_crossvalidated_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_crossvalidated_model_fit.md)
  – i.e. everything available for testing a fitted model’s
  generalization to genuinely held-out data, along with how to score
  each one (most need a different scoring approach than `xsl_datasets`’s
  standard diagonal convention, which is exactly why they’re standalone;
  `benitez2020` and `kachergis_initial_accuracy` are the two
  directly-scorable exceptions, kept out of the fitting pool
  specifically to serve as held-out data)
- Added a fourth standalone dataset, `vlach_debrock2017` (Vlach &
  DeBrock, 2017, *Journal of Memory and Language*, “Remember dax?
  Relations between children’s cross-situational word learning, memory,
  and language abilities”). 12 symmetric word-object pairs, 2 pairs per
  training trial, 36 trials, with pairs varying in whether their 6
  repetitions are massed or spaced (n = 47 children, ages 2-5). The
  source only reports an overall mean/SD across all pairs and
  participants, not a per-word breakdown, so `accuracy` is `NA`
  throughout rather than fabricated – kept standalone (not part of
  `xsl_datasets`) for the same reason as
  `kachergis2012_highlighting`/`gangwani2011_category`. See
  [`?vlach_debrock2017`](https://www.kachergis.com/XSLmodels/reference/vlach_debrock2017.md)
  and `data-raw/add_vlach_debrock2017.R`
- Added a third standalone dataset, `gangwani2011_category` (Experiment
  1 of Gangwani, Kachergis & Yu, “Simultaneous Cross-situational
  Learning of Category and Object Names”; an undergraduate-journal
  version is Gangwani & Kachergis, *Indiana Undergraduate Journal of
  Cognitive Science* 5, 2010). A hierarchical design: each training
  trial shows 2 objects and names 3 words – the two objects’ own 1-to-1
  names plus one 1-to-many “category” label naming those two objects and
  two others seen on other trials – so every object carries both a basic
  name and a category label, and the paper’s finding is that learners
  violate mutual exclusivity by learning both. A named list of three
  `xslData` objects (one per training block: ad hoc / natural / ad hoc),
  sharing one 36-trial co-occurrence schedule. Its 15 x 12 (word x
  object) association matrix breaks `xslData`’s diagonal-scoring
  convention the same way `kachergis2012_highlighting` does, so it is
  kept standalone; score it with `score_gangwani2011_category()` in the
  new `tests/bakeoff_comparison/gangwani2011_category_fit.R`, which
  reads 12-AFC name accuracy, 3-AFC category accuracy, and the paper’s
  headline ME-violation measure straight off any model’s matrix. See
  [`?gangwani2011_category`](https://www.kachergis.com/XSLmodels/reference/gangwani2011_category.md)
  and `data-raw/add_gangwani2011_category.R`

### Other changes

- `control$start_matrix` is no longer silently ignored. Only some models
  initialized from it; the rest dropped it without warning (so e.g. a
  familiarization phase passed as a start matrix simply vanished for
  them). Models now declare `supports_start_matrix` in
  [`xslMod()`](https://www.kachergis.com/XSLmodels/reference/xslMod-class.md),
  and
  [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
  errors if a start matrix is given to one that doesn’t, or if it
  doesn’t match the training data’s dimensions.
  [`baseline()`](https://www.kachergis.com/XSLmodels/reference/baseline.md),
  [`decay()`](https://www.kachergis.com/XSLmodels/reference/decay.md),
  [`rescorla_wagner()`](https://www.kachergis.com/XSLmodels/reference/rescorla_wagner.md),
  [`softmax_rl()`](https://www.kachergis.com/XSLmodels/reference/softmax_rl.md),
  [`uncfam_sampling()`](https://www.kachergis.com/XSLmodels/reference/uncfam_sampling.md),
  and
  [`multi_sampling()`](https://www.kachergis.com/XSLmodels/reference/multi_sampling.md)
  now support it, joining the
  [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md)
  family,
  [`propose_but_verify()`](https://www.kachergis.com/XSLmodels/reference/propose_but_verify.md),
  and
  [`pursuit()`](https://www.kachergis.com/XSLmodels/reference/pursuit.md).
  The remaining models
  ([`fazly()`](https://www.kachergis.com/XSLmodels/reference/fazly.md),
  [`guess_and_test()`](https://www.kachergis.com/XSLmodels/reference/guess_and_test.md),
  [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md),
  [`bayesian_decay()`](https://www.kachergis.com/XSLmodels/reference/bayesian_decay.md),
  [`kalman_filter()`](https://www.kachergis.com/XSLmodels/reference/kalman_filter.md),
  [`fgt2009()`](https://www.kachergis.com/XSLmodels/reference/fgt2009.md)/[`fgt2009_rsa()`](https://www.kachergis.com/XSLmodels/reference/fgt2009_rsa.md),
  [`minerva2()`](https://www.kachergis.com/XSLmodels/reference/minerva2.md)/[`todam()`](https://www.kachergis.com/XSLmodels/reference/todam.md)/[`rem()`](https://www.kachergis.com/XSLmodels/reference/rem.md))
  have no single association matrix a start matrix maps onto (or would
  need a model-specific convention, e.g. a variance as well as a mean),
  so prior learning should be passed to them as training trials, as
  `kachergis_initial_accuracy` does. A custom model built with
  [`xslMod()`](https://www.kachergis.com/XSLmodels/reference/xslMod-class.md)
  must set `supports_start_matrix = TRUE` to receive one. Runs without a
  start matrix are unchanged

### Documentation

- The main vignette now covers every model and dataset added since 0.3.0
  ([`uncfam_gamma()`](https://www.kachergis.com/XSLmodels/reference/uncfam_gamma.md),
  [`uncfam_elimination()`](https://www.kachergis.com/XSLmodels/reference/uncfam_elimination.md),
  [`minerva2()`](https://www.kachergis.com/XSLmodels/reference/minerva2.md)/[`todam()`](https://www.kachergis.com/XSLmodels/reference/todam.md)/[`rem()`](https://www.kachergis.com/XSLmodels/reference/rem.md);
  `vlach_debrock2017`, `benitez2020`, `xsl_holdout_datasets`), and adds
  two sections: passing prior learning to a model as training trials
  vs. a `start_matrix`, and testing a fitted model’s generalization on
  the held-out datasets. Its description of the dataset structure used
  field names (`trials`, `objs`, `perf`) that no longer exist – so its
  [`create_cooc_matrix()`](https://www.kachergis.com/XSLmodels/reference/create_cooc_matrix.md)
  example was silently printing an empty matrix – and said words/objects
  must be referred to by index, which no longer holds

### Bug Fixes

- [`xsl_fit()`](https://www.kachergis.com/XSLmodels/reference/xsl_fit.md)
  with a parallel DEoptim backend
  (`DEoptim.control(parallelType = "parallel")`) silently returned
  `bestval = Inf` when `control` was passed as a variable
  (e.g. `ctrl <- xslControl(n_sim = 100); xsl_fit(..., control = ctrl)`):
  `control` was never forced, so the objective shipped to the worker
  processes carried an unevaluated promise that each worker tried to
  evaluate in its own empty global environment, every evaluation
  errored, and the error was converted to `Inf`. `control` is now forced
  before fitting, and
  [`xsl_fit()`](https://www.kachergis.com/XSLmodels/reference/xsl_fit.md)
  warns when every evaluation of a fit failed instead of returning an
  all-`Inf` result silently. Serial fits were unaffected.
- [`create_cooc_matrix()`](https://www.kachergis.com/XSLmodels/reference/create_cooc_matrix.md)
  looped over the number of distinct *words* rather than the number of
  trials: with more words than trials it errored, and with fewer
  (e.g. its own documented example, `xsl_datasets[[1]]`: 18 words, 36
  trials) it silently tallied only the first trials. It also indexed by
  raw label (the same issue as
  [\#14](https://github.com/kachergis/XSLmodels/issues/14)). Both fixed;
  [`plot_training_trials()`](https://www.kachergis.com/XSLmodels/reference/plot_training_trials.md)
  now indexes by label too. No model uses either function, so no fits
  change
- [`propose_but_verify()`](https://www.kachergis.com/XSLmodels/reference/propose_but_verify.md)
  and
  [`pursuit()`](https://www.kachergis.com/XSLmodels/reference/pursuit.md)
  drew new hypotheses with `sample(tr_o, ...)`. On a trial with a single
  object, `tr_o` is one value, and when that value is an integer `k`,
  R’s `sample(k, n)` draws from `1:k` rather than returning `k` – so a
  word seen alone with an object usually hypothesized a *different*
  object, one not even on the trial
  ([`propose_but_verify()`](https://www.kachergis.com/XSLmodels/reference/propose_but_verify.md)
  hypothesized the right object ~1/8 of the time in an 8-object toy).
  Both now index into `tr_o`
  (`tr_o[sample.int(length(tr_o), n, replace = TRUE)]`, as
  [`guess_and_test()`](https://www.kachergis.com/XSLmodels/reference/guess_and_test.md)
  already did). No `xsl_datasets` condition has single-object trials, so
  fits to it are unchanged; `kachergis_initial_accuracy` (18
  single-object familiarization trials per condition),
  `kachergis2012_highlighting`’s words-as-cues condition (28 trials
  naming two words with one object), and the naturalistic corpora
  (`rollins_corpus`, `fm_corpus`) are affected. Integer-labelled data
  (e.g. `kachergis_initial_accuracy`) was affected before this release
  too; the corpora were not – they reached these models as string
  labels, for which [`sample()`](https://rdrr.io/r/base/sample.html)
  behaves as intended – until
  [\#14](https://github.com/kachergis/XSLmodels/issues/14) began handing
  models integer positions, so for the corpora this is a regression in
  0.4.0.
- Models indexed their association matrices by raw word/object value
  (`m[tr_w, tr_o]`) rather than by position in the sorted vocabulary,
  which is only correct for labels that are exactly `1..N`
  ([\#14](https://github.com/kachergis/XSLmodels/issues/14)): a
  vocabulary with a gap crashed (“subscript out of bounds”), and a raw
  value that still fell in range silently updated the wrong row. Fixed
  once, in
  [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md):
  models now receive each dataset’s words/objects as positions, and the
  original labels are restored on the returned matrix, `perf`, and
  trajectory. Test trials are scored by label, and a `start_matrix` with
  dimnames is aligned to the data by label. Checked against every
  registry model on every bundled dataset (23 models x 75 datasets,
  fixed seed): 1721 of 1725 runs are bit-identical, including all of
  `xsl_datasets` and the standalone datasets, whose labels are already
  `1..N`. The 4 that differ are
  [`propose_but_verify()`](https://www.kachergis.com/XSLmodels/reference/propose_but_verify.md)
  and
  [`pursuit()`](https://www.kachergis.com/XSLmodels/reference/pursuit.md)
  on `rollins_corpus`/`fm_corpus`, where the fix corrects a real error:
  both compared a column *position* against the trial’s object *labels*,
  which can never match for character labels, so on the corpora every
  hypothesis was treated as disconfirmed and none was ever verified.
  (Handing these models integer positions also exposed the single-object
  [`sample()`](https://rdrr.io/r/base/sample.html) bug above on the same
  corpora; both fixes are needed for correct corpus results.) The
  `propose_but_verify` and `pursuit` results previously in
  `tests/bakeoff_comparison/corpus_report.md` were therefore invalid
  (including pursuit’s reported collapse on FM); the report and
  [`vignette("corpora")`](https://www.kachergis.com/XSLmodels/articles/corpora.md)
  have been rerun on the fixed code
- [`uncfam_predictive()`](https://www.kachergis.com/XSLmodels/reference/uncfam_predictive.md)
  now caps associations at `beta` (1), its stated maximum, as well as
  flooring them at 0. Its unnormalized update could overshoot far above
  `beta` on a word’s first exposure: the prediction error is then
  ~`beta`, and it is scaled by `exp(B * entropy)` of the word’s row,
  which
  [`update_known()`](https://www.kachergis.com/XSLmodels/reference/update_known.md)
  spreads over every object seen so far – so a word first seen after
  many others could reach an association in the thousands in a single
  trial (e.g. ~4600 for the 18th of 18 sequentially introduced words at
  X = .8, B = 1.6, C = .7). That association then dominated the word’s
  row and collapsed its entropy, locking in the first pairing it was
  seen with; in the initial-accuracy study this made the model predict
  learners would choose an initially inaccurate word’s familiarization
  referent 3-4x as often as they did. **This changes
  [`uncfam_predictive()`](https://www.kachergis.com/XSLmodels/reference/uncfam_predictive.md)’s
  fits** wherever the overshoot occurred, including the corpus-fit gains
  reported for it in `tests/bakeoff_comparison/corpus_report.md` (not
  rerun here)
- [`get_perf()`](https://www.kachergis.com/XSLmodels/reference/get_perf.md)
  now treats negative associations as 0 before applying the Luce choice
  rule (as
  [`predict_referent()`](https://www.kachergis.com/XSLmodels/reference/predict_referent.md)
  already did), and answers a word whose associations are then all 0 at
  chance (`1 / ncol(m)`) rather than returning `NaN`. Error-driven
  models
  ([`rescorla_wagner()`](https://www.kachergis.com/XSLmodels/reference/rescorla_wagner.md),
  [`kalman_filter()`](https://www.kachergis.com/XSLmodels/reference/kalman_filter.md))
  can learn negative associations, for which `diag(m) / rowSums(m)` gave
  per-item “probabilities” outside \[0, 1\] – which DEoptim could
  exploit when fitting. In the initial-accuracy study, fitted
  [`rescorla_wagner()`](https://www.kachergis.com/XSLmodels/reference/rescorla_wagner.md)
  had negative associations for about half of participants and
  out-of-range predictions for 25 of 61. **This changes those models’
  fits** wherever negative associations occurred
- `kachergis_initial_accuracy` put the *familiarization* pairing on the
  diagonal (the `xslData` “correct referent” slot), but the experiment’s
  test-correct answer is always the *study* pairing. For every initially
  inaccurate item these differ, so any model’s accuracy on those items
  was actually its probability of choosing the wrong, familiarization
  object. Its per-item `accuracy` was also keyed by `init_word_ind` (the
  word originally familiarized with the tested word’s correct object)
  rather than by the tested word. Both are fixed: objects are now
  indexed by the word they are studied with, so the study pairing is the
  diagonal and an initially inaccurate word’s familiarization object is
  off-diagonal, and `accuracy` is keyed by the tested word. It now also
  excludes the 4 participants whose median test response time was under
  400 ms (as the accompanying manuscript does), leaving 34 High IA and
  27 Low IA participants.
  `tests/bakeoff_comparison/kachergis_initial_accuracy_fit.R` and
  `kachergis_initial_accuracy_persubject_fit.R` are updated and rerun
  accordingly
- `kachergis_initial_accuracy`’s familiarization trials were in
  word-index order; they now follow the order participants actually saw
  them (the same for every participant, recovered from the raw
  familiarization records). Order matters for the
  [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md)
  family, whose first-exposure update depends on how many objects have
  already been seen via
  [`update_known()`](https://www.kachergis.com/XSLmodels/reference/update_known.md)
  – for
  [`uncfam_predictive()`](https://www.kachergis.com/XSLmodels/reference/uncfam_predictive.md)
  it determined how far a word’s familiarization association overshot
  `beta` before the cap above. The bakeoff scripts are rerun accordingly

## XSLmodels 0.3.0

### New Features

- Added two new model variants of
  [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md):
  [`uncfam_attention()`](https://www.kachergis.com/XSLmodels/reference/uncfam_attention.md)
  (BAM+Attention), which scales a trial’s learning rate by that trial’s
  object uncertainty relative to the running mean (implementing Fitneva
  & Christiansen 2015’s system-level attention account), and
  [`uncfam_predictive()`](https://www.kachergis.com/XSLmodels/reference/uncfam_predictive.md)
  (BAM+Prediction), which replaces the normalized update rule with an
  item-level, Rescorla-Wagner-style prediction-error term (floored at 0
  to prevent the unnormalized update from diverging over trials)
- Added two standalone datasets, documented but deliberately not
  appended to `xsl_datasets`: `kachergis2012_highlighting` (Kachergis,
  2012, CogSci) and `kachergis_initial_accuracy` (an unpublished MTurk
  initial-accuracy manipulation). `kachergis2012_highlighting`‘s
  training trials are genuine simultaneous 2-cue trials (2 words + 1
  object, or 2 objects + 1 word, per trial, matching the paper’s Figure
  2), read directly from the real per-trial ordering file for the real
  N=67 dataset behind the paper’s published statistics – confirmed by
  reproducing its exact reported response proportions and chi-square
  values (an earlier version of this dataset, built from a different,
  superficially similar file before that real data was located, did not
  reproduce them, and has been replaced). Each condition replicates the
  classic 3-role highlighting structure (PE, PL, I) twice;
  words-as-cues’ PL items have their real target at a different index
  than their own word index, and its I items have two legitimate targets
  – neither fits `xslData`’s one-correct-object-per-word `accuracy`
  convention, so only its two PE items get a real accuracy value (the
  rest are `NA`). Objects-as-cues has no such issue and gets a real
  accuracy value for all 4 of its items. Because of the partial-NA
  accuracy vector, `kachergis2012_highlighting` is kept standalone: an
  `NA` would silently poison every other dataset’s aggregate fit in
  [`get_group_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_group_model_fit.md)/[`get_crossvalidated_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_crossvalidated_model_fit.md),
  which sum/average SSE across all of `xsl_datasets`.
  `kachergis_initial_accuracy` has no such blocker but is kept
  standalone for now. See their
  [`?help`](https://rdrr.io/r/utils/help.html) pages and
  `data-raw/add_kachergis2012_highlighting.R`/`add_kachergis_initial_accuracy.R`
  for full construction details, and
  `tests/bakeoff_comparison/kachergis2012_highlighting_fit.R` for a
  custom scorer that fits a model against all four of the paper’s
  reported proportions (PE-E, PL-L, I-E, I-L) directly off the
  association matrix, the way the paper’s own (non-package) fitting
  procedure did
- Added
  [`kalman_filter()`](https://www.kachergis.com/XSLmodels/reference/kalman_filter.md),
  a Kalman-filter generalization of
  [`rescorla_wagner()`](https://www.kachergis.com/XSLmodels/reference/rescorla_wagner.md)’s
  error-driven update: each word-object association is tracked as a
  Gaussian belief (mean and variance), giving an adaptive learning rate
  that starts high under uncertainty and shrinks with confidence, rather
  than a fixed rate (Dayan & Kakade, 2000; Kruschke, 2008)
- Added
  [`softmax_rl()`](https://www.kachergis.com/XSLmodels/reference/softmax_rl.md),
  a Q-learning-style reinforcement learning model. Unlike every other
  model in the package (which updates every word-object pair presented
  together on a trial), it makes a discrete choice per word – sampling a
  candidate referent from a softmax policy over its current values, then
  updating only that guess via a TD/delta-rule reward (1 if the guess
  was present in the scene, 0 otherwise). This mirrors
  [`propose_but_verify()`](https://www.kachergis.com/XSLmodels/reference/propose_but_verify.md)/[`pursuit()`](https://www.kachergis.com/XSLmodels/reference/pursuit.md)’s
  propose-and-verify logic but replaces their threshold-based
  keep/discard rules with graded value learning and explicit softmax
  exploration
- Added two naturalistic corpora imported from the wurwur package
  (github.com/mcfrank/wurwur), as standalone objects (not appended to
  `xsl_datasets`, which is scored by SSE against a human accuracy vector
  these don’t have): `rollins_corpus` – the CHILDES/Rollins corpus the
  Frank, Goodman & Tenenbaum (2009) model was fit to (619 mother-infant
  utterances, 416 words, 22 objects) – and `fm_corpus` – the larger
  Frank, Tenenbaum & Fernald corpus (4763 utterances, 1122 words, 30
  objects), which additionally carries the speaker’s hand-coded
  referential intention per utterance (`fm_corpus$intents`). Each is a
  list bundling the training `xslData` (`$data`) with a gold-standard
  lexicon (`$gold`, plus `$gold_variants` for FM) to be scored with
  [`get_fscore()`](https://www.kachergis.com/XSLmodels/reference/get_fscore.md)/[`get_roc()`](https://www.kachergis.com/XSLmodels/reference/get_roc.md)/[`get_tp()`](https://www.kachergis.com/XSLmodels/reference/get_tp.md)
  rather than SSE. Gaze/hand attentional cues in the FM source are not
  imported. See `data-raw/add_wurwur_corpora.R`
- Added
  [`predict_referent()`](https://www.kachergis.com/XSLmodels/reference/predict_referent.md),
  a model-agnostic trial-level prediction: given any model’s word-object
  matrix, a heard word, and the objects present, it returns the
  probability distribution over those objects
  (`P(object | word) proportional to m[word, object] * prior(object)`,
  normalized over the objects present) – the quantity to compare against
  a participant’s choice on a referent-selection trial. Supports a
  non-uniform `prior` (set an entry to 0 to remove an object the speaker
  has no epistemic access to) and a `pragmatic = TRUE` mode that
  resolves the objects with a one-step Rational Speech Act pragmatic
  listener
  ([`rsa_listener()`](https://www.kachergis.com/XSLmodels/reference/rsa_listener.md)/[`rsa_speaker()`](https://www.kachergis.com/XSLmodels/reference/rsa_listener.md),
  also exported), yielding strong mutual exclusivity when a heard word
  is lexically ambiguous and a competitor word names one of the
  candidates.
  [`mafc_test()`](https://www.kachergis.com/XSLmodels/reference/mafc_test.md)
  is now a thin wrapper over it (behavior unchanged; gains a `...`
  passthrough for `pragmatic`/`threshold`)
- Added
  [`fgt2009()`](https://www.kachergis.com/XSLmodels/reference/fgt2009.md)
  and
  [`fgt2009_rsa()`](https://www.kachergis.com/XSLmodels/reference/fgt2009_rsa.md),
  a pure-R port of the intentional Bayesian word-learning model of
  Frank, Goodman & Tenenbaum (2009) and its Rational Speech Act (RSA)
  pragmatic extension, from the Python package `wordlearn`
  (github.com/mcfrank/wurwur). Unlike every other model in the package –
  which tally word-object associations incrementally, trial by trial –
  this is a **batch** model: it does joint MCMC inference (blocked
  per-object Gibbs plus MI-biased single-edge Metropolis moves) over the
  whole corpus at once, asking which lexicon best explains *all* the
  data, so `xslFit$matrix` holds posterior edge marginals
  `P(word names object | corpus)` rather than a running tally. It
  therefore has no learning trajectory and ignores `control$reps`. The
  scoring kernel is verified to match the Python reference to numerical
  precision. `gamma`/`kappa` default to the values used for the
  analogous cross-situational simulation in the source package
  (`gamma = 1`, since every word in a controlled XSL experiment is a
  referential label). The lexicon-size prior `alpha` scales with corpus
  size and its fit-vs-`alpha` curve is single-peaked, so it is not wired
  into `xsl_model_registry()`’s DEoptim bounds like the other models;
  use the new
  [`fgt2009_sweep_alpha()`](https://www.kachergis.com/XSLmodels/reference/fgt2009_sweep_alpha.md)
  helper instead (which takes an optional `gold` argument to report the
  best-threshold F-score against a gold lexicon at each `alpha`, for
  corpora with no human accuracy vector)
- Added a vignette, “Running and fitting models on naturalistic
  corpora”, covering how to run any model on
  `rollins_corpus`/`fm_corpus`, score the learned matrix against a gold
  lexicon with
  [`get_fscore()`](https://www.kachergis.com/XSLmodels/reference/get_fscore.md)/[`get_roc()`](https://www.kachergis.com/XSLmodels/reference/get_roc.md)/[`get_roc_max()`](https://www.kachergis.com/XSLmodels/reference/get_roc.md),
  and choose
  [`fgt2009()`](https://www.kachergis.com/XSLmodels/reference/fgt2009.md)’s
  `alpha` by sweeping. It ends with a quick model comparison
  (`bayesian_decay` and `fazly` recover the gold lexicon best on both
  corpora, with `fgt2009` close behind and highest-precision). The
  comparison script and its outputs are in
  `tests/bakeoff_comparison/corpus_gold_comparison.R` (every model at
  registry defaults); a companion, `corpus_gold_fits.R`, fits each
  model’s parameters to each corpus (parallel DEoptim maximizing
  gold-lexicon F, since these corpora have no accuracy vector;
  [`fgt2009()`](https://www.kachergis.com/XSLmodels/reference/fgt2009.md)
  by an `alpha` sweep). Fitting lifts every model – dramatically for the
  ones whose registry defaults were tuned on controlled experiments
  (`tilles` +0.34, `uncfam_predictive` +0.15/+0.32) – and
  `bayesian_decay` fit to the FM corpus reaches F = 0.56.
  `tests/bakeoff_comparison/corpus_report.md` is a rendered write-up of
  all of this

### Other changes

- [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
  is now far more memory-frugal on long inputs (corpora). Previously it
  built the full list of every simulation’s `xslFit` – each carrying a
  word-by-object matrix *per training trial* – and only reduced them at
  the end, so a stochastic model on the 4763-utterance FM corpus at
  `n_sim = 50` needed tens of GB and simply failed. Now: (1) the
  per-trial trajectory (`xslFit$traj`) is only recorded when
  `xslControl(keep_traj = TRUE)` – it is off by default and is not used
  by any function in the package; (2)
  [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
  accumulates the summed matrix one simulation at a time rather than
  holding all `n_sim` at once; (3) the full per-simulation list
  (`fits[[i]]$sims`) is dropped unless `xslControl(keep_sims = TRUE)`,
  replaced by `fits[[i]]$responses`, a compact `n_sim` x n-words matrix
  of each simulated participant’s final per-word accuracy. `matrix`,
  `perf`, and `sse` are numerically unchanged.

### Performance

- [`uncfam_sampling()`](https://www.kachergis.com/XSLmodels/reference/uncfam_sampling.md)/[`multi_sampling()`](https://www.kachergis.com/XSLmodels/reference/multi_sampling.md):
  every trial was allocating two full `voc_sz x ref_sz` matrices and
  computing a full outer product, even though only the handful of cells
  at `[tr_w, tr_o]` are ever nonzero. Entropy, weighting, and the update
  are now computed on that small per-trial submatrix instead.
  Behaviour-preserving – the
  [`sample()`](https://rdrr.io/r/base/sample.html) call’s probability
  vector is still built at full `ref_sz` length (zero outside `tr_o`),
  so the RNG draw sequence, and therefore every existing fit, is
  unchanged. 1.17x faster on a small lab condition, 1.97x on
  `rollins_corpus` (bigger vocabularies benefit more, since that’s the
  dimension the fix targets)
- [`shannon_entropy()`](https://www.kachergis.com/XSLmodels/reference/shannon_entropy.md)
  computed `sum(p)` twice (once for the `<= 0` check, again for
  normalization); now computed once and reused
- [`update_known()`](https://www.kachergis.com/XSLmodels/reference/update_known.md)’s
  `which(...)`-based zero-filling replaced with direct logical-vector
  indexing, removing five [`which()`](https://rdrr.io/r/base/which.html)
  calls per trial

### Bug Fixes

- [`update_known()`](https://www.kachergis.com/XSLmodels/reference/update_known.md)
  computed `which(m[w, fam_objects] == 0)` – positions *within* the
  `fam_objects`-filtered subset – and then indexed `m[w, zeros]` as if
  those were absolute column positions, silently filling `startval` into
  the wrong cell whenever `fam_objects` (or `fam_words`, for the
  symmetric object-side fill) was a proper subset of all columns/rows –
  i.e. whenever some word or object was still wholly unfamiliar. Affects
  all 5 models that call it
  ([`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md),
  [`uncfam_attention()`](https://www.kachergis.com/XSLmodels/reference/uncfam_attention.md),
  [`uncfam_predictive()`](https://www.kachergis.com/XSLmodels/reference/uncfam_predictive.md),
  [`uncfam_sampling()`](https://www.kachergis.com/XSLmodels/reference/uncfam_sampling.md),
  [`multi_sampling()`](https://www.kachergis.com/XSLmodels/reference/multi_sampling.md)).
  In practice this only ever mis-set a handful of near-zero cells during
  early training that get overwritten by real learning signal soon after
  – verified to make no difference to the final matrix on any of
  `xsl_datasets`’ 53 conditions or `fm_corpus`, and a single cell’s
  `startval` on `rollins_corpus`. Fixed as part of the logical-indexing
  rewrite above.
- [`guess_and_test()`](https://www.kachergis.com/XSLmodels/reference/guess_and_test.md)
  errored (`if` with a zero- or multiple-length condition at the
  disconfirmation step) on any utterance that repeats a word – common in
  a naturalistic corpus, impossible in a controlled trial – because the
  repeated word was visited twice and the first pass could clear or
  double-set its hypothesis. It now de-duplicates a trial’s words and
  objects. Its disconfirmation check also compared a column *position*
  to the object *labels* (only equivalent when objects are labelled
  `1..N`), and it applied new hypotheses to `need_hypoths[w]` rather
  than the actual stored word `store[w]` (setting hypotheses for the
  wrong words whenever only a subset rolled below the storage
  threshold); both are fixed.
- [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md)
  coerced each trial’s words/objects with
  [`as.integer()`](https://rdrr.io/r/base/integer.html) (it indexes its
  state by position), turning any non-integer label into `NA` and
  leaving the matrix all-zero; it also never set `dimnames` on its
  matrix, so the result could not be scored against a gold lexicon by
  label. It now maps labels to positions with
  [`match()`](https://rdrr.io/r/base/match.html) and names its matrix.
  `xsl_datasets` results are unchanged (the labels there are already
  `1..N`).
- [`softmax_rl()`](https://www.kachergis.com/XSLmodels/reference/softmax_rl.md)
  checked its sampled guess against the trial’s objects with
  `proposal %in% tr_o`, comparing a column *position* (`1..ref_sz`)
  against the objects’ *labels*. For `xsl_datasets` the object labels
  are `1..N` so it happened to work, but on any dataset whose objects
  have non-integer (or non-contiguous) labels – e.g. either bundled
  corpus – every reward was 0 and the learned Q-matrix stayed
  identically zero. It now maps the objects present to positions
  (`match(tr_o, ref)`) before the check, and skips a trial with no
  objects present. `xsl_datasets` results are unchanged.
- [`uncfam_sampling()`](https://www.kachergis.com/XSLmodels/reference/uncfam_sampling.md)
  and
  [`multi_sampling()`](https://www.kachergis.com/XSLmodels/reference/multi_sampling.md)
  errored ([`sample()`](https://rdrr.io/r/base/sample.html): “too few
  positive probabilities”) on any dataset containing an utterance with
  no objects present – e.g. the ~320 non-referential utterances in
  `fm_corpus`, which made both models unable to run on a naturalistic
  corpus. Such a trial now leaves the association matrix unchanged apart
  from decay (as
  [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md)
  already did), by skipping the per-word sampling when its weights are
  all zero and only applying the normalized update when something was
  sampled. Behaviour on datasets without objectless trials (all of
  `xsl_datasets`) is unchanged.
- [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md)
  was essentially unfittable – three separate bugs (not the single one
  originally suspected) made a quick DEoptim search return `Inf` for
  every draw: (1) its `alpha` term was recomputed fresh every trial
  instead of persisting per-word across trials, so words absent from the
  current trial (needed by the “other old words” update) always had
  `alpha = NA`; (2) an internal matrix was sized `voc_sz x voc_sz`
  instead of `voc_sz x ref_sz`, a copy-paste bug that only breaks on
  asymmetric datasets (word count != object count); (3) a flux
  computation divided by a quantity that can legitimately be zero (a
  previously-seen word paired with an entirely new-to-it set of
  objects), producing `Inf * 0 = NaN`. One dataset failed on 100% of a
  40-draw sweep regardless of parameters before these fixes; after them,
  a 100-draw sweep shows a residual ~2% failure rate confined to extreme
  parameter-space tails, on par with other models’ known numerical edges

## XSLmodels 0.2.0

### New Features

- Added helper functions
  [`show_models()`](https://www.kachergis.com/XSLmodels/reference/show_models.md),
  [`show_datasets()`](https://www.kachergis.com/XSLmodels/reference/show_datasets.md),
  [`get_group_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_group_model_fit.md),
  and
  [`get_crossvalidated_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_crossvalidated_model_fit.md)
  (now actually exported and working)
- Re-implemented k-fold cross-validation
  ([`cross_validated_group_fits()`](https://www.kachergis.com/XSLmodels/reference/cross_validated_group_fits.md),
  [`get_train_test_split()`](https://www.kachergis.com/XSLmodels/reference/get_train_test_split.md))
  for the current `xslMod`/`xslData` architecture
- Added 9 new conditions to `xsl_datasets` (44 -\> 53): 2 from
  Kachergis, Yu, & Shiffrin (2009) (temporal contiguity), 3 from Suanda,
  Mugwanya, & Namy (2014), and 4 from Koehne, Trueswell, & Gleitman
  (2013)

### Bug Fixes

- [`xslData()`](https://www.kachergis.com/XSLmodels/reference/xslData-class.md)
  no longer rejects data with no `response_matrix` supplied – this was
  breaking the vignette, most function examples, and
  [`get_example_ambiguous_condition()`](https://www.kachergis.com/XSLmodels/reference/get_example_ambiguous_condition.md)/[`get_example_unambiguous_condition()`](https://www.kachergis.com/XSLmodels/reference/get_example_unambiguous_condition.md)
- [`get_group_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_group_model_fit.md)/[`get_crossvalidated_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_crossvalidated_model_fit.md)
  called
  [`uncfam_sampling()`](https://www.kachergis.com/XSLmodels/reference/uncfam_sampling.md),
  [`multi_sampling()`](https://www.kachergis.com/XSLmodels/reference/multi_sampling.md),
  [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md),
  and
  [`fazly()`](https://www.kachergis.com/XSLmodels/reference/fazly.md)
  with incorrect parameter names, causing them to error for those models
- [`update_params()`](https://www.kachergis.com/XSLmodels/reference/update_params.md)
  was dropping the parameter list’s names/type, which made
  [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
  error for every model except
  [`bayesian_decay()`](https://www.kachergis.com/XSLmodels/reference/bayesian_decay.md)
  whenever it was called after fitting (e.g. from
  [`xsl_fit()`](https://www.kachergis.com/XSLmodels/reference/xsl_fit.md)
  or cross-validation)
- [`xsl_fit()`](https://www.kachergis.com/XSLmodels/reference/xsl_fit.md)
  now treats a model erroring or returning `NA`/`NaN` SSE for a given
  parameter draw as an infinitely bad fit instead of aborting the whole
  optimization run
- Fixed
  [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md)
  mislabeling its model name as `"rescorla_wagner"`
- [`create_cooc_matrix()`](https://www.kachergis.com/XSLmodels/reference/create_cooc_matrix.md)
  test had an incorrect expected value
- [`plot_training_trials()`](https://www.kachergis.com/XSLmodels/reference/plot_training_trials.md)
  now gives an informative error if the optional `viridis`/`gganimate`
  packages aren’t installed, instead of a raw namespace-loading error
- [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
  checked `!is.null(dat$test)` to decide whether to use
  [`mafc_test()`](https://www.kachergis.com/XSLmodels/reference/mafc_test.md),
  but
  [`xslData()`](https://www.kachergis.com/XSLmodels/reference/xslData-class.md)’s
  `test` defaults to [`list()`](https://rdrr.io/r/base/list.html) (not
  `NULL`), so any dataset built without explicit test trials – including
  the package’s own
  [`get_example_ambiguous_condition()`](https://www.kachergis.com/XSLmodels/reference/get_example_ambiguous_condition.md)/[`get_example_unambiguous_condition()`](https://www.kachergis.com/XSLmodels/reference/get_example_unambiguous_condition.md)
  – was silently routed through `mafc_test(mat, list())`. That returned
  `numeric(0)` rather than erroring (an R quirk: `1:0` counts down
  instead of being empty, and `vec[i] <- numeric(0)` truncates the
  vector rather than erroring), producing a false `sse = 0` “perfect
  fit” with no warning. Now checks `length(dat$test) > 0`.
- [`guess_and_test()`](https://www.kachergis.com/XSLmodels/reference/guess_and_test.md)
  had an inverted guard clause (`if (length(which(m[w,]==1))) next`)
  that made its hypothesis-disconfirmation step permanently unreachable,
  since it was only reached for words that already have a stored
  hypothesis (guaranteeing the guard’s condition was always true).
  Hypotheses were therefore never disconfirmed once formed, silently
  disabling a core part of the model (“…on later encounters, learners
  attempt to retrieve this hypothesis from memory and test it against a
  new context, updating it only if it is disconfirmed”). Found by
  comparing the package’s fits against the original pre-package research
  code’s fits for the same 44-condition dataset.

### Documentation

- Enhanced README with working examples
- Updated vignette with proper model categorization
- Added comprehensive function documentation
- Documented models and datasets
