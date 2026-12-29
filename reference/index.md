# Package index

## Models

Cross-situational word learning models

- [`baseline()`](https://www.kachergis.com/XSLmodels/reference/baseline.md)
  : Baseline model
- [`decay()`](https://www.kachergis.com/XSLmodels/reference/decay.md) :
  Decay model
- [`uncfam()`](https://www.kachergis.com/XSLmodels/reference/uncfam.md)
  : Kachergis 2012
- [`uncfam_general()`](https://www.kachergis.com/XSLmodels/reference/uncfam_general.md)
  : General biased associative model (nests the uncfam family)
- [`uncfam_gamma()`](https://www.kachergis.com/XSLmodels/reference/uncfam_gamma.md)
  : Kachergis 2012 with a free familiarity exponent
- [`uncfam_elimination()`](https://www.kachergis.com/XSLmodels/reference/uncfam_elimination.md)
  : Biased associative model with learning by elimination
- [`uncfam_attention()`](https://www.kachergis.com/XSLmodels/reference/uncfam_attention.md)
  : Biased associative model with attention scaled to trial uncertainty
- [`uncfam_predictive()`](https://www.kachergis.com/XSLmodels/reference/uncfam_predictive.md)
  : Predictive biased associative model (item-level prediction error)
- [`uncfam_sampling()`](https://www.kachergis.com/XSLmodels/reference/uncfam_sampling.md)
  : Kachergis 2012
- [`multi_sampling()`](https://www.kachergis.com/XSLmodels/reference/multi_sampling.md)
  : Multi-sampling associative model
- [`propose_but_verify()`](https://www.kachergis.com/XSLmodels/reference/propose_but_verify.md)
  : Trueswell et al. 2013 propose-but-verify model
- [`pursuit()`](https://www.kachergis.com/XSLmodels/reference/pursuit.md)
  : Stevens et al. 2014 pursuit model
- [`fazly()`](https://www.kachergis.com/XSLmodels/reference/fazly.md) :
  Fazly et al. 2010 probabilistic associative model
- [`guess_and_test()`](https://www.kachergis.com/XSLmodels/reference/guess_and_test.md)
  : Guess and test model
- [`rescorla_wagner()`](https://www.kachergis.com/XSLmodels/reference/rescorla_wagner.md)
  : Rescorla-Wagner (1972) error-driven associative model
- [`tilles()`](https://www.kachergis.com/XSLmodels/reference/tilles.md)
  : Tilles and Fontanari (2013) reinforcement model
- [`bayesian_decay()`](https://www.kachergis.com/XSLmodels/reference/bayesian_decay.md)
  : Bayesian decay model
- [`kalman_filter()`](https://www.kachergis.com/XSLmodels/reference/kalman_filter.md)
  : Kalman filter associative model
- [`softmax_rl()`](https://www.kachergis.com/XSLmodels/reference/softmax_rl.md)
  : Softmax reinforcement learning model
- [`fgt2009()`](https://www.kachergis.com/XSLmodels/reference/fgt2009.md)
  : Frank, Goodman & Tenenbaum (2009) intentional Bayesian word-learning
  model
- [`fgt2009_rsa()`](https://www.kachergis.com/XSLmodels/reference/fgt2009_rsa.md)
  : Frank, Goodman & Tenenbaum word-learning model with pragmatic (RSA)
  reasoning
- [`yf2015()`](https://www.kachergis.com/XSLmodels/reference/yf2015.md)
  : Yurovsky & Frank (2015) Integrated model, trial by trial
- [`yf2015_paradigm()`](https://www.kachergis.com/XSLmodels/reference/yf2015_paradigm.md)
  : The trial-level model on Yurovsky & Frank's (2015) paradigm
- [`yf2015_predict()`](https://www.kachergis.com/XSLmodels/reference/yf2015_predict.md)
  : Predictions of Yurovsky & Frank's (2015) models
- [`yf2015_fit()`](https://www.kachergis.com/XSLmodels/reference/yf2015_fit.md)
  : Fit Yurovsky & Frank's (2015) models by maximum likelihood
- [`minerva2()`](https://www.kachergis.com/XSLmodels/reference/minerva2.md)
  : MINERVA2 episodic memory model
- [`todam()`](https://www.kachergis.com/XSLmodels/reference/todam.md) :
  TODAM holographic reduced representation model
- [`rem()`](https://www.kachergis.com/XSLmodels/reference/rem.md) : REM
  (Retrieving Effectively from Memory) model

## Running and fitting models

- [`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
  : Run XSL model
- [`xsl_fit()`](https://www.kachergis.com/XSLmodels/reference/xsl_fit.md)
  : Fit XSL model using differential evolution
- [`fgt2009_sweep_alpha()`](https://www.kachergis.com/XSLmodels/reference/fgt2009_sweep_alpha.md)
  : Sweep the lexicon-size prior alpha for an FGT model
- [`update_params()`](https://www.kachergis.com/XSLmodels/reference/update_params.md)
  : Update parameters of xslMod
- [`get_group_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_group_model_fit.md)
  : Get group model fit for a specific model
- [`get_crossvalidated_model_fit()`](https://www.kachergis.com/XSLmodels/reference/get_crossvalidated_model_fit.md)
  : Get cross-validated model fit
- [`cross_validated_group_fits()`](https://www.kachergis.com/XSLmodels/reference/cross_validated_group_fits.md)
  : Perform Cross-Validation on Group Fits of a Model
- [`get_train_test_split()`](https://www.kachergis.com/XSLmodels/reference/get_train_test_split.md)
  : Split Data into Training and Testing Sets Based on Indices

## Datasets and data structures

- [`xsl_datasets`](https://www.kachergis.com/XSLmodels/reference/xsl_datasets.md)
  : Cross-situational word learning experiment data
- [`kachergis2012_highlighting`](https://www.kachergis.com/XSLmodels/reference/kachergis2012_highlighting.md)
  : Kachergis (2012) highlighting experiment data
- [`kachergis_initial_accuracy`](https://www.kachergis.com/XSLmodels/reference/kachergis_initial_accuracy.md)
  : Kachergis, Grimmick, & Gureckis initial accuracy experiment data
- [`kachergis_priming`](https://www.kachergis.com/XSLmodels/reference/kachergis_priming.md)
  : Kachergis, Yu & Shiffrin priming experiments: 4-block learning
  trajectories
- [`gangwani2011_category`](https://www.kachergis.com/XSLmodels/reference/gangwani2011_category.md)
  : Gangwani, Kachergis & Yu simultaneous category + object name
  learning
- [`vlach_debrock2017`](https://www.kachergis.com/XSLmodels/reference/vlach_debrock2017.md)
  : Vlach & DeBrock (2017) spaced/massed repetition experiment data
- [`benitez2020`](https://www.kachergis.com/XSLmodels/reference/benitez2020.md)
  : Benitez et al. (2020) temporal-structure-of-naming experiment data
- [`suanda2014`](https://www.kachergis.com/XSLmodels/reference/suanda2014.md)
  : Suanda, Mugwanya, & Namy (2014) cross-situational learning in
  children
- [`koehne2013`](https://www.kachergis.com/XSLmodels/reference/koehne2013.md)
  : Koehne, Trueswell, & Gleitman (2013) multiple-meaning word learning
- [`yurovsky_frank2015`](https://www.kachergis.com/XSLmodels/reference/yurovsky_frank2015.md)
  : Yurovsky & Frank (2015) multiple-referent tracking experiments
- [`xsl_holdout_datasets`](https://www.kachergis.com/XSLmodels/reference/xsl_holdout_datasets.md)
  : Registry of datasets held out from xsl_datasets
- [`rollins_corpus`](https://www.kachergis.com/XSLmodels/reference/rollins_corpus.md)
  : CHILDES/Rollins naturalistic word-learning corpus (Frank et al.
  2009)
- [`fm_corpus`](https://www.kachergis.com/XSLmodels/reference/fm_corpus.md)
  : Frank, Tenenbaum & Fernald naturalistic word-learning corpus
- [`xslData()`](https://www.kachergis.com/XSLmodels/reference/xslData-class.md)
  [`new_xslData()`](https://www.kachergis.com/XSLmodels/reference/xslData-class.md)
  : xslData S3 class
- [`new_xslFit()`](https://www.kachergis.com/XSLmodels/reference/xslMod-class.md)
  [`xslMod()`](https://www.kachergis.com/XSLmodels/reference/xslMod-class.md)
  [`new_xslMod()`](https://www.kachergis.com/XSLmodels/reference/xslMod-class.md)
  : Constructor for xsl_model S3 class
- [`xslControl()`](https://www.kachergis.com/XSLmodels/reference/xslControl-class.md)
  [`new_xslControl()`](https://www.kachergis.com/XSLmodels/reference/xslControl-class.md)
  : xslControl S3 class
- [`xslFit()`](https://www.kachergis.com/XSLmodels/reference/xslFit-class.md)
  : xslFit S3 class
- [`get_example_ambiguous_condition()`](https://www.kachergis.com/XSLmodels/reference/get_example_ambiguous_condition.md)
  : Get example ambiguous condition
- [`get_example_unambiguous_condition()`](https://www.kachergis.com/XSLmodels/reference/get_example_unambiguous_condition.md)
  : Get example unambiguous condition
- [`show_datasets()`](https://www.kachergis.com/XSLmodels/reference/show_datasets.md)
  : Show available datasets in the package
- [`show_models()`](https://www.kachergis.com/XSLmodels/reference/show_models.md)
  : Show available models in the package
- [`create_cooc_matrix()`](https://www.kachergis.com/XSLmodels/reference/create_cooc_matrix.md)
  : Creates co-occurrence matrix from training trials

## Evaluating model performance

- [`get_perf()`](https://www.kachergis.com/XSLmodels/reference/get_perf.md)
  : Calculate Luce choice (proportion correct) for each item in a model
  knowledge matrix
- [`softmax_weights()`](https://www.kachergis.com/XSLmodels/reference/softmax_weights.md)
  : Softmax choice weights
- [`remember_guess()`](https://www.kachergis.com/XSLmodels/reference/remember_guess.md)
  : Remember-or-guess choice rule
- [`mafc_test()`](https://www.kachergis.com/XSLmodels/reference/mafc_test.md)
  : Evaluate m-alternative forced choice test
- [`predict_referent()`](https://www.kachergis.com/XSLmodels/reference/predict_referent.md)
  : Predict referent selection for a single trial from an association
  matrix
- [`choice_probabilities()`](https://www.kachergis.com/XSLmodels/reference/choice_probabilities.md)
  : Choice probabilities for each test item, with human response counts
- [`rsa_listener()`](https://www.kachergis.com/XSLmodels/reference/rsa_listener.md)
  [`rsa_speaker()`](https://www.kachergis.com/XSLmodels/reference/rsa_listener.md)
  : Rational Speech Act pragmatic listener and speaker
- [`get_tp()`](https://www.kachergis.com/XSLmodels/reference/get_tp.md)
  : Get true positives (TP), given a knowledge matrix and a
  gold-standard lexicon
- [`get_fscore()`](https://www.kachergis.com/XSLmodels/reference/get_fscore.md)
  : Calculate F-score, precision, recall, and specificity for a
  knowledge matrix at a given threshold
- [`get_roc()`](https://www.kachergis.com/XSLmodels/reference/get_roc.md)
  [`plot_roc()`](https://www.kachergis.com/XSLmodels/reference/get_roc.md)
  [`get_roc_max()`](https://www.kachergis.com/XSLmodels/reference/get_roc.md)
  : Calculate receiver operating characteristic (ROC) scores for a model
  association Matrix
- [`plot_training_trials()`](https://www.kachergis.com/XSLmodels/reference/plot_training_trials.md)
  : Create Animated Plot of Co-Occurrence Matrix from Training Trials
