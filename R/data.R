#' Cross-situational word learning experiment data
#'
#' @details Most conditions are scored with [get_perf()] (choice among all
#'   objects). Conditions whose test offered only some of the objects carry a
#'   `test` specification -- for each tested word, the objects offered -- and
#'   are scored with [mafc_test()]: the four 4AFC conditions (211-214),
#'   condition 204, whose 6 extra objects (19-24, which have no word) were not
#'   offered at test (see `data-raw/fix_204_224_225.R`), and the
#'   12 filtering conditions (`filt*E_*L`; Kachergis, Yu, & Shiffrin, 2012).
#'   In the filtering conditions each word co-occurs with its own object and
#'   its partner's, and was tested twice: with the partner's object absent
#'   (items 1-12, own object correct) and with its own object absent (items
#'   13-24, partner's object correct; `test$correct`), so `accuracy` has 24
#'   entries (see `data-raw/fix_filtering_tests.R`). Condition 214's
#'   participants were tested with condition 213's 4AFC displays, so the two
#'   share a `test` (see `data-raw/fix_4afc_tests.R`).
#'
#'   Every condition also carries a `response_matrix`: for each test item,
#'   how many participants chose each object, from which `accuracy` is exactly
#'   recoverable (see `data-raw/fix_freqcd_add_responses.R` and
#'   `data-raw/raw_responses.R`, which document the source files and each
#'   source's participant exclusions).
"xsl_datasets"

#' Kachergis (2012) highlighting experiment data
#'
#' A list of two `xslData` objects ("words as cues" and "objects as cues")
#' from the highlighting experiment in Kachergis (2012, CogSci), "Learning
#' Nouns with Domain-General Associative Learning Mechanisms". Training
#' trials (genuine simultaneous 2-cue trials, matching the paper's Figure
#' 2: 2 words + 1 object, or 2 objects + 1 word, per trial) are read
#' directly from the real per-trial ordering file for the real N=67
#' dataset behind the paper's published statistics -- confirmed by
#' reproducing its exact reported response proportions and chi-square
#' values. See `data-raw/add_kachergis2012_highlighting.R` for the full
#' construction rationale, including index relabeling needed to work
#' around a `uncfam_model()` indexing limitation.
#'
#' Each condition replicates the classic 3-role highlighting structure
#' (PE, PL, I) twice. Words-as-cues' PL items have their real target at a
#' different index than their own word index, and its I items have two
#' legitimate targets -- neither fits `xslData`'s one-correct-object-per-
#' word `accuracy` convention, so only its two PE items get a real
#' accuracy value (the rest are `NA`). Objects-as-cues has no such issue
#' (every tested word's own index is among its trained objects after
#' relabeling), so all 4 of its items have real accuracy. Because of the
#' partial-NA accuracy vector, this dataset is kept standalone rather than
#' appended to [xsl_datasets]: an `NA` would silently poison every other
#' dataset's aggregate fit in
#' `get_group_model_fit()`/`get_crossvalidated_model_fit()`, which sum SSE
#' across all of `xsl_datasets`. See
#' `tests/bakeoff_comparison/kachergis2012_highlighting_fit.R` for a custom
#' scorer that fits a model against all four of the paper's reported
#' proportions (PE-E, PL-L, I-E, I-L) directly off the association matrix,
#' the way the paper's own (non-package) fitting procedure did.
"kachergis2012_highlighting"

#' Kachergis, Grimmick, & Gureckis initial accuracy experiment data
#'
#' A list of two `xslData` objects ("High Initial Accuracy" and "Low Initial
#' Accuracy") from an unpublished MTurk cross-situational word learning
#' experiment manipulating how many of 18 words are first shown
#' ("familiarized") with a different object than the one they are then
#' cross-situationally studied with. The study pairing is the test-correct
#' one, and is on the diagonal (`m[w, w]`); an initially inaccurate word's
#' familiarization object is off-diagonal. The first 18 training trials are
#' the familiarization phase. Not included in [xsl_datasets] (see
#' `data-raw/add_kachergis_initial_accuracy.R` for construction details and
#' `tests/bakeoff_comparison/kachergis_initial_accuracy_fit.R` for an example
#' model comparison).
"kachergis_initial_accuracy"

#' Kachergis, Yu & Shiffrin priming experiments: 4-block learning trajectories
#'
#' Three experiments run alongside Kachergis, Yu & Shiffrin's frequency and
#' contextual-diversity studies. Participants studied the same
#' cross-situational training sequence four times, taking an 18AFC test on
#' all 18 words after each repetition. Each condition is therefore a
#' multi-block [xslData-class]: `train` is one block, `accuracy` is a 4 x 18
#' matrix (one row per block), and `response_matrix` is a list of four 18 x 18
#' confusion matrices. [xsl_run()] scores block `b` on a model trained on `b`
#' repetitions of the sequence, so a model's learning trajectory can be
#' compared with people's.
#'
#' A named list of three conditions:
#' - `"4x4 6x"`: 4 words and 4 objects per trial, 27 trials, every pair 6
#'   times (n = 54). The sequence is that of the original 4x4 condition,
#'   which differs from `xsl_datasets` condition `223` only in words 4 and 16
#'   trading places between trials 11 and 24.
#' - `"4x4 3/6/9x"`: 4 words and 4 objects per trial, 27 trials, 6 pairs each
#'   3, 6 and 9 times (n = 44); the training of `3_x8_369_4x4`.
#' - `"3x3 3/6/9x"`: 3 words and 3 objects per trial, 36 trials, 6 pairs each
#'   3, 6 and 9 times with low contextual diversity (n = 66); the training of
#'   `freq369-3x3loCD`.
#'
#' The participants are different from those in `xsl_datasets` (until
#' XSLmodels PR #30, their first block had been pooled into `3_x8_369_4x4` and
#' `freq369-3x3loCD`). Participants whose accuracy across all four blocks was
#' below 2/18 were excluded in the original analysis. Not included in
#' [xsl_datasets]; see `data-raw/add_kachergis_priming.R` for construction
#' details.
#'
#' @examples
#' d <- kachergis_priming[["4x4 6x"]]
#' d
#' rowMeans(d$accuracy)   # people's learning curve
#' fit <- xsl_run(uncfam(X = .2, B = 3, C = .97), d)
#' rowMeans(fit$fits[[1]]$perf)   # the model's
"kachergis_priming"

#' Gangwani, Kachergis & Yu simultaneous category + object name learning
#'
#' Experiment 1 of Gangwani, Kachergis & Yu, "Simultaneous Cross-situational
#' Learning of Category and Object Names" (an undergraduate-journal version is
#' Gangwani & Kachergis, *Indiana Undergraduate Journal of Cognitive Science*
#' 5, 2010). A **hierarchical** cross-situational design: on every training
#' trial the learner sees 2 objects and hears 3 words -- the two objects' own
#' 1-to-1 names *plus* one 1-to-many "category" label that names those two
#' objects and two further objects seen on other trials. Every object is thus
#' part of a 2-to-1 word-referent mapping (a basic name and a category label),
#' and the paper's finding is that learners violate mutual exclusivity: they
#' learn *both* labels for the same object.
#'
#' A named list of three [xslData-class] objects, one per training block --
#' `"block 1 (ad hoc)"`, `"block 2 (natural)"`, `"block 3 (ad hoc)"` -- run in
#' that fixed order. All three share the same 36-trial co-occurrence schedule
#' (only the stimuli differ); each carries its own block-specific human data.
#'
#' Per object: `train$words[[t]]` is `c(name_i, name_j, category_label)` and
#' `train$objects[[t]]` is `c(i, j)`. Words 1-12 are object names (name `i`
#' pairs with object `i`); words 13-15 are the category labels (13/14/15 name
#' objects 1-4 / 5-8 / 9-12). `accuracy` is per-word human P(correct referent |
#' word), length 15: positions 1-12 are 12-AFC name accuracy, positions 13-15
#' are 3-AFC category-membership accuracy (n = 34 canonical-block-order
#' participants; the paper reports 33, dropping one more low performer).
#' `response_matrix` (15 x 12, row-normalised) is the full human choice
#' distribution including the category labels. `test` holds only the 12 name
#' trials (12-AFC).
#'
#' **Not part of [xsl_datasets]**, and not scorable by the built-in
#' `xsl_run()` SSE: the association matrix is 15 words x 12 objects, so
#' `get_perf()` / `mafc_test()` (which score via the diagonal `m[w, w]`) cover
#' only words 1-12. Score the category labels -- and the ME-violation measure
#' that is the paper's point -- with `score_gangwani2011_category()` in
#' `tests/bakeoff_comparison/gangwani2011_category_fit.R`. The natural-category
#' feature-similarity effect (block 2) and generalization to novel objects are
#' out of scope for the package's amodal, index-based models and are not
#' represented. See `data-raw/add_gangwani2011_category.R` for construction
#' details.
#'
#' @examples
#' block1 <- gangwani2011_category[["block 1 (ad hoc)"]]
#' # 15 x 12 matrix; suppressWarnings() because get_perf()'s diagonal rule
#' # warns on the non-square matrix (the built-in SSE is not meaningful here).
#' m <- suppressWarnings(xsl_run(baseline(), block1))$fits[[1]]$matrix
#' mafc_test(m, block1$test)                           # names (words 1-12) only
"gangwani2011_category"

#' CHILDES/Rollins naturalistic word-learning corpus (Frank et al. 2009)
#'
#' The corpus the intentional Bayesian model of Frank, Goodman & Tenenbaum
#' (2009) was fit to: 619 mother-to-infant utterances from the Rollins corpus
#' in CHILDES, each paired with the set of objects present in the scene (six
#' toys rotated in groups). 416 word types, 22 object types.
#'
#' A list with:
#' \describe{
#'   \item{`data`}{an [xslData-class] object with the 619 training utterances
#'     (`data$train$words[[t]]` / `data$train$objects[[t]]` are character
#'     vectors). No `accuracy` or `test` -- there is no human
#'     referent-selection data for this corpus.}
#'   \item{`gold`}{the gold-standard lexicon as `list(words, objects)` (34
#'     word-object pairs), for scoring a learned matrix with [get_fscore()],
#'     [get_roc()], [get_roc_max()], or [get_tp()].}
#'   \item{`reference`}{the citation string.}
#' }
#'
#' Not part of [xsl_datasets] (which is scored by SSE against a human accuracy
#' vector these corpora don't have). Imported from the wurwur package
#' (\url{https://github.com/mcfrank/wurwur}); see
#' `data-raw/add_wurwur_corpora.R`.
#'
#' @source Frank, M. C., Goodman, N. D., & Tenenbaum, J. B. (2009). Using
#'   speakers' referential intentions to model early cross-situational word
#'   learning. *Psychological Science, 20*(5), 578-585. Corpus originally from
#'   Rollins (2003), CHILDES.
#'
#' @examples
#' m <- suppressWarnings(
#'   xsl_run(baseline(), rollins_corpus$data)$fits[[1]]$matrix)
#' get_roc_max(m, gold_lexicon = rollins_corpus$gold)
"rollins_corpus"

#' Frank, Tenenbaum & Fernald naturalistic word-learning corpus
#'
#' 4763 caregiver utterances (24 mother-infant sessions), each paired with the
#' objects present in the scene. 1122 word types, 30 object types present in
#' scenes; roughly half the utterances are non-referential. Unlike
#' [rollins_corpus], the speaker's referential intention is hand-coded per
#' utterance.
#'
#' A list with:
#' \describe{
#'   \item{`data`}{an [xslData-class] object with the 4763 training utterances
#'     (character-vector `words`/`objects` per trial). No `accuracy`/`test`.}
#'   \item{`intents`}{a length-4763 list; `intents[[t]]` is the object(s) the
#'     speaker referred to on utterance `t` (character vector, empty for
#'     non-referential utterances). A per-utterance gold signal.}
#'   \item{`gold`}{a hand-curated gold lexicon as `list(words, objects)` (41
#'     pairs), for [get_fscore()] / [get_roc()] / [get_tp()].}
#'   \item{`gold_variants`}{`list(strict, permissive)` -- two auto-derived
#'     alternatives (39 and 116 pairs) from looser vs. tighter co-occurrence
#'     thresholds on the coded intentions.}
#'   \item{`reference`}{the citation string.}
#' }
#'
#' Not part of [xsl_datasets]. Gaze/hand attentional cues present in the source
#' CSVs are not imported. Imported from the wurwur package
#' (\url{https://github.com/mcfrank/wurwur}); see
#' `data-raw/add_wurwur_corpora.R`.
#'
#' @source Frank, M. C., Tenenbaum, J. B., & Fernald, A. (2013). Social and
#'   discourse contributions to the determination of reference in
#'   cross-situational word learning. *Language Learning and Development,
#'   9*(1), 1-24.
#'
#' @examples
#' length(fm_corpus$data$train$words)
#' fm_corpus$intents[[1]]
#' fm_corpus$gold_variants$strict$words
"fm_corpus"

#' Vlach & DeBrock (2017) spaced/massed repetition experiment data
#'
#' An [xslData-class] object from Vlach, H. A., & DeBrock, C. A. (2017).
#' "Remember dax? Relations between children's cross-situational word
#' learning, memory, and language abilities." *Journal of Memory and
#' Language, 93*, 217-230. 12 to-be-learned word-object pairs (symmetric
#' design: word `i` pairs with object `i`), 2 pairs per training trial, 36
#' trials; pairs vary in whether their 6 repetitions fall on consecutive
#' trials (massed) or are spread out (spaced), the paper's memory/spacing
#' manipulation. `n_subj` is 47 children (ages 2-5).
#'
#' No per-word accuracy is available from this dataset, only the paper's
#' overall mean across all pairs and participants (accuracy = .5583, sd =
#' .1975; see `data-raw/XSL-dataset-fields.csv`), so `accuracy` is `NA`
#' throughout. **Not included in [xsl_datasets]** and not scorable by
#' `xsl_run()`'s built-in per-item SSE -- usable for running/fitting models
#' and comparing simulated performance against the one real number this
#' paper reports. See `data-raw/add_vlach_debrock2017.R` for construction
#' details.
#'
#' @examples
#' m <- xsl_run(baseline(), vlach_debrock2017)$fits[[1]]$matrix
#' dim(m)
"vlach_debrock2017"

#' Benitez et al. (2020) temporal-structure-of-naming experiment data
#'
#' A named list of 7 [xslData-class] objects from Benitez, V. L., et al.
#' (2020), "The temporal structure of naming events differentially affects
#' children's and adults' cross-situational word learning" (data/materials:
#' \url{https://osf.io/2hmxr/}): one per condition (Interleaved, Massed,
#' Unstructured) x age-group (kids, adults) combination, except
#' Unstructured's first training order, which only has child data.
#' Unstructured has two training orders; its second and third were confirmed
#' identical by the original extraction and are pooled as "order 2/3".
#'
#' 8 symmetric word-object pairs (word `i` pairs with object `i`), 2 pairs
#' per training trial, 12 trials, followed by an 8-item 2AFC test.
#' `accuracy` and `response_matrix` are real per-word 2AFC accuracy and raw
#' response counts for that condition/age-group combination (not an
#' estimate) -- structurally this could join [xsl_datasets], but is kept
#' standalone deliberately as held-out generalization-test data; see
#' `xsl_holdout_datasets`. `data-raw/Benitez2020-rep/Benitez2020_XSLdata_extraction.R`
#' extracts the raw OSF data into training orders, 2AFC test trials, and
#' response matrices; `data-raw/add_benitez2020.R` builds the `xslData`
#' objects from those.
#'
#' @examples
#' benitez2020[["Interleaved, kids"]]$accuracy
#' m <- xsl_run(baseline(), benitez2020[["Massed, adults"]])$fits[[1]]$matrix
#' mafc_test(m, benitez2020[["Massed, adults"]]$test)
"benitez2020"

#' Registry of datasets held out from xsl_datasets
#'
#' A named list, one entry per dataset in the package that is **not** part of
#' [xsl_datasets] and therefore never seen by
#' [get_group_model_fit()]/[get_crossvalidated_model_fit()] -- i.e. every
#' dataset available for testing a fitted model's generalization to
#' genuinely held-out data. This is a lookup table (dataset name -> how to
#' score it), not a copy of the data itself -- look up the dataset by its own
#' name (e.g. `benitez2020`, `vlach_debrock2017`) to use it.
#'
#' Each entry has:
#' \describe{
#'   \item{`scorable`}{Whether the dataset can be scored with the package's
#'     standard diagonal convention (`xsl_run()` + `mafc_test()`/`get_perf()`)
#'     out of the box.}
#'   \item{`scoring`}{How to actually score a model's fit against it.}
#'   \item{`note`}{Why it's held out, or any caveat for using it.}
#' }
#'
#' Most of these are standalone for a structural reason (partial-`NA`
#' accuracy, a non-square association matrix, or no human accuracy data at
#' all, e.g. the naturalistic corpora) -- see each dataset's own `?help`
#' page for the full rationale. `benitez2020`, `kachergis_initial_accuracy`,
#' `kachergis_priming`, `suanda2014`, and `koehne2013` are the exceptions: all are directly
#' scorable the same way `xsl_datasets` conditions are, and are kept out of
#' the group/CV fitting pool specifically to have real held-out data to test
#' generalization against (`suanda2014` and `koehne2013` only at the level of
#' condition means).
#'
#' @examples
#' xsl_holdout_datasets$benitez2020$scoring
#' names(xsl_holdout_datasets)[sapply(xsl_holdout_datasets, `[[`, "scorable")]
"xsl_holdout_datasets"

#' Suanda, Mugwanya, & Namy (2014) cross-situational learning in children
#'
#' Three conditions (low, medium, and high contextual diversity) from Suanda,
#' Mugwanya, & Namy (2014), *Cross-situational statistical word learning in
#' young children*, Journal of Experimental Child Psychology, 126, 395-411
#' (\doi{10.1016/j.jecp.2014.06.003}): 8 word-object pairs, 2 words and 2
#' objects per training trial, children aged 5-7.
#'
#' Only each condition's reported mean accuracy is available (no per-item or
#' per-participant data), so `accuracy` is that mean replicated across items.
#' Held out of [xsl_datasets] (see [xsl_holdout_datasets]), as in the original
#' bake-off: use it to test whether a model fit elsewhere generalizes, by
#' comparing its mean predicted accuracy with the reported mean.
#'
#' @format A named list of 3 [xslData] objects, one per condition.
#' @examples
#' sapply(suanda2014, \(d) d$accuracy[1])
#' fit <- xsl_run(uncfam(X = .1, B = 2, C = .97), suanda2014[["Suanda2014-hiCD"]])
#' mean(fit$fits[[1]]$perf)
"suanda2014"

#' Koehne, Trueswell, & Gleitman (2013) multiple-meaning word learning
#'
#' Four conditions from Koehne, Trueswell, & Gleitman (2013), *Multiple
#' proposal memory in observational word learning*, Proceedings of the 35th
#' Annual Conference of the Cognitive Science Society: 8 words, 1 word and 4
#' objects per trial, each word with one referent present whenever it is heard
#' and one present half the time; the order of trials with (P) and without (A)
#' the 50% referent is blocked (AAAPPP, PPPAAA) or alternating (APAPAP,
#' PAPAPA).
#'
#' Only each condition's reported mean accuracy is available (no per-item or
#' per-participant data), so `accuracy` is that mean replicated across items.
#' Held out of [xsl_datasets] (see [xsl_holdout_datasets]), as in the original
#' bake-off: use it to test whether a model fit elsewhere generalizes, by
#' comparing its mean predicted accuracy with the reported mean.
#'
#' @format A named list of 4 [xslData] objects, one per condition.
#' @examples
#' sapply(koehne2013, \(d) d$accuracy[1])
"koehne2013"

#' Yurovsky & Frank (2015) multiple-referent tracking experiments
#'
#' Trial-level data from the three experiments of Yurovsky & Frank (2015), *An
#' integrative account of constraints on cross-situational learning*,
#' Cognition, 145, 53-62 (\doi{10.1016/j.cognition.2015.07.013}), from
#' <https://github.com/dyurovsky/XSIT-MIN>. Adults on Mechanical Turk heard each
#' of 8 novel words twice. On a word's first (exposure) trial they saw several
#' novel objects and guessed its referent; its second (test) trial came some
#' trials later and contained one object from the exposure trial among novel
#' ones: the one they chose (Same), one they didn't (Switch), or one they
#' didn't with a new word (New Label). Above-chance choices on Switch trials
#' show that learners remember more than their single hypothesis.
#'
#' Unlike the package's other datasets these are not [xslData] objects: which
#' object reappears depends on each participant's own guess, and each word is
#' tested at a fixed interval during training rather than in a final test.
#' Model them with the paper's closed-form models, [yf2015_predict()] and
#' [yf2015_fit()], or run the trial-level [yf2015()] model through the
#' paradigm with [yf2015_paradigm()]. Registered in [xsl_holdout_datasets] as
#' not scorable by [xsl_run()].
#'
#' @format A list of two tibbles.
#'
#' `exp12`: Experiments 1 and 2, one row per test trial (15,992), 8 per
#' participant (4 Same and 4 Switch or New Label):
#' \describe{
#'   \item{experiment}{1 (Same and Switch trials; 1196 participants) or 2
#'     (Same and New Label trials; 803 participants).}
#'   \item{subject}{Participant ID (unique across experiments).}
#'   \item{n_referents}{Objects per trial: 2, 3, 4 or 8 (between subjects).}
#'   \item{interval}{Trials from a word's exposure trial to its test trial: 1
#'     (back-to-back), 2, 4 or 8 (between subjects). One more than the number
#'     of intervening trials, as in the paper's analyses and model.}
#'   \item{trial_type}{`Same`, `Switch` or `New Label`.}
#'   \item{item}{The word (1-8).}
#'   \item{trial}{The test trial's position in the session.}
#'   \item{chose_repeated}{Whether the participant chose the object repeated
#'     from the exposure trial (the correct choice on Same and Switch trials;
#'     the original `correct` column).}
#'   \item{rt}{Response time (ms).}
#' }
#'
#' `exp3`: Experiment 3 (the paper's Appendix), one row per test trial (1892).
#' Each test trial for a word A showed one of A's exposure-trial objects (the
#' target) and one of the intervening word B's (the competitor), plus 2 novel
#' objects in the 4-referent condition:
#' \describe{
#'   \item{subject}{Participant ID.}
#'   \item{n_referents}{2 or 4 (between subjects).}
#'   \item{trial_type}{Target vs. competitor: e.g. `Switch vs. Same`, a target
#'     the participant did not choose for A against a competitor they did
#'     choose for B.}
#'   \item{target, competitor}{`Same` (chosen on its exposure trial) or
#'     `Switch` (not chosen).}
#'   \item{item}{The word.}
#'   \item{correct}{Chose the target.}
#'   \item{familiar}{Chose the competitor.}
#'   \item{rt}{Response time (ms).}
#'   \item{in_both_conditions}{One of 8 workers who took both the 2- and the
#'     4-referent version. The paper reports 231 4-referent participants, not
#'     the 239 here, so it presumably meant to exclude their 4-referent
#'     session; they are kept, as in its analyses.}
#' }
#'
#' @source <https://github.com/dyurovsky/XSIT-MIN> (`data/`); see
#'   `data-raw/add_yurovsky_frank2015.R` and
#'   `data-raw/YurovskyFrank2015/PROVENANCE.md`, which also reports a
#'   reproduction of the paper's analyses.
#' @seealso [yf2015_fit()], [yf2015_predict()], [yf2015_paradigm()]
#' @examples
#' d <- yurovsky_frank2015$exp12
#' # proportion choosing the repeated referent, by condition
#' with(d, tapply(chose_repeated, list(n_referents, trial_type), mean))
"yurovsky_frank2015"
