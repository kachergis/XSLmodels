# Correct the test of condition 204, three training trials of conditions 224
# and 225, and the descriptions of the three temporal-contiguity "_contr"
# conditions in xsl_datasets.
#
# The paper cited below is Kachergis & Yu (2013), "More naturalistic
# cross-situational word learning" (https://escholarship.org/uc/item/8fz765gs),
# which reports conditions 204 ("3x4 +6o", 20 participants), 224 ("3x3", 36) and
# 225 ("2x2", 19).
#
# - 204 (3x4 +6o): 18 words, their 18 objects, and 6 extra objects (19-24) that
#   have no word. It had no `test`, so models were scored among all 24 objects.
#   The paper's Procedure says each word was tested by 18AFC, "a display of all
#   18 trained objects", and gives chance as 1/18 for every condition. The raw
#   data agree: none of the 360 responses (262 of them errors) is to objects
#   19-24, though random errors among 23 objects would have put about 68 there.
#   204 now has a `test` offering objects 1-18 for every word.
#
# - 224 (3x3), trials 26 and 36: the objects of words 10 and 12 were exchanged
#   (words 10,15,5 with objects 15,12,5, and words 1,14,12 with objects
#   10,14,1), so words 10 and 12 each appeared once without their object.
#   The objects are wrong, not the words:
#     - all 36 trials' words match the order file, data-raw/orders/orig_3x3.txt,
#       which (as a symmetric design) has one list for words and objects;
#     - conditions 214 and 218 (3x4), built from the same 36 trials' words plus
#       one object, show objects 10,15,5 and 1,14,12 on these two trials;
#     - 224's sequence is that of 201-204 with some items traded between trials.
#       Those conditions have words 12,15,5 on trial 26 and 1,14,10 on trial 36,
#       with exactly the objects 224 had: the objects of this one trade were
#       not updated.
#
# - 225 (2x2), trial 32: words 3,5 were paired with objects 13,5. Object 13 is a
#   typo for 3:
#     - every word and every object but 3 (5 times) and 13 (7) occurs 6 times;
#     - 13 also appears on trial 31, but no other word or object of 225 is on
#       two consecutive trials, which the paper says the design ruled out;
#     - conditions 212, 213, 216 and 217 (2x3 and 2x4), built from the same 54
#       trials' words, show objects 3 and 5 on this trial.
#   The paper also says that in the 2x2 and 3x3 conditions each word and object
#   appears 6 times, and always with its counterpart.
#
# - 1olap3tr_contr, temp_cont_1olap2tr_contr, temp_cont_2olap2tr_contr: their
#   `description` said they reorder the original 4x4 schedule. They share no
#   trial with it (data-raw/orders/orig_order4x4.txt) or with condition 223.
#   Only the text changes; see add_temporal_contiguity_overlap.R, whose
#   descriptions are corrected the same way.
#
# The training typos are in every intermediate copy
# (data-raw/data/asymmetric_conditions.RData, data-raw/orders/...,
# data-raw/combined_data.rda), so those are left as they are and the
# corrections are applied to xsl_datasets here, as in fix_4afc_tests.R.
#
# Run once, from the package root: Rscript data-raw/fix_204_224_225.R

devtools::load_all(".")

labels <- vapply(xsl_datasets, `[[`, character(1), "label")
at <- function(label) which(labels == label)
num <- function(x) as.numeric(unlist(x, use.names = FALSE))
trials <- function(label, what) lapply(xsl_datasets[[at(label)]]$train[[what]], num)
trial_key <- function(x) vapply(x, \(v) paste(sort(num(v)), collapse = ","), "")
read_order <- function(f) {
  m <- as.matrix(read.table(file.path("data-raw/orders", f), sep = "\t"))
  lapply(seq_len(nrow(m)), \(i) num(m[i, ]))
}

# --- 204: 18AFC among the objects that have a word ---------------------------
e <- new.env()
load("data-raw/data/asym_test_data.RData", e)
r204 <- as.integer(e$tdat$Response[e$tdat$condnum == 204])
i204 <- at("204")
stopifnot(length(xsl_datasets[[i204]]$test) == 0,
          setequal(num(trials("204", "words")), 1:18),
          setequal(num(trials("204", "objects")), 1:24),
          length(r204) == 360, all(r204 %in% 1:18))
xsl_datasets[[i204]]$test <- list(
  words = as.list(as.numeric(1:18)),
  objects = rep(list(as.numeric(1:18)), 18)
)

# --- 224 and 225: objects that don't match their trial's words ---------------
# the conditions built from the same trials' words show the corrected objects
# (plus their extra ones) on every trial
stopifnot(identical(trial_key(trials("224", "words")), trial_key(read_order("orig_3x3.txt"))))
derived <- list("224" = c("214", "218"), "225" = c("212", "213", "216", "217"))
for (lab in names(derived)) for (other in derived[[lab]]) {
  m <- match(trial_key(trials(lab, "words")), trial_key(trials(other, "words")))
  stopifnot(!anyNA(m), all(mapply(\(w, o) all(w %in% o), trials(lab, "words"),
                                  trials(other, "objects")[m])))
}

fix_object <- function(d, trial, from, to) {
  o <- d$train$objects[[trial]]
  stopifnot(sum(o == from) == 1, !to %in% o)
  o[o == from] <- to
  d$train$objects[[trial]] <- o
  d
}
xsl_datasets[[at("224")]] <- xsl_datasets[[at("224")]] |>
  fix_object(26, from = 12, to = 10) |>
  fix_object(36, from = 10, to = 12)
xsl_datasets[[at("225")]] <- xsl_datasets[[at("225")]] |>
  fix_object(32, from = 13, to = 3)
for (lab in names(derived)) {
  stopifnot(identical(trial_key(trials(lab, "words")), trial_key(trials(lab, "objects"))),
            all(table(num(trials(lab, "objects"))) == 6))
}

# --- temporal contiguity: not reorderings of the original 4x4 schedule -------
wrong <- paste(
  "18-word vocabulary -- a reordering of the original 4x4 schedule manipulating",
  "how many trials separate a pair's repeated co-occurrences (temporal contiguity).")
right <- paste(
  "18-word vocabulary, each pair occurring 6 times; some pairs repeat on",
  "consecutive trials (temporal contiguity). The trials are not those of the",
  "original 4x4 schedule (condition 223).")
original <- c(trial_key(read_order("orig_order4x4.txt")), trial_key(trials("223", "words")))
for (lab in c("1olap3tr_contr", "temp_cont_1olap2tr_contr", "temp_cont_2olap2tr_contr")) {
  d <- xsl_datasets[[at(lab)]]
  stopifnot(!any(trial_key(d$train$words) %in% original), grepl(wrong, d$description, fixed = TRUE))
  xsl_datasets[[at(lab)]]$description <- sub(wrong, right, d$description, fixed = TRUE)
}

usethis::use_data(xsl_datasets, overwrite = TRUE)
