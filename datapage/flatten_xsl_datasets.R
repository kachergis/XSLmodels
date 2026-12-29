# Flatten xsl_datasets (the experimental conditions) into tidy, relational
# tables suitable for uploading to Redivis as the backing data for a
# datapages/datapage (https://github.com/datapages/datapage) site.
#
# Writes five CSVs to datapage/output/ (columns: see datapage/README.md):
#   - conditions.csv: one row per condition: design and sample size from the
#     package, description/citation from data-raw/XSL-dataset-fields.csv
#   - trials.csv: one row per training trial: words and objects presented
#   - accuracy.csv: one row per test item: tested word, correct object,
#     human accuracy
#   - test_alternatives.csv: one row per object offered on a test item, for
#     the conditions whose test alternatives are recorded
#   - response_counts.csv: one row per (test item, object): how many
#     participants chose it
#
# A test item is identified by (label, item). An item is not a word: the
# filtering conditions (filt*) test each of 12 words twice, so they have 24.
#
# Stops without writing anything if the response counts don't reproduce a
# condition's accuracy and sample size, or if a condition has no metadata row.
#
# Run from the package root: Rscript datapage/flatten_xsl_datasets.R

devtools::load_all(quiet = TRUE)

out_dir <- "datapage/output"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

flat <- function(x) as.numeric(unlist(x, use.names = FALSE))
present <- function(x) { x <- flat(x); x[!is.na(x)] }

# ---- metadata ----
# a condition's row is the one whose order_filename is its label
metadata <- read.csv("data-raw/XSL-dataset-fields.csv", stringsAsFactors = FALSE,
                     encoding = "UTF-8", na.strings = c("", "NA"))
metadata_cols <- c("description", "experiment_name", "dataset_name", "citation",
                   "age_years", "link", "item_group", "adult_data", "sd_accuracy")

labels <- vapply(xsl_datasets, `[[`, character(1), "label")
stopifnot("duplicated condition labels" = !anyDuplicated(labels))
n_rows <- vapply(labels, \(l) sum(metadata$order_filename == l), integer(1))
if (any(n_rows != 1)) {
  stop("not exactly one row in data-raw/XSL-dataset-fields.csv for: ",
       paste(labels[n_rows != 1], collapse = ", "))
}

# ---- one condition -> its rows of each table ----

# The tested word and correct object of each test item, in `accuracy` order.
# Without a `test`, item i tests word i, whose correct object is object i.
test_items <- function(d) {
  if (length(d$test) == 0) {
    word <- seq_along(d$accuracy)
    stopifnot(setequal(word, present(d$train$words)))
    correct <- word
  } else {
    word <- flat(d$test$words)
    correct <- if (is.null(d$test$correct)) word else flat(d$test$correct)
  }
  stopifnot(length(word) == length(d$accuracy), length(correct) == length(word))
  data.frame(label = d$label, item = seq_along(word), word = word,
             correct_object = correct, accuracy = d$accuracy)
}

# The objects offered on each test item; NULL if the condition has no `test`
test_alternatives <- function(d, items) {
  if (length(d$test) == 0) return(NULL)
  offered <- lapply(d$test$objects, flat)
  stopifnot(length(offered) == nrow(items),
            !any(vapply(offered, anyDuplicated, integer(1)) > 0),
            all(mapply(`%in%`, items$correct_object, offered)))
  item <- rep(items$item, lengths(offered))
  object <- unlist(offered)
  data.frame(label = d$label, item = item, object = object,
             is_correct = object == items$correct_object[item])
}

# How many participants chose each object on each test item. Objects known not
# to have been offered are left out (nobody may have chosen one); the rest are
# kept even if nobody chose them.
response_counts <- function(d, items, alternatives) {
  m <- d$response_matrix
  stopifnot(nrow(m) == nrow(items))
  counts <- data.frame(label = d$label,
                       item = rep(items$item, each = ncol(m)),
                       object = rep(as.numeric(colnames(m)), times = nrow(m)),
                       n_responses = as.integer(t(m)))
  if (is.null(alternatives)) return(counts)
  offered <- paste(counts$item, counts$object) %in%
    paste(alternatives$item, alternatives$object)
  stopifnot(sum(offered) == nrow(alternatives), all(counts$n_responses[!offered] == 0))
  counts[offered, ]
}

flatten_condition <- function(d) {
  items <- test_items(d)
  alternatives <- test_alternatives(d, items)
  list(
    conditions = cbind(
      data.frame(label = d$label, condition = d$condition, n_subj = d$n_subj,
                 n_trials = length(d$train$words),
                 voc_sz = length(unique(present(d$train$words))),
                 ref_sz = length(unique(present(d$train$objects))),
                 n_test_items = nrow(items),
                 has_test_alternatives = !is.null(alternatives)),
      metadata[match(d$label, metadata$order_filename), metadata_cols]
    ),
    trials = data.frame(
      label = d$label, trial = seq_along(d$train$words),
      words = vapply(d$train$words, \(w) paste(present(w), collapse = ","), ""),
      objects = vapply(d$train$objects, \(o) paste(present(o), collapse = ","), "")
    ),
    accuracy = items,
    test_alternatives = alternatives,
    response_counts = response_counts(d, items, alternatives)
  )
}

rows <- lapply(xsl_datasets, flatten_condition)
table_names <- c("conditions", "trials", "accuracy", "test_alternatives", "response_counts")
tables <- lapply(setNames(nm = table_names), function(nm) {
  out <- do.call(rbind, lapply(rows, `[[`, nm))
  rownames(out) <- NULL
  out
})

# ---- check: the response counts reproduce accuracy ----
# done on the finished tables, joined by their keys, as a user of them would
check_responses <- function(tables) {
  acc <- tables$accuracy
  rc <- tables$response_counts
  key <- \(x) paste(x$label, x$item)
  stopifnot(!anyDuplicated(key(acc)), !anyDuplicated(paste(key(rc), rc$object)),
            setequal(key(acc), key(rc)))
  total <- tapply(rc$n_responses, key(rc), sum)[key(acc)]
  is_correct <- rc$object == acc$correct_object[match(key(rc), key(acc))]
  n_correct <- tapply(rc$n_responses * is_correct, key(rc), sum)[key(acc)]
  n_subj <- tables$conditions$n_subj[match(acc$label, tables$conditions$label)]
  bad <- total != n_subj | abs(n_correct / total - acc$accuracy) > 1e-9
  if (any(bad)) stop("response counts don't reproduce accuracy / n_subj for: ",
                     paste(key(acc)[bad], collapse = "; "))
}
check_responses(tables)

# ---- write ----
for (nm in table_names) {
  write.csv(tables[[nm]], file.path(out_dir, paste0(nm, ".csv")),
            row.names = FALSE, na = "", fileEncoding = "UTF-8")
}

cat("response counts reproduce the accuracy of all", nrow(tables$accuracy),
    "test items (", sum(tables$conditions$n_subj), "participants )\n")
for (nm in table_names) cat(nm, ":", nrow(tables[[nm]]), "rows\n")
for (col in c("description", "citation")) {
  missing <- tables$conditions$label[is.na(tables$conditions[[col]])]
  cat("conditions with no ", col, ": ",
      if (length(missing)) paste(missing, collapse = ", ") else "none", "\n", sep = "")
}
