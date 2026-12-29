# Tables for the XSL datasets page

`output/` holds `xsl_datasets` (47 conditions, 924 test items) as flat CSVs, meant to back a public data page built from the [datapage template](https://github.com/datapages/datapage). Nothing here is uploaded anywhere yet.

To regenerate them, run this from the package root:

```bash
Rscript datapage/flatten_xsl_datasets.R
```

The script stops without writing anything if the response counts don't reproduce a condition's accuracy and sample size, or if a condition doesn't have exactly one metadata row.

## Tables

Tables join on `label`, the condition's unique ID. Test-level tables join on `label` and `item`. Use `label`, not `condition`, to tell conditions apart: 215 and 222 are both named `1x3`.

| Table | One row per | Columns |
|---|---|---|
| `conditions.csv` | condition | `label`, `condition` (short name), `n_subj`, `n_trials`, `voc_sz` and `ref_sz` (words and objects in training), `n_test_items`, `has_test_alternatives`, then metadata: `description`, `experiment_name`, `dataset_name`, `citation`, `age_years`, `link`, `item_group`, `adult_data`, `sd_accuracy` |
| `trials.csv` | training trial | `label`, `trial`, `words`, `objects` (comma-separated IDs) |
| `accuracy.csv` | test item | `label`, `item`, `word` (the word tested), `correct_object`, `accuracy` (proportion of participants correct) |
| `test_alternatives.csv` | object offered on a test item | `label`, `item`, `object`, `is_correct` |
| `response_counts.csv` | test item and object | `label`, `item`, `object`, `n_responses` (participants who chose it, including 0) |

- **An item is not a word.** The 12 filtering conditions (`filt*`) test each of 12 words twice: items 1-12 with the word's own object correct, and items 13-24 with its partner's object correct. In every other condition, item `i` tests word `i`.
- **`test_alternatives.csv` covers only the 16 conditions whose alternatives are recorded**: 211-214 (4 objects per item) and `filt*` (11 per item). The package scores the others as a choice among all the condition's objects.
- **`response_counts.csv` lists only offered objects** for those 16 conditions, and all of the condition's objects for the rest.
- **`n_subj` counts participants within a condition.** Some people took part in several conditions, so its sum (1609) is not a count of distinct people.

## Metadata

The metadata columns come from the row of `data-raw/XSL-dataset-fields.csv` whose `order_filename` is the condition's label. Edit them there, then rerun the script.

## Known gaps

- **215's test format is unresolved** ([issue 44](https://github.com/kachergis/XSLmodels/issues/44)). It is scored among all 18 objects, but probably had fewer alternatives.
- **204 was probably tested with 18 objects, not 24.** None of its 360 responses is to the 6 extra objects that have no word (19-24), but the package scores it among all 24.
- **The Kachergis & Yu (2013) citation needs checking.** The metadata gives it for 23 conditions (201-207, 211-225 and 301), but the model comparison paper says 13 conditions come from that paper and that several others are unpublished data from Chen Yu's lab.
- **`sd_accuracy` is blank for 35 conditions, and `age_years` and `item_group` for all of them.**
