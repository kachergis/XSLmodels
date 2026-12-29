# Remember-or-guess choice rule

The choice rule of Yurovsky & Frank (2015): a learner hearing word `w`
recalls one of its remembered referents, or else guesses among the
objects on offer. Reading the association strengths `r_o = m[w, o]` of
the alternatives as the probabilities of recalling each one, the
probability of choosing object `o` among `k` alternatives is \$\$P(o) =
r_o + (1 - \textstyle\sum r) \\ g_o\$\$ when \\\sum r \le 1\\, where
\\g\\ is the guessing distribution, and \\P(o) = r_o / \sum r\\ (Luce
choice) when the strengths sum to more than

1.  The two agree at \\\sum r = 1\\. With one remembered object and
    uniform guessing this is \\M + (1 - M) / k\\, the paper's Eq. 5.

## Usage

``` r
remember_guess(m, word, objects, mu = 0, prior = NULL)
```

## Arguments

- m:

  A word-by-object matrix of association strengths (negative entries are
  treated as 0).

- word:

  The word: a row name of `m`, or a row index. A value not in `m` is a
  novel word.

- objects:

  The alternatives: column names of `m`, or column indices. An entry not
  in `m` is a novel object (strength 0 with every word).

- mu:

  Mutual-exclusivity strength, `mu >= 0`.

- prior:

  Optional weights over `objects` scaling the guessing distribution; an
  object with weight 0 is never chosen.

## Value

A numeric vector of choice probabilities over `objects`, summing to 1.

## Details

Unlike Luce choice, the rule depends on how many alternatives there are,
so it is not a transformation of the matrix (as
[`softmax_weights()`](https://www.kachergis.com/XSLmodels/reference/softmax_weights.md)
is), and it is not scale-free: strengths are probabilities.

**Mutual exclusivity.** Guesses are uniform by default. With `mu > 0`
they avoid objects associated with other words: \\g_o \propto \exp(-\mu
c_o)\\, where \\c_o\\ is object `o`'s summed strength with every word
but `w`. A novel word (not a row of `m`) has nothing to recall, so it is
a pure guess: chance with `mu = 0`, and below chance for objects already
named with `mu > 0`.

A model uses this rule in
[`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md),
[`get_perf()`](https://www.kachergis.com/XSLmodels/reference/get_perf.md),
[`mafc_test()`](https://www.kachergis.com/XSLmodels/reference/mafc_test.md)
and
[`choice_probabilities()`](https://www.kachergis.com/XSLmodels/reference/choice_probabilities.md)
when its parameters include `choice_rule = "remember_guess"` (and
optionally `mu`), as
[`yf2015()`](https://www.kachergis.com/XSLmodels/reference/yf2015.md)'s
do. For a stochastic model
[`xsl_run()`](https://www.kachergis.com/XSLmodels/reference/xsl_run.md)
applies it to the mean of the simulations' matrices; that is the mean of
the simulated learners' choice probabilities as long as no learner's
strengths sum to more than 1 and `mu = 0`, where the rule is linear.

## References

Yurovsky, D., & Frank, M. C. (2015). An integrative account of
constraints on cross-situational learning. *Cognition*, 145, 53-62.
[doi:10.1016/j.cognition.2015.07.013](https://doi.org/10.1016/j.cognition.2015.07.013)

## See also

[`predict_referent()`](https://www.kachergis.com/XSLmodels/reference/predict_referent.md),
whose `rule` argument uses it.

## Examples

``` r
m <- matrix(c(.6, .1, 0, 0, 0, .5), 2, byrow = TRUE,
            dimnames = list(c("A", "B"), c("a1", "a2", "b1")))
remember_guess(m, "A", c("a1", "a2"))          # .6 + .3 / 2 for a1
#> [1] 0.75 0.25
remember_guess(m, "A", c("a2", "x", "y"))      # a2 vs. two novel objects
#> [1] 0.4 0.3 0.3
remember_guess(m, "C", c("b1", "x"), mu = 2)   # a novel word avoids b1
#> [1] 0.2689414 0.7310586
```
