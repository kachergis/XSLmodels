# Per-learner scoring of stochastic models (xslControl(scoring = "per_learner")):
# each simulated learner answers the test alone, and the prediction is the
# mean of the learners' choice probabilities.

labels <- vapply(xsl_datasets, `[[`, "", "label")
filt <- xsl_datasets[grepl("^filt", labels)]
# scored among all objects; a 4AFC test; filtering tests (correct = partner)
conds <- xsl_datasets[labels %in% c("201", "212", "filt3E_6L")]
run_seeded <- function(mod, data, ..., seed = 1) {
  set.seed(seed)
  xsl_run(mod, data, xslControl(...))
}
per_learner <- function(mod, data, ...) run_seeded(mod, data, ..., scoring = "per_learner")

# one learner's choice distribution over each item's alternatives, written out
# independently of the package's scoring code
learner_probs <- function(m, dat, choose) {
  if (length(dat$test) == 0) return(lapply(seq_len(nrow(m)), \(i) choose(unname(m[i, ]))))
  lapply(seq_along(dat$test$words), \(i) {
    choose(unname(m[as.character(dat$test$words[[i]]), as.character(dat$test$objects[[i]])]))
  })
}
luce <- function(v, d = 1) {
  v <- pmax(v, 0)^d
  if (sum(v) > 0) v / sum(v) else rep(1 / length(v), length(v))
}
softmax <- function(beta) function(v) exp(beta * v) / sum(exp(beta * v))
mean_probs <- function(f, choose) {
  ps <- lapply(f$sims, \(s) learner_probs(s$matrix, f$data, choose))
  lapply(seq_along(ps[[1]]), \(i) rowMeans(vapply(ps, `[[`, ps[[1]][[i]], i)))
}
p_correct <- function(probs, dat) {
  vapply(seq_along(probs), \(i) {
    if (length(dat$test) == 0) return(probs[[i]][i])
    target <- if (is.null(dat$test$correct)) dat$test$words[[i]] else dat$test$correct[[i]]
    probs[[i]][match(target, dat$test$objects[[i]])]
  }, 1)
}

test_that("deterministic models give identical results under both scorings", {
  data <- c(conds, list(kachergis_priming[["4x4 6x"]]))
  registry <- xsl_model_registry()
  for (nm in setdiff(names(registry), c("fgt2009", "fgt2009_rsa"))) {  # slow samplers
    mod <- registry[[nm]]$constructor()
    if (mod$stochastic) next
    for (obj in c("sse", "binomial", "multinomial")) {
      expect_identical(per_learner(mod, data, objective = obj),
                       run_seeded(mod, data, objective = obj), info = paste(nm, obj))
    }
  }
})

test_that("summed scoring is the default, and scoring doesn't change the simulations", {
  expect_equal(xslControl()$scoring, "summed")
  expect_error(xslControl(scoring = "mean"))
  mod <- propose_but_verify(alpha = .5, alpha_increase = .3)
  default <- run_seeded(mod, conds, n_sim = 5)
  expect_identical(run_seeded(mod, conds, n_sim = 5, scoring = "summed"), default)
  # an xslControl built before the option existed
  old <- xslControl(n_sim = 5)
  old$scoring <- NULL
  set.seed(1)
  expect_identical(xsl_run(mod, conds, old), default)
  pl <- per_learner(mod, conds, n_sim = 5)
  for (i in seq_along(conds)) {
    expect_identical(pl$fits[[i]]$matrix, default$fits[[i]]$matrix)
    expect_identical(pl$fits[[i]]$responses, default$fits[[i]]$responses)
    expect_null(pl$fits[[i]]$sims)
  }
})

test_that("hypothesis-testing models no longer predict 1 on the filtering conditions", {
  expect_length(filt, 12)
  for (mod in list(propose_but_verify(alpha = .5, alpha_increase = .3), guess_and_test(f = .3, sa = .7))) {
    summed <- run_seeded(mod, filt, n_sim = 100)
    pl <- per_learner(mod, filt, n_sim = 100)
    expect_true(all(vapply(summed$fits, \(f) all(f$perf > 1 - 1e-9), TRUE)), info = mod$name)
    expect_true(all(vapply(pl$fits, \(f) all(f$perf < .99), TRUE)), info = mod$name)
    expect_true(all(vapply(pl$fits, \(f) all(f$perf > 0), TRUE)), info = mod$name)
    expect_lt(pl$sse, summed$sse)
  }
})

test_that("the prediction is the mean of the learners' own choices, on every scoring path", {
  power_pbv <- propose_but_verify(alpha = .5, alpha_increase = .3)
  power_pbv$params$ch_dec <- 2.5
  phi_pbv <- propose_but_verify(alpha = .5, alpha_increase = .3)
  phi_pbv$params$phi <- 4
  cases <- list(
    luce = list(uncfam_sampling(X = .3, B = 1, C = .95, K = 1), luce),
    ch_dec = list(power_pbv, \(v) luce(v, 2.5)),
    phi = list(phi_pbv, softmax(4)),
    softmax_rl = list(softmax_rl(alpha = .3, beta = 3), softmax(3))
  )
  for (nm in names(cases)) {
    mod <- cases[[nm]][[1]]
    r <- per_learner(mod, conds, n_sim = 8, keep_sims = TRUE, objective = "multinomial", lapse = .05)
    b <- per_learner(mod, conds, n_sim = 8, objective = "binomial", lapse = .05)
    for (i in seq_along(r$fits)) {
      f <- r$fits[[i]]
      probs <- mean_probs(f, cases[[nm]][[2]])
      info <- paste(nm, f$data$label)
      expect_equal(unname(f$perf), p_correct(probs, f$data), info = info)
      expect_equal(f$sse, sum((p_correct(probs, f$data) - f$data$accuracy)^2), info = info)
      # choice_probabilities() on the learners' matrices is the same distribution
      ch <- choice_probabilities(lapply(f$sims, `[[`, "matrix"), f$data, d = mod$params$ch_dec,
                                 phi = if (nm == "softmax_rl") mod$params$beta else mod$params$phi)
      expect_equal(ch$p, probs, info = info)
      lapsed <- lapply(probs, \(p) .95 * p + .05 / length(p))
      expect_equal(f$loglik, sum(mapply(\(h, p) dmultinom(h, prob = p, log = TRUE), ch$counts, lapsed)),
                   info = info)
      expect_equal(b$fits[[i]]$loglik,
                   sum(dbinom(round(f$data$accuracy * f$data$n_subj), f$data$n_subj,
                              p_correct(lapsed, f$data), log = TRUE)), info = info)
    }
  }
})

test_that("a learner who knows none of the alternatives guesses uniformly", {
  # every learner's only hypothesis for word 1 is object 3, which isn't offered
  # to half of the items
  know3 <- xslMod("know3", "always hypothesizes object 3", params = list(), stochastic = TRUE,
                  model = \(params, data, control) {
                    m <- matrix(0, 3, 3, dimnames = list(1:3, 1:3))
                    m[, 3] <- 1
                    xslFit(perf = get_perf(m), matrix = m)
                  })
  d <- xslData(train = list(words = list(1:3), objects = list(1:3)),
               test = list(words = list(1, 2, 3), objects = list(1:2, c(1, 2, 3), c(3, 1))),
               accuracy = c(.5, .5, .5))
  expect_equal(per_learner(know3, d, n_sim = 3)$fits[[1]]$perf, c(1 / 2, 0, 1))
})

test_that("softmax_rl()'s beta matters at test only with per-learner scoring", {
  # same learners (beta also drives learning), scored with different betas
  mod <- softmax_rl(alpha = .3, beta = 3)
  frozen <- mod
  frozen$model <- \(params, data, control) mod$model(mod$params, data, control)
  sharper <- frozen
  sharper$params$beta <- 10
  for (d in conds) {
    expect_identical(run_seeded(frozen, d, n_sim = 5)$fits[[1]]$perf,
                     run_seeded(sharper, d, n_sim = 5)$fits[[1]]$perf)
    expect_false(isTRUE(all.equal(per_learner(frozen, d, n_sim = 5)$fits[[1]]$perf,
                                  per_learner(sharper, d, n_sim = 5)$fits[[1]]$perf)))
  }
  # without a test, it is the accuracy the model itself computes with softmax
  f <- per_learner(mod, conds[[1]], n_sim = 5)$fits[[1]]
  expect_equal(unname(f$perf), colMeans(f$responses))
  expect_error(xslMod("x", "x", identity, list(a = 1), TRUE, softmax_param = "beta"))
})

test_that("per-learner scoring works on multi-block designs", {
  d <- kachergis_priming[["4x4 3/6/9x"]]
  mod <- softmax_rl(alpha = .3, beta = 3)
  for (obj in c("sse", "binomial", "multinomial")) {
    f <- per_learner(mod, d, n_sim = 4, keep_sims = TRUE, objective = obj)$fits[[1]]
    expect_equal(dim(f$perf), c(4, 18))
    for (b in 1:4) {
      expect_equal(unname(f$perf[b, ]), p_correct(mean_probs(f$blocks[[b]], softmax(3)), list()))
    }
    if (obj != "sse") expect_equal(f$loglik, sum(vapply(f$blocks, `[[`, 1, "loglik")))
  }
})

test_that("every stochastic model gives valid per-learner predictions", {
  skip_on_cran()
  registry <- xsl_model_registry()
  for (nm in names(registry)) {
    mod <- registry[[nm]]$constructor()
    if (!mod$stochastic) next
    for (f in per_learner(mod, conds, n_sim = 2, objective = "multinomial")$fits) {
      expect_true(all(is.finite(f$perf) & f$perf >= 0 & f$perf <= 1), info = nm)
      expect_true(is.finite(f$loglik), info = nm)
    }
  }
})

test_that("models can be fit and cross-validated with per-learner scoring", {
  de <- DEoptim::DEoptim.control(NP = 20, itermax = 1, trace = FALSE)
  ctrl <- xslControl(n_sim = 3, scoring = "per_learner")
  fit <- xsl_fit(softmax_rl(alpha = .3, beta = 3), conds, lower = c(.01, .1), upper = c(1, 20),
                 control = ctrl, deoptim_control = de, seed = 1)[[1]]
  expect_true(is.finite(fit$optim$bestval))
  cv <- cross_validated_group_fits(guess_and_test(f = .3, sa = .7), conds, lower = c(.01, .01),
                                   upper = c(1, 1), n_folds = 3, control = ctrl,
                                   deoptim_control = de, seed = 1)
  expect_true(all(is.finite(cv$test_sse)))
})

test_that("per-learner scoring uses the remember-or-guess rule, with and without mu", {
  data <- c(conds, list(kachergis_priming[["4x4 3/6/9x"]]))
  for (mu in c(0, 2)) {
    mod <- yf2015(sigma = .57, lambda = .17, gamma = 1.62, mu = mu)
    expect_true(mod$stochastic)
    r <- per_learner(mod, data, n_sim = 4, keep_sims = TRUE, objective = "multinomial", lapse = .05)
    for (f in c(r$fits[1:3], r$fits[[4]]$blocks)) {
      items <- if (length(f$data$test)) f$data$test else list(words = as.list(1:18), objects = rep(list(1:18), 18))
      probs <- lapply(seq_along(items$words), \(i) rowMeans(vapply(f$sims, \(s) {
        remember_guess(s$matrix, as.character(items$words[[i]]), as.character(items$objects[[i]]), mu = mu)
      }, numeric(length(items$objects[[i]])))))
      expect_equal(unname(f$perf), p_correct(probs, f$data))
      ch <- choice_probabilities(lapply(f$sims, `[[`, "matrix"), f$data, rule = "remember_guess", mu = mu, lapse = .05)
      expect_equal(ch$p, lapply(probs, \(p) .95 * p + .05 / length(p)))
      expect_equal(f$loglik, sum(mapply(\(h, p) dmultinom(h, prob = p, log = TRUE), ch$counts, ch$p)))
    }
  }
})
