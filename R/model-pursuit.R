# Stevens et al. 2014 pursuit model
# The pursuit model assumes that when word w is heard, it’s strongest associated meaning (h) is selected,
# and the association A(w,h) is updated based on the presence or absence of that referent.
# A(w,h) is increased if h is present in the current context, and no other association involving w is strengthened.
# If h is not present, A(w,h) is decreased and a single new referent is chosen from the context.
# Whenever the P(h’|w) for some h’ exceeds a threshold value, that meaning is added to the lexicon (never to be removed).

# for each word w in utterance
# 1) if w is novel, choose a referent in context with minimum association and give it gamma
# 2) else, add new objects to w's hypothesis space
# 3) if w is in the lexicon: if w's hypothesized meaning is in the scene, reward that meaning
#	 otherwise, penalize that meaning
# 4) if w is not in the current lexicon:
#      for each obj o in the scene, if o is not in the current lexicon, reward that meaning
# 5) update the current lexicon (threshold)

# following Bush and Mosteller (1951) Linear Reward-Penalty (LR-P) scheme:
# reward: p(h) = p(h) + gamma*(1-p(h)) and reduce all h'!=h: p(h') = p(h')*(1-gamma)
# penalty: p(h) = p(h)*(1-gamma)

#params = c(.2, .6, .05)

pursuit_model <- function(params, data, control) {
  gamma <- params[["gamma"]] # learning rate
  thresh <- params[["threshold"]] # threshold (prob) to move an association to the known lexicon
  lambda <- params[["lambda"]] # smoothing probability

  #reps <- control[["reps"]]
  start_matrix <- control[["start_matrix"]]
  # verbose <- control[["verbose"]]

  voc <- sort(unique(unlist(data$words)))
  ref <- sort(unique(unlist(data$objects[!is.na(data$objects)])))
  voc_sz <- length(voc) # vocabulary size
  ref_sz <- length(ref) # number of objects

  if (is.matrix(start_matrix)) {
    m <- start_matrix
  } else {
    m <- matrix(0, voc_sz, ref_sz) # association matrix A(w,h)
  }
  colnames(m) <- ref
  rownames(m) <- voc
  lexicon <- matrix(0, voc_sz, ref_sz) # for any association that reaches threshold
  colnames(lexicon) <- ref
  rownames(lexicon) <- voc
  comp_score <- rep(0, length(data$words))
  freq <- rep(0, voc_sz) # number of occurrences per pair, so far (to index the resps matrix)
  names(freq) <- voc
  keep_traj <- isTRUE(control[["keep_traj"]])
  traj <- list()

  for (t in seq_along(data$words)) {
    tr_w <- unlist(data$words[t])
    tr_w <- tr_w[!is.na(tr_w)]
    tr_w <- tr_w[tr_w != ""]
    tr_o <- unlist(data$objects[t])
    tr_o <- tr_o[!is.na(tr_o)]
    if (length(tr_o) == 0) {
      index <- t
      if (keep_traj) traj[[index]] <- m
      next
    }
    novel <- tr_w[which(freq[tr_w] == 0)] # novel words
    freq[tr_w] <- freq[tr_w] + 1 # tracks word freq
    # drop = FALSE here and below: with only one word (or object) in training,
    # m[, tr_o] (or m[tr_w, ]) would otherwise collapse to a vector
    have_hypoths <- tr_w[which(rowSums(m[tr_w, , drop = FALSE]) != 0)] # words which have non-zero assocs
    #need_hypoths = tr_w[which(rowSums(m[tr_w,1:ref_sz])==0)] # words with zero

    # initialize...
    # 1) if w is novel, select one from available refs with minimum assoc to any other word
    for (w in seq_along(novel)) {
      if (length(novel) == 0) next
      # find max assoc for each referent (including to words not on trial?)
      max_assoc <- apply(m[, tr_o, drop = FALSE], 2, max)
      # select one referent with minimum maximum association
      min_ref <- tr_o[which(max_assoc == min(max_assoc))]
      if (length(min_ref) > 1) min_ref <- sample(min_ref, 1) # break ties
      m[novel[w], min_ref] <- gamma
    }

    for (w in have_hypoths) {
      hypo <- which(m[w, ] == max(m[w, 1:ref_sz])) # strongest one
      if (length(hypo) > 1) hypo <- sample(hypo, 1) # (choose one if >1 strongest)
      if (!is.element(hypo, tr_o)) { # not on trial, so weaken:
        m[w, hypo] <- m[w, hypo] * (1 - gamma) # disconfirmed
        # not on trial, so random new hypothesized referent -- indexed into
        # tr_o, not sample(tr_o, 1): a single-object trial makes tr_o one
        # integer k, and sample(k, 1) draws from 1:k (see test-models.R)
        new_hyp <- tr_o[sample.int(length(tr_o), 1)]
        m[w, new_hyp] <- m[w, new_hyp] + gamma * (1 - m[w, new_hyp])
      } else {
        m[w, hypo] <- m[w, hypo] + gamma * (1 - m[w, hypo]) # confirmed: strengthen
      }
    }

    pm_w <- m + lambda
    pm_w <- pm_w / rowSums(pm_w) # Eq 1
    lexicon[which(pm_w > thresh)] <- 1 # add to lexicon
    if (keep_traj) traj[[t]] <- lexicon
    #comp_score[t] = sum(diag(lexicon) / rowSums(lexicon+1e-9)) # should use index
    comp_score[t] <- sum(get_perf(pm_w))
  }
  resp_prob <- get_perf(lexicon + 1e-12)

  # if(verbose) print(m)
  #want = list(perf=diag(pm_w), matrix=pm_w, comp_score=comp_score)
  xslFit(perf = as.numeric(resp_prob), matrix = lexicon + 1e-12, traj = traj) # other: comp_score=as.numeric(comp_score),
}

#' Stevens et al. 2014 pursuit model
#'
#' @param gamma learning rate
#' @param threshold threshold (probability) to move an association to the known lexicon
#' @param lambda smoothing probability
#'
#' @return An object of class xslMod
#' @export
#'
#' @examples
#' mod <- pursuit(gamma = .2, threshold = .3, lambda = .05)
#' xsl_run(mod, get_example_ambiguous_condition())
pursuit <- function(gamma, threshold, lambda) {
  xslMod(
    name = "pursuit",
    description = "Stevens et al. 2014 pursuit model",
    model = pursuit_model,
    params = list(gamma = gamma, threshold = threshold, lambda = lambda),
    stochastic = TRUE,
    supports_start_matrix = TRUE
  )
}
