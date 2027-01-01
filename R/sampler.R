#' Ways to choose the next trial
#'
#' `tpe_sampler()` learns from the trials so far. It splits them into a small
#' group of good ones and the rest, models where each group lies, and picks the
#' candidate that looks most like the good group and least like the rest. This is
#' the tree-structured Parzen estimator, with the default settings of 'Optuna'.
#' `random_sampler()` ignores earlier trials.
#'
#' @param n_startup Random trials before learning starts.
#' @param n_candidates Candidates compared for each new trial.
#' @param joint Whether to model the settings together, so that the search can
#'   follow settings that depend on each other. Settings that are not in every
#'   trial so far are always modelled one at a time.
#' @return A sampler for [create_study()].
#' @references Bergstra J, Bardenet R, Bengio Y, Kegl B (2011). "Algorithms for
#'   Hyper-Parameter Optimization." *Advances in Neural Information Processing
#'   Systems*, 24.
#'
#'   Falkner S, Klein A, Hutter F (2018). "BOHB: Robust and Efficient
#'   Hyperparameter Optimization at Scale." *Proceedings of the 35th
#'   International Conference on Machine Learning*.
#' @export
#' @examples
#' create_study(sampler = tpe_sampler(n_startup = 5), seed = 1)
tpe_sampler <- function(n_startup = 10, n_candidates = 24, joint = TRUE) {
  if (!is_whole(n_startup) || n_startup < 1) {
    fail("n_startup must be a positive whole number")
  }
  if (!is_whole(n_candidates) || n_candidates < 1) {
    fail("n_candidates must be a positive whole number")
  }
  if (!is_flag(joint)) fail("joint must be TRUE or FALSE")
  structure(list(name = "tpe", n_startup = n_startup,
                 n_candidates = n_candidates, joint = joint),
            class = "hypertuneR_sampler")
}

#' @rdname tpe_sampler
#' @export
random_sampler <- function() {
  structure(list(name = "random"), class = "hypertuneR_sampler")
}

# A random value, as it is stored: a number, or the position of a choice
draw_random <- function(range) {
  if (range$type == "choice") return(sample.int(length(range$values), 1))
  b <- bounds(range)
  outer_value(range, stats::runif(1, b[1], b[2]))
}

# Values for `ranges` (a named list) given the finished trials. NULL means that
# there is too little to learn from.
draw_tpe <- function(ranges, history, sampler, maximise) {
  n <- length(history)
  if (n < sampler$n_startup) return(NULL)
  good <- seq_len(n) %in% best_trials(history, min(ceiling(0.1 * n), 25), maximise)
  has <- vapply(history, function(t) {
    all(vapply(names(ranges), function(p) {
      identical(t$ranges[[p]], ranges[[p]])
    }, NA))
  }, NA)
  values <- function(which) {
    lapply(stats::setNames(nm = names(ranges)), function(p) {
      vapply(history[which], function(t) as.numeric(t$stored[[p]]), 0)
    })
  }
  below <- parzen(ranges, values(good & has))
  above <- parzen(ranges, values(!good & has))
  candidates <- parzen_sample(below, ranges, sampler$n_candidates)
  gain <- parzen_density(below, ranges, candidates) -
    parzen_density(above, ranges, candidates)
  lapply(candidates, `[`, which.max(gain))
}

# Positions of the k best trials. Finished trials come before stopped ones, and
# stopped ones are ordered by how far they got, then by their last report.
best_trials <- function(history, k, maximise) {
  sign <- if (maximise) -1 else 1
  done <- vapply(history, function(t) t$state == "complete", NA)
  value <- vapply(history, function(t) {
    if (t$state == "complete") return(t$value)
    if (nrow(t$reports)) utils::tail(t$reports$value, 1) else Inf * sign
  }, 0)
  reached <- vapply(history, function(t) {
    if (nrow(t$reports)) as.numeric(utils::tail(t$reports$step, 1)) else -Inf
  }, 0)
  reached[done] <- 0
  utils::head(order(!done, -reached, sign * value), k)
}

# A mixture with one kernel per trial plus a wide one that covers the whole range
parzen <- function(ranges, values) {
  n <- length(values[[1]])
  weight <- c(trial_weights(n), 1)
  kernels <- lapply(stats::setNames(nm = names(ranges)), function(p) {
    range <- ranges[[p]]
    if (range$type == "choice") {
      m <- length(range$values)
      prob <- matrix(1 / (n + 1), n + 1, m)
      prob[cbind(seq_len(n), values[[p]])] <- 1 + 1 / (n + 1)
      prob[n + 1, ] <- 1
      return(prob / rowSums(prob))
    }
    b <- bounds(range)
    width <- b[2] - b[1]
    mu <- c(inner(range, values[[p]]), mean(b))
    sd <- c(neighbour_gap(mu[-(n + 1)], b), width)
    sd <- pmin(pmax(sd, width / min(100, n + 2)), max(width, 1e-12))
    sd[n + 1] <- max(width, 1e-12)
    list(mu = mu, sd = sd, lo = b[1], hi = b[2])
  })
  list(weight = weight / sum(weight), kernels = kernels)
}

# The newest 25 trials count fully and older ones less
trial_weights <- function(n) {
  if (n < 25) return(rep(1, n))
  c(seq(1 / n, 1, length.out = n - 25), rep(1, 25))
}

# The larger of the distances to the kernels on either side. A kernel on its own
# is measured to the ends of the range.
neighbour_gap <- function(mu, b) {
  n <- length(mu)
  if (n == 0) return(numeric())
  if (n == 1) return(max(mu - b[1], b[2] - mu))
  o <- order(mu)
  gap <- diff(mu[o])
  sd <- numeric(n)
  sd[o] <- pmax(c(gap[1], gap), c(gap, gap[n - 1]))
  sd
}

parzen_sample <- function(mixture, ranges, size) {
  from <- sample.int(length(mixture$weight), size, TRUE, mixture$weight)
  lapply(stats::setNames(nm = names(ranges)), function(p) {
    k <- mixture$kernels[[p]]
    u <- stats::runif(size)
    if (ranges[[p]]$type == "choice") {
      upto <- t(apply(k[from, , drop = FALSE], 1, cumsum))
      if (ncol(k) == 1) return(rep(1, size))
      return(pmin(rowSums(u > upto) + 1, ncol(k)))
    }
    if (k$lo == k$hi) return(rep(ranges[[p]]$low, size))
    mu <- k$mu[from]
    sd <- k$sd[from]
    a <- stats::pnorm(k$lo, mu, sd)
    z <- stats::qnorm(a + u * (stats::pnorm(k$hi, mu, sd) - a), mu, sd)
    outer_value(ranges[[p]], pmin(pmax(z, k$lo), k$hi))
  })
}

# Log density of each candidate: all settings of one kernel multiply, then the
# kernels add up
parzen_density <- function(mixture, ranges, x) {
  each <- matrix(log(mixture$weight), length(x[[1]]), length(mixture$weight),
                 byrow = TRUE)
  for (p in names(ranges)) {
    k <- mixture$kernels[[p]]
    range <- ranges[[p]]
    if (range$type == "choice") {
      each <- each + t(log(k[, x[[p]], drop = FALSE]))
      next
    }
    if (k$lo == k$hi) next
    inside <- stats::pnorm(k$hi, k$mu, k$sd) - stats::pnorm(k$lo, k$mu, k$sd)
    mass <- vapply(seq_along(k$mu), function(j) {
      if (is.null(range$step)) {
        stats::dnorm(inner(range, x[[p]]), k$mu[j], k$sd[j])
      } else {
        h <- half_step(range)
        stats::pnorm(inner(range, x[[p]] + h), k$mu[j], k$sd[j]) -
          stats::pnorm(inner(range, x[[p]] - h), k$mu[j], k$sd[j])
      }
    }, numeric(length(x[[p]])))
    mass <- matrix(mass, ncol = length(k$mu))
    each <- each + log(pmax(mass, 1e-300)) -
      matrix(log(inside), nrow(each), ncol(each), byrow = TRUE)
  }
  top <- apply(each, 1, max)
  top + log(rowSums(exp(each - top)))
}
