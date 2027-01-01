#' Ways to stop poor trials early
#'
#' A trial that reports progress with `trial$report()` can be stopped when it
#' falls behind, which leaves more time for better ones.
#'
#' `median_pruner()` stops a trial whose best report so far is worse than the
#' median of the other finished trials at the same step. `halving_pruner()` sets
#' checkpoints and lets only the best share of trials past each one.
#'
#' @param n_startup Trials that must finish before any is stopped.
#' @param n_warmup No trial is stopped at or before this step.
#' @param quantile Share of finished trials that a trial must match: 0.5 is the
#'   median, and 0.25 keeps only trials as good as the best quarter.
#' @return A pruner for [create_study()].
#' @export
#' @examples
#' create_study(pruner = median_pruner(n_warmup = 1))
median_pruner <- function(n_startup = 5, n_warmup = 0, quantile = 0.5) {
  if (!is_whole(n_startup) || n_startup < 1) {
    fail("n_startup must be a positive whole number")
  }
  if (!is_number(n_warmup) || n_warmup < 0) {
    fail("n_warmup must be zero or more")
  }
  if (!is_number(quantile) || quantile <= 0 || quantile >= 1) {
    fail("quantile must be between 0 and 1")
  }
  structure(list(name = "median", stop = function(step, reports, history,
                                                  maximise) {
    done <- Filter(function(t) t$state == "complete", history)
    if (length(done) < n_startup || step <= n_warmup) return(FALSE)
    others <- unlist(lapply(done, function(t) {
      t$reports$value[t$reports$step == step]
    }))
    if (!length(others)) return(FALSE)
    if (maximise) {
      max(reports$value) < stats::quantile(others, 1 - quantile, names = FALSE)
    } else {
      min(reports$value) > stats::quantile(others, quantile, names = FALSE)
    }
  }), class = "hypertuneR_pruner")
}

#' @rdname median_pruner
#' @param min_step First checkpoint.
#' @param factor Each checkpoint is `factor` times as far as the one before, and
#'   one trial in `factor` gets past it.
#' @export
halving_pruner <- function(min_step = 1, factor = 3) {
  if (!is_whole(min_step) || min_step < 1) {
    fail("min_step must be a positive whole number")
  }
  if (!is_whole(factor) || factor < 2) {
    fail("factor must be a whole number of at least 2")
  }
  structure(list(name = "halving", stop = function(step, reports, history,
                                                   maximise) {
    rung <- min_step * factor^(0:60)
    if (!step %in% rung) return(FALSE)
    others <- unlist(lapply(history, function(t) {
      t$reports$value[t$reports$step == step]
    }))
    now <- utils::tail(reports$value, 1)
    all <- c(others, now)
    if (length(all) < factor) return(FALSE)
    better <- if (maximise) sum(all > now) else sum(all < now)
    better >= max(1, length(all) %/% factor)
  }), class = "hypertuneR_pruner")
}
