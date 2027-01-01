#' Look at the trials of a study
#'
#' @param study A study from [create_study()] or a fitted [HyperSearchCV].
#' @return `trials()` gives a data frame (a tibble when 'tibble' is installed)
#'   with one row per trial: its number, state (`"complete"`, `"pruned"` or
#'   `"failed"`), value, settings and seconds. A setting that the trial did not
#'   use is missing.
#' @export
#' @examples
#' study <- create_study(direction = "minimize", seed = 1)
#' study$optimize(function(trial) {
#'   x <- trial$suggest_float("x", -5, 5)
#'   y <- trial$suggest_int("y", 1, 10)
#'   x^2 + y / 100
#' }, n_trials = 25)
#' trials(study)
trials <- function(study) {
  study <- as_study(study)
  history <- study$history
  names <- unique(unlist(lapply(history, function(t) names(t$params))))
  settings <- lapply(stats::setNames(nm = names), function(p) {
    values <- lapply(history, function(t) {
      if (p %in% names(t$params)) t$params[[p]] else NA
    })
    simple <- all(vapply(values, function(v) is.atomic(v) && length(v) == 1, NA))
    if (simple) unlist(values) else {
      used <- vapply(history, function(t) p %in% names(t$params), NA)
      ifelse(used, vapply(values, label, ""), NA)
    }
  })
  out <- data.frame(
    trial = vapply(history, function(t) as.integer(t$number), 0L),
    state = vapply(history, `[[`, "", "state"),
    value = vapply(history, `[[`, 0, "value")
  )
  for (p in names) out[[p]] <- settings[[p]]
  out$seconds <- vapply(history, `[[`, 0, "seconds")
  as_table(out)
}

#' Which settings mattered
#'
#' Fits a random forest that predicts the value of a trial from its settings, and
#' measures how much worse it gets when one setting is shuffled. Needs the
#' 'randomForest' package. Treat the result as a guide: a setting can look
#' unimportant only because its range was narrow.
#'
#' @inheritParams trials
#' @param seed Whole number that makes the forest repeatable.
#' @return A data frame (a tibble when 'tibble' is installed) with a row per
#'   setting, most important first. The `importance` column adds up to 1.
#' @export
#' @examples
#' study <- create_study(direction = "minimize", seed = 1)
#' study$optimize(function(trial) {
#'   x <- trial$suggest_float("x", -5, 5)
#'   y <- trial$suggest_int("y", 1, 10)
#'   x^2 + y / 100
#' }, n_trials = 40)
#' if (requireNamespace("randomForest", quietly = TRUE)) param_importance(study)
param_importance <- function(study, seed = 1) {
  study <- as_study(study)
  if (!requireNamespace("randomForest", quietly = TRUE)) {
    fail("param_importance() needs the 'randomForest' package")
  }
  done <- Filter(function(t) t$state == "complete" && is.finite(t$value),
                 study$history)
  if (length(done) < 10) fail("Too few finished trials: at least 10 are needed")
  names <- unique(unlist(lapply(done, function(t) names(t$stored))))
  X <- as.data.frame(lapply(stats::setNames(nm = names), function(p) {
    range <- Find(Negate(is.null), lapply(done, function(t) t$ranges[[p]]))
    x <- vapply(done, function(t) {
      if (is.null(t$stored[[p]])) NA_real_ else as.numeric(t$stored[[p]])
    }, 0)
    if (range$type == "choice") {
      return(factor(ifelse(is.na(x), "unused", x)))
    }
    x <- inner(range, x)
    x[is.na(x)] <- bounds(range)[1] - diff(bounds(range))
    x
  }), check.names = FALSE, optional = TRUE)
  y <- vapply(done, `[[`, 0, "value")
  score <- with_seed(seed, {
    forest <- randomForest::randomForest(X, y, ntree = 500, importance = TRUE)
    pmax(randomForest::importance(forest, type = 1, scale = FALSE)[, 1], 0)
  })
  if (sum(score) > 0) score <- score / sum(score)
  o <- order(-score)
  as_table(data.frame(param = names[o], importance = unname(score[o])))
}

as_study <- function(x) {
  if (inherits(x, "hypertuneR_search")) {
    if (is.null(x$study_)) fail("Call fit first")
    x <- x$study_
  }
  if (!inherits(x, "hypertuneR_study")) fail("study must come from create_study()")
  if (!length(x$history)) fail("The study has no trials yet")
  x
}

#' @export
print.hypertuneR_study <- function(x, ...) {
  state <- vapply(x$history, `[[`, "", "state")
  cat("A study to ", x$direction, ": ", length(state),
      if (length(state) == 1) " trial" else " trials", sep = "")
  if (any(state == "pruned")) cat(",", sum(state == "pruned"), "stopped early")
  if (any(state == "failed")) cat(",", sum(state == "failed"), "failed")
  cat("\n")
  if (!is.null(x$best_params)) {
    cat("  best value: ", format(x$best_value, digits = 5), " (trial ",
        x$best_trial, ")\n", sep = "")
    cat("  best settings:", paste(names(x$best_params),
                                  vapply(x$best_params, function(v) {
                                    if (is.numeric(v)) format(v, digits = 4) else
                                      label(v)
                                  }, ""),
                                  sep = " = ", collapse = ", "), "\n")
  }
  invisible(x)
}

#' Plot a study
#'
#' `"history"` shows the value of every trial and the best so far, `"slice"` the
#' value against each setting, and `"importance"` the result of
#' [param_importance()]. Needs the 'ggplot2' package.
#'
#' @param object A study from [create_study()].
#' @param type Which plot.
#' @param ... Not used.
#' @return A ggplot.
#' @exportS3Method ggplot2::autoplot
#' @examples
#' study <- create_study(direction = "minimize", seed = 1)
#' study$optimize(function(trial) {
#'   trial$suggest_float("x", -5, 5)^2
#' }, n_trials = 25)
#' if (requireNamespace("ggplot2", quietly = TRUE)) ggplot2::autoplot(study)
autoplot.hypertuneR_study <- function(object,
                                type = c("history", "slice", "importance"),
                                ...) {
  type <- match.arg(type)
  study <- as_study(object)
  blue <- "#0072B2"
  if (type == "importance") {
    data <- as.data.frame(param_importance(study))
    data$param <- factor(data$param, rev(data$param))
    return(ggplot2::ggplot(data, ggplot2::aes(.data$importance, .data$param)) +
             ggplot2::geom_col(fill = blue, width = 0.6) +
             ggplot2::labs(x = "importance", y = NULL))
  }
  data <- as.data.frame(trials(study))
  data <- data[data$state == "complete", ]
  if (!nrow(data)) fail("No trial has finished")
  if (type == "history") {
    running <- if (study$direction == "maximize") cummax else cummin
    data$best <- running(data$value)
    return(ggplot2::ggplot(data, ggplot2::aes(.data$trial, .data$value)) +
             ggplot2::geom_point(colour = "grey60") +
             ggplot2::geom_step(ggplot2::aes(y = .data$best), colour = blue,
                                linewidth = 0.9) +
             ggplot2::labs(x = "trial", y = "value"))
  }
  done <- study$history[data$trial]
  names <- unique(unlist(lapply(done, function(t) names(t$ranges))))
  slices <- do.call(rbind, lapply(names, function(p) {
    used <- Filter(function(t) !is.null(t$ranges[[p]]), done)
    range <- used[[1]]$ranges[[p]]
    where <- vapply(used, function(t) {
      if (range$type == "choice") as.numeric(t$stored[[p]]) else
        if (range$log) log10(t$stored[[p]]) else as.numeric(t$stored[[p]])
    }, 0)
    title <- if (range$type == "choice") {
      paste0(p, " (", paste(seq_along(range$values), vapply(range$values, label,
                                                            ""),
                            sep = " = ", collapse = ", "), ")")
    } else if (range$log) paste(p, "(log10)") else p
    data.frame(param = title, x = where, trial = vapply(used, `[[`, 0, "number"),
               value = vapply(used, `[[`, 0, "value"))
  }))
  ggplot2::ggplot(slices, ggplot2::aes(.data$x, .data$value,
                                       colour = .data$trial)) +
    ggplot2::geom_point() +
    ggplot2::facet_wrap(ggplot2::vars(.data$param), scales = "free_x") +
    ggplot2::scale_colour_gradient(low = "#C6DBEF", high = "#08306B") +
    ggplot2::labs(x = NULL, y = "value")
}
