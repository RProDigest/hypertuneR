#' Tune a model of 'sklearnR'
#'
#' Cross-validates a model or pipeline with settings that learn from the trials
#' so far, then refits the best one on all the data. It is used like
#' [sklearnR::GridSearchCV], but you give ranges in place of lists of values and
#' say how many trials to run.
#'
#' @section Construction:
#' `HyperSearchCV$new(estimator, space, n_trials = 50, cv = 5, scoring = NULL,
#' pruner = median_pruner(), sampler = tpe_sampler(), timeout = NULL,
#' random_state = NULL, n_jobs = NULL, storage = NULL, verbose = FALSE)`
#'
#' * `estimator`: a classifier, regressor or pipeline of 'sklearnR'. It is not
#'   modified.
#' * `space`: a named list of ranges; see [float_range()]. For a pipeline, join
#'   the step and the setting with two underscores. Or a function of a trial that
#'   returns a named list of settings, for settings that depend on each other;
#'   see [create_study()].
#' * `cv`, `scoring`: as in [sklearnR::cross_val_score()]. Larger scores are
#'   better.
#' * `pruner`: after each fold the mean score so far is reported, and a trial
#'   that has fallen behind skips its other folds. `NULL` always runs every fold.
#' * `random_state`: optional whole number that makes the settings repeatable.
#' * the rest: as in [create_study()].
#'
#' @section Methods:
#' `$fit(X, y, groups = NULL)`, then `$predict(X)`, `$score(X, y)` and, when the
#' model has it, `$predict_proba(X)` with the refitted model. `$clone()` gives an
#' unfitted copy. The best of many scores is a little too good, so keep some rows
#' out of `$fit()` for a last check.
#'
#' @section Fitted attributes:
#' `best_params_`, `best_score_`, `best_estimator_`, `classes_` for classifiers
#' and `study_`, for [trials()] and [param_importance()].
#'
#' @format NULL
#' @usage NULL
#' @export
#' @examples
#' if (requireNamespace("sklearnR", quietly = TRUE)) {
#'   search <- HyperSearchCV$new(
#'     sklearnR::KNeighborsClassifier$new(),
#'     list(n_neighbors = int_range(1, 30),
#'          weights = choices("uniform", "distance")),
#'     n_trials = 15, random_state = 1
#'   )
#'   search$fit(iris[1:4], iris$Species)
#'   search$best_params_
#' }
HyperSearchCV <- list(new = function(estimator, space, n_trials = 50, cv = 5,
                                    scoring = NULL, pruner = median_pruner(),
                                    sampler = tpe_sampler(), timeout = NULL,
                                    random_state = NULL, n_jobs = NULL,
                                    storage = NULL, verbose = FALSE) {
  if (!requireNamespace("sklearnR", quietly = TRUE)) {
    fail("HyperSearchCV needs the 'sklearnR' package")
  }
  if (!is.environment(estimator) || !is.function(estimator$predict) ||
      !is.function(estimator$set_params)) {
    fail("estimator must be a classifier, regressor or pipeline of 'sklearnR'")
  }
  if (!is.function(space) &&
      (!is.list(space) || !length(space) || is.null(names(space)) ||
       !all(nzchar(names(space))) ||
       !all(vapply(space, inherits, NA, "hypertuneR_range")))) {
    fail("space must be a named list of ranges or a function of a trial")
  }
  estimator <- estimator$clone()
  search <- structure(new.env(parent = emptyenv()), class = "hypertuneR_search")
  search$name <- "HyperSearchCV"
  search$estimator <- estimator
  search$classifier <- estimator$classifier
  search$clone <- function() {
    HyperSearchCV$new(estimator, space, n_trials, cv, scoring, pruner, sampler,
                     timeout, random_state, n_jobs, storage, verbose)
  }
  configure <- function(params) {
    model <- estimator$clone()
    if (length(params)) do.call(model$set_params, params)
    model
  }
  settings <- function(trial) {
    if (is.function(space)) {
      params <- space(trial)
      if (!is.list(params) || (length(params) && is.null(names(params)))) {
        fail("space must return a named list of settings")
      }
      return(params)
    }
    out <- list()
    for (p in names(space)) out[p] <- list(trial$suggest(p, space[[p]]))
    out
  }

  search$fit <- function(X, y, groups = NULL) {
    splitter <- if (is.numeric(cv)) {
      if (isTRUE(estimator$classifier)) sklearnR::StratifiedKFold$new(cv) else
        sklearnR::KFold$new(cv)
    } else cv
    if (!is.list(splitter) || !is.function(splitter$split)) {
      fail("cv must be a number of folds or a splitter")
    }
    folds <- if (is.null(groups)) splitter$split(X, y) else
      splitter$split(X, y, groups)
    study <- create_study("maximize", sampler, pruner, random_state, storage)
    study$optimize(function(trial) {
      params <- settings(trial)
      model <- configure(params)
      scores <- numeric()
      for (k in seq_along(folds)) {
        one <- list(split = function(...) folds[k])
        scores[k] <- sklearnR::cross_val_score(model, X, y, cv = one,
                                               scoring = scoring)
        if (k < length(folds)) trial$report(mean(scores), k)
      }
      mean(scores)
    }, n_trials = n_trials, timeout = timeout, n_jobs = n_jobs,
    verbose = verbose)
    if (is.null(study$best_params)) fail("No trial finished")
    search$study_ <- study
    search$best_score_ <- study$best_value
    # a function may return settings that differ from what it asked for
    search$best_params_ <- if (is.function(space)) {
      settings(replay(study$history[[study$best_trial]]))
    } else study$best_params
    search$best_estimator_ <- configure(search$best_params_)$fit(X, y)
    search$classes_ <- search$best_estimator_$classes_
    if (is.function(search$best_estimator_$predict_proba)) {
      search$predict_proba <- function(X) best()$predict_proba(X)
    }
    invisible(search)
  }
  best <- function() {
    if (is.null(search$best_estimator_)) fail("Call fit first")
    search$best_estimator_
  }
  search$predict <- function(X) best()$predict(X)
  search$score <- function(X, y) {
    rows <- seq_len(nrow(X))
    fitted <- best()
    if (is.null(scoring)) return(fitted$score(X, y))
    if (is.function(scoring)) return(scoring(fitted, X, y))
    # score the fitted model as it is, with the metric given by name
    still <- new.env(parent = emptyenv())
    for (name in ls(fitted)) still[[name]] <- fitted[[name]]
    still$fit <- function(...) invisible(still)
    still$clone <- function() still
    class(still) <- class(fitted)
    sklearnR::cross_val_score(still, X, y, scoring = scoring,
                              cv = list(split = function(...) {
                                list(list(train = rows, test = rows))
                              }))
  }
  search
})

# A trial that gives back the settings of one that has run
replay <- function(trial) {
  get <- function(name, ...) trial$params[[name]]
  structure(list(number = trial$number, suggest_float = get, suggest_int = get,
                 suggest_choice = get, suggest = get,
                 report = function(...) invisible()), class = "hypertuneR_trial")
}

#' @export
print.hypertuneR_search <- function(x, ...) {
  cat("HyperSearchCV\n  estimator: ")
  print(x$estimator)
  if (is.null(x$study_)) cat("  (not fitted)\n") else print(x$study_)
  invisible(x)
}

#' @exportS3Method ggplot2::autoplot
autoplot.hypertuneR_search <- function(object, ...) {
  autoplot.hypertuneR_study(as_study(object), ...)
}

#' @export
#' @importFrom stats predict
predict.hypertuneR_search <- function(object, newdata, type = c("response", "prob"),
                                ...) {
  type <- match.arg(type)
  if (type == "response") return(object$predict(newdata))
  if (is.null(object$predict_proba)) fail("This model has no probabilities")
  object$predict_proba(newdata)
}
