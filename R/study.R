#' Search for the best settings of a function
#'
#' A study runs your function many times, each time with new settings, and learns
#' from the results which settings to try next. The function can do anything: fit
#' a model, run a simulation or call another program. It gets a `trial`, asks it
#' for settings, and returns one number.
#'
#' @section Asking for settings:
#' * `trial$suggest_float(name, low, high, log = FALSE, step = NULL)`;
#' * `trial$suggest_int(name, low, high, log = FALSE, step = 1)`;
#' * `trial$suggest_choice(name, ...)` for one of the values in `...`.
#'
#' The arguments are as in [float_range()]. Use `if` and loops as you like, so
#' that a setting is asked for only when it is needed. Ask for the same name with
#' the same range each time, or what was learned about it is lost.
#'
#' @section Stopping a poor trial early:
#' Call `trial$report(value, step)` as the work goes on, where `step` counts up.
#' With a `pruner`, the trial is stopped there and then if it has fallen behind.
#'
#' @section Methods:
#' * `$optimize(objective, n_trials = NULL, timeout = NULL, n_jobs = NULL,
#'   verbose = FALSE)` runs trials until there are `n_trials` more or `timeout`
#'   seconds have passed, and returns the study. Call it again to go on. A trial
#'   that gives an error or a missing value is recorded as failed, and the study
#'   goes on. With `n_jobs` above 1, or `-1` for every core, that many trials run
#'   at a time in forked processes, and each batch learns from the ones before
#'   it. On Windows it is always one.
#' * `$add_trial(params, value)` records a result that you already have. `params`
#'   is a named list of `list(value, range)` pairs; see the examples.
#'
#' @section Attributes:
#' * `best_value`, `best_params`, `best_trial`: the best finished trial. The
#'   first one wins ties;
#' * `n_trials`: number of trials so far.
#'
#' @param direction `"maximize"` or `"minimize"`.
#' @param sampler How to choose settings: [tpe_sampler()] or [random_sampler()].
#' @param pruner How to stop poor trials early: `NULL` for never,
#'   [median_pruner()] or [halving_pruner()].
#' @param seed Optional whole number that makes the settings repeatable. It does
#'   not change the random numbers of your own function.
#' @param storage Optional path of an `.rds` file. The study is saved there after
#'   every trial, so that [load_study()] can go on after a crash or another day.
#' @return A study.
#' @export
#' @examples
#' study <- create_study(direction = "minimize", seed = 1)
#' study$optimize(function(trial) {
#'   x <- trial$suggest_float("x", -10, 10)
#'   (x - 2)^2
#' }, n_trials = 30)
#' study$best_params
#'
#' # a setting that exists only for one of the choices
#' study <- create_study(seed = 1)
#' study$optimize(function(trial) {
#'   shape <- trial$suggest_choice("shape", "flat", "hill")
#'   if (shape == "flat") return(0.5)
#'   1 - abs(trial$suggest_float("centre", 0, 1) - 0.3)
#' }, n_trials = 30)
#' trials(study)
create_study <- function(direction = "maximize", sampler = tpe_sampler(),
                         pruner = NULL, seed = NULL, storage = NULL) {
  if (!is_string(direction) || !direction %in% c("maximize", "minimize")) {
    fail('direction must be "maximize" or "minimize"')
  }
  if (!inherits(sampler, "hypertuneR_sampler")) {
    fail("sampler must be tpe_sampler() or random_sampler()")
  }
  if (!is.null(pruner) && !inherits(pruner, "hypertuneR_pruner")) {
    fail("pruner must be NULL, median_pruner() or halving_pruner()")
  }
  if (!is.null(seed) && !is_whole(seed)) fail("seed must be a whole number")
  if (!is.null(storage)) {
    if (!is_string(storage)) fail("storage must be the path of a file")
    if (file.exists(storage)) {
      fail(storage, " exists already. Use load_study() to go on with it")
    }
  }
  new_study(list(direction = direction, sampler = sampler, pruner = pruner,
                 seed = seed %||% sample.int(.Machine$integer.max, 1),
                 history = list()), storage)
}

#' @rdname create_study
#' @param path File that was the `storage` of a study.
#' @export
load_study <- function(path) {
  if (!is_string(path) || !file.exists(path)) fail("No study at ", path)
  state <- readRDS(path)
  if (!is.list(state) || !identical(state$format, "hypertuneR study 1")) {
    fail(path, " does not hold a hypertuneR study")
  }
  new_study(state, path)
}

new_study <- function(state, storage) {
  study <- structure(new.env(parent = emptyenv()), class = "hypertuneR_study")
  study$direction <- state$direction
  study$sampler <- state$sampler
  study$pruner <- state$pruner
  study$seed <- state$seed
  study$history <- state$history
  study$storage <- storage
  maximise <- state$direction == "maximize"

  save <- function() {
    if (is.null(storage)) return(invisible())
    temporary <- paste0(storage, ".tmp")
    saveRDS(list(format = "hypertuneR study 1", direction = study$direction,
                 sampler = study$sampler, pruner = study$pruner,
                 seed = study$seed, history = study$history), temporary)
    if (!file.rename(temporary, storage)) fail("Could not write ", storage)
  }
  update <- function() {
    study$n_trials <- length(study$history)
    done <- Filter(function(t) t$state == "complete", study$history)
    if (length(done)) {
      value <- vapply(done, `[[`, 0, "value")
      best <- done[[if (maximise) which.max(value) else which.min(value)]]
      study$best_trial <- best$number
      study$best_value <- best$value
      study$best_params <- best$params
    }
    save()
  }
  record <- function(trial, verbose) {
    study$history[[length(study$history) + 1]] <- trial
    update()
    if (verbose) {
      message("Trial ", trial$number, ": ", switch(
        trial$state, complete = format(trial$value, digits = 5),
        pruned = "stopped early", failed = paste("failed,", trial$error)))
    }
  }

  study$optimize <- function(objective, n_trials = NULL, timeout = NULL,
                             n_jobs = NULL, verbose = FALSE) {
    if (!is.function(objective)) fail("objective must be a function of a trial")
    if (is.null(n_trials) && is.null(timeout)) {
      fail("Give n_trials, timeout or both")
    }
    if (!is.null(n_trials) && (!is_whole(n_trials) || n_trials < 1)) {
      fail("n_trials must be a positive whole number")
    }
    if (!is.null(timeout) && (!is_number(timeout) || timeout <= 0)) {
      fail("timeout must be a positive number of seconds")
    }
    if (!is_flag(verbose)) fail("verbose must be TRUE or FALSE")
    cores <- count_cores(n_jobs)
    start <- proc.time()[["elapsed"]]
    before <- length(study$history)
    left <- n_trials %||% Inf
    while (left > 0 && (is.null(timeout) ||
                        proc.time()[["elapsed"]] - start < timeout)) {
      batch <- length(study$history) + seq_len(min(cores, left))
      one <- function(number) run_trial(number, objective, study)
      results <- if (length(batch) == 1) list(one(batch)) else {
        parallel::mclapply(batch, one, mc.cores = cores, mc.preschedule = FALSE)
      }
      for (i in seq_along(batch)) {
        result <- results[[i]]
        if (!is.list(result)) {
          result <- blank_trial(batch[i])
          result$error <- "the process ended without a result"
        }
        record(result, verbose)
      }
      left <- left - length(batch)
    }
    new <- study$history[seq_along(study$history) > before]
    bad <- Filter(function(t) t$state == "failed", new)
    if (length(bad) && length(bad) == length(new)) {
      fail("Every trial failed. The first error was: ", bad[[1]]$error)
    }
    if (length(bad)) {
      warning(length(bad), " of ", length(new), " trials failed. The first ",
              "error was: ", bad[[1]]$error, call. = FALSE)
    }
    invisible(study)
  }

  study$add_trial <- function(params, value) {
    if (!is_number(value)) fail("value must be a number")
    if (!is.list(params) || is.null(names(params)) ||
        !all(vapply(params, function(p) {
          is.list(p) && length(p) == 2 && inherits(p[[2]], "hypertuneR_range")
        }, NA))) {
      fail("params must be a named list of list(value, range) pairs")
    }
    trial <- blank_trial(length(study$history) + 1)
    for (name in names(params)) {
      trial <- store_value(trial, name, params[[name]][[2]],
                           position(params[[name]][[1]], params[[name]][[2]], name))
    }
    trial$state <- "complete"
    trial$value <- value
    record(trial, FALSE)
    invisible(study)
  }
  update()
  study
}

blank_trial <- function(number) {
  list(number = number, state = "failed", value = NA_real_, params = list(),
       stored = list(), ranges = list(),
       reports = data.frame(step = numeric(), value = numeric()),
       seconds = NA_real_, error = NULL)
}

store_value <- function(trial, name, range, stored) {
  trial$ranges[[name]] <- range
  trial$stored[[name]] <- stored
  value <- if (range$type == "choice") range$values[[stored]] else {
    if (range$type == "int") as.integer(round(stored)) else stored
  }
  trial$params[name] <- list(value)
  trial
}

# How a value given by the user is stored
position <- function(value, range, name) {
  if (range$type == "choice") {
    at <- which(vapply(range$values, identical, NA, value))
    if (!length(at)) fail(name, " is not one of its choices")
    return(at[1])
  }
  if (!is_number(value) || value < range$low || value > range$high) {
    fail(name, " is outside its range")
  }
  value
}

run_trial <- function(number, objective, study) {
  record <- blank_trial(number)
  maximise <- study$direction == "maximize"
  history <- Filter(function(t) t$state != "failed", study$history)
  sampler <- study$sampler
  draw <- new_stream(with_seed(study$seed, {
    stats::runif(number)[number] * .Machine$integer.max
  }))

  # settings that every earlier trial has are drawn together
  together <- list()
  if (sampler$name == "tpe" && sampler$joint && length(history)) {
    shared <- Reduce(intersect, lapply(history, function(t) names(t$ranges)))
    first <- history[[length(history)]]$ranges
    shared <- Filter(function(p) {
      all(vapply(history, function(t) identical(t$ranges[[p]], first[[p]]), NA))
    }, shared)
    if (length(shared)) {
      ranges <- first[sort(shared)]
      together <- draw(draw_tpe(ranges, history, sampler, maximise))
    }
  }
  suggest <- function(name, range) {
    if (!is_string(name) || !nzchar(name)) fail("name must be a string")
    known <- record$ranges[[name]]
    if (!is.null(known)) {
      if (!identical(known, range)) {
        fail(name, " was asked for twice with different ranges")
      }
      return(record$params[[name]])
    }
    stored <- if (!is.null(together[[name]]) &&
                  identical(first[[name]], range)) {
      together[[name]]
    } else if (sampler$name == "tpe") {
      draw(draw_tpe(stats::setNames(list(range), name), history, sampler,
                    maximise))[[name]]
    }
    if (is.null(stored)) stored <- draw(draw_random(range))
    record <<- store_value(record, name, range, stored)
    record$params[[name]]
  }
  trial <- structure(list(
    number = number,
    suggest_float = function(name, low, high, log = FALSE, step = NULL) {
      suggest(name, float_range(low, high, log, step))
    },
    suggest_int = function(name, low, high, log = FALSE, step = 1) {
      suggest(name, int_range(low, high, log, step))
    },
    suggest_choice = function(name, ...) suggest(name, choices(...)),
    suggest = suggest,
    report = function(value, step) {
      if (!is_number(value)) fail("value must be a number")
      if (!is_number(step)) fail("step must be a number")
      last <- record$reports$step[nrow(record$reports)]
      if (length(last) && step <= last) fail("step must go up")
      record$reports[nrow(record$reports) + 1, ] <<- list(step, value)
      if (!is.null(study$pruner) &&
          isTRUE(study$pruner$stop(step, record$reports, history, maximise))) {
        stop(structure(class = c("hypertuneR_pruned", "error", "condition"),
                       list(message = "trial stopped early", call = NULL)))
      }
      invisible()
    }
  ), class = "hypertuneR_trial")

  start <- proc.time()[["elapsed"]]
  tryCatch({
    value <- objective(trial)
    if (!is.numeric(value) || length(value) != 1 || is.na(value)) {
      fail("the objective must return one number that is not missing")
    }
    record$value <- as.numeric(value)
    record$state <- "complete"
  }, hypertuneR_pruned = function(e) {
    record$state <<- "pruned"
  }, error = function(e) {
    record$error <<- conditionMessage(e)
  })
  record$seconds <- proc.time()[["elapsed"]] - start
  record
}

count_cores <- function(n_jobs) {
  if (is.null(n_jobs)) return(1)
  if (!is_whole(n_jobs) || (n_jobs < 1 && n_jobs != -1)) {
    fail("n_jobs must be NULL, a positive whole number or -1")
  }
  if (.Platform$OS.type != "unix") return(1)
  if (n_jobs == -1) max(1, parallel::detectCores(), na.rm = TRUE) else n_jobs
}
