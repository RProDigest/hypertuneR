bowl <- function(trial) {
  x <- trial$suggest_float("x", -10, 10)
  y <- trial$suggest_float("y", -10, 10)
  (x - 2)^2 + (y + 1)^2
}

test_that("the same seed gives the same study and leaves the user's stream alone", {
  set.seed(9)
  before <- .Random.seed
  a <- create_study("minimize", seed = 3)$optimize(bowl, n_trials = 25)
  expect_identical(.Random.seed, before)
  b <- create_study("minimize", seed = 3)$optimize(bowl, n_trials = 25)
  expect_identical(trials(a)[1:5], trials(b)[1:5])
  c <- create_study("minimize", seed = 4)$optimize(bowl, n_trials = 25)
  expect_false(identical(trials(a)$x, trials(c)$x))
})

test_that("going on gives the same trials as running at once", {
  whole <- create_study("minimize", seed = 1)$optimize(bowl, n_trials = 30)
  parts <- create_study("minimize", seed = 1)
  parts$optimize(bowl, n_trials = 12)
  parts$optimize(bowl, n_trials = 18)
  expect_identical(trials(whole)$x, trials(parts)$x)
})

test_that("learning beats chance", {
  score <- function(sampler) {
    stats::median(vapply(1:15, function(seed) {
      create_study("minimize", sampler, seed = seed)$
        optimize(bowl, n_trials = 60)$best_value
    }, 0))
  }
  expect_lt(score(tpe_sampler()), score(random_sampler()) / 5)
  expect_lt(score(tpe_sampler(joint = FALSE)), score(random_sampler()) / 3)
})

test_that("the best trial follows the direction", {
  up <- create_study("maximize", seed = 1)$optimize(bowl, n_trials = 15)
  down <- create_study("minimize", seed = 1)$optimize(bowl, n_trials = 15)
  expect_identical(up$best_value, max(trials(up)$value))
  expect_identical(down$best_value, min(trials(down)$value))
  expect_identical(down$best_params$x, trials(down)$x[down$best_trial])
})

test_that("settings stay in their ranges and on their steps", {
  study <- create_study(seed = 2)
  study$optimize(function(trial) {
    a <- trial$suggest_int("a", 3, 12, step = 4)
    b <- trial$suggest_float("b", 0, 1, step = 0.25)
    c <- trial$suggest_float("c", 1e-4, 1e4, log = TRUE)
    d <- trial$suggest_int("d", 1, 1000, log = TRUE)
    e <- trial$suggest_int("e", 5, 5)
    f <- trial$suggest_float("f", 2, 2)
    a + b + log(c) + d / 1000
  }, n_trials = 80)
  t <- trials(study)
  expect_setequal(unique(t$a), c(3, 7, 11))
  expect_true(all(t$b %in% (0:4 / 4)))
  expect_true(all(t$c >= 1e-4 & t$c <= 1e4))
  expect_true(is.integer(t$d) && all(t$d >= 1 & t$d <= 1000))
  expect_true(all(t$e == 5) && all(t$f == 2))
})

test_that("random values cover a stepped range evenly", {
  study <- create_study(sampler = random_sampler(), seed = 5)
  study$optimize(function(trial) trial$suggest_int("n", 1, 5), n_trials = 1000)
  expect_gt(stats::chisq.test(table(trials(study)$n))$p.value, 0.001)
})

test_that("settings can depend on each other", {
  study <- create_study("minimize", seed = 1)
  study$optimize(function(trial) {
    if (trial$suggest_choice("kind", "a", "b") == "a") {
      return(1 + trial$suggest_float("p", 0, 1))
    }
    abs(trial$suggest_float("q", 0, 1) - 0.5)
  }, n_trials = 50)
  t <- trials(study)
  expect_identical(is.na(t$p), t$kind == "b")
  expect_identical(is.na(t$q), t$kind == "a")
  expect_gt(mean(utils::tail(t$kind, 25) == "b"), 0.7)
  expect_named(study$best_params, c("kind", "q"))
})

test_that("choices can be any value", {
  study <- create_study(seed = 1)
  study$optimize(function(trial) {
    f <- trial$suggest_choice("f", NULL, mean, "text", 1:3)
    if (is.null(f)) 2 else if (is.function(f)) 1 else 0
  }, n_trials = 30)
  expect_identical(study$best_params, list(f = NULL))
  expect_type(trials(study)$f, "character")
})

test_that("failed trials are recorded and the study goes on", {
  study <- create_study(seed = 1)
  expect_warning(study$optimize(function(trial) {
    x <- trial$suggest_float("x", 0, 1)
    if (x < 0.3) stop("too small")
    if (x > 0.9) return(NaN)
    x
  }, n_trials = 40), "trials failed")
  t <- trials(study)
  expect_identical(t$state == "failed", t$x < 0.3 | t$x > 0.9)
  expect_error(create_study()$optimize(function(trial) stop("no"), n_trials = 2),
               "Every trial failed. The first error was: no")
})

test_that("a median pruner stops what an inspection of the reports says", {
  study <- create_study("maximize", pruner = median_pruner(n_startup = 4),
                        seed = 1)
  study$optimize(function(trial) {
    x <- trial$suggest_float("x", 0, 1)
    for (step in 1:5) trial$report(x * step, step)
    x
  }, n_trials = 40)
  h <- study$history
  state <- vapply(h, `[[`, "", "state")
  expect_true(all(state[1:4] == "complete"))
  expect_true(any(state == "pruned"))
  for (i in which(state == "pruned")) {
    at <- utils::tail(h[[i]]$reports$step, 1)
    earlier <- Filter(function(t) t$state == "complete", h[seq_len(i - 1)])
    others <- vapply(earlier, function(t) t$reports$value[at], 0)
    expect_lt(max(h[[i]]$reports$value), stats::median(others))
  }
  expect_true(all(is.na(trials(study)$value[state == "pruned"])))
})

test_that("warm-up steps are respected and lower can be better", {
  study <- create_study("minimize", seed = 1,
                        pruner = median_pruner(n_startup = 2, n_warmup = 3))
  study$optimize(function(trial) {
    x <- trial$suggest_float("x", 0, 1)
    for (step in 1:6) trial$report(x, step)
    x
  }, n_trials = 30)
  stopped <- Filter(function(t) t$state == "pruned", study$history)
  expect_gt(length(stopped), 0)
  expect_true(all(vapply(stopped, function(t) max(t$reports$step), 0) > 3))
})

test_that("a halving pruner stops only at its checkpoints", {
  study <- create_study("maximize", random_sampler(),
                        halving_pruner(min_step = 1, factor = 3), seed = 1)
  study$optimize(function(trial) {
    x <- trial$suggest_float("x", 0, 1)
    for (step in 1:10) trial$report(x, step)
    x
  }, n_trials = 60)
  stopped <- Filter(function(t) t$state == "pruned", study$history)
  expect_true(all(vapply(stopped, function(t) max(t$reports$step), 0) %in%
                    c(1, 3, 9)))
  expect_gt(length(stopped), 30)
  expect_gt(study$best_value, 0.9)
})

test_that("a study is saved after every trial and can be resumed", {
  path <- tempfile(fileext = ".rds")
  whole <- create_study("minimize", seed = 7)$optimize(bowl, n_trials = 24)
  study <- create_study("minimize", seed = 7, storage = path)
  study$optimize(bowl, n_trials = 11)
  rm(study)
  again <- load_study(path)
  expect_identical(again$n_trials, 11L)
  again$optimize(bowl, n_trials = 13)
  expect_identical(trials(again)$x, trials(whole)$x)
  expect_identical(load_study(path)$best_value, again$best_value)
  expect_error(create_study(storage = path), "load_study")
  saveRDS(1, path)
  expect_error(load_study(path), "does not hold")
})

test_that("trials can run at the same time", {
  skip_on_os("windows")
  study <- create_study("minimize", seed = 1)
  study$optimize(bowl, n_trials = 21, n_jobs = 2)
  expect_identical(trials(study)$trial, 1:21)
  expect_identical(anyDuplicated(trials(study)$x), 0L)
})

test_that("a time limit ends the study", {
  study <- create_study(seed = 1)
  study$optimize(function(trial) {
    Sys.sleep(0.05)
    trial$suggest_float("x", 0, 1)
  }, timeout = 0.5)
  expect_true(study$n_trials > 1 && study$n_trials < 12)
})

test_that("known results can be added", {
  study <- create_study("minimize", seed = 1)
  study$add_trial(list(x = list(2, float_range(-10, 10)),
                       y = list(-1, float_range(-10, 10))), 0)
  study$optimize(bowl, n_trials = 5)
  expect_identical(study$best_trial, 1)
  expect_error(study$add_trial(list(x = list(99, float_range(0, 1))), 1),
               "outside its range")
})

test_that("importance finds the setting that matters", {
  skip_if_not_installed("randomForest")
  study <- create_study("minimize", random_sampler(), seed = 1)
  study$optimize(function(trial) {
    trial$suggest_float("a", -1, 1)^2 * 10 + trial$suggest_float("b", -1, 1) / 20
  }, n_trials = 60)
  out <- param_importance(study)
  expect_identical(out$param[1], "a")
  expect_gt(out$importance[1], 0.9)
  expect_equal(sum(out$importance), 1)
})

test_that("plots draw", {
  skip_if_not_installed("ggplot2")
  study <- create_study("minimize", seed = 1)
  study$optimize(function(trial) {
    k <- trial$suggest_choice("k", "a", "b")
    bowl(trial) + (k == "a") + trial$suggest_float("z", 0.1, 10, log = TRUE)
  }, n_trials = 15)
  for (type in c("history", "slice")) {
    expect_silent(ggplot2::ggplot_build(ggplot2::autoplot(study, type)))
  }
  skip_if_not_installed("randomForest")
  expect_silent(ggplot2::ggplot_build(ggplot2::autoplot(study, "importance")))
})

test_that("wrong arguments are refused with a reason", {
  expect_error(create_study("up"), "direction")
  expect_error(create_study(pruner = TRUE), "pruner")
  expect_error(create_study()$optimize(bowl), "n_trials")
  expect_error(float_range(2, 1), "low")
  expect_error(float_range(0, 1, log = TRUE), "above zero")
  expect_error(int_range(1.5, 3), "whole")
  expect_error(choices(), "at least one")
  expect_error(trials(create_study()), "no trials")
  twice <- function(trial) {
    trial$suggest_float("x", 0, 1)
    trial$suggest_float("x", 0, 2)
  }
  expect_error(create_study()$optimize(twice, n_trials = 1), "twice")
})
