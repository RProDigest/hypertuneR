# hypertuneR <img src="man/figures/logo.png" align="right" height="139" alt="hypertuneR hex logo" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/RProDigest/hypertuneR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/RProDigest/hypertuneR/actions/workflows/R-CMD-check.yaml)
[![License: GPL v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](LICENSE.md)
<!-- badges: end -->

hypertuneR finds good settings for any R function. It learns from the trials so far to
choose the next one, and can stop poor trials early. It works like the Python
package [Optuna](https://optuna.org), but it is written in R and needs no Python.

Use it for a model, a simulation or any code that takes settings and gives back a
number.

## Installation

```r
# install.packages("remotes")
remotes::install_github("RProDigest/hypertuneR")
```

## Tune any function

Write a function that asks a `trial` for settings and returns one number:

```r
library(hypertuneR)

study <- create_study(direction = "minimize", seed = 1)

study$optimize(\(trial) {
  x <- trial$suggest_float("x", -10, 10)
  y <- trial$suggest_float("y", -10, 10)
  (x - 2)^2 + (y + 1)^2
}, n_trials = 100)

study
trials(study)            # a tibble with one row per trial
param_importance(study)  # which settings mattered
autoplot(study)          # an ordinary ggplot
```

Settings can depend on each other, because the function is ordinary R code:

```r
\(trial) {
  kind <- trial$suggest_choice("kind", "linear", "radial")
  cost <- trial$suggest_float("cost", 0.01, 100, log = TRUE)
  if (kind == "radial") {
    gamma <- trial$suggest_float("gamma", 0.001, 10, log = TRUE)
  }
  # fit, score and return
}
```

## Tune a sklearnR pipeline

`HyperSearchCV` is used like `GridSearchCV` of
[sklearnR](https://github.com/RProDigest/sklearnR), with ranges in place of lists
of values. Trials that fall behind skip their remaining folds.

```r
library(tidyverse)
library(sklearnR)

model <- Pipeline$new(list(
  scale = StandardScaler$new(),
  svc   = SVC$new()
))

search <- HyperSearchCV$new(
  model,
  list(svc__C     = float_range(0.01, 1000, log = TRUE),
       svc__gamma = float_range(0.0001, 10, log = TRUE)),
  n_trials = 40, random_state = 42
)
search$fit(iris |> select(-Species), iris |> pull(Species))

search$best_params_
trials(search)
```

It also takes the models that
[whittlr](https://github.com/RProDigest/whittlr) keeps:
`HyperSearchCV$new(whittle(screen)$SVC, ...)`.

## What it does

- **Learns as it goes**, with the tree-structured Parzen estimator, for one
  setting at a time or all together.
- **Stops poor trials early**: report progress with `trial$report()` and choose
  `median_pruner()` or `halving_pruner()`.
- **Saves and resumes**: give `storage = "study.rds"`, and `load_study()` goes on
  from the last finished trial.
- **Survives errors**: a trial that fails is recorded, and the study goes on.
- **Is repeatable**: a `seed` gives the same settings and does not touch your own
  random numbers.
- **Runs in parallel** with `n_jobs`, on macOS and Linux.

## How it compares with Optuna

Median distance from the best possible value after 100 trials, over 60 seeds
(lower is better), against Optuna 5.1.0 with its default sampler:

| Problem | hypertuneR | Optuna | Random search |
|---|---|---|---|
| Bowl, 2 settings | 0.011 | 0.012 | 1.084 |
| Branin, 2 settings | 0.027 | 0.030 | 0.292 |
| Hartmann, 6 settings | 0.111 | 0.106 | 1.135 |
| Log, whole-number and choice settings | 0.002 | 0.001 | 0.428 |
| Settings that depend on a choice | 0.019 | 0.016 | 0.183 |

None of the differences between hypertuneR and Optuna is statistically significant
(Wilcoxon tests, all p > 0.5). Optuna is faster for each trial, and it does things
that hypertuneR does not: several goals at once, a dashboard, shared databases and many
more samplers.

## Good to know

- With one or two settings and quick fits, a grid search does just as well. hypertuneR
  earns its place with more settings, wide ranges or slow fits.
- The best of many scores is a little too good. Keep some rows out of the search
  for a last check.
- The more trials you run, the more a small data set can be over-tuned.

## Licence

GPL-3. hypertuneR is an independent project and is not affiliated with Optuna. Its
sampler follows Optuna's default settings; see
[inst/COPYRIGHTS](inst/COPYRIGHTS) for Optuna's MIT licence.
