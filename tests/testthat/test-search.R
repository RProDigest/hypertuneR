skip_if_not_installed("sklearnR")

pipe <- function() {
  sklearnR::Pipeline$new(list(
    scale = sklearnR::StandardScaler$new(),
    model = sklearnR::LogisticRegression$new()
  ))
}
folds <- sklearnR::StratifiedKFold$new(4, shuffle = TRUE, random_state = 1)

test_that("a search scores and refits as cross_val_score() would", {
  search <- HyperSearchCV$new(pipe(), list(
    model__C = float_range(0.001, 100, log = TRUE)
  ), n_trials = 12, cv = folds, pruner = NULL, random_state = 1)
  expect_error(search$predict(iris[1:4]), "Call fit first")
  search$fit(iris[1:4], iris$Species)
  best <- pipe()
  do.call(best$set_params, search$best_params_)
  expect_equal(search$best_score_, mean(sklearnR::cross_val_score(
    best, iris[1:4], iris$Species, cv = folds)))
  best$fit(iris[1:4], iris$Species)
  expect_identical(search$predict(iris[1:4]), best$predict(iris[1:4]))
  expect_equal(search$score(iris[1:4], iris$Species),
               best$score(iris[1:4], iris$Species))
  expect_equal(predict(search, iris[1:4], type = "prob"),
               best$predict_proba(iris[1:4]))
  expect_identical(nrow(trials(search)), 12L)
  expect_output(print(search), "best settings")
  expect_null(search$clone()$study_)
})

test_that("a pruned search skips folds", {
  search <- HyperSearchCV$new(pipe(), list(
    model__C = float_range(1e-6, 100, log = TRUE)
  ), n_trials = 30, cv = folds, random_state = 2)
  search$fit(iris[1:4], iris$Species)
  expect_true(any(trials(search)$state == "pruned"))
})

test_that("a space can be a function, and a metric a name", {
  search <- HyperSearchCV$new(pipe(), function(trial) {
    kind <- trial$suggest_choice("kind", "linear", "near")
    if (kind == "linear") {
      list(model__C = trial$suggest_float("C", 0.01, 10, log = TRUE))
    } else {
      list(model = sklearnR::KNeighborsClassifier$new(
        n_neighbors = trial$suggest_int("k", 1, 15)))
    }
  }, n_trials = 15, scoring = "balanced_accuracy", random_state = 1)
  search$fit(iris[1:4], iris$Species)
  expect_gt(search$best_score_, 0.9)
  expect_equal(search$score(iris[1:4], iris$Species),
               sklearnR::balanced_accuracy_score(iris$Species,
                                                 search$predict(iris[1:4])))
})

test_that("regression and groups work", {
  X <- CO2[c("conc")]
  search <- HyperSearchCV$new(
    sklearnR::DecisionTreeRegressor$new(random_state = 1),
    list(max_depth = int_range(1, 6)), n_trials = 8,
    cv = sklearnR::GroupKFold$new(4), random_state = 1
  )
  search$fit(X, CO2$uptake, groups = CO2$Plant)
  expect_length(search$predict(X), 84)
  expect_null(search$predict_proba)
})

test_that("wrong arguments are refused with a reason", {
  expect_error(HyperSearchCV$new(1, list()), "estimator")
  expect_error(HyperSearchCV$new(pipe(), list(model__C = 1:3)), "space")
  bad <- HyperSearchCV$new(pipe(), list(nothing = int_range(1, 3)), n_trials = 2)
  expect_error(bad$fit(iris[1:4], iris$Species), "Every trial failed")
})
