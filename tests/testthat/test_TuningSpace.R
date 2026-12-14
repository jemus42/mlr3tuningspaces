test_that("get_learner function works", {
  learner = lts("classif.rpart.default")$get_learner(predict_type = "prob")
  expect_learner(learner)
  expect_equal(learner$predict_type, "prob")
})

test_that("get_learner function works with added parameters", {
  search_space = lts("classif.xgboost.default", min_child_weight = to_tune(0, 10))

  expect_class(search_space$get_learner()$param_set$values$min_child_weight, "TuneToken")
})

test_that("get_learner function works with changed parameters", {
  search_space = lts("classif.xgboost.default", nrounds = to_tune(1, 10000))

  expect_equal(search_space$get_learner()$param_set$values$nrounds$content$upper, 10000)
})

test_that("as.data.table.TuningSpace works", {
  keys =  mlr_tuning_spaces$keys()
  walk(keys, function(key) {
    tab = as.data.table(lts(key))
    expect_data_table(tab)
    expect_names(names(tab), must.include = c("id"))
  })
})

test_that("print works with constants only", {
  values = list(cp = 0.1, minsplit = 2L)
  tuning_space = TuningSpace$new("test", values = values, tags = "test", learner = "classif.rpart")
  expect_output(print(tuning_space), "minsplit")
})

test_that("as.data.table.TuningSpace shows bounds of logscale domains on the original scale", {
  values = list(cp = to_tune(p_dbl(1e-4, 1e-1, logscale = TRUE)), minsplit = to_tune(1, 64, logscale = TRUE))
  tuning_space = TuningSpace$new("test", values = values, tags = "test", learner = "classif.rpart")
  tab = as.data.table(tuning_space)
  expect_equal(tab$lower, c(1e-4, 1))
  expect_equal(tab$upper, c(1e-1, 64))
  expect_equal(tab$logscale, c(TRUE, TRUE))
})
