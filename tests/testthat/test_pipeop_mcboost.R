skip_if_not_installed("mlr3")

test_that("MCBoost class instantiation", {
  skip_on_cran()
  skip_on_os("solaris")
  skip_if_not_installed("mlr3")
  skip_if_not_installed("mlr3learners")
  skip_if_not_installed("mlr3pipelines")
  gr = gunion(list(
    "data" = po("nop"),
    "prediction" = po("learner_cv", lrn("classif.rpart"))
    )) %>>%
    PipeOpMCBoost$new(param_vals = list(multiplicative = FALSE))
  expect_is(gr, "Graph")
  tsk = tsk("sonar")
  tid = sample(1:208, 108)
  train_out = gr$train(tsk$clone()$filter(tid))
  expect_is(gr$state$mcboost$mc, "MCBoost")
  expect_list(gr$state$mcboost$mc$iter_models, types = "LearnerPredictor")
  expect_true(!gr$state$mcboost$mc$multiplicative)
  pr = gr$predict(tsk$clone()$filter(setdiff(1:208, tid)))
  expect_is(pr[[1]], "Prediction")
})

test_that("pipeop instantiation", {
  skip_on_cran()
  skip_on_os("solaris")
  skip_if_not_installed("mlr3")
  skip_if_not_installed("mlr3pipelines")
  pop = po("mcboost")
  expect_is(pop, "PipeOpMCBoost")
  expect_is(pop, "PipeOp")
  expect_list(pop$param_set$values, len = 0L)
  expect_true(pop$predict_type == "prob")
})

test_that("MCBoost ppl", {
  skip_on_cran()
  skip_on_os("solaris")
  skip_if_not_installed("mlr3")
  skip_if_not_installed("mlr3learners")
  skip_if_not_installed("mlr3pipelines")

  l = lrn("classif.featureless")$train(tsk("sonar"))
  pp = ppl_mcboost()
  expect_is(pp, "Graph")
  pp$param_set$values$mcboost.init_predictor = l
  pp$train(tsk("sonar"))
  expect_true(!is.null(pp$state))
  prd = pp$predict(tsk("sonar"))
  expect_is(prd[[1]], "PredictionClassif")
})

test_that("MCBoostSurv ppl", {
  skip_on_cran()
  skip_on_os("solaris")
  skip_if_not_installed("mlr3")
  skip_if_not_installed("mlr3learners")
  skip_if_not_installed("mlr3pipelines")
  skip_on_os("solaris")
  gr = ppl_mcboost(lrn("classif.rpart"))
  expect_is(gr, "Graph")
})

test_that("PipeOpMCBoost works for prob and response predictions", {
  skip_on_cran()
  skip_if_not_installed("mlr3learners")
  for (positive in c("M", "R")) {
    task = tsk("sonar")
    task$positive = positive
    for (predict_type in c("response", "prob")) {
      learner = lrn("classif.rpart", predict_type = predict_type)
      gr = ppl_mcboost(learner, param_vals = list(auditor_fitter = "TreeAuditorFitter", eta = 0.1))
      gr$train(task)
      prd = gr$predict(task)[[1]]
      expect_is(prd, "PredictionClassif")
      # Initial predictor has an accuracy > 0.8, flipped labels would lead to an accuracy < 0.2.
      expect_gt(prd$score(msr("classif.acc")), 0.8)
    }
  }
})

test_that("PipeOpMCBoost passes all parameters to MCBoost", {
  skip_on_cran()
  pop = po("mcboost")
  expect_set_equal(pop$param_set$ids(), names(formals(MCBoost$public_methods$initialize)))
  pop$param_set$values = list(eval_fulldata = TRUE, iter_sampling = "bootstrap", weight_degree = 2L, bucket_strategy = "simple")
  gr = gunion(list(
    "data" = po("nop"),
    "prediction" = po("learner_cv", lrn("classif.rpart"))
  )) %>>% pop
  gr$train(tsk("sonar"))
  mc = gr$state$mcboost$mc
  expect_true(mc$eval_fulldata)
  expect_equal(mc$iter_sampling, "bootstrap")
  expect_equal(mc$weight_degree, 2L)
})
