skip_if_not_installed("mlr3")

test_that("MCBoost multicalibrate with subpops d = 2", {
  skip_on_os("solaris")
  skip_on_cran()
  # Sonar task
  tsk = tsk("sonar")
  data = tsk$data(cols = tsk$feature_names)
  labels = tsk$data(cols = tsk$target_names)[[1]]

  # Add group indicators for subpops
  data[, AGE_LE := sample(c(0,1), nrow(data), TRUE)]
  data[, G_1 := c(rep(0, 100), rep(1, 108))]
  data[, G_2 := c(rep(1, 50), rep(0, 158))]
  subpops = list("AGE_LE", "G_1", "G_2", function(x) x[["V1"]] > quantile(data$V1,.9))

  # Fit  initial model
  lp = LearnerPredictor$new(lrn("classif.rpart", maxdepth = 1L, predict_type = "prob"))
  lp$fit(data, labels)

  mc = MCBoost$new(default_model_class = lp, subpops = subpops, alpha = 0, weight_degree = 2L)
  mc$multicalibrate(data, labels)
  expect_is(mc$auditor_fitter, "SubpopAuditorFitter")
  expect_list(mc$iter_models, types = "SubpopPredictor", len = mc$max_iter)
  expect_list(mc$iter_partitions, types = "ProbRange", len = mc$max_iter)
  expect_numeric(mc$predict_probs(data), lower = 0, upper = 1, len = nrow(data))
})

test_that("Residuals are audited with all weights in every iteration", {
  skip_on_cran()
  resids = list()
  RecordingFitter = R6::R6Class("RecordingFitter", inherit = SubpopAuditorFitter,
    public = list(
      fit = function(data, resid, mask) {
        resids[[length(resids) + 1L]] <<- resid
        super$fit(data, resid, mask)
      }
    )
  )
  data = data.table(g = c(1, 1, 1, 0))
  labels = c(1, 1, 0, 0)
  mc = MCBoost$new(auditor_fitter = RecordingFitter$new(list("g")), alpha = 0, max_iter = 2L, num_buckets = 1L,
    multiplicative = FALSE, weight_degree = 3L)
  mc$multicalibrate(data, labels)

  # Iteration 1: predictions are 0.5
  expect_equal(resids[1:3], list(0.5 - labels, (0.5 - labels) * 0.5, (0.5 - labels) * 0.25))
  # Iteration 2: predictions after one update
  p = mc$predict_probs(data, t = 1L)
  expect_equal(resids[4:6], list(p - labels, (p - labels) * p, (p - labels) * p^2))
})

test_that("Updates are weighted", {
  skip_on_cran()
  data = data.table(g = c(1, 1, 1, 1))
  # Correlation is 0 for degree 1, and mean(p * (p - labels)) = 0.15 for degree 2
  p = c(0.8, 0.8, 0.2, 0.2)
  labels = c(1, 0, 1, 0) * 0.5 + c(0, 0, 0.25, 0.25)
  mc = MCBoost$new(init_predictor = function(data) p, subpops = list("g"), alpha = 0, max_iter = 1L,
    num_buckets = 1L, multiplicative = FALSE, weight_degree = 2L)
  mc$multicalibrate(data, labels)
  corrs = c(mean(p - labels), mean(p * (p - labels)))
  expect_equal(mc$iter_corr[[1L]], corrs)
  degree = which.max(abs(corrs))
  expect_equal(mc$iter_degrees, degree)
  expect_equal(mc$predict_probs(data), p - corrs[degree] * p^(degree - 1L))
})

test_that("Predictions fulfill the definition of low-degree multi-calibration", {
  skip_on_cran()
  set.seed(1)
  n = 500L
  data = data.table(all = 1, g = rbinom(n, 1, 0.5), x = runif(n))
  # Predictions are too extreme, but unbiased on average
  scores = data$x
  labels = rbinom(n, 1, 0.5 + 0.4 * (data$x - 0.5))
  alpha = 1e-3

  # E[c(x) * p^j * (y - p)] for all subpopulations and j = 0, ..., k - 1
  violations = function(p, k) {
    unlist(lapply(c("all", "g"), function(g) {
      map_dbl(seq_len(k) - 1L, function(j) abs(mean(data[[g]] * p^j * (labels - p))))
    }))
  }
  calibrate = function(k) {
    mc = MCBoost$new(init_predictor = function(data) scores, subpops = list("all", "g"), alpha = alpha,
      max_iter = 2000L, num_buckets = 1L, multiplicative = FALSE, weight_degree = k)
    mc$multicalibrate(data, labels)
    mc$predict_probs(data)
  }
  p1 = calibrate(1L)
  expect_true(all(violations(p1, 1L) < alpha))
  expect_gt(max(violations(p1, 2L)), 10 * alpha)
  for (k in 2:3) {
    # degree k implies all lower degrees
    expect_true(all(violations(calibrate(k), k) < alpha))
  }
})

test_that("predict_probs and print work for weight_degree > 1", {
  skip_on_cran()
  data = data.table(g = rep(c(1, 0), 50), x = 1:100 / 100)
  labels = as.numeric(data$x > 0.4)
  for (multiplicative in c(TRUE, FALSE)) {
    for (eval_fulldata in c(TRUE, FALSE)) {
      mc = MCBoost$new(init_predictor = function(data) data$x, auditor_fitter = "TreeAuditorFitter", alpha = 0,
        weight_degree = 2L, multiplicative = multiplicative, eval_fulldata = eval_fulldata)
      mc$multicalibrate(data, labels)
      prds = mc$predict_probs(data)
      expect_lt(mean((prds - labels)^2), mean((data$x - labels)^2))
      expect_integerish(mc$iter_degrees, lower = 1, upper = 2, len = length(mc$iter_models))
      # 3 buckets x 2 degrees
      expect_numeric(mc$iter_corr[[1L]], len = 6L)
      expect_output(print(mc), "Bucket_3_Degree_2")
    }
  }
})
