#' Multi-Calibration Boosting
#'
#' @description
#'   Implements Multi-Calibration Boosting by Hebert-Johnson et al. (2018) and
#'   Multi-Accuracy Boosting by Kim et al. (2019) for the multi-calibration of a
#'   machine learning model's prediction.
#'   Multi-Calibration works best in scenarios where the underlying data & labels are unbiased
#'   but a bias is introduced within the algorithm's fitting procedure. This is often the case,
#'   e.g. when an algorithm fits a majority population while ignoring or under-fitting minority
#'   populations.\cr
#'   Expects initial models that fit binary outcomes or continuous outcomes with
#'   predictions that are in (or scaled to) the 0-1 range.
#'   The method defaults to `Multi-Accuracy Boosting` as described in Kim et al. (2019).
#'   In order to obtain behaviour as described in Hebert-Johnson et al. (2018) set
#'   `multiplicative=FALSE` and `num_buckets` to 10.
#'   \itemize{
#'   For additional details, please refer to the relevant publications:
#'     \item{Hebert-Johnson et al., 2018. Multicalibration: Calibration for the (Computationally-Identifiable) Masses.
#'      Proceedings of the 35th International Conference on Machine Learning, PMLR 80:1939-1948.
#'      https://proceedings.mlr.press/v80/hebert-johnson18a.html.}{}
#'     \item{Kim et al., 2019. Multiaccuracy: Black-Box Post-Processing for Fairness in Classification.
#'     Proceedings of the 2019 AAAI/ACM Conference on AI, Ethics, and Society (AIES '19).
#'     Association for Computing Machinery, New York, NY, USA, 247–254.
#'     https://dl.acm.org/doi/10.1145/3306618.3314287}{}
#'     \item{Gopalan et al., 2022. Low-Degree Multicalibration.
#'     Proceedings of the 35th Conference on Learning Theory, PMLR 178:3193-3234.
#'     https://proceedings.mlr.press/v178/gopalan22a.html}{}
#'  }
#'
#' @examples
#' # See vignette for more examples.
#' # Instantiate the object
#' \dontrun{
#' mc = MCBoost$new()
#' # Run multi-calibration on training dataset.
#' mc$multicalibrate(iris[1:100, 1:4], factor(sample(c("A", "B"), 100, TRUE)))
#' # Predict on test set
#' mc$predict_probs(iris[101:150, 1:4])
#' # Get auditor effect
#' mc$auditor_effect(iris[101:150, 1:4])
#' }
#' @export
MCBoost = R6::R6Class("MCBoost",
  public = list(

    #' @field max_iter [`integer`] \cr
    #'   The maximum number of iterations of the multi-calibration/multi-accuracy method.
    max_iter = NULL,

    #' @field alpha  [`numeric`] \cr
    #'   Accuracy parameter that determines the stopping condition.
    alpha = NULL,

    #' @field eta  [`numeric`] \cr
    #'   Parameter for multiplicative weight update (step size).
    eta = NULL,

    #' @field num_buckets [`integer`] \cr
    #' The number of buckets to split into in addition to using the whole sample.
    num_buckets = NULL,
    #' @field bucket_strategy  [`character`] \cr
    #'   Currently only supports "simple", even split along probabilities.
    #'   Only relevant for `num_buckets` > 1.
    bucket_strategy = NULL,

    #' @field rebucket [`logical`] \cr
    #'   Should buckets be re-calculated at each iteration?
    rebucket = NULL,

    #' @field eval_fulldata [`logical`] \cr
    #'   Should auditor be evaluated on the full data?
    eval_fulldata = NULL,

    #' @field partition [`logical`] \cr
    #'   True/False flag for whether to split up predictions by their "partition"
    #'   (e.g., predictions less than 0.5 and predictions greater than 0.5).
    partition = NULL,

    #' @field multiplicative [`logical`] \cr
    #'   Specifies the strategy for updating the weights (multiplicative weight vs additive).
    multiplicative = NULL,

    #' @field iter_sampling [`character`] \cr
    #'   Specifies the strategy to sample the validation data for each iteration.
    iter_sampling = NULL,

    #' @field auditor_fitter [`AuditorFitter`] \cr
    #'   Specifies the type of model used to fit the residuals.
    auditor_fitter = NULL,

    #' @field predictor [`function`] \cr
    #'   Initial predictor function.
    predictor = NULL,

    #' @field iter_models [`list`] \cr
    #'   Cumulative list of fitted models.
    iter_models = list(),

    #' @field iter_partitions [`list`] \cr
    #'   Cumulative list of data partitions for models.
    iter_partitions = list(),

    #' @field iter_corr [`list`] \cr
    #'   Auditor correlation in each iteration.
    iter_corr = list(),

    #' @field iter_signs [`numeric`] \cr
    #'   Direction (sign of the auditor correlation) of the update in each iteration.
    iter_signs = numeric(0),

    #' @field iter_degrees [`integer`] \cr
    #'   Degree of the weight used for the update in each iteration, see `weight_degree`.
    iter_degrees = integer(0),

    #' @field auditor_effects [`list`] \cr
    #'   Auditor effect in each iteration.
    auditor_effects = list(),

    #' @field bucket_strategies [`character`] \cr
    #'   Possible bucket_strategies.
    bucket_strategies = "simple",

    #' @field weight_degree [`integer`] \cr
    #'   Weighting degree for low-degree multi-calibration.
    weight_degree = 1L,

    #' @description
    #'   Initialize a multi-calibration instance.
    #'
    #' @param max_iter [`integer`] \cr
    #'   The maximum number of iterations of the multi-calibration/multi-accuracy method.
    #'   Default `5L`.
    #' @param alpha  [`numeric`] \cr
    #'   Accuracy parameter that determines the stopping condition. Default `1e-4`.
    #' @param eta  [`numeric`] \cr
    #'   Parameter for multiplicative weight update (step size). Default `1.0`.
    #' @param partition [`logical`] \cr
    #'   True/False flag for whether to split up predictions by their "partition"
    #'   (e.g., predictions less than 0.5 and predictions greater than 0.5).
    #'   Defaults to `TRUE` (multi-accuracy boosting).
    #' @param num_buckets [`integer`] \cr
    #'   The number of buckets to split into in addition to using the whole sample. Default `2L`.
    #' @param bucket_strategy  [`character`] \cr
    #'   Currently only supports "simple", even split along probabilities.
    #'   Only taken into account for `num_buckets` > 1.
    #' @param rebucket [`logical`] \cr
    #'   Should buckets be re-done at each iteration? Default `FALSE`.
    #' @param eval_fulldata [`logical`] \cr
    #'   Should the auditor be evaluated on the full data or on the respective bucket for determining
    #'   the stopping criterion? Default `FALSE`, auditor is only evaluated on the bucket.
    #'   Set to `TRUE` to stay closer to the algorithm proposed in the corresponding
    #'   multi-accuracy paper (Kim et al., 2019) where auditor effects are computed across the full
    #'   sample.
    #' @param multiplicative [`logical`] \cr
    #'   Specifies the strategy for updating the weights (multiplicative weight vs additive).
    #'   Defaults to `TRUE` (multi-accuracy boosting). Set to `FALSE` for multi-calibration.
    #' @param auditor_fitter [`AuditorFitter`]|[`character`]|[`mlr3::Learner`] \cr
    #'   Specifies the type of model used to fit the
    #'   residuals. The default is [`RidgeAuditorFitter`].
    #'   Can be a `character`, the name of a [`AuditorFitter`], a [`mlr3::Learner`] that is then
    #'   auto-converted into a [`LearnerAuditorFitter`] or a custom [`AuditorFitter`].
    #' @template params_subpops
    #' @param default_model_class `Predictor` \cr
    #'   The class of the model that should be used as the init predictor model if
    #'   `init_predictor` is not specified. Defaults to `ConstantPredictor` which
    #'   predicts a constant value.
    #' @param init_predictor [`function`]|[`mlr3::Learner`] \cr
    #'   The initial predictor function to use (i.e., if the user has a pretrained model).
    #'   If a `mlr3` `Learner` is passed, it will be autoconverted using `mlr3_init_predictor`.
    #'   This requires the [`mlr3::Learner`] to be trained.
    #' @param iter_sampling [`character`] \cr
    #'   How to sample the validation data for each iteration?
    #'   Can be `bootstrap`, `split` or `none`.\cr
    #'   "split" splits the data into `max_iter` parts and validates on each sample in each iteration.
    #'   This requires at least `max_iter` observations.\cr
    #'   "bootstrap" uses a new bootstrap sample in each iteration.\cr
    #'   "none" uses the same dataset in each iteration.
    #' @param weight_degree [`integer`] \cr
    #'   Degree `k` for low-degree multi-calibration as described in Gopalan et al. (2022).
    #'   In each iteration, residuals are audited using the weights `p^0, ..., p^(k-1)`, where `p` are the current
    #'   predictions. The update uses the weight with the largest correlation.
    #'   Initialized to 1, which applies constant weighting with 1 (multi-accuracy).
    #'   Weights are applied in addition to buckets. Set `num_buckets = 1` and `multiplicative = FALSE`
    #'   to obtain the algorithm described in the paper.
    initialize = function(
      max_iter = 5,
      alpha = 1e-4,
      eta = 1,
      num_buckets = 2,
      partition = ifelse(num_buckets>1, TRUE, FALSE),
      bucket_strategy = "simple",
      rebucket = FALSE,
      eval_fulldata = FALSE,
      multiplicative = TRUE,
      auditor_fitter = NULL,
      subpops = NULL,
      default_model_class = ConstantPredictor,
      init_predictor = NULL,
      iter_sampling = "none",
      weight_degree = 1L) {

      self$max_iter = assert_int(max_iter, lower = 0)
      self$alpha = assert_number(alpha, lower = 0)
      self$eta = assert_number(eta)
      self$partition = assert_flag(partition)
      self$num_buckets = assert_int(num_buckets, lower = 1)
      if (self$num_buckets == 1L && self$partition) stop("If partition=TRUE, num_buckets musst be > 1!")
      self$bucket_strategy = assert_choice(bucket_strategy, choices = self$bucket_strategies)
      self$rebucket = assert_flag(rebucket)
      self$eval_fulldata = assert_flag(eval_fulldata)
      self$multiplicative = assert_flag(multiplicative)
      self$auditor_fitter = private$get_auditor_fitter(subpops, auditor_fitter)
      self$predictor = private$get_predictor(init_predictor, default_model_class)
      self$iter_sampling = assert_choice(iter_sampling, choices = c("none", "bootstrap", "split"))
      self$weight_degree = assert_int(weight_degree, lower = 1L)
      invisible(self)
    },

    #' @description
    #' Run multi-calibration. Results of a previous call are discarded.
    #' @template params_data_label
    #' @param predictor_args [`any`] \cr
    #'   Arguments passed on to `init_predictor`. Defaults to `NULL`.
    #'   Can be used to supply pre-computed predictions if the initial model is not available,
    #'   see the vignette "MCBoost - Basics and Extensions".
    #' @param audit [`logical`] \cr
    #'   Perform auditing? Initialized to `FALSE`.
    #' @param ... [`any`] \cr
    #'  Params passed on to other methods.
    #'
    #' @return `NULL`
    multicalibrate = function(data, labels, predictor_args = NULL, audit = FALSE, ...) {

      if (is.matrix(data) || is.data.frame(data)) data = as.data.table(as.data.frame(data))
      assert_data_table(data)
      assert_flag(audit)

      labels = private$assert_labels(labels, ...)
      assert_numeric(labels, len = nrow(data))
      if (self$iter_sampling == "split" && nrow(data) < self$max_iter) {
        stop(sprintf("iter_sampling = 'split' requires at least max_iter (%s) observations, but data has %s.", self$max_iter, nrow(data)))
      }

      # Reset results from previous calls
      self$iter_models = list()
      self$iter_partitions = list()
      self$iter_corr = list()
      self$iter_signs = numeric(0)
      self$iter_degrees = integer(0)
      self$auditor_effects = list()

      pred_probs = private$assert_prob(do.call(self$predictor, discard(list(data, predictor_args), is.null)), data, ...)
      buckets = private$create_buckets(pred_probs)
      resid = private$compute_residuals(pred_probs, labels)

      new_probs = pred_probs

      if (self$iter_sampling == "split") {
        idxs = split(seq_len(nrow(data)), rep(seq_len(self$max_iter), ceiling(nrow(data) / self$max_iter))[seq_len(nrow(data))])
      }

      for (i in seq_len(self$max_iter)) {
        # One auditor for each combination of bucket and weight degree
        corrs = numeric(length(buckets) * self$weight_degree)
        models = vector(mode = "list", length = length(corrs))

        # Sampling strategies for the validation data in each iteration.
        if (self$iter_sampling == "bootstrap") {
          idx = sample(nrow(data), nrow(data), replace = TRUE)
        } else if (self$iter_sampling == "split") {
          idx = idxs[[i]]
        } else {
          idx = seq_len(nrow(data))
        }

        probs = private$get_probs(pred_probs, new_probs)

        for (degree in seq_len(self$weight_degree)) {
          # Multiply residuals with weights for low-degree MC.
          weighted_resid = resid * private$compute_weights(new_probs, degree)
          # Fit on partitions
          for (j in seq_along(buckets)) {
            in_bucket = private$get_masked(data, weighted_resid, idx, probs, buckets[[j]])
            if (is.null(in_bucket)) next
            out = self$auditor_fitter$fit_to_resid(in_bucket$data_m, in_bucket$resid_m, in_bucket$idx_m)
            id = (degree - 1L) * length(buckets) + j
            corrs[id] = out[[1]]
            models[[id]] = out[[2]]
            if (self$eval_fulldata) {
              corrs[id] = private$calculate_corr(auditor = out[[2]], data = data, resid = weighted_resid, idx = idx)
            }
          }
        }

        self$iter_corr = c(self$iter_corr, list(corrs))

        if (max(abs(corrs)) < self$alpha) {
          break
        } else {
          max_id = which.max(abs(corrs))
          max_key = buckets[[(max_id - 1L) %% length(buckets) + 1L]]
          max_degree = (max_id - 1L) %/% length(buckets) + 1L
          prob_mask = max_key$in_range_mask(probs)
          self$iter_models = c(self$iter_models, models[[max_id]])
          self$iter_partitions = c(self$iter_partitions, max_key)
          self$iter_signs = c(self$iter_signs, sign(corrs[max_id]))
          self$iter_degrees = c(self$iter_degrees, max_degree)
          new_probs = private$update_probs(new_probs, self$iter_models[[length(self$iter_models)]], data, prob_mask,
            update_sign = sign(corrs[max_id]), degree = max_degree, audit = audit)
          resid = private$compute_residuals(new_probs, labels)
        }
      }
      if (!length(self$iter_models)) {
        warning("The model is already calibrated wrt. the provided residual fitter and alpha!")
      }
      invisible(NULL)
    },
    #' @description
    #' Predict a dataset with multi-calibrated predictions
    #' @param x [`data.table`][data.table::data.table] \cr
    #'   Prediction data.
    #' @param t [`integer`] \cr
    #'   Number of multi-calibration steps to predict. Default: `Inf` (all).
    #' @param predictor_args [`any`] \cr
    #'  Arguments passed on to `init_predictor`. Defaults to `NULL`.
    #' @param audit [`logical`] \cr
    #'  Should audit weights be stored? Default `FALSE`.
    #' @param ... [`any`] \cr
    #'  Params passed on to the residual prediction model's predict method.
    #' @return [`numeric`]\cr
    #'   Numeric vector of multi-calibrated predictions.
    predict_probs = function(x, t = Inf, predictor_args = NULL, audit = FALSE, ...) {
      if (!length(self$iter_models)) {
        warning("multicalibrate was not run! Returning original predictions!")
      }
      # convert to data.table
      if (is.matrix(x) || is.data.frame(x)) x = as.data.table(as.data.frame(x))
      assert_data_table(x)
      orig_preds = private$assert_prob(do.call(self$predictor, discard(list(x, predictor_args), is.null)), x, ...)
      new_preds = orig_preds
      for (i in seq_along(self$iter_models)) {
        if (i <= t) {
          probs = private$get_probs(orig_preds, new_preds)
          mask = self$iter_partitions[[i]]$in_range_mask(probs)
          new_preds = private$update_probs(new_preds, self$iter_models[[i]], x,
            mask = mask, audit = audit, update_sign = self$iter_signs[i], degree = self$iter_degrees[i], ...)
        }
      }
      return(new_preds)
    },
    #' @description
    #' Compute the auditor effect for each instance which are the cumulative
    #' absolute predictions of the auditor. It indicates "how much"
    #' each observation was affected by multi-calibration on average across iterations.
    #' @param x [`data.table`][data.table::data.table] \cr
    #'   Prediction data.
    #' @param aggregate [`logical`] \cr
    #'   Should the auditor effect be aggregated across iterations? Defaults to `TRUE`.
    #' @param t [`integer`] \cr
    #'   Number of multi-calibration steps to predict. Defaults to `Inf` (all).
    #' @param predictor_args [`any`] \cr
    #'  Arguments passed on to `init_predictor`. Defaults to `NULL`.
    #' @param ... [`any`] \cr
    #'  Params passed on to the residual prediction model's predict method.
    #' @return [`numeric`] \cr
    #'   Numeric vector of auditor effects for each row in `x`.
    auditor_effect = function(x, aggregate = TRUE, t = Inf, predictor_args = NULL, ...) {
      assert_flag(aggregate)
      # Only collect effects for `x`, restore the stored auditor effects after returning
      stored_effects = self$auditor_effects
      on.exit({
        self$auditor_effects = stored_effects
      })
      self$auditor_effects = list()
      self$predict_probs(x, t, predictor_args, audit = TRUE, ...)
      if (aggregate) {
        Reduce("+", self$auditor_effects) / length(self$auditor_effects)
      } else {
        self$auditor_effects
      }
    },
    #' @description
    #' Prints information about multi-calibration.
    #' @param ... `any`\cr
    #' Not used.
    print = function(...) {
      cat(format(self, ...), sep = "\n")
      if (length(self$iter_models)) {
        catf("Fitted Multi-calibration model (%s iters)", length(self$iter_models))
        dt = rbindlist(map(
          self$iter_corr,
          function(x) {
            nms = paste0("Bucket_", seq_len(length(x) / self$weight_degree))
            if (self$weight_degree > 1L) {
              nms = paste0(nms, "_Degree_", rep(seq_len(self$weight_degree), each = length(nms)))
            }
            setNames(as.data.frame(as.list(x)), nms)
          }), fill = TRUE)
        dt = cbind("iter" = seq_len(nrow(dt)), dt)
        catf("Correlations per iteration:")
        print(dt)
      }
    }
  ),
  private = list(
    update_probs = function(orig_preds, model, x, mask = NULL, audit = FALSE, update_sign = 1, degree = 1L, ...) {
      deltas = numeric(length(orig_preds))
      deltas[mask] = model$predict(x, ...)[mask]
      deltas = deltas * private$compute_weights(orig_preds, degree)

      if (self$multiplicative) {

        update_weights = exp(-self$eta * update_sign * deltas)
        # Add a small term to enable moving away from 0.
        new_preds = update_weights * pmax(orig_preds, 1e-4)
      } else {
        update_weights = (self$eta * update_sign * deltas)
        new_preds = orig_preds - update_weights
      }

      if (audit) {
        self$auditor_effects = c(self$auditor_effects, list(abs(deltas)))
      }
      return(clip_prob(new_preds))
    },

    compute_residuals = function(prediction, labels) {
      prediction - labels
    },

    # Weights for low-degree multi-calibration: monomials of degree `degree - 1`.
    compute_weights = function(prediction, degree) {
      prediction^(degree - 1L)
    },

    assert_labels = function(labels, ...) {
      # data.table to factor
      if (is.data.table(labels) && ncol(labels) == 1L) {
        labels = labels[[1]]
      }
      # factor to one-hot
      if (is.factor(labels)) {
        labels = one_hot(labels)
        if (is.matrix(labels)) stop("MCBoost cannot handle multiclass classification")
      }
      assert_numeric(labels, lower = 0, upper = 1)

      labels
    },

    create_buckets = function(pred_probs) {
      # not use pred_probs
      buckets = list(ProbRange$new())

      if (self$num_buckets > 1L) {
        # if (self$partition && self$num_buckets > 1L) {
        frac = 1 / self$num_buckets
        buckets = c(buckets, mlr3misc::map(seq_len(self$num_buckets), function(b) {
          ProbRange$new((b - 1) * frac, b * frac)
        }))
        buckets[[2]]$lower = -Inf
        buckets[[length(buckets)]]$upper = Inf
      }
      buckets
    },

    assert_prob = function(prob, data, ...) {
      assert_numeric(prob, len = nrow(data), finite = TRUE)
    },

    get_masked = function(data, resid, idx, probs, bucket) {
      mask = bucket$in_range_mask(probs[idx])

      if (sum(mask) < 1L) {
        return(NULL)
      } # case no obs. are in the bucket. Are assigned corrs=0.

      data_m = data[idx, ][mask, ]
      resid_m = resid[idx][mask]
      idx_m = idx[mask]

      return(list(data_m = data_m, resid_m = resid_m, idx_m = idx_m))
    },

    get_probs = function(pred_probs, new_probs) {
      if (self$rebucket) {
        probs = new_probs
      } else {
        probs = pred_probs
      }
    },

    get_auditor_fitter = function(subpops, auditor_fitter) {
      # Subpopulation fitters.
      if (!is.null(subpops)) {
        auditor_fitter = SubpopAuditorFitter$new(subpops)
      } else {
        if (is.null(auditor_fitter)) {
          auditor_fitter = RidgeAuditorFitter$new()
        } else if (inherits(auditor_fitter, "Learner")) {
          auditor_fitter = LearnerAuditorFitter$new(auditor_fitter)
        } else if (inherits(auditor_fitter, "AuditorFitter")) {
          auditor_fitter = auditor_fitter
        } else if (inherits(auditor_fitter, "character")) {
          auditor_fitter = switch(auditor_fitter,
            "TreeAuditorFitter" = TreeAuditorFitter$new(),
            "RidgeAuditorFitter" = RidgeAuditorFitter$new(),
            "CVTreeAuditorFitter" = CVTreeAuditorFitter$new(),
            "CVRidgeAuditorFitter" = CVRidgeAuditorFitter$new(),
            stop(sprintf("auditor_fitter '%s' not found, must be '[CV]TreeAuditorFitter' or '[CV]RidgeAuditorFitter'", auditor_fitter))
          )
        } else {
          stop(sprintf("auditor_fitter must be of type 'AuditorFitter' or character"))
        }
      }
      auditor_fitter
    },

    get_predictor = function(init_predictor, default_model_class) {
      # Initial Predictor
      if (is.null(init_predictor)) {
        # Can be a class-generator -> Instantiate
        if (inherits(default_model_class, "R6ClassGenerator")) {
          dm = default_model_class$new()
        } else {
          dm = assert_class(default_model_class, "Predictor")
        }
        init_predictor = function(data) {
          dm$predict(data)
        }
      } else if (inherits(init_predictor, "Learner")) {
        if (!is.null(init_predictor$state)) {
          # Fitted learner
          init_predictor = mlr3_init_predictor(init_predictor)
        } else {
          # Not fitted
          init_predictor = LearnerPredictor$new(init_predictor)
        }
      }
      assert_function(init_predictor, args = "data")
    },

    calculate_corr = function(auditor, data, resid, idx) {
      mean(auditor$predict(data[idx, ]) * resid[idx])
    }
  )
)
