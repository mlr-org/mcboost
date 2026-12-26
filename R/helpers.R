#' One-hot encode a factor variable
#' @description
#'   For factors with two levels, the *first* level is encoded as 1 and the second level as 0.
#'   This follows `mlr3`, where the first level is the positive class by default.
#'   Note that this also holds for `factor(c(0, 1))`, where `"0"` is encoded as 1.
#'   Use `1 - one_hot(labels)`, or numeric labels, if the second level should be encoded as 1.
#' @param labels [`factor`]\cr
#'   Factor to encode.
#' @examples
#'  \dontrun{
#'  one_hot(factor(c("a", "b", "a")))
#'  }
#' @return [`numeric`] | [`matrix`]\cr
#'   Vector of encoded labels for factors with two levels,
#'   otherwise a matrix with one column per level.
#' @export
one_hot = function(labels) {
  con = contrasts(labels, contrasts = FALSE)
  mat = con[as.integer(labels), , drop = FALSE]
  rownames(mat) = NULL
  if (ncol(mat) == 2L) mat = unname(mat[, 1L])
  return(mat)
}


# clip numbers (probabilities) to [0;1]
clip_prob = function(prob) {
  prob[prob > 1] = 1
  prob[prob < 0] = 0
  return(prob)
}


# Convert a X,y pair to a task
# Required for interacting with 'mlr3'
xy_to_task = function(x, y) {

  x = data.table::data.table(x)
  yname = "ytmp"

  # Safe yname
  i = 0
  while (yname %in% names(x)) {
    i = i + 1
    yname = paste0("ytmp", i)
  }

  x[, (yname) := y]

  if (is.numeric(y)) {
    ti = mlr3::TaskRegr
  } else {
    ti = mlr3::TaskClassif
  }
  ti$new(id = "tmptsk", backend = x, target = yname)
}

# glmnet can not be fitted on a single feature.
# Adds a constant column, which does not affect the fit.
pad_glmnet = function(data, learner) {
  if (ncol(data) == 1L && "glmnet" %in% learner$packages) {
    data = cbind(data, constant_pad = 0)
  }
  data
}

#' Create an initial predictor function from a trained mlr3 learner
#'
#' @param learner [`mlr3::Learner`]
#'   A trained learner used for initialization.
#' @examples
#'  \dontrun{
#'  library("mlr3")
#'  l = lrn("classif.featureless")$train(tsk("sonar"))
#'  mlr3_init_predictor(l)
#'  }
#' @return [`function`]
#' @export
mlr3_init_predictor = function(learner) {
  if (is.null(learner$state)) stop("Learner needs to be trained first!")
  if (learner$predict_type == "response") {
    function(data, ...) {
      one_hot(learner$predict_newdata(data)$response)
    }
  } else if ("distr" %in% learner$predict_types) {
    function(data, ...) {
      as.data.table(learner$predict_newdata(data))$distr[[1]][[1]]
    }
  } else if(learner$predict_type == "prob") {
    function(data, ...) {
      learner$predict_newdata(data)$prob[, 1L]
    }
  } else{
    stop("Predict type of your learner is not implemented. (response, distr, prob)")
  }
}



#' Create even intervals
#' @param frac [`numeric`]
#' number of buckets
#' @param min [`numeric`]
#' maximum value
#' @param max [`numeric`]
#' minimum value
#' @return [`numeric`]
#' @noRd
even_bucket = function(frac, min, max) {
  pos = c(0, seq_len(frac))
  min + pos / frac * (max - min)
}
