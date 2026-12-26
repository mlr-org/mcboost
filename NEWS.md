# mcboost (development version)

* Fixed: Auditor models are now stored separately for each iteration. `predict_probs()` previously used the last
  fitted model in every iteration. Predictions can differ from previous versions.
* Fixed: `predict_probs()` now uses the same update direction as `multicalibrate()`, and `SubpopAuditorFitter`
  updates subpopulations in the correct direction.
* Fixed: Low-degree multi-calibration (`weight_degree > 1`) now follows Algorithm 1 in Gopalan et al. (2022):
  Residuals are audited with all weights up to the given degree in every iteration, and updates are weighted.
  `weight_degree` can now be larger than 2 (#41).
* Fixed: `PipeOpMCBoost` now works with learners that have `predict_type = "prob"`.
* Fixed: `one_hot()` and `$predict_probs()` now work for a single observation.
* Fixed: Repeated calls to `$multicalibrate()` now start from the initial predictor.
* Fixed: `$auditor_effect()` now returns the correct result after `$multicalibrate(audit = TRUE)`.
* Fixed: `glmnet`-based auditors now work with a single feature.
* `$multicalibrate()` now checks the length of `labels`, and that `iter_sampling = "split"` is used with at least
  `max_iter` observations.
* `PipeOpMCBoost` now supports the parameters `bucket_strategy`, `eval_fulldata`, `iter_sampling` and `weight_degree`.
* Documented the encoding used in `one_hot()` (#46).
* Added an example for calibrating pre-computed predictions to the vignette (#42).
* Removed the `tidyverse` dependency from the vignette (#40).
* Moved `rmarkdown` to `Suggests` and `paradox` to `Imports`.

# mcboost 0.4.4

* Fix link anchors

# mcboost 0.4.3

* Compatibility with upcoming 'paradox' release.
* Change the vignette to not use the holdout task.

# mcboost 0.4.2
* Removed new functionality for survival tasks added in `0.4.0`.
  A dependency, `mlr3proba` was removed from CRAN for now.
  The functionality will be added back when `mlr3proba` is re-introduced to CRAN.
  Users who wish to use `mcboost` for `survival` are adviced to use version `0.4.1` usetogether with the GitHub version of `mlr3proba`.
* Improved stability of unit tests and example checks on CRAN.

# mcboost 0.4.1
* Fixed unit error in unit tests that led to non-passing unit tests with new mlr3proba version.

# mcboost 0.4.0
* [Experimental] mcboost now has experimental support for *survival* tasks.
  See `MCBoostSurv` and the corresponding vignette "MCBoostSurv - Basics" for more information.
* We have published an article about mcboost in the Journal of Open Source Software: "https://joss.theoj.org/papers/10.21105/joss.03453". See citation("mcboost") for the citation info.


# mcboost 0.3.3
* Auditors can now also update weights if correlations are negative by switching the sign of the update direction as intended in the paper.
* Minor adaptions to improve stability of unit tests

# mcboost 0.3.2
* Minor adpations to improve stability of unit tests

# mcboost 0.3.1

* Fixed a bug for additive weight updates, were updates went
  in the wrong direction.
* Added new parameter `eval_fulldata` that allows to compute
  auditor effect across the full sample (as opposed to the bucket).

# mcboost 0.3.0

* First CRAN-ready version of the package.
* Added a `NEWS.md` file to track changes to the package.
