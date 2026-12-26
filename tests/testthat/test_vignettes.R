test_that("package and example vignette do not depend on tidyverse", {
  desc_path = system.file("DESCRIPTION", package = "mcboost")
  skip_if_not(nzchar(desc_path) && file.exists(desc_path))

  desc = read.dcf(desc_path)
  dep_fields = intersect(c("Depends", "Imports", "Suggests", "Enhances"), colnames(desc))
  pkgs = unlist(strsplit(paste(desc[, dep_fields], collapse = ","), ","))
  pkgs = trimws(sub("\\s*\\(.*\\)$", "", pkgs))
  pkgs = pkgs[nzchar(pkgs)]
  expect_false("tidyverse" %in% pkgs)

  vig_candidates = c(
    file.path("..", "..", "vignettes", "mcboost_example.Rmd"),
    system.file("doc", "mcboost_example.Rmd", package = "mcboost")
  )
  vig_path = vig_candidates[nzchar(vig_candidates) & file.exists(vig_candidates)][1L]
  skip_if(is.na(vig_path))
  skip_if_not_installed("knitr")

  old_not_cran = Sys.getenv("NOT_CRAN", unset = NA_character_)
  old_deps_only = Sys.getenv("_R_CHECK_DEPENDS_ONLY_", unset = NA_character_)
  on.exit({
    if (is.na(old_not_cran)) Sys.unsetenv("NOT_CRAN") else Sys.setenv(NOT_CRAN = old_not_cran)
    if (is.na(old_deps_only)) Sys.unsetenv("_R_CHECK_DEPENDS_ONLY_") else Sys.setenv("_R_CHECK_DEPENDS_ONLY_" = old_deps_only)
  }, add = TRUE)
  Sys.setenv(NOT_CRAN = "true", "_R_CHECK_DEPENDS_ONLY_" = "false")

  purl_file = tempfile(fileext = ".R")
  on.exit(unlink(purl_file), add = TRUE)
  knitr::purl(vig_path, output = purl_file, quiet = TRUE)
  exprs = parse(purl_file)
  expect_true(length(exprs) > 0L)

  collect_loaded_pkgs = function(expr) {
    if (!is.call(expr)) return(character(0))
    fn = expr[[1L]]
    out = character(0)
    if (is.symbol(fn) && as.character(fn) %in% c("library", "require", "requireNamespace")) {
      pkg_arg = expr[[2L]]
      out = c(out, if (is.symbol(pkg_arg)) as.character(pkg_arg) else as.character(pkg_arg)[1L])
    } else if (is.symbol(fn) && as.character(fn) %in% c("::", ":::")) {
      out = c(out, as.character(expr[[2L]]))
    }
    c(out, unlist(lapply(as.list(expr)[-1L], collect_loaded_pkgs), use.names = FALSE))
  }

  used_pkgs = unique(unlist(lapply(as.list(exprs), collect_loaded_pkgs), use.names = FALSE))
  tidyverse_pkgs = c("tidyverse", "dplyr", "tidyr", "purrr", "forcats", "ggplot2", "readr", "tibble", "stringr")
  expect_false(any(tidyverse_pkgs %in% used_pkgs))
})
