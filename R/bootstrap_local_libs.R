nhanes_required_packages <- function() {
  c(
    "ggplot2", "scales", "dplyr", "tidyr", "stringr", "purrr",
    "survey", "splines", "ragg", "readr", "tibble", "forcats"
  )
}

nhanes_bootstrap_local_libs <- function(lib = file.path(getwd(), "vendor", "R_libs"), repos = "https://cloud.r-project.org") {
  if (!dir.exists(lib)) dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  .libPaths(unique(c(normalizePath(lib, winslash = "/", mustWork = FALSE), .libPaths())))
  pkgs <- nhanes_required_packages()
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    message("Installing project-local R packages to: ", lib)
    install.packages(missing, lib = lib, repos = repos, dependencies = TRUE)
  } else {
    message("All required packages are already available.")
  }
  invisible(.libPaths())
}
