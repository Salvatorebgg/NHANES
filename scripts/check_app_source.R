cmd_args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", cmd_args, value = TRUE)
script_dir <- if (length(file_arg) > 0) {
  dirname(normalizePath(sub("^--file=", "", file_arg[[1]]), winslash = "/", mustWork = TRUE))
} else {
  normalizePath("scripts", winslash = "/", mustWork = TRUE)
}
app_dir <- normalizePath(file.path(script_dir, ".."), winslash = "/", mustWork = TRUE)
old_wd <- getwd()
on.exit(setwd(old_wd), add = TRUE)
setwd(app_dir)

cat("Checking app.R under UTF-8...\n")
tryCatch({
  obj <- source(file.path(app_dir, "app.R"), local = TRUE, encoding = "UTF-8")$value
  cat("OK: app.R sourced successfully.\n")
  cat("Object class:", paste(class(obj), collapse = ", "), "\n")
}, error = function(e) {
  cat("FAILED:\n")
  cat(conditionMessage(e), "\n")
  cat("\nTraceback:\n")
  traceback()
  quit(status = 1)
})
