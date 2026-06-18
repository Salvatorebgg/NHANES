args <- commandArgs(trailingOnly = TRUE)
port <- if (length(args) >= 1) as.integer(args[[1]]) else 3839
host <- if (length(args) >= 2) args[[2]] else "127.0.0.1"
cmd_args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", cmd_args, value = TRUE)
script_dir <- if (length(file_arg) > 0) {
  dirname(normalizePath(sub("^--file=", "", file_arg[[1]]), winslash = "/", mustWork = TRUE))
} else {
  normalizePath("scripts", winslash = "/", mustWork = TRUE)
}
app_dir <- normalizePath(file.path(script_dir, ".."), winslash = "/", mustWork = TRUE)

if (!requireNamespace("shiny", quietly = TRUE)) {
  stop("Please install the shiny package before running this app.")
}

# Windows + Chinese path + UTF-8 app.R may trigger shiny::runApp(appDir=...) source diagnostics
# such as "Possible missing comma" and "Error in value[3L]".
# Source the app explicitly with UTF-8, then pass the app object to runApp.
old_wd <- getwd()
on.exit(setwd(old_wd), add = TRUE)
setwd(app_dir)
app_file <- file.path(app_dir, "app.R")
app_obj <- tryCatch(
  source(app_file, local = TRUE, encoding = "UTF-8")$value,
  error = function(e) {
    message("Failed to source app.R with UTF-8. Original error:")
    message(conditionMessage(e))
    stop(e)
  }
)

shiny::runApp(
  appDir = app_obj,
  host = host,
  port = port,
  launch.browser = FALSE
)
