library(shiny)

source("app.R", encoding = "UTF-8")

file_names <- c("DEMO_L.xpt", "BMX_L.xpt", "BPXO_L.xpt", "BPQ_L.xpt")
paths <- file.path("www", "xpt", file_names)
stopifnot(all(file.exists(paths)))

files <- read_uploaded_files(paths, file_names)
file_html <- htmltools::renderTags(beginner_file_cards(files))$html
doc_html <- htmltools::renderTags(official_doc_cards(files))$html

stopifnot(grepl("DEMO_L.xpt", file_html, fixed = TRUE))
stopifnot(grepl("11,933 行", file_html, fixed = TRUE))
stopifnot(length(gregexpr("preprocess-doc-link", doc_html, fixed = TRUE)[[1]]) == 4L)
stopifnot(grepl("BPXO_L.htm", doc_html, fixed = TRUE))

testServer(server, {
  session$setInputs(user_files = data.frame(
    name = file_names,
    size = file.info(paths)$size,
    type = rep("application/octet-stream", length(paths)),
    datapath = paths,
    stringsAsFactors = FALSE
  ))
  session$flushReact()
  session$flushReact()

  stopifnot(identical(upload_status()$state, "success"))
  stopifnot(nrow(raw_dataset()$data) == 11933)

  defaults <- role_defaults_for(raw_dataset()$data, "bmi", "hypertension_140")
  session$setInputs(
    role_exposure = defaults$exposure,
    role_outcome = defaults$outcome,
    role_covars = defaults$covars,
    min_age = 18,
    run_analysis = 1
  )
  session$flushReact()

  result <- analysis_state()
  if (is.null(result)) stop(analysis_error())
  stopifnot(result$clean$analysis_n > 0)
  stopifnot(grepl("BMI", result$clean$exposure_label))
  stopifnot(grepl("高血压", result$clean$outcome_label))
})

message("NHANES real XPT preprocess test passed.")
