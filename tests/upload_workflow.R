library(shiny)

source("app.R", encoding = "UTF-8")

example_file <- tempfile(fileext = ".csv")
write_csv_excel(make_example_nhanes(300), example_file)

testServer(server, {
  stopifnot(is.null(analysis_state()))

  session$setInputs(user_files = data.frame(
    name = "nhanes_uric_acid_hypertension_example.csv",
    size = file.info(example_file)$size,
    type = "text/csv",
    datapath = example_file,
    stringsAsFactors = FALSE
  ))
  session$flushReact()
  session$flushReact()

  stopifnot(identical(upload_status()$state, "success"))
  stopifnot(grepl("已读取", upload_status()$message))
  stopifnot(is.null(analysis_state()))

  defaults <- role_defaults_for(raw_dataset()$data, "uric_acid", "hypertension_140")
  session$setInputs(
    role_exposure = defaults$exposure,
    role_outcome = defaults$outcome,
    role_covars = defaults$covars,
    min_age = 18,
    run_analysis = 1
  )
  session$flushReact()

  result <- analysis_state()
  if (is.null(result)) {
    stop(analysis_error())
  }
  stopifnot(result$clean$analysis_n > 0)
  stopifnot(nrow(result$table1) >= 4)
  stopifnot(nrow(result$model$table) >= 1)
  stopifnot(nrow(result$flow) == 4)

  session$setInputs(cancel_upload = 1)
  session$flushReact()
  stopifnot(is.null(analysis_state()))
  stopifnot(identical(upload_status()$state, "cancel"))
  stopifnot(grepl("已清空", upload_status()$message))
})

message("NHANES upload workflow test passed.")
