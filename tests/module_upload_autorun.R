library(shiny)

source("app.R", encoding = "UTF-8")

df <- make_example_nhanes(500)
module_files <- list(
  DEMO_L = df[, c("SEQN", "RIDAGEYR", "RIAGENDR", "RIDRETH3", "INDFMPIR", "WTINT2YR", "SDMVPSU", "SDMVSTRA")],
  SMQ_L = df[, c("SEQN", "SMQ020")],
  BPQ_L = df[, c("SEQN", "BPQ020", "BPQ150")]
)

paths <- vapply(names(module_files), function(name) {
  path <- tempfile(pattern = name, fileext = ".csv")
  write_csv_excel(module_files[[name]], path)
  path
}, character(1))

testServer(server, {
  stopifnot(is.null(analysis_state()))
  session$setInputs(
    data_source = "upload_files",
    exposure_type = "uric_acid",
    outcome_type = "hypertension_140",
    min_age = 18
  )
  session$setInputs(user_files = data.frame(
    name = paste0(names(module_files), ".csv"),
    size = file.info(paths)$size,
    type = "text/csv",
    datapath = unname(paths),
    stringsAsFactors = FALSE
  ))
  session$flushReact()
  session$flushReact()

  stopifnot(is.null(analysis_state()))
  defaults <- role_defaults_for(raw_dataset()$data, "uric_acid", "hypertension_140")
  session$setInputs(
    role_exposure = defaults$exposure,
    role_exposure_mode = defaults$exposure_mode,
    role_outcome = defaults$outcome,
    role_outcome_mode = defaults$outcome_mode,
    role_covars = defaults$covars,
    role_seqn = defaults$seqn,
    role_age = defaults$age,
    role_sex = defaults$sex,
    role_race = defaults$race,
    role_pir = defaults$pir,
    role_weight = defaults$weight,
    role_psu = defaults$psu,
    role_strata = defaults$strata,
    confirm_roles = 1
  )
  session$flushReact()

  result <- analysis_state()
  if (is.null(result)) {
    stop(analysis_error())
  }
  stopifnot(identical(upload_status()$state, "success"))
  stopifnot(grepl("已确认变量并完成分析", upload_status()$message))
  stopifnot(result$clean$analysis_n > 0)
  stopifnot(grepl("曾吸烟", result$clean$exposure_label))
  stopifnot(grepl("高血压", result$clean$outcome_label))
})

message("NHANES module upload autorun test passed.")
