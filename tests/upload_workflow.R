library(shiny)

source("app.R", encoding = "UTF-8")

example_file <- tempfile(fileext = ".csv")
write_csv_excel(make_example_nhanes(300), example_file)

default_mapping <- list(
  map_seqn = "SEQN",
  map_age = "RIDAGEYR",
  map_sex = "RIAGENDR",
  map_race = "RIDRETH3",
  map_pir = "INDFMPIR",
  map_weight = "WTMEC2YR",
  map_psu = "SDMVPSU",
  map_strata = "SDMVSTRA",
  map_uric_acid = "LBXSUA",
  map_bmi = "BMXBMI",
  map_sbp1 = "BPXOSY1",
  map_sbp2 = "BPXOSY2",
  map_sbp3 = "BPXOSY3",
  map_dbp1 = "BPXODI1",
  map_dbp2 = "BPXODI2",
  map_dbp3 = "BPXODI3",
  map_self_hbp = "BPQ020",
  map_hbp_med = "BPQ150",
  map_hba1c = "LBXGH",
  map_glucose = "LBXGLU",
  map_diabetes_self = "DIQ010",
  map_smoker = "SMQ020",
  map_active = "PAQ605"
)

testServer(server, {
  stopifnot(is.null(analysis_state()))

  do.call(session$setInputs, c(default_mapping, list(
    data_source = "upload_merged",
    exposure_type = "uric_acid",
    outcome_type = "hypertension_140",
    min_age = 18
  )))

  session$setInputs(user_file = data.frame(
    name = "nhanes_uric_acid_hypertension_example.csv",
    size = file.info(example_file)$size,
    type = "text/csv",
    datapath = example_file,
    stringsAsFactors = FALSE
  ))
  session$flushReact()
  session$flushReact()

  stopifnot(identical(upload_status()$state, "success"))
  stopifnot(grepl("上传成功", upload_status()$message))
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
  stopifnot(result$clean$analysis_n > 0)
  stopifnot(nrow(result$table1) >= 4)
  stopifnot(nrow(result$model$table) >= 1)
  stopifnot(nrow(result$flow) == 4)

  session$setInputs(cancel_upload = 1)
  session$flushReact()
  stopifnot(is.null(analysis_state()))
  stopifnot(identical(upload_status()$state, "cancel"))
  stopifnot(grepl("已取消上传", upload_status()$message))

  session$setInputs(run_analysis = 2)
  session$flushReact()
  stopifnot(is.null(analysis_state()))
  stopifnot(grepl("请先上传", analysis_error()))
})

message("NHANES upload workflow test passed.")
