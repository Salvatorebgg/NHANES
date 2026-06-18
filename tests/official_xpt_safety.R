library(shiny)

source("app.R", encoding = "UTF-8")

set.seed(20260615)
person <- data.frame(
  SEQN = 1:120,
  RIDAGEYR = sample(20:79, 120, replace = TRUE),
  CUSTOM_A = rnorm(120, 6, 1.5),
  CUSTOM_B = rbinom(120, 1, 0.45),
  WTINT2YR = rep(1, 120)
)
overlap <- data.frame(
  SEQN = 1:120,
  CUSTOM_A = person$CUSTOM_A,
  EXTRA_C = sample(0:2, 120, replace = TRUE)
)
no_seqn <- data.frame(
  AUX_ID = 1:30,
  AUX_VALUE = seq_len(30)
)
long_form <- data.frame(
  SEQN = rep(1:40, each = 3),
  ITEM_VALUE = seq_len(120)
)

prepared <- prepare_nhanes_upload(list(
  DEMO_J = person,
  AUX_J = no_seqn,
  DETAIL_J = long_form,
  EXTRA_J = overlap
))
stopifnot(is.data.frame(prepared$data))
stopifnot(nrow(prepared$data) == 120)
stopifnot(length(prepared$issues) == 2)
stopifnot(!any(grepl("\\.x$|\\.y$", names(prepared$data))))
stopifnot(all(c("CUSTOM_A", "CUSTOM_B", "EXTRA_C") %in% names(prepared$data)))

defaults <- role_defaults_for(prepared$data)
stopifnot(nzchar(defaults$exposure))
stopifnot(nzchar(defaults$outcome))
stopifnot(isTRUE(analysis_readiness(prepared$data, defaults)$ok))

result <- suppressWarnings(analyze_nhanes_roles(prepared$data, defaults, 18))
stopifnot(result$clean$analysis_n > 0)

no_key_prepared <- prepare_nhanes_upload(list(
  FILE_A_J = no_seqn,
  FILE_B_J = transform(no_seqn, AUX_VALUE = AUX_VALUE * 2)
))
stopifnot(is.data.frame(no_key_prepared$data))
stopifnot(length(no_key_prepared$issues) >= 1)

actual_names <- c(
  "P_DEMO.xpt", "P_BMX.xpt", "P_GHB.xpt", "P_DIQ.xpt",
  "DEMO_L.xpt", "BMX_L.xpt", "GHB_L.xpt", "DIQ_L.xpt"
)
actual_paths <- file.path("www", "xpt", actual_names)
actual <- read_uploaded_files(actual_paths, actual_names)
actual_prepared <- prepare_nhanes_upload(actual)
stopifnot(is.data.frame(actual_prepared$data))
stopifnot(nrow(actual_prepared$data) > 20000)
stopifnot(all(c(".cycle", ".merge_strategy") %in% names(actual_prepared$data)))

stopifnot(grepl("/Public/2017/DataFiles/P_DEMO.htm", nhanes_doc_url_from_file("P_DEMO.xpt"), fixed = TRUE))
stopifnot(grepl("/Public/2017/DataFiles/DEMO_J.htm", nhanes_doc_url_from_file("DEMO_J.xpt"), fixed = TRUE))
stopifnot(grepl("/Public/2021/DataFiles/DEMO_L.htm", nhanes_doc_url_from_file("DEMO_L.xpt"), fixed = TRUE))

person_csv <- tempfile(fileext = ".csv")
aux_csv <- tempfile(fileext = ".csv")
write.csv(person, person_csv, row.names = FALSE, fileEncoding = "UTF-8")
write.csv(no_seqn, aux_csv, row.names = FALSE, fileEncoding = "UTF-8")

testServer(server, {
  upload <- data.frame(
    name = c("CUSTOM_J.csv", "AUX_J.csv"),
    size = file.info(c(person_csv, aux_csv))$size,
    type = rep("text/csv", 2),
    datapath = c(person_csv, aux_csv),
    stringsAsFactors = FALSE
  )
  session$setInputs(user_files = upload)
  session$flushReact()
  session$flushReact()

  stopifnot(identical(upload_status()$state, "warning"))
  stopifnot(is.data.frame(raw_dataset()$data))
  stopifnot(length(raw_dataset()$issues) == 1)
  stopifnot(length(output$upload_guidance_ui) > 0)

  defaults <- role_defaults_for(raw_dataset()$data)
  suppressWarnings({
    session$setInputs(
      role_exposure = defaults$exposure,
      role_outcome = defaults$outcome,
      role_covars = defaults$covars,
      min_age = 18,
      run_analysis = 1
    )
    session$flushReact()
  })
  if (is.null(analysis_state())) stop(analysis_error())
})

message("NHANES official XPT safety test passed.")
