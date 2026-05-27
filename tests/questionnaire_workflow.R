source(file.path("R", "data.R"), encoding = "UTF-8")
source(file.path("R", "analysis.R"), encoding = "UTF-8")
source("app.R", encoding = "UTF-8")

df <- make_example_nhanes(500)
files <- list(
  DEMO_L = df[, c("SEQN", "RIDAGEYR", "RIAGENDR", "RIDRETH3", "INDFMPIR", "WTINT2YR", "SDMVPSU", "SDMVSTRA")],
  SMQ_L = df[, c("SEQN", "SMQ020")],
  BPQ_L = df[, c("SEQN", "BPQ020", "BPQ150")]
)
merged <- merge_nhanes_files(files)
choice <- choose_analysis_type(merged, "smoking", "hypertension_140")

stopifnot(identical(choice$exposure, "smoking"))
stopifnot(identical(choice$outcome, "hypertension_140"))
stopifnot(identical(choice$mapping$weight, "WTINT2YR"))
stopifnot(identical(choice$mapping$smoker, "SMQ020"))
stopifnot(identical(choice$mapping$self_hbp, "BPQ020"))

result <- analyze_nhanes(merged, choice$mapping, choice$exposure, choice$outcome, 18)
stopifnot(result$clean$analysis_n > 0)
stopifnot(nrow(result$table1) >= 4)
stopifnot(nrow(result$model$table) >= 1)

message("NHANES questionnaire workflow test passed.")
