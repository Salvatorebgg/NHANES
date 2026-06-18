source(file.path("R", "data.R"), encoding = "UTF-8")
source(file.path("R", "analysis.R"), encoding = "UTF-8")

example <- make_example_nhanes(300)
mapping <- list(
  seqn = "SEQN",
  age = "RIDAGEYR",
  sex = "RIAGENDR",
  race = "RIDRETH3",
  pir = "INDFMPIR",
  bmi = "BMXBMI",
  uric_acid = "LBXSUA",
  hba1c = "LBXGH",
  glucose = "LBXGLU",
  sbp1 = "BPXOSY1",
  sbp2 = "BPXOSY2",
  sbp3 = "BPXOSY3",
  dbp1 = "BPXODI1",
  dbp2 = "BPXODI2",
  dbp3 = "BPXODI3",
  self_hbp = "BPQ020",
  hbp_med = "BPQ150",
  diabetes_self = "DIQ010",
  smoker = "SMQ020",
  active = "PAQ605",
  weight = "WTMEC2YR",
  psu = "SDMVPSU",
  strata = "SDMVSTRA"
)

result <- analyze_nhanes(example, mapping, "uric_acid", "hypertension_140", 18)
stopifnot(result$clean$analysis_n > 0)
stopifnot(nrow(result$table1) >= 4)
stopifnot(nrow(result$model$table) >= 1)
stopifnot(nrow(result$forest) >= 1)
stopifnot(nrow(result$flow) == 4)

message("NHANES smoke test passed.")
