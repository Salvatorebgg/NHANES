source(file.path("R", "data.R"), encoding = "UTF-8")
source(file.path("R", "analysis.R"), encoding = "UTF-8")
source("app.R", encoding = "UTF-8")

df <- make_example_nhanes(420)
df$CUSTOM_EXP <- round(df$BMXBMI + rnorm(nrow(df), 0, 1.2), 1)
df$CUSTOM_OUT <- ifelse(df$BPQ020 == 1 | df$BPQ150 == 1, 1, 0)
df$CUSTOM_COV <- ifelse(df$RIDAGEYR >= 60, "older", "younger")

roles <- list(
  seqn = "SEQN",
  age = "RIDAGEYR",
  sex = "RIAGENDR",
  race = "RIDRETH3",
  pir = "INDFMPIR",
  weight = "WTINT2YR",
  psu = "SDMVPSU",
  strata = "SDMVSTRA",
  exposure = "CUSTOM_EXP",
  outcome = "CUSTOM_OUT",
  covars = c("CUSTOM_COV", "BMXBMI"),
  exposure_mode = "continuous",
  outcome_mode = "auto",
  mapping = auto_mapping_for(df),
  labels = variable_labels_for(names(df))
)

result <- analyze_nhanes_roles(df, roles, 18)
stopifnot(result$clean$analysis_n > 0)
stopifnot(isTRUE(result$clean$custom_roles))
stopifnot(grepl("CUSTOM_EXP", result$clean$exposure_label))
stopifnot(grepl("CUSTOM_OUT", result$clean$outcome_label))
stopifnot(nrow(result$table1) >= 3)
stopifnot(nrow(result$model$table) >= 1)

inventory <- file_inventory_table(list(DEMO_TEST = df[, c("SEQN", "RIDAGEYR", "RIAGENDR", "WTINT2YR")]), df)
stopifnot(nrow(inventory) == 1)
stopifnot(grepl("DEMO", inventory$识别类型[[1]]))

message("NHANES role confirmation workflow test passed.")
