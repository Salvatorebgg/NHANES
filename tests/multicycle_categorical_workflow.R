source(file.path("R", "data.R"), encoding = "UTF-8")
source(file.path("R", "analysis.R"), encoding = "UTF-8")
source("app.R", encoding = "UTF-8")

df1 <- make_example_nhanes(220, seed = 1)
df2 <- make_example_nhanes(240, seed = 2)

files <- list(
  DEMO_J = df1[, c("SEQN", "RIDAGEYR", "RIAGENDR", "RIDRETH3", "INDFMPIR", "WTINT2YR", "SDMVPSU", "SDMVSTRA")],
  SMQ_J = df1[, c("SEQN", "SMQ020")],
  BPQ_J = df1[, c("SEQN", "BPQ020", "BPQ150")],
  DEMO_L = df2[, c("SEQN", "RIDAGEYR", "RIAGENDR", "RIDRETH3", "INDFMPIR", "WTINT2YR", "SDMVPSU", "SDMVSTRA")],
  SMQ_L = df2[, c("SEQN", "SMQ020")],
  BPQ_L = df2[, c("SEQN", "BPQ020", "BPQ150")]
)

merged <- merge_nhanes_files(files)
stopifnot(nrow(merged) == nrow(df1) + nrow(df2))
stopifnot(".cycle" %in% names(merged))
stopifnot(identical(unique(merged$.merge_strategy), "跨周期纵向合并"))
stopifnot(length(unique(merged$.cycle)) == 2)

roles <- role_defaults_for(merged, "smoking", "hypertension_140")
roles$exposure <- "RIDRETH3"
roles$exposure_mode <- "categorical"
roles$outcome <- "__hypertension_140"
roles$labels <- variable_labels_for(names(merged))

result <- analyze_nhanes_roles(merged, roles, 18)
stopifnot(result$clean$analysis_n > 0)
stopifnot(isTRUE(result$clean$exposure_categorical))
stopifnot(nrow(result$plot_data) >= 2)
stopifnot(nrow(result$table1) >= 3)
stopifnot(!is.null(result$causal))
stopifnot(!is.null(result$bkmr))

message("NHANES multicycle categorical workflow test passed.")
