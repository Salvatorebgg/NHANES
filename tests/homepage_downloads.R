stopifnot(requireNamespace("htmltools", quietly = TRUE))
stopifnot(requireNamespace("haven", quietly = TRUE))

app_env <- new.env(parent = globalenv())
source("app.R", local = app_env, encoding = "UTF-8")

html <- htmltools::renderTags(app_env$ui)$html
expected_files <- c(
  "DEMO_L.xpt",
  "BMX_L.xpt",
  "BPXO_L.xpt",
  "BPQ_L.xpt",
  "P_DEMO.xpt",
  "P_BMX.xpt",
  "P_GHB.xpt",
  "P_DIQ.xpt",
  "GHB_L.xpt",
  "DIQ_L.xpt"
)

stopifnot(length(gregexpr('class="home-study-column', html, fixed = TRUE)[[1]]) == 3L)
stopifnot(length(gregexpr('class="home-xpt-link', html, fixed = TRUE)[[1]]) == 12L)
stopifnot(grepl("BMI 与高血压", html, fixed = TRUE))
stopifnot(grepl("BMI 与糖尿病变化", html, fixed = TRUE))
stopifnot(grepl("从问题到分析", html, fixed = TRUE))

for (file_name in expected_files) {
  path <- file.path("www", "xpt", file_name)
  stopifnot(file.exists(path), file.info(path)$size > 0)
  data <- haven::read_xpt(path)
  stopifnot(nrow(data) > 0, ncol(data) > 1)
}

message("NHANES homepage download test passed.")
