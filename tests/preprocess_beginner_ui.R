stopifnot(requireNamespace("htmltools", quietly = TRUE))

app_env <- new.env(parent = globalenv())
source("app.R", local = app_env, encoding = "UTF-8")

html <- htmltools::renderTags(app_env$ui)$html

stopifnot(length(gregexpr('class="beginner-preprocess-column', html, fixed = TRUE)[[1]]) == 2L)
stopifnot(grepl('id="user_files"', html, fixed = TRUE))
stopifnot(!grepl('id="data_source"', html, fixed = TRUE))
stopifnot(!grepl('id="user_file"', html, fixed = TRUE))
stopifnot(grepl('id="beginner_role_inputs_ui"', html, fixed = TRUE))
stopifnot(grepl('id="official_doc_ui"', html, fixed = TRUE))
stopifnot(grepl('id="beginner_start_ui"', html, fixed = TRUE))
stopifnot(!grepl("上传模块文件", html, fixed = TRUE))
stopifnot(!grepl("上传合并数据", html, fixed = TRUE))
stopifnot(!grepl("确认变量 / 生成分析集", html, fixed = TRUE))

stopifnot(grepl(
  "/Public/2021/DataFiles/DEMO_L.htm",
  app_env$nhanes_doc_url_from_file("DEMO_L.xpt"),
  fixed = TRUE
))
stopifnot(grepl(
  "/Public/2017/DataFiles/P_GHB.htm",
  app_env$nhanes_doc_url_from_file("P_GHB.xpt"),
  fixed = TRUE
))

message("NHANES beginner preprocess UI test passed.")
