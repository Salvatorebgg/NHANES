# 冒烟测试：用"示例数据1"(单周期 _L.xpt) 跑通分析，并验证所有 draw_* 在带 style 时不报错。
suppressWarnings(suppressMessages({
  library(shiny)
  # 源 app.R 以获得 role_defaults_for / variable_labels_for 等 UI 层 helper；
  # 末尾的 shinyApp(ui, server) 只构建对象、不会阻塞运行。
  invisible(capture.output(source("app.R", encoding = "UTF-8")))
}))

xpt_dir <- file.path("www", "xpt")
files <- c("DEMO_L.xpt", "BMX_L.xpt", "BPXO_L.xpt", "BPQ_L.xpt", "GHB_L.xpt", "DIQ_L.xpt")
files <- files[file.exists(file.path(xpt_dir, files))]
cat("读取文件:", paste(files, collapse = ", "), "\n")

file_list <- lapply(files, function(f) read_user_data(file.path(xpt_dir, f), f))
names(file_list) <- files
merged <- merge_nhanes_files(file_list)
cat("合并后行数:", nrow(merged), " 列数:", ncol(merged), "\n")

roles <- role_defaults_for(merged)
roles$labels <- variable_labels_for(names(merged))
res <- analyze_nhanes_roles(merged, roles, 18)
cat("分析完成: 暴露 =", res$clean$exposure_label, " 结局 =", res$clean$outcome_label,
    " 分析样本 =", res$clean$analysis_n, "\n\n")

# 含自定义协变量的场景，复现"下标出界"路径（label_map 缺键）
roles2 <- roles
cand <- setdiff(intersect(c("LBXSUA", "LBXGH", "LBXGLU", "BMXBMI"), names(merged)), NULL)
if (length(cand) >= 1) {
  roles2$covars <- cand[1:min(2, length(cand))]
  res2 <- tryCatch(analyze_nhanes_roles(merged, roles2, 18), error = function(e) { cat("带协变量分析报错:", conditionMessage(e), "\n"); NULL })
} else res2 <- NULL

draws <- list(
  missingness = draw_missingness_plot,
  flow = draw_flow_plot,
  distribution = draw_exposure_distribution_plot,
  model = draw_model_ladder_plot,
  prevalence = draw_prevalence_plot,
  rcs = draw_rcs_plot,
  forest = draw_forest_plot,
  sensitivity = draw_sensitivity_plot
)

run_draw <- function(name, fn, result, style) {
  tmp <- tempfile(fileext = ".png")
  ok <- tryCatch({
    grDevices::png(tmp, width = 1200, height = 900, res = 120)
    on.exit(grDevices::dev.off(), add = TRUE)
    if ("preview" %in% names(formals(fn))) fn(result, preview = TRUE, style = style) else fn(result, style = style)
    TRUE
  }, error = function(e) { cat("  [FAIL]", name, "->", conditionMessage(e), "\n"); FALSE })
  if (file.exists(tmp)) unlink(tmp)
  ok
}

styles <- list(
  default = list(),
  themed = list(theme = "学术蓝", title = "自定义标题", bar_width = 0.8, alpha = 0.7, point_size = 1.5, line_width = 1.8),
  grayscale = list(theme = "灰度", point_size = 0.7, line_width = 0.6)
)

cat("=== 默认分析结果绘图 ===\n")
all_ok <- TRUE
for (nm in names(draws)) {
  for (sname in names(styles)) {
    ok <- run_draw(paste0(nm, "/", sname), draws[[nm]], res, styles[[sname]])
    if (!ok) all_ok <- FALSE else cat("  [OK]  ", nm, "/", sname, "\n")
  }
}

if (!is.null(res2)) {
  cat("\n=== 带自定义协变量(复现 label_map 越界路径) ===\n")
  for (nm in c("missingness")) {
    ok <- run_draw(paste0(nm, "(covars)"), draws[[nm]], res2, list())
    if (!ok) all_ok <- FALSE else cat("  [OK]  ", nm, "(covars)\n")
    # 也跑 build_table1 走第 558 行那条路径
    t1 <- tryCatch({ build_table1(res2$clean); TRUE }, error = function(e){ cat("  [FAIL] build_table1 ->", conditionMessage(e), "\n"); FALSE })
    if (!t1) all_ok <- FALSE else cat("  [OK]   build_table1(covars)\n")
  }
}

cat("\n", if (all_ok) "ALL CHARTS OK" else "SOME CHARTS FAILED", "\n")
quit(status = if (all_ok) 0 else 1)
