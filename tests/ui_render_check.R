# UI 渲染检查：确认新的 chart_card / variant_tabs / 下载菜单能渲染为合法 HTML。
suppressWarnings(suppressMessages(library(shiny)))
e <- new.env()
invisible(capture.output(source("app.R", encoding = "UTF-8", local = e)))

cc <- get("chart_card", envir = e)
vt <- get("variant_tabs", envir = e)

html1 <- as.character(cc("prevalence", "prevalence_plot",
                         controls = c("bar", "alpha", "point", "line"),
                         title_placeholder = "加权比例图",
                         defaults = list(bar = 0.58, alpha = 0.92)))

items <- list(
  list(id = "md_ladder", label = "模型阶梯图", body = div("a")),
  list(id = "md_table", label = "三模型结果", body = div("b"))
)
html2 <- as.character(vt("model", items))

active_panes <- lengths(regmatches(html2, gregexpr("variant-pane active", html2)))
active_tabs <- lengths(regmatches(html2, gregexpr("chart-variant-tab active", html2)))

out <- c(
  paste("download-menu-btn:", grepl("download-menu-btn", html1)),
  paste("app-slider:", grepl("app-slider", html1)),
  paste("theme-select:", grepl("sty_prevalence_theme", html1)),
  paste("title-input:", grepl("sty_prevalence_title", html1)),
  paste("hidden-png-link:", grepl("download_prevalence_png", html1)),
  paste("hidden-pdf-link:", grepl("download_prevalence_pdf", html1)),
  paste("plot-output:", grepl("prevalence_plot", html1)),
  paste("variant-tab:", grepl("chart-variant-tab", html2)),
  paste("active-pane-count(expect 1):", active_panes),
  paste("active-tab-count(expect 1):", active_tabs)
)
writeLines(out, "tests/ui_check.txt")
cat(paste(out, collapse = "\n"), "\n")
