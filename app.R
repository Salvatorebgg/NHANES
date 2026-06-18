local_lib <- file.path(getwd(), "vendor", "R_libs")
if (dir.exists(local_lib)) {
  .libPaths(unique(c(normalizePath(local_lib, winslash = "/", mustWork = FALSE), .libPaths())))
}

library(shiny)
library(htmltools)

options(sass.cache = FALSE, shiny.maxRequestSize = 80 * 1024^2)

addResourcePath(
  "xpt",
  normalizePath(file.path("www", "xpt"), winslash = "/", mustWork = TRUE)
)

source(file.path("R", "data.R"), encoding = "UTF-8")
source(file.path("R", "analysis.R"), encoding = "UTF-8")
source(file.path("R", "plots_rebuilt.R"), encoding = "UTF-8")

soft_badge <- function(text, cls = "badge-mint") {
  span(class = paste("soft-badge", cls), text)
}

metric_card <- function(label, value, sub = NULL) {
  div(class = "metric-card", div(class = "metric-label", label), div(class = "metric-value", value), if (!is.null(sub)) div(class = "metric-sub", sub))
}

bullet_list <- function(items) {
  tags$ul(class = "clean-list", lapply(items, tags$li))
}

compact_table <- function(data) {
  data_expr <- substitute(data)
  data_env <- parent.frame()
  renderTable({
    eval(data_expr, data_env)
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%")
}

write_csv_excel <- function(x, file) {
  x <- as.data.frame(x, stringsAsFactors = FALSE, check.names = FALSE)
  lines <- utils::capture.output(utils::write.csv(x, row.names = FALSE, na = ""))
  con <- file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  writeBin(charToRaw(paste(enc2utf8(lines), collapse = "\r\n")), con)
  writeBin(charToRaw("\r\n"), con)
}

open_plot_device <- function(file, width = 2400, height = 1600, res = 300) {
  if (requireNamespace("ragg", quietly = TRUE)) {
    ragg::agg_png(filename = file, width = width, height = height, units = "px", res = res, background = "white")
  } else {
    png(file, width = width, height = height, res = res, bg = "white")
  }
}

# 按格式打开绘图设备：PNG / SVG / TIFF / PDF，缺失依赖时降级到 PNG。
open_plot_device_fmt <- function(file, fmt = "png", width = 2400, height = 1600, res = 300) {
  fmt <- tolower(fmt)
  win <- width / res
  hin <- height / res
  if (fmt == "svg") {
    if (requireNamespace("svglite", quietly = TRUE)) {
      svglite::svglite(file, width = win, height = hin, bg = "white")
    } else {
      grDevices::svg(file, width = win, height = hin, bg = "white")
    }
  } else if (fmt == "pdf") {
    if (capabilities("cairo")) {
      grDevices::cairo_pdf(file, width = win, height = hin, bg = "white")
    } else {
      grDevices::pdf(file, width = win, height = hin, bg = "white")
    }
  } else if (fmt == "tiff") {
    if (requireNamespace("ragg", quietly = TRUE)) {
      ragg::agg_tiff(filename = file, width = width, height = height, units = "px", res = res, background = "white", compression = "lzw")
    } else {
      grDevices::tiff(file, width = width, height = height, res = res, bg = "white", compression = "lzw")
    }
  } else {
    open_plot_device(file, width = width, height = height, res = res)
  }
}

# 下载格式与文件后缀/MIME。
chart_download_formats <- function() list(
  png = list(label = "PNG", note = "高清位图", ext = "png", mime = "image/png"),
  svg = list(label = "SVG", note = "矢量图", ext = "svg", mime = "image/svg+xml"),
  tiff = list(label = "TIFF", note = "期刊位图", ext = "tiff", mime = "image/tiff"),
  pdf = list(label = "PDF", note = "矢量排版", ext = "pdf", mime = "application/pdf")
)

# 右上角"下载图像 ▾"下拉菜单（对齐参考项目 .download-menu-btn / .download-menu）。
# 每个格式选项点击时触发一个隐藏的 Shiny downloadLink（id = download_<prefix>_<fmt>）。
chart_download_menu <- function(prefix) {
  fmts <- chart_download_formats()
  opts <- lapply(names(fmts), function(k) {
    f <- fmts[[k]]
    tags$button(
      type = "button",
      class = "download-option export-btn",
      `data-prefix` = prefix,
      `data-fmt` = k,
      span(class = "download-option-badge", f$label),
      tags$small(f$note)
    )
  })
  div(
    class = "chart-download-wrap",
    tags$button(
      type = "button", class = "download-menu-btn",
      `data-menu` = paste0("menu_", prefix),
      `data-prefix` = prefix,
      span(class = "download-menu-copy", tags$strong("下载图像"), tags$small("当前图形导出：PNG / SVG / TIFF / PDF")),
      span(class = "download-menu-caret", HTML("&#9662;"))
    ),
    div(class = "download-menu", id = paste0("menu_", prefix), opts)
  )
}


# 参数控件目录：滑块为 .app-slider + 值 chip 形式，对齐参考。
appearance_slider <- function(id, label, min, max, value, step) {
  div(
    class = "appearance-section",
    tags$label(class = "appearance-label", label),
    div(
      class = "slider-row",
      tags$input(
        type = "range", class = "app-slider", id = id,
        min = min, max = max, value = value, step = step,
        `data-val` = paste0("val_", id)
      ),
      span(class = "slider-val", id = paste0("val_", id), as.character(value))
    )
  )
}

appearance_color <- function(id, label, value = "#2F7775") {
  div(
    class = "appearance-section",
    tags$label(class = "appearance-label", label),
    div(
      class = "color-input-row",
      tags$input(type = "color", class = "app-color", id = id, value = value),
      span(class = "color-chip", id = paste0("chip_", id), toupper(value))
    )
  )
}

# 右侧"图形参数"面板：图表主题 + 图表标题 + 适用的外观滑块。
# defaults: 各滑块初始值，应与对应图的原始默认外观一致（point/line 为倍率，默认 1）。
chart_settings_panel <- function(prefix, controls = character(0), title_placeholder = "默认标题", defaults = list()) {
  d <- utils::modifyList(list(
    width = 860, height = 700,
    bar = 0.62, alpha = 0.9, point = 1, line = 1,
    color_a = "#2F7775", color_b = "#D95F33"
  ), defaults)
  sliders <- list()
  if ("width" %in% controls) sliders <- c(sliders, list(appearance_slider(paste0("sty_", prefix, "_width"), "图宽", 640, 1100, d$width, 10)))
  if ("height" %in% controls) sliders <- c(sliders, list(appearance_slider(paste0("sty_", prefix, "_height"), "图高", 520, 920, d$height, 10)))
  if ("bar" %in% controls)   sliders <- c(sliders, list(appearance_slider(paste0("sty_", prefix, "_bar"), "柱体宽度", 0.2, 0.95, d$bar, 0.01)))
  if ("alpha" %in% controls) sliders <- c(sliders, list(appearance_slider(paste0("sty_", prefix, "_alpha"), "透明度", 0.1, 1, d$alpha, 0.05)))
  if ("point" %in% controls) sliders <- c(sliders, list(appearance_slider(paste0("sty_", prefix, "_point"), "点/标记大小", 0.5, 2, d$point, 0.05)))
  if ("line" %in% controls)  sliders <- c(sliders, list(appearance_slider(paste0("sty_", prefix, "_line"), "线条粗细", 0.5, 2.5, d$line, 0.05)))
  if ("color_a" %in% controls) sliders <- c(sliders, list(appearance_color(paste0("sty_", prefix, "_color_a"), "系列 A 颜色", d$color_a)))
  if ("color_b" %in% controls) sliders <- c(sliders, list(appearance_color(paste0("sty_", prefix, "_color_b"), "系列 B 颜色", d$color_b)))
  tags$aside(
    class = "chart-settings-panel",
    tags$h4("图形参数"),
    div(
      class = "appearance-section",
      tags$label(class = "appearance-label", "图表主题"),
      tags$select(
        class = "form-select", id = paste0("sty_", prefix, "_theme"),
        lapply(names(chart_theme_presets()), function(nm) tags$option(value = nm, nm))
      )
    ),
    div(
      class = "appearance-section",
      tags$label(class = "appearance-label", "图表标题"),
      tags$input(type = "text", class = "form-select", id = paste0("sty_", prefix, "_title"), placeholder = title_placeholder)
    ),
    div(class = "appearance-controls", sliders)
  )
}

# 单张图的工作台：左侧图像填满预览区 + 右上下载菜单 + 右侧参数面板。
chart_card <- function(prefix, plot_id, controls = character(0), title_placeholder = "默认标题", defaults = list(), settings_panel = NULL) {
  div(
    class = "chart-workbench",
    div(
      class = "chart-preview-main",
      div(class = "chart-card-toolbar", chart_download_menu(prefix)),
      div(class = "chart-active-plot", plotOutput(plot_id, height = "100%", width = "100%"))
    ),
    if (is.null(settings_panel)) chart_settings_panel(prefix, controls, title_placeholder, defaults) else settings_panel
  )
}


# 文本/表格工作台：左侧内容 + 右侧参数/下载栏，和图形工作台保持同一套横向布局。
text_workbench <- function(left, right = NULL, cls = "") {
  div(
    class = paste("text-workbench", cls),
    div(class = "text-preview-main", left),
    tags$aside(
      class = "chart-settings-panel text-settings-panel",
      if (is.null(right)) tagList(
        tags$h4("参数与导出"),
        div(class = "appearance-section", tags$label(class = "appearance-label", "显示模式"), tags$select(class = "form-select", tags$option("紧凑预览"))),
        div(class = "appearance-section", tags$label(class = "appearance-label", "说明"), div(class = "side-help", "当前内容保持与左侧主视图同步。"))
      ) else right
    )
  )
}


# 一个分析 Tab 内的图表/表格切换：顶部小标签 + 多个 variant pane（一次只显示一个）。
variant_tabs <- function(group, items, actions = NULL) {
  tabs <- lapply(seq_along(items), function(i) {
    it <- items[[i]]
    tags$button(
      type = "button",
      class = paste("chart-variant-tab", if (i == 1) "active" else ""),
      `data-group` = group,
      `data-target` = it$id,
      it$label
    )
  })
  panes <- lapply(seq_along(items), function(i) {
    it <- items[[i]]
    div(
      class = paste("variant-pane", if (i == 1) "active" else ""),
      id = it$id,
      `data-group` = group,
      it$body
    )
  })
  div(
    class = "result-view-stack",
    div(
      class = "chart-variant-tabs-row",
      div(class = "chart-variant-tabs", tabs),
      if (!is.null(actions)) div(class = "variant-tabs-actions", actions)
    ),
    div(class = "variant-pane-host", panes)
  )
}

section_head <- function(step, title, desc) {
  div(
    class = "step-head",
    span(class = "step-badge", step),
    div(div(class = "step-title", title), div(class = "step-desc", desc))
  )
}

tip_box <- function(title, body, type = "info") {
  div(class = paste("tip-box", type), div(class = "tip-title", title), div(class = "tip-body", body))
}

browser_shot <- function(url, title, body) {
  div(
    class = "shot",
    div(class = "shot-head", span(class = "dot red"), span(class = "dot yellow"), span(class = "dot green"), div(class = "urlbar", url)),
    div(class = "shot-body", div(class = "shot-title", title), body)
  )
}

code_panel <- function(title, code) {
  div(class = "code-panel", div(class = "code-head", title), tags$pre(code))
}

resource_button <- function(output_id, label) {
  downloadButton(output_id, label, class = "download-btn")
}

home_xpt_link <- function(file_name, title, role, cycle) {
  tags$a(
    class = "home-xpt-link",
    href = paste0("xpt/", file_name),
    download = file_name,
    div(
      class = "home-xpt-copy",
      strong(title),
      span(paste(cycle, "·", role))
    ),
    span(class = "home-xpt-name", file_name)
  )
}

home_file_group <- function(cycle, files) {
  div(
    class = "home-file-group",
    div(class = "home-file-cycle", cycle),
    div(
      class = "home-file-list",
      lapply(files, function(file) {
        home_xpt_link(
          file_name = file$file,
          title = file$title,
          role = file$role,
          cycle = cycle
        )
      })
    )
  )
}

home_flow_step <- function(number, title, text) {
  div(
    class = "home-flow-step",
    span(class = "home-flow-number", number),
    div(
      class = "home-flow-copy",
      strong(title),
      p(text)
    )
  )
}

home_study_column <- function(number, kicker, title, description, tags, content, footer = NULL, class = "") {
  div(
    class = paste("home-study-column", class),
    div(
      class = "home-study-head",
      span(class = "home-study-number", number),
      div(
        div(class = "home-study-kicker", kicker),
        h3(title)
      )
    ),
    p(class = "home-study-desc", description),
    if (!is.null(tags) && length(tags) > 0) div(
      class = "home-study-tags",
      lapply(tags, function(tag) span(tag))
    ),
    div(class = "home-study-content", content),
    if (!is.null(footer)) div(class = "home-study-footer", footer)
  )
}

home_bmi_hypertension_column <- function() {
  files <- list(
    list(
      file = "DEMO_L.xpt",
      title = "人口学与抽样设计",
      role = "年龄、性别、权重、PSU、Strata"
    ),
    list(
      file = "BMX_L.xpt",
      title = "身体测量",
      role = "BMI 暴露变量 BMXBMI"
    ),
    list(
      file = "BPXO_L.xpt",
      title = "血压检查",
      role = "收缩压与舒张压测量"
    ),
    list(
      file = "BPQ_L.xpt",
      title = "血压问卷",
      role = "高血压诊断与用药信息"
    )
  )

  home_study_column(
    number = "01",
    kicker = "示例数据1",
    title = "BMI与高血压",
    description = "研究成人 BMI 水平与高血压患病情况的关系。四个文件均为 NHANES 2021–2023 官方原始 XPT。",
    tags = c("2021–2023", "暴露：BMI", "结局：高血压"),
    content = home_file_group("2021–2023", files),
    footer = p(
      class = "home-study-note",
      "逐个下载，不在首页合并。进入数据预处理后再按 SEQN 合并。"
    )
  )
}

home_multicycle_diabetes_column <- function() {
  prepandemic_files <- list(
    list(
      file = "P_DEMO.xpt",
      title = "人口学与抽样设计",
      role = "年龄、性别与调查权重"
    ),
    list(
      file = "P_BMX.xpt",
      title = "身体测量",
      role = "BMI 暴露变量 BMXBMI"
    ),
    list(
      file = "P_GHB.xpt",
      title = "糖化血红蛋白",
      role = "HbA1c 客观指标 LBXGH"
    ),
    list(
      file = "P_DIQ.xpt",
      title = "糖尿病问卷",
      role = "自报诊断与治疗信息"
    )
  )
  recent_files <- list(
    list(
      file = "DEMO_L.xpt",
      title = "人口学与抽样设计",
      role = "年龄、性别与调查权重"
    ),
    list(
      file = "BMX_L.xpt",
      title = "身体测量",
      role = "BMI 暴露变量 BMXBMI"
    ),
    list(
      file = "GHB_L.xpt",
      title = "糖化血红蛋白",
      role = "HbA1c 客观指标 LBXGH"
    ),
    list(
      file = "DIQ_L.xpt",
      title = "糖尿病问卷",
      role = "自报诊断与治疗信息"
    )
  )

  home_study_column(
    number = "02",
    kicker = "示例数据2",
    title = "多周期BMI和糖尿病变化",
    description = "比较 2017–March 2020 与 2021–2023 两阶段中，BMI 与糖尿病及 HbA1c 的关联是否发生变化。",
    tags = c("2017–2023", "暴露：BMI", "结局：糖尿病 / HbA1c"),
    content = tagList(
      home_file_group("2017–March 2020", prepandemic_files),
      home_file_group("2021–2023", recent_files)
    ),
    footer = p(
      class = "home-study-note",
      "先在各阶段内部按 SEQN 合并，再纵向追加周期；权重需按 CDC 多周期规则处理。"
    )
  )
}

home_research_flow_column <- function() {
  nhanes_official_btn <- tags$a(
    href = "https://wwwn.cdc.gov/nchs/nhanes/",
    target = "_blank",
    rel = "noopener noreferrer",
    class = "btn calc-btn home-next-button nhanes-official-link",
    "打开 NHANES 官网"
  )

  flow <- div(
    class = "home-flow",
    home_flow_step(
      "1",
      "明确研究问题",
      "写清人群、暴露、结局、协变量和调查周期。"
    ),
    home_flow_step(
      "2",
      "核对变量与文件",
      "在 NHANES Doc 中确认变量名、编码、单位与适用人群。"
    ),
    home_flow_step(
      "3",
      "逐个下载 XPT",
      "下载 DEMO、暴露、结局及必要协变量文件，不预先合并。"
    ),
    home_flow_step(
      "4",
      "上传并预处理",
      "同周期按 SEQN 横向合并，跨周期统一变量后纵向追加。"
    ),
    home_flow_step(
      "5",
      "结果",
      "检查缺失、样本筛选和权重，再生成 Table 1、模型结果和结果讨论。"
    )
  )

  home_study_column(
    number = "03",
    kicker = "自定义选题",
    title = "自定义选题",
    description = "先明确要研究什么，再决定下载哪些文件。首页只负责取数，合并和清洗统一放到下一步。",
    tags = c("问题", "下载", "合并", "清洗", "分析"),
    content = div(
      div(class = "home-flow-cta", nhanes_official_btn),
      flow
    ),
    footer = actionButton(
      "go_preprocess",
      "进入数据预处理",
      class = "btn calc-btn home-next-button"
    ),
    class = "home-flow-column"
  )
}

nhanes_doc_url_from_file <- function(file_name) {
  code <- toupper(tools::file_path_sans_ext(basename(file_name %||% "")))
  suffix <- if (grepl("^P_", code)) "P" else sub("^.*_([A-L])$", "\\1", code)
  folder <- switch(
    suffix,
    P = "2017",
    L = "2021",
    K = "2019",
    J = "2017",
    I = "2015",
    H = "2013",
    G = "2011",
    F = "2009",
    E = "2007",
    D = "2005",
    C = "2003",
    B = "2001",
    A = "1999",
    ""
  )
  if (!nzchar(folder) || !grepl("^[A-Z0-9_]+$", code)) return("")
  paste0(
    "https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/",
    folder,
    "/DataFiles/",
    code,
    ".htm"
  )
}

beginner_file_cards <- function(files) {
  if (is.null(files) || length(files) == 0) {
    return(empty_state("等待上传", "一次选择本次研究需要的全部 XPT、CSV 或 TXT 文件。"))
  }
  div(
    class = "preprocess-file-list",
    lapply(names(files), function(name) {
      data <- files[[name]]
      source_name <- attr(data, "source_name") %||% name
      div(
        class = "preprocess-file-item",
        div(
          strong(source_name),
          span(paste(detect_module_name(source_name, names(data)), "·", detect_nhanes_cycle(source_name)))
        ),
        tags$small(paste0(format(nrow(data), big.mark = ","), " 行"))
      )
    })
  )
}

official_doc_cards <- function(files) {
  if (is.null(files) || length(files) == 0) {
    return(div(class = "preprocess-doc-empty", "上传后，这里会列出对应的官方 Doc。"))
  }
  links <- lapply(names(files), function(name) {
    source_name <- attr(files[[name]], "source_name") %||% name
    url <- nhanes_doc_url_from_file(source_name)
    if (!nzchar(url)) return(NULL)
    tags$a(
      class = "preprocess-doc-link",
      href = url,
      target = "_blank",
      rel = "noopener",
      div(
        strong(detect_module_name(source_name, names(files[[name]]))),
        span("核对变量定义、编码与缺失值")
      ),
      tags$small("打开 Doc")
    )
  })
  links <- Filter(Negate(is.null), links)
  if (length(links) == 0) {
    return(tags$a(
      class = "preprocess-doc-link",
      href = "https://wwwn.cdc.gov/nchs/nhanes/search/default.aspx",
      target = "_blank",
      rel = "noopener",
      div(strong("NHANES 变量搜索"), span("按变量名查找官方说明")),
      tags$small("打开官网")
    ))
  }
  div(class = "preprocess-doc-list", links)
}

path_card <- function(step, title, text) {
  div(class = "path-card", div(class = "path-step", step), div(class = "path-title", title), div(class = "path-text", text))
}

hero_action <- function(id, title, sub = NULL, cls = "primary") {
  actionButton(
    id,
    label = tagList(span(class = "hero-action-title", title), if (!is.null(sub)) span(class = "hero-action-sub", sub)),
    class = paste("hero-action", cls)
  )
}

visual_flow <- function(items) {
  children <- list()
  for (i in seq_along(items)) {
    item <- items[[i]]
    children <- c(children, list(
      div(
        class = "flow-node",
        div(class = "flow-circle", item$num),
        div(class = "flow-title", item$title),
        div(class = "flow-sub", item$sub)
      )
    ))
    if (i < length(items)) children <- c(children, list(div(class = "flow-arrow", "→")))
  }
  do.call(div, c(list(class = "visual-flow"), children))
}

action_card <- function(title, text, badge = NULL, tone = "mint") {
  div(
    class = paste("action-card-lite", tone),
    if (!is.null(badge)) div(class = "action-badge", badge),
    h4(title),
    p(text)
  )
}

empty_state <- function(title, text) {
  div(
    class = "empty-state",
    div(class = "empty-ring"),
    h4(title),
    p(text)
  )
}

clean_report_lines <- function(result) {
  clean <- result$clean
  flow <- result$flow
  missing_rate <- clean$missing_n / max(clean$adult_n, 1)
  qc_level <- if (clean$analysis_n >= 300 && missing_rate <= 0.25) {
    "良好：可进入完整教学分析。"
  } else if (clean$analysis_n >= 120 && missing_rate <= 0.40) {
    "可用：建议在报告中说明缺失与样本限制。"
  } else {
    "需谨慎：建议重新检查变量映射、缺失编码和纳入标准。"
  }
  c(
    "Nhanes数据库全流程 - 清洗报告",
    paste0("生成时间: ", format(Sys.time(), "%Y-%m-%d %H:%M")),
    "",
    "一、质控摘要",
    paste0("- 质量评级: ", qc_level),
    paste0("- 原始样本: ", fmt_int(clean$raw_n)),
    paste0("- 成人样本: ", fmt_int(clean$adult_n)),
    paste0("- 最终分析集: ", fmt_int(clean$analysis_n)),
    paste0("- 关键缺失排除: ", fmt_int(clean$missing_n), "（", fmt_pct(missing_rate), "）"),
    "",
    "二、变量定义",
    paste0("- 暴露: ", clean$exposure_label),
    paste0("- 结局: ", clean$outcome_label),
    paste0("- 最低年龄: ", clean$min_age),
    paste0("- 报告单位: ", clean$exposure_unit),
    "",
    "三、质量判断",
    if (clean$analysis_n >= 200) "- 样本量: 足以跑通教学分析。" else "- 样本量: 偏小，模型和亚组结果需要谨慎解释。",
    if (missing_rate <= 0.35) "- 缺失: 当前缺失比例可接受。" else "- 缺失: 偏高，建议核对 7/9/77/99 等特殊编码和变量选择。",
    "- 权重: 已识别权重变量；正式论文需用 survey 设计对象复核权重、PSU 和 strata。",
    "",
    "四、流程表",
    paste0(flow$步骤, ": N=", flow$N, ifelse(nzchar(flow$排除), paste0("；", flow$排除), "")),
    "",
    "五、下一步",
    "- 下载清洗后 CSV。",
    "- 进入 STEP 03 生成 Table 1、模型、RCS、森林图和报告。"
  )
}

analysis_report_lines <- function(result) {
  clean <- result$clean
  full <- result$model$full
  main_result <- if (!is.null(full)) {
    paste0(clean$exposure_unit, "，OR=", fmt_num(full$or, 2), "（95% CI ", fmt_num(full$low, 2), "-", fmt_num(full$high, 2), "，P=", fmt_p(full$p), "）")
  } else {
    "完全校正模型未能稳定估计。"
  }
  c(
    clean_report_lines(result),
    "",
    "六、结果摘要",
    paste0("- 研究问题: ", clean$exposure_label, " 与 ", clean$outcome_label, " 的关联。"),
    paste0("- 主模型: ", main_result),
    if (isTRUE(result$rcs$ok)) paste0("- RCS: P for non-linearity = ", fmt_p(result$rcs$p_non_linear), "。") else "- RCS: 当前数据不适合稳定绘制。",
    "- 结论边界: NHANES 横断面分析只能支持“关联”，不能直接写因果。",
    "",
    "七、详细解读",
    result$interpretation,
    "",
    "八、图表导读",
    "- Figure 1: 展示从原始合并数据到最终分析集的排除路径。",
    "- 加权比例图: 展示暴露组和参照组的结局比例差异。",
    "- RCS 曲线: 判断连续暴露是否存在非线性或阈值。",
    "- 森林图: 查看亚组方向是否一致，不能替代交互检验。",
    "",
    "九、Table 1",
    capture.output(print(result$table1, row.names = FALSE)),
    "",
    "十、三模型",
    capture.output(print(result$model$table, row.names = FALSE)),
    "",
    "十一、敏感性分析",
    capture.output(print(result$sensitivity, row.names = FALSE)),
    "",
    "十二、因果推断教学模块",
    capture.output(print(result$causal, row.names = FALSE)),
    "",
    "十三、BKMR 混合暴露预检",
    capture.output(print(result$bkmr, row.names = FALSE)),
    "",
    "十四、可直接改写进论文的 Results 句式",
    result$paper$results
  )
}

auto_pick <- function(cols, candidates) {
  guess_column(cols, candidates)
}

has_any_col <- function(cols, candidates) {
  nzchar(auto_pick(cols, candidates))
}

auto_mapping_for <- function(data, exposure_type = NULL, outcome_type = NULL) {
  cols <- names(data)
  uses_mec <- has_any_col(cols, c("BMXBMI", "LBXSUA", "LBXGH", "LBXGLU", "BPXOSY1", "BPXSY1", "BPXODI1", "BPXDI1"))
  weight_candidates <- if (uses_mec) {
    c("WTMEC2YR", "WTMECPRP", "WTINT2YR", "WTSAF2YR", "weight")
  } else {
    c("WTINT2YR", "WTMEC2YR", "WTMECPRP", "weight")
  }
  list(
    seqn = auto_pick(cols, c("SEQN", "seqn", "id")),
    age = auto_pick(cols, c("RIDAGEYR", "RIDAGEEX", "age")),
    sex = auto_pick(cols, c("RIAGENDR", "sex", "gender")),
    race = auto_pick(cols, c("RIDRETH3", "RIDRETH1", "race", "race_ethnicity")),
    pir = auto_pick(cols, c("INDFMPIR", "pir")),
    weight = auto_pick(cols, weight_candidates),
    psu = auto_pick(cols, c("SDMVPSU", "psu")),
    strata = auto_pick(cols, c("SDMVSTRA", "strata")),
    uric_acid = auto_pick(cols, c("LBXSUA", "uric_acid", "ua")),
    bmi = auto_pick(cols, c("BMXBMI", "bmi")),
    sbp1 = auto_pick(cols, c("BPXOSY1", "BPXSY1", "BPXOSY", "BPXSY", "sbp1", "sbp")),
    sbp2 = auto_pick(cols, c("BPXOSY2", "BPXSY2", "sbp2")),
    sbp3 = auto_pick(cols, c("BPXOSY3", "BPXSY3", "sbp3")),
    dbp1 = auto_pick(cols, c("BPXODI1", "BPXDI1", "BPXODI", "BPXDI", "dbp1", "dbp")),
    dbp2 = auto_pick(cols, c("BPXODI2", "BPXDI2", "dbp2")),
    dbp3 = auto_pick(cols, c("BPXODI3", "BPXDI3", "dbp3")),
    self_hbp = auto_pick(cols, c("BPQ020", "BPQ030", "BPQ020A", "self_hbp", "hypertension_self")),
    hbp_med = auto_pick(cols, c("BPQ150", "BPQ040A", "BPQ050A", "BPQ040", "BPQ050", "hbp_med", "hypertension_med")),
    hba1c = auto_pick(cols, c("LBXGH", "hba1c")),
    glucose = auto_pick(cols, c("LBXGLU", "glucose")),
    diabetes_self = auto_pick(cols, c("DIQ010", "diabetes_self")),
    smoker = auto_pick(cols, c("SMQ020", "SMQ040", "SMQ050Q", "smoker", "smoking")),
    active = auto_pick(cols, c("PAQ605", "PAQ650", "PAQ620", "active", "physical_activity"))
  )
}

available_analysis_types <- function(data) {
  mapping <- auto_mapping_for(data)
  exposures <- c(
    uric_acid = nzchar(mapping$uric_acid),
    bmi = nzchar(mapping$bmi),
    hba1c = nzchar(mapping$hba1c),
    obesity = nzchar(mapping$bmi),
    smoking = nzchar(mapping$smoker),
    inactivity = nzchar(mapping$active)
  )
  outcomes <- c(
    hypertension_140 = nzchar(mapping$self_hbp) || nzchar(mapping$hbp_med) || nzchar(mapping$sbp1) || nzchar(mapping$dbp1),
    hypertension_130 = nzchar(mapping$self_hbp) || nzchar(mapping$hbp_med) || nzchar(mapping$sbp1) || nzchar(mapping$dbp1),
    diabetes = nzchar(mapping$diabetes_self) || nzchar(mapping$hba1c) || nzchar(mapping$glucose),
    dysglycemia = nzchar(mapping$diabetes_self) || nzchar(mapping$hba1c) || nzchar(mapping$glucose)
  )
  list(exposures = exposures, outcomes = outcomes, mapping = mapping)
}

choose_analysis_type <- function(data, exposure_type, outcome_type) {
  available <- available_analysis_types(data)
  pick_available <- function(requested, fallback, available_vec) {
    requested <- requested %||% ""
    priority <- unique(c(requested, fallback))
    priority <- priority[nzchar(priority)]
    ok <- vapply(priority, function(item) {
      item %in% names(available_vec) && isTRUE(available_vec[[item]])
    }, logical(1))
    matched <- priority[ok]
    if (length(matched) > 0) matched[[1]] else requested
  }
  exposure <- pick_available(
    exposure_type,
    c("bmi", "smoking", "uric_acid", "hba1c", "obesity", "inactivity"),
    available$exposures
  )
  outcome <- pick_available(
    outcome_type,
    c("hypertension_140", "diabetes", "dysglycemia", "hypertension_130"),
    available$outcomes
  )
  list(
    exposure = exposure %||% exposure_type,
    outcome = outcome %||% outcome_type,
    mapping = available$mapping,
    available = available
  )
}

known_variable_meta <- function() {
  data.frame(
    variable = c("SEQN", "RIDAGEYR", "RIAGENDR", "RIDRETH3", "INDFMPIR", "WTINT2YR", "WTMEC2YR", "WTMECPRP", "SDMVPSU", "SDMVSTRA", "LBXSUA", "BMXBMI", "LBXGH", "LBXGLU", "BPQ020", "BPQ150", "BPQ050A", "BPQ040A", "DIQ010", "SMQ020", "PAQ605", "PAQ650", "BPXOSY1", "BPXOSY2", "BPXOSY3", "BPXODI1", "BPXODI2", "BPXODI3"),
    label = c("受试者 ID", "年龄", "性别", "种族/族裔", "收入贫困比", "访谈权重", "体检权重", "特殊体检权重", "PSU", "分层", "血清尿酸", "BMI", "糖化血红蛋白", "空腹血糖", "自报高血压", "高血压服药", "高血压服药", "高血压服药", "自报糖尿病", "曾吸烟", "高强度体力活动", "中等强度体力活动", "收缩压 1", "收缩压 2", "收缩压 3", "舒张压 1", "舒张压 2", "舒张压 3"),
    module = c("DEMO", "DEMO", "DEMO", "DEMO", "DEMO", "DEMO", "DEMO", "DEMO", "DEMO", "DEMO", "BIOPRO", "BMX", "GHB", "GLU", "BPQ", "BPQ", "BPQ", "BPQ", "DIQ", "SMQ", "PAQ", "PAQ", "BPXO", "BPXO", "BPXO", "BPXO", "BPXO", "BPXO"),
    role = c("ID", "核心", "核心", "协变量", "协变量", "权重", "权重", "权重", "抽样", "抽样", "暴露", "暴露/协变量", "暴露/结局", "暴露/结局", "结局", "结局", "结局", "结局", "结局/协变量", "暴露/协变量", "协变量", "协变量", "结局", "结局", "结局", "结局", "结局", "结局"),
    stringsAsFactors = FALSE
  )
}

variable_label <- function(col) {
  meta <- known_variable_meta()
  hit <- meta[match(col, meta$variable), , drop = FALSE]
  if (nrow(hit) == 1 && !is.na(hit$label[[1]])) paste0(col, "（", hit$label[[1]], "）") else col
}

variable_labels_for <- function(cols) {
  stats::setNames(as.list(vapply(cols, variable_label, character(1))), cols)
}

variable_choice_vector <- function(data, empty = TRUE, columns = names(data)) {
  cols <- intersect(columns, names(data))
  labels <- vapply(cols, function(col) {
    x <- data[[col]]
    miss <- if (length(x) == 0) 1 else mean(is.na(x))
    numeric_n <- tryCatch(sum(is.finite(safe_numeric(x)), na.rm = TRUE), error = function(e) 0)
    type <- if (is.numeric(x) || numeric_n >= max(5, length(x) * 0.5)) "数值" else "分类"
    paste0(variable_label(col), "｜", type, "｜缺失 ", fmt_pct(miss, 0))
  }, character(1))
  out <- stats::setNames(cols, labels)
  if (isTRUE(empty)) c("未选择" = "", out) else out
}

outcome_choice_vector <- function(data) {
  available <- available_analysis_types(data)
  composite <- character(0)
  if (isTRUE(available$outcomes[["hypertension_140"]])) composite <- c(composite, "复合高血压：BPQ/BPXO" = "__hypertension_140")
  if (isTRUE(available$outcomes[["hypertension_130"]])) composite <- c(composite, "复合高血压风险：130/80" = "__hypertension_130")
  if (isTRUE(available$outcomes[["diabetes"]])) composite <- c(composite, "复合糖尿病：DIQ/GHB/GLU" = "__diabetes")
  if (isTRUE(available$outcomes[["dysglycemia"]])) composite <- c(composite, "复合糖代谢异常：HbA1c/血糖" = "__dysglycemia")
  c(composite, variable_choice_vector(data, empty = FALSE, columns = analysis_candidate_columns(data)))
}

analysis_candidate_columns <- function(data) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) return(character(0))
  technical <- grepl("^(SEQN|SDMV|WT[A-Z0-9_]*|\\.cycle|\\.merge_strategy)$", names(data), ignore.case = TRUE)
  usable <- vapply(data, function(x) {
    if (is.list(x) && !is.data.frame(x)) return(FALSE)
    raw <- as.character(x)
    raw <- raw[!is.na(raw) & nzchar(trimws(raw))]
    length(raw) >= 2 && length(unique(raw)) >= 2
  }, logical(1))
  names(data)[usable & !technical]
}

generic_role_defaults <- function(data, exposure = "", outcome = "") {
  first_or_empty <- function(x) if (length(x) > 0) x[[1]] else ""
  candidates <- analysis_candidate_columns(data)
  if (!nzchar(exposure) || !exposure %in% candidates) {
    numeric_candidates <- candidates[vapply(data[candidates], function(x) {
      sum(is.finite(safe_numeric(x)), na.rm = TRUE) >= max(5, nrow(data) * 0.25)
    }, logical(1))]
    exposure <- first_or_empty(if (length(numeric_candidates) > 0) numeric_candidates else candidates)
  }
  outcome_candidates <- setdiff(candidates, exposure)
  if (!nzchar(outcome) || (!grepl("^__", outcome) && !outcome %in% outcome_candidates)) {
    binary_candidates <- outcome_candidates[vapply(data[outcome_candidates], is_binary_like, logical(1))]
    outcome <- first_or_empty(if (length(binary_candidates) > 0) binary_candidates else outcome_candidates)
  }
  list(exposure = exposure, outcome = outcome, candidates = candidates)
}

analysis_readiness <- function(data, roles = NULL) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) {
    return(list(ok = FALSE, message = "没有可用于分析的数据行。"))
  }
  defaults <- roles %||% role_defaults_for(data)
  exposure <- defaults$exposure %||% ""
  outcome <- defaults$outcome %||% ""
  if (!nzchar(exposure) || !exposure %in% names(data)) {
    return(list(ok = FALSE, message = "当前文件中没有可用的研究因素，请上传包含研究变量的模块。"))
  }
  if (!nzchar(outcome)) {
    return(list(ok = FALSE, message = "当前文件中没有可用的研究结局，请上传结局模块或选择其他变量。"))
  }
  if (!grepl("^__", outcome) && !outcome %in% names(data)) {
    return(list(ok = FALSE, message = "所选结局不在当前数据中，请重新选择。"))
  }
  if (identical(exposure, outcome)) {
    return(list(ok = FALSE, message = "研究因素和研究结局不能是同一个变量。"))
  }
  list(ok = TRUE, message = "变量已就绪，可以开始分析。")
}

detect_module_name <- function(file_name, cols) {
  lower <- tolower(file_name %||% "")
  has <- function(keys) any(keys %in% cols)
  if (grepl("demo|demographics", lower) || has(c("RIDAGEYR", "RIAGENDR", "WTINT2YR", "SDMVPSU"))) return("DEMO 人口学")
  if (grepl("bpx|bpxo|blood", lower) || has(c("BPXOSY1", "BPXSY1", "BPXODI1", "BPXDI1"))) return("BPXO 血压体检")
  if (grepl("bpq", lower) || has(c("BPQ020", "BPQ150", "BPQ050A", "BPQ040A"))) return("BPQ 高血压问卷")
  if (grepl("smq|smoking", lower) || has(c("SMQ020", "SMQ040"))) return("SMQ 吸烟问卷")
  if (grepl("diq|diabetes", lower) || has(c("DIQ010"))) return("DIQ 糖尿病问卷")
  if (grepl("bmx|body", lower) || has(c("BMXBMI"))) return("BMX 体测")
  if (grepl("biopro|chem|lab", lower) || has(c("LBXSUA"))) return("BIOPRO 生化")
  if (grepl("ghb|glyco", lower) || has(c("LBXGH"))) return("GHB 糖化血红蛋白")
  if (grepl("glu|glucose", lower) || has(c("LBXGLU"))) return("GLU 血糖")
  if (grepl("paq|activity", lower) || has(c("PAQ605", "PAQ650"))) return("PAQ 体力活动")
  "未识别模块"
}

file_inventory_table <- function(files, merged_data = NULL) {
  if (!is.null(files) && length(files) > 0) {
    rows <- lapply(names(files), function(name) {
      df <- files[[name]]
      cols <- names(df)
      known <- intersect(cols, known_variable_meta()$variable)
      data.frame(
        文件 = name,
        周期 = detect_nhanes_cycle(name),
        识别类型 = detect_module_name(name, cols),
        行数 = nrow(df),
        列数 = ncol(df),
        关键变量 = if (length(known) > 0) paste(head(known, 8), collapse = ", ") else paste(head(cols, 6), collapse = ", "),
        stringsAsFactors = FALSE
      )
    })
    out <- do.call(rbind, rows)
    cycles <- unique(out$周期)
    out$合并策略 <- if (length(cycles) > 1 && !"未识别周期" %in% cycles) "跨周期纵向" else "同周期横向"
    return(out)
  }
  if (!is.null(merged_data)) {
    cols <- names(merged_data)
    strategy <- if (".merge_strategy" %in% cols) unique(merged_data$.merge_strategy)[[1]] else "已合并"
    cycle <- if (".cycle" %in% cols) paste(unique(merged_data$.cycle), collapse = "、") else "未识别周期"
    return(data.frame(文件 = "合并数据", 周期 = cycle, 识别类型 = strategy, 行数 = nrow(merged_data), 列数 = ncol(merged_data), 关键变量 = paste(head(intersect(cols, known_variable_meta()$variable), 10), collapse = ", "), 合并策略 = strategy, stringsAsFactors = FALSE))
  }
  data.frame(文件 = character(0), 周期 = character(0), 识别类型 = character(0), 行数 = integer(0), 列数 = integer(0), 关键变量 = character(0), 合并策略 = character(0))
}

role_defaults_for <- function(data, requested_exposure = NULL, requested_outcome = NULL) {
  requested_exposure <- requested_exposure %||% "bmi"
  requested_outcome <- requested_outcome %||% "hypertension_140"
  choice <- choose_analysis_type(data, requested_exposure, requested_outcome)
  m <- choice$mapping
  exposure_col <- switch(choice$exposure,
    uric_acid = m$uric_acid,
    bmi = m$bmi,
    hba1c = m$hba1c,
    obesity = m$bmi,
    smoking = m$smoker,
    inactivity = m$active,
    m$bmi %||% m$uric_acid %||% m$smoker
  )
  outcome_available <- choice$outcome %in% names(choice$available$outcomes) &&
    isTRUE(choice$available$outcomes[[choice$outcome]])
  outcome_col <- if (outcome_available) {
    switch(choice$outcome,
      hypertension_140 = "__hypertension_140",
      hypertension_130 = "__hypertension_130",
      diabetes = "__diabetes",
      dysglycemia = "__dysglycemia",
      ""
    )
  } else {
    ""
  }
  generic <- generic_role_defaults(data, exposure_col %||% "", outcome_col)
  exposure_col <- generic$exposure
  outcome_col <- generic$outcome
  covars <- unique(c(m$age, m$sex, m$race, m$pir, m$bmi, m$smoker, m$diabetes_self, m$active))
  covars <- covars[nzchar(covars) & covars != exposure_col]
  list(
    seqn = m$seqn, age = m$age, sex = m$sex, race = m$race, pir = m$pir,
    weight = m$weight, psu = m$psu, strata = m$strata,
    exposure = exposure_col %||% "", outcome = outcome_col, covars = covars,
    exposure_mode = if (choice$exposure %in% c("smoking", "obesity", "inactivity")) "binary" else "auto",
    outcome_mode = "auto",
    mapping = m,
    exposure_type = choice$exposure
  )
}

guide_card <- function(num, title, text, chip = NULL, tone = "") {
  div(
    class = paste("guide-card", tone),
    div(class = "guide-num", num),
    h4(title),
    p(text),
    if (!is.null(chip)) span(class = "guide-chip", chip)
  )
}

quick_check_ui <- function() {
  div(
    class = "guide-panel",
    div(
      class = "guide-intro",
      div(h3("开题前看这 4 点"), p("有一项说不清，先回到 Doc 或换变量。")),
      div(class = "guide-mini", "人群 + 暴露 + 结局")
    ),
    div(
      class = "guide-grid four",
      guide_card("01", "题目成型", "一句话能说明研究对象和核心变量。", "PECO"),
      guide_card("02", "Doc 能查到", "变量名、单位、编码和缺失都有出处。", "Codebook"),
      guide_card("03", "周期对得上", "暴露、结局、协变量来自同一或可比周期。", "Cycle"),
      guide_card("04", "权重讲得通", "访谈看 WTINT；体检/实验室看 WTMEC。", "Weight")
    ),
    div(
      class = "guide-chip-row",
      span("推荐：患病率 / 关联 / 趋势"),
      span("谨慎：因果 / 中介"),
      span("留痕：Doc + 清洗日志")
    )
  )
}

fit_scope_ui <- function() {
  div(
    class = "guide-grid fit-grid",
    guide_card("OK", "很适合", "患病率、横断面关联、营养代谢和环境暴露。", "主线", "good"),
    guide_card("△", "可做但要审", "趋势、亚组、预测、死亡链接；先核周期和权重。", "复核", "caution"),
    guide_card("?", "只作探索", "中介、因果、罕见终点；结论要收住。", "探索", "soft"),
    guide_card("NO", "不建议", "药物疗效、手术比较、病程细节。换队列或病历库。", "换库", "danger")
  )
}

module_compass_ui <- function() {
  modules <- list(
    list(code = "DEMO", title = "底座", text = "年龄、性别、种族、权重、PSU、Strata"),
    list(code = "BMX / BPXO", title = "体检", text = "BMI、血压、腰围、人体测量"),
    list(code = "LAB", title = "实验室", text = "HbA1c、尿酸、血脂、肾功能"),
    list(code = "BPQ / SMQ / DIQ", title = "问卷", text = "疾病史、用药、吸烟、糖尿病"),
    list(code = "DR1 / DR2", title = "膳食", text = "24h 回顾、营养素、能量摄入")
  )
  div(
    class = "module-compass",
    lapply(modules, function(x) {
      div(
        class = "module-compass-card",
        div(class = "module-code", x$code),
        div(class = "module-copy", h4(x$title), p(x$text)),
        div(class = "module-key", "SEQN")
      )
    })
  )
}

cycle_design_ui <- function() {
  div(
    class = "cycle-design",
    div(
      class = "cycle-stack",
      div(class = "cycle-pill latest", strong("2021-2023"), span("本路线周期：DEMO_L / BMX_L / BPXO_L / BPQ_L")),
      div(class = "cycle-pill", strong("1999-2018"), span("常规两年周期；适合单周期或多周期合并")),
      div(class = "cycle-pill warn", strong("2017-March 2020"), span("特殊 3.2 年周期；注意 P_ 文件和权重")),
      div(class = "cycle-pill", strong("多周期"), span("变量定义一致后，再折算权重"))
    ),
    div(
      class = "design-kit",
      div(class = "design-chip", strong("SEQN"), span("合并键")),
      div(class = "design-chip", strong("WTMEC2YR"), span("体检权重")),
      div(class = "design-chip", strong("SDMVSTRA"), span("分层")),
      div(class = "design-chip", strong("SDMVPSU"), span("PSU"))
    )
  )
}

mistake_topic_ui <- function() {
  mistakes <- list(
    list(k = "普通回归", v = "标准误会偏小", fix = "正式稿使用 survey 设计；教学稿写明近似。"),
    list(k = "权重相加", v = "多周期不能硬拼", fix = "按 CDC 指南折算合并权重。"),
    list(k = "只看 XPT", v = "编码和跳题会漏", fix = "先读 Doc，再进入清洗。"),
    list(k = "写成因果", v = "横断面难定先后", fix = "写关联、患病率或趋势。")
  )
  topics <- list(
    list(k = "慢病负担", v = "肥胖、糖尿病、高血压、肾功能。", tag = "稳"),
    list(k = "暴露关联", v = "BMI、吸烟、活动、炎症指标。", tag = "主"),
    list(k = "趋势变化", v = "多个周期看疾病或实验室指标。", tag = "扩"),
    list(k = "亚组差异", v = "年龄、性别、种族、合并症。", tag = "亮")
  )
  div(
    class = "mistake-topic",
    div(
      class = "mistake-band",
      div(class = "band-title", "四个高频坑"),
      div(class = "mistake-grid",
        lapply(mistakes, function(x) {
          div(class = "mistake-card",
            span(class = "mistake-key", x$k),
            h4(x$v),
            p(x$fix)
          )
        })
      )
    ),
    div(
      class = "topic-band",
      div(class = "band-title", "更容易跑通的题"),
      div(class = "topic-grid",
        lapply(topics, function(x) {
          div(class = "topic-card",
            div(class = "topic-head", h4(x$k), span(x$tag)),
            p(x$v)
          )
        })
      )
    )
  )
}

home_runway_ui <- function() {
  div(class = "home-runway", style = "display:none;")
}

template_card <- function(title, tag, body) {
  div(
    class = "template-card",
    div(class = "template-card-head", h4(title), span(class = "template-tag", tag)),
    div(class = "template-card-body", body)
  )
}

style_block <- tags$style(HTML("
  body {
    background:
      linear-gradient(135deg, rgba(222, 242, 237, 0.72) 0%, rgba(255,255,255,0) 36%),
      linear-gradient(225deg, rgba(255, 236, 222, 0.62) 0%, rgba(255,255,255,0) 34%),
      linear-gradient(180deg, #fbfcfb 0%, #f5f8f7 54%, #f8fbfa 100%);
    font-family: 'Noto Sans SC', 'Microsoft YaHei', Arial, sans-serif;
    color: #24343b;
  }
  @keyframes riseIn { from { opacity:0; transform: translateY(8px); } to { opacity:1; transform: translateY(0); } }
  .app-shell { max-width: 1380px; margin: 22px auto; padding: 0 10px 34px; }
  .hero {
    background: linear-gradient(135deg, rgba(255,255,255,0.78) 0%, rgba(238,247,244,0.78) 48%, rgba(255,248,242,0.74) 100%);
    backdrop-filter: blur(18px); -webkit-backdrop-filter: blur(18px);
    border: 1px solid rgba(220,235,230,0.78); border-radius: 14px; padding: 28px 30px; margin-bottom: 14px;
    box-shadow: 0 24px 60px rgba(91, 119, 110, 0.12);
    display: flex; justify-content: space-between; gap: 18px; align-items: center; flex-wrap: wrap;
    animation: riseIn .45s ease both;
  }
  .hero-kicker { display:inline-flex; align-items:center; gap:8px; color:#5f8077; font-size:12px; font-weight:820; letter-spacing:.04em; text-transform:uppercase; margin-bottom:8px; }
  .hero-title { font-size: 30px; font-weight: 820; color: #263a40; margin-bottom: 8px; letter-spacing: 0; }
  .hero-subtitle { max-width: 820px; font-size: 15px; color: #607177; line-height: 1.8; }
  .hero-actions { display:flex; gap:10px; flex-wrap:wrap; margin-top:16px; }
  .hero-action {
    min-width:154px; min-height:48px; border-radius:10px; border:1px solid rgba(211,228,222,.9);
    box-shadow:0 12px 26px rgba(98,126,118,.10); padding:9px 14px; text-align:left;
    transition: transform .18s ease, box-shadow .18s ease, border-color .18s ease;
  }
  .hero-action:hover { transform: translateY(-2px); box-shadow:0 18px 34px rgba(98,126,118,.16); border-color:#c1d8d0; }
  .hero-action.primary { background:linear-gradient(135deg,#dff1ea,#e8eefb 60%,#fff1e7); color:#274249; }
  .hero-action.secondary { background:rgba(255,255,255,.82); color:#33474d; }
  .hero-action-title { display:block; font-weight:820; font-size:13px; line-height:1.25; }
  .hero-action-sub { display:block; font-size:11px; color:#6f8086; margin-top:3px; line-height:1.25; }
  .hero-stats { display: grid; grid-template-columns: repeat(4, minmax(90px, 1fr)); gap: 10px; min-width: 380px; }
  .hero-stat { background: rgba(255,255,255,0.62); backdrop-filter: blur(14px); border: 1px solid rgba(230,239,236,0.86); border-radius: 10px; padding: 12px; text-align: center; transition: transform .18s ease, box-shadow .18s ease; }
  .hero-stat:hover { transform: translateY(-2px); box-shadow:0 12px 24px rgba(98,126,118,.12); }
  .hero-stat .num { font-size: 23px; font-weight: 820; color: #ea580c; }
  .hero-stat .label { font-size: 12px; color: #687a80; margin-top: 4px; }
  .difficulty {
    background: rgba(255,248,240,.72); backdrop-filter: blur(14px); border: 1px solid rgba(253,228,199,.8); border-radius: 10px; color: #7c2d12;
    padding: 12px 16px; margin-bottom: 14px; line-height: 1.75; font-size: 13px;
  }
  .home-runway {
    display:grid; grid-template-columns:minmax(260px,.72fr) minmax(0,1.6fr); gap:18px; align-items:stretch;
    padding:18px; margin: 4px 0 18px; border-radius:16px;
    background:linear-gradient(135deg,rgba(255,255,255,.88),rgba(240,249,246,.78) 58%,rgba(255,247,240,.72));
    border:1px solid rgba(220,235,230,.92); box-shadow:0 18px 42px rgba(92,125,116,.10);
  }
  .runway-copy { display:flex; flex-direction:column; justify-content:center; }
  .runway-copy h3 { margin:0 0 7px; font-size:22px; color:#102a33; font-weight:880; letter-spacing:0; }
  .runway-copy p { margin:0; color:#607177; font-size:15px; line-height:1.7; }
  .runway-steps { display:grid; grid-template-columns:repeat(9,auto); align-items:center; justify-content:space-between; gap:8px; }
  .runway-step {
    min-width:118px; min-height:88px; padding:12px; border-radius:14px; background:rgba(255,255,255,.86);
    border:1px solid #dfecea; box-shadow:0 12px 26px rgba(92,125,116,.08);
    display:grid; grid-template-columns:auto 1fr; gap:10px; align-items:center;
    transition:transform .18s ease, box-shadow .18s ease;
  }
  .runway-step:hover { transform:translateY(-2px); box-shadow:0 18px 34px rgba(92,125,116,.13); }
  .runway-num { width:34px; height:34px; border-radius:999px; display:flex; align-items:center; justify-content:center; background:#eef7f3; color:#ea580c; font-weight:900; font-size:13px; }
  .runway-step strong { display:block; color:#102a33; font-size:16px; font-weight:880; margin-bottom:3px; }
  .runway-step small { display:block; color:#65767c; font-size:12px; line-height:1.35; }
  .runway-arrow { color:#ea580c; font-size:28px; font-weight:900; }
  .learning-rail {
    background: rgba(255,255,255,0.70); backdrop-filter: blur(16px); border:1px solid rgba(230,239,236,.86); border-radius:10px;
    padding: 13px; margin-bottom:16px; display:grid; grid-template-columns: repeat(5,minmax(0,1fr));
    gap:10px; box-shadow:0 10px 26px rgba(119,145,137,0.06);
  }
  .path-card { background:rgba(255,255,255,.72); border:1px solid rgba(231,239,236,.92); border-radius:10px; padding:12px; min-height:108px; transition: transform .18s ease, box-shadow .18s ease; }
  .path-card:hover { transform: translateY(-2px); box-shadow:0 14px 28px rgba(98,126,118,.10); }
  .path-step { display:inline-flex; align-items:center; justify-content:center; width:34px; height:34px; border-radius:999px; background:#edf7f3; color:#5c7f76; font-weight:820; margin-bottom:8px; }
  .path-title { font-weight:820; color:#0f2533; font-size:14px; margin-bottom:5px; }
  .path-text { color:#65767c; font-size:12px; line-height:1.65; }
  .nav-pills { margin-bottom: 16px; }
  .nav-pills > li { margin-right: 8px; margin-bottom: 8px; }
  .nav-pills > li > a, .nav-pills .nav-link {
    border-radius: 10px; color: #586b71; background: rgba(255,255,255,0.72); backdrop-filter: blur(12px);
    border: 1px solid #e3ece9; font-weight: 760;
    transition: transform .18s ease, box-shadow .18s ease, background .18s ease;
  }
  .nav-pills > li > a:hover, .nav-pills .nav-link:hover {
    transform: translateY(-1px); box-shadow:0 10px 22px rgba(98,126,118,.10);
  }
  .nav-pills > li.active > a, .nav-pills > li.active > a:focus, .nav-pills > li.active > a:hover, .nav-pills .nav-link.active {
    color: #3b3f42; background: linear-gradient(135deg, #dff1ea 0%, #e8eefb 60%, #fff1e7 100%);
    border: 1px solid #d7e7e2;
  }
  .soft-card {
    background: rgba(255,255,255,0.76); backdrop-filter: blur(16px); -webkit-backdrop-filter: blur(16px);
    border: 1px solid rgba(231,239,236,0.86); border-radius: 10px;
    padding: 20px 21px; margin-bottom: 16px; box-shadow: 0 16px 38px rgba(119,145,137,0.08);
    animation: riseIn .38s ease both;
  }
  .card-input { background: linear-gradient(180deg, rgba(255,255,255,0.96), rgba(250,252,251,0.96)); }
  .card-note { background: linear-gradient(180deg, rgba(255,255,255,0.96), rgba(255,250,245,0.96)); }
  .step-head { display: flex; align-items: center; gap: 16px; padding-bottom: 17px; margin-bottom: 18px; border-bottom: 2px dashed #e2e8e6; }
  .step-badge { display:inline-flex; align-items:center; justify-content:center; min-width:90px; min-height:40px; padding: 8px 14px; background: linear-gradient(135deg,#ef5b21,#e22b2b); color:#fff; border-radius: 999px; font-weight: 820; font-size: 13px; box-shadow: 0 9px 22px rgba(234,88,12,0.18); }
  .step-title { font-size: 25px; font-weight: 820; color: #0f2533; line-height: 1.25; }
  .step-desc { color: #65767c; line-height: 1.65; margin-top: 4px; font-size:15px; }
  .section-title { font-size: 19px; font-weight: 820; color: #39484e; margin: 0 0 13px; }
  .section-title-spaced { margin-top: 18px; }
  .form-label, .control-label { font-weight: 670; color: #3c4c52; }
  .form-control, .form-select, select {
    border-radius: 8px !important; border: 1px solid #dce9e5; min-height: 42px; background: #fcfefd;
  }
  .calc-btn, .download-btn, .secondary-btn {
    width: 100%; min-height: 44px; border-radius: 10px; font-weight: 780; color: #3f535a;
    border: 1px solid #dce8e4; box-shadow: none !important; margin-bottom: 10px;
    transition: transform .18s ease, box-shadow .18s ease, background .18s ease;
  }
  .calc-btn, .download-btn { background: linear-gradient(135deg, #dff1ea 0%, #e8eefb 54%, #fff1e7 100%); }
  .secondary-btn { background: #fff; }
  .calc-btn:hover, .download-btn:hover, .secondary-btn:hover { background: linear-gradient(135deg, #d8ece5 0%, #e3ebfa 55%, #feecdf 100%); border-color: #cbded8; transform: translateY(-1px); box-shadow: 0 10px 22px rgba(98,126,118,.12) !important; }
  .cancel-btn { background:#fff8f8 !important; color:#8f1f1f !important; border-color:#f0d0cc !important; }
  .cancel-btn:hover { background:#fff1f1 !important; border-color:#efb9b3 !important; }
  .soft-badge { display:inline-block; padding: 6px 11px; border-radius:999px; font-size:12px; font-weight:720; margin: 0 6px 8px 0; }
  .badge-mint { background:#edf7f3; color:#5c7f76; } .badge-lilac{background:#f3eefc;color:#74658a;} .badge-peach{background:#fff1e7;color:#9b6b4c;} .badge-sky{background:#edf5ff;color:#58748f;}
  .module-grid, .analysis-grid, .resource-grid, .info-grid, .timeline-grid { display:grid; grid-template-columns: repeat(3, minmax(0,1fr)); gap: 14px; }
  .module-card, .analysis-card, .resource-card {
    background:rgba(255,255,255,.78); backdrop-filter: blur(14px); border:1px solid rgba(231,239,236,.9); border-radius:10px; padding:17px; min-height: 170px;
    box-shadow: 0 10px 24px rgba(120,145,137,0.06); transition: transform .18s ease, box-shadow .18s ease, border-color .18s ease;
  }
  .module-card:hover, .analysis-card:hover, .resource-card:hover { transform: translateY(-3px); box-shadow:0 18px 34px rgba(120,145,137,.12); border-color:#d5e5df; }
  .module-icon, .analysis-icon {
    width:48px; height:48px; border-radius:10px; display:flex; align-items:center; justify-content:center;
    color:white; font-weight:820; margin-bottom: 12px; font-size: 17px;
  }
  .module-card h4, .analysis-card h4 { font-size: 16px; font-weight: 780; margin: 0 0 8px; color:#0f2533; }
  .module-code { font-size: 12px; color:#ea580c; font-weight:760; margin-bottom: 7px; }
  .module-card p, .analysis-card p { font-size: 14px; color:#65767c; line-height:1.65; margin-bottom: 12px; }
  .action-grid-lite { display:grid; grid-template-columns: repeat(3,minmax(0,1fr)); gap:14px; margin: 12px 0 16px; }
  .action-card-lite { background:rgba(255,255,255,.78); border:1px solid rgba(231,239,236,.92); border-radius:12px; padding:16px; min-height:134px; transition: transform .18s ease, box-shadow .18s ease; }
  .action-card-lite:hover { transform: translateY(-2px); box-shadow:0 16px 30px rgba(98,126,118,.10); }
  .action-card-lite h4 { margin:6px 0 7px; font-size:16px; color:#0f2533; font-weight:820; }
  .action-card-lite p { margin:0; font-size:14px; color:#607177; line-height:1.65; }
  .action-badge { display:inline-flex; padding:5px 10px; border-radius:999px; font-size:12px; font-weight:820; background:#fff1e7; color:#9b4f1f; }
  .guide-panel { padding:4px 0 2px; }
  .guide-intro { display:flex; align-items:flex-end; justify-content:space-between; gap:16px; margin-bottom:14px; }
  .guide-intro h3 { margin:0 0 5px; color:#102a33; font-size:22px; font-weight:880; letter-spacing:0; }
  .guide-intro p { margin:0; color:#607177; font-size:15px; line-height:1.6; }
  .guide-mini { flex:0 0 auto; padding:9px 13px; border-radius:999px; background:#eef7f3; border:1px solid #dcece7; color:#2f6863; font-size:14px; font-weight:820; }
  .guide-grid { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:13px; }
  .guide-card {
    position:relative; overflow:hidden; min-height:150px; padding:18px; border-radius:14px;
    background:linear-gradient(145deg,rgba(255,255,255,.92),rgba(248,252,250,.88));
    border:1px solid rgba(220,235,230,.95); box-shadow:0 16px 34px rgba(92,125,116,.08);
    transition:transform .18s ease, box-shadow .18s ease, border-color .18s ease;
  }
  .guide-card:after { content:\"\"; position:absolute; right:-34px; top:-34px; width:96px; height:96px; border-radius:999px; background:rgba(239,91,33,.08); }
  .guide-card:hover { transform:translateY(-3px); box-shadow:0 22px 42px rgba(92,125,116,.13); border-color:#cfe3dc; }
  .guide-num { width:42px; height:42px; border-radius:999px; display:flex; align-items:center; justify-content:center; background:#eef7f3; color:#ea580c; font-weight:880; font-size:14px; margin-bottom:12px; }
  .guide-card h4 { margin:0 0 8px; color:#102a33; font-size:18px; line-height:1.25; font-weight:880; letter-spacing:0; }
  .guide-card p { margin:0; color:#5e7278; font-size:15px; line-height:1.62; }
  .guide-chip { display:inline-flex; margin-top:13px; padding:5px 10px; border-radius:999px; background:#fff3ea; color:#9a4b1f; font-size:12px; font-weight:840; }
  .guide-card.good { border-color:#bfe2d7; background:linear-gradient(145deg,#ffffff,#f0faf6); }
  .guide-card.caution { border-color:#f6d5b9; background:linear-gradient(145deg,#ffffff,#fff8ef); }
  .guide-card.soft { border-color:#d9e2f4; background:linear-gradient(145deg,#ffffff,#f6f8ff); }
  .guide-card.danger { border-color:#f3c8c0; background:linear-gradient(145deg,#ffffff,#fff6f4); }
  .guide-chip-row { display:flex; flex-wrap:wrap; gap:9px; margin-top:14px; }
  .guide-chip-row span { padding:8px 12px; border-radius:999px; background:rgba(255,255,255,.84); border:1px solid #e1eeea; color:#40575e; font-size:14px; font-weight:780; }
  .fit-grid .guide-card { min-height:156px; }
  .module-compass { display:grid; grid-template-columns:repeat(5,minmax(0,1fr)); gap:12px; }
  .module-compass-card {
    display:grid; grid-template-rows:auto 1fr auto; min-height:154px; padding:16px; border-radius:14px;
    background:rgba(255,255,255,.86); border:1px solid rgba(222,235,231,.95);
    box-shadow:0 14px 30px rgba(92,125,116,.08); transition:transform .18s ease, box-shadow .18s ease;
  }
  .module-compass-card:hover { transform:translateY(-3px); box-shadow:0 22px 40px rgba(92,125,116,.13); }
  .module-code { color:#ea580c; font-size:15px; font-weight:900; letter-spacing:0; margin-bottom:12px; }
  .module-copy h4 { margin:0 0 7px; color:#102a33; font-size:18px; font-weight:880; }
  .module-copy p { margin:0; color:#607177; font-size:15px; line-height:1.58; }
  .module-key { justify-self:start; margin-top:13px; padding:5px 10px; border-radius:999px; background:#eef7f3; color:#47736c; font-size:12px; font-weight:840; }
  .cycle-design { display:grid; grid-template-columns:1.4fr .8fr; gap:14px; align-items:stretch; }
  .cycle-stack { display:grid; gap:10px; }
  .cycle-pill { display:flex; align-items:center; gap:13px; padding:14px 16px; border-radius:14px; background:rgba(255,255,255,.88); border:1px solid #e0ede9; box-shadow:0 12px 26px rgba(92,125,116,.07); }
  .cycle-pill strong { color:#102a33; font-size:18px; min-width:150px; }
  .cycle-pill span { color:#607177; font-size:15px; line-height:1.5; }
  .cycle-pill.latest { border-color:#bfe2d7; background:linear-gradient(135deg,#f4fbf8,#ffffff); }
  .cycle-pill.warn { border-color:#f5d1ad; background:linear-gradient(135deg,#fff8ef,#ffffff); }
  .design-kit { display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:10px; }
  .design-chip { min-height:104px; border-radius:14px; padding:16px; background:linear-gradient(145deg,#ffffff,#f7fbfa); border:1px solid #e0ede9; box-shadow:0 12px 26px rgba(92,125,116,.07); }
  .design-chip strong { display:block; color:#ea580c; font-size:18px; margin-bottom:8px; }
  .design-chip span { color:#607177; font-size:15px; font-weight:760; }
  .mistake-topic { display:grid; gap:16px; }
  .mistake-band, .topic-band { border-radius:16px; border:1px solid rgba(222,235,231,.95); background:rgba(255,255,255,.82); padding:18px; box-shadow:0 16px 34px rgba(92,125,116,.07); }
  .band-title { color:#102a33; font-size:20px; font-weight:900; margin-bottom:14px; letter-spacing:0; }
  .mistake-grid, .topic-grid { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:12px; }
  .mistake-card, .topic-card { min-height:142px; border-radius:14px; border:1px solid #e0ede9; background:linear-gradient(145deg,#ffffff,#f8fbfa); padding:16px; transition:transform .18s ease, box-shadow .18s ease; }
  .mistake-card:hover, .topic-card:hover { transform:translateY(-3px); box-shadow:0 18px 34px rgba(92,125,116,.12); }
  .mistake-key { display:inline-flex; padding:5px 10px; border-radius:999px; background:#fff1e7; color:#b64a16; font-size:12px; font-weight:900; margin-bottom:12px; }
  .mistake-card h4 { margin:0 0 9px; font-size:18px; color:#102a33; font-weight:900; }
  .mistake-card p, .topic-card p { margin:0; color:#61757b; font-size:15px; line-height:1.58; }
  .topic-head { display:flex; align-items:center; justify-content:space-between; gap:10px; margin-bottom:10px; }
  .topic-head h4 { margin:0; color:#102a33; font-size:18px; font-weight:900; }
  .topic-head span { flex:0 0 auto; border-radius:999px; padding:5px 9px; background:#eef7f3; color:#47736c; font-size:12px; font-weight:880; }
  .result-dock { background:rgba(255,255,255,.72); border:1px solid rgba(226,236,232,.92); border-radius:12px; padding:16px; margin-top:12px; box-shadow:0 18px 38px rgba(98,126,118,.07); }
  .result-intro { display:flex; align-items:flex-start; justify-content:space-between; gap:16px; padding-bottom:12px; border-bottom:1px solid #e4eeeb; margin-bottom:12px; }
  .result-intro p { margin:3px 0 0; color:#65777d; line-height:1.65; font-size:13px; }
  .result-order { flex:0 0 auto; color:#9a4a18; background:#fff7ed; border:1px solid #fed7aa; border-radius:999px; padding:7px 12px; font-size:12px; font-weight:850; white-space:nowrap; }
  .analysis-workspace .nav-pills { display:flex; flex-wrap:wrap; gap:8px; margin:12px 0 16px; border-bottom:0; }
  .analysis-workspace .nav-pills > li { float:none; margin:0; }
  .analysis-workspace .nav-pills > li > a { border:1px solid #dce8e4; border-radius:9px; color:#40565d; background:#fff; font-weight:830; padding:9px 14px; }
  .analysis-workspace .nav-pills > li.active > a,
  .analysis-workspace .nav-pills > li.active > a:focus,
  .analysis-workspace .nav-pills > li.active > a:hover { color:#0f2533; background:linear-gradient(135deg,#e7f5f0,#fff3e9); border-color:#cfded9; box-shadow:0 10px 20px rgba(98,126,118,.09); }
  .analysis-section { border:1px solid #e5eeeb; border-radius:10px; background:#fff; padding:14px; margin:12px 0; }
  .analysis-section-head { display:flex; align-items:center; justify-content:space-between; gap:12px; margin-bottom:12px; }
  .analysis-section-head h4 { margin:0; color:#0f2533; font-size:16px; font-weight:850; }
  .analysis-section-head span { color:#6a7d83; font-size:12px; }
  .download-row.compact-result-downloads { grid-template-columns:repeat(3,minmax(0,1fr)); margin:0 0 12px; }
  .empty-state {
    min-height:150px; display:flex; flex-direction:column; align-items:center; justify-content:center; text-align:center;
    background:linear-gradient(135deg,rgba(247,251,250,.86),rgba(255,250,246,.78));
    border:1px dashed rgba(195,216,209,.95); border-radius:12px; padding:22px; color:#607177; margin:10px 0 14px;
  }
  .empty-ring {
    width:46px; height:46px; border-radius:999px; margin-bottom:10px;
    background: conic-gradient(from 35deg, #6EAEFF 0 28%, #2E82FF 28% 58%, #EAF3FF 58% 100%);
    -webkit-mask: radial-gradient(farthest-side, transparent calc(100% - 8px), #000 calc(100% - 7px));
    mask: radial-gradient(farthest-side, transparent calc(100% - 8px), #000 calc(100% - 7px));
  }
  .empty-state h4 { margin:0 0 7px; font-size:16px; color:#314349; font-weight:820; }
  .empty-state p { margin:0; max-width:520px; font-size:14px; line-height:1.7; }
  .visual-flow {
    display:grid; grid-template-columns: repeat(6, minmax(90px,1fr)); gap: 10px; align-items: stretch;
    background:linear-gradient(135deg,rgba(247,251,250,.86),rgba(255,250,246,.8));
    border:1px solid rgba(226,236,232,.94); border-radius:14px; padding:16px; margin:14px 0 16px;
  }
  .flow-node { position:relative; text-align:center; background:rgba(255,255,255,.76); border:1px solid rgba(231,239,236,.95); border-radius:12px; padding:14px 10px; min-height:142px; display:flex; flex-direction:column; align-items:center; justify-content:flex-start; }
  .flow-circle { width:42px; height:42px; border-radius:999px; display:flex; align-items:center; justify-content:center; background:linear-gradient(135deg,#eaf6f2,#fff1e7); color:#ea580c; font-weight:860; font-size:15px; margin-bottom:9px; box-shadow:0 10px 20px rgba(234,88,12,.10); }
  .flow-title { color:#0f2533; font-weight:840; font-size:15px; margin-bottom:6px; }
  .flow-sub { color:#65767c; font-size:13px; line-height:1.45; }
  .flow-arrow { display:flex; align-items:center; justify-content:center; color:#ea580c; font-size:28px; font-weight:900; margin:0 -8px; pointer-events:none; }
  .visual-flow .flow-arrow { display:none; }
  @media (min-width: 1100px) {
    .visual-flow { grid-template-columns: minmax(96px,1fr) 28px minmax(96px,1fr) 28px minmax(96px,1fr) 28px minmax(96px,1fr) 28px minmax(96px,1fr) 28px minmax(96px,1fr); }
    .visual-flow .flow-arrow { display:flex; }
  }
  .info-card, .timeline-card, .paper-card {
    background:#fff; border:1px solid #e7efec; border-radius:8px; padding:15px;
    box-shadow:0 10px 24px rgba(120,145,137,0.05);
  }
  .info-card h4, .timeline-card h4, .paper-card h4 { margin:0 0 8px; font-size:15px; color:#0f2533; font-weight:800; }
  .info-card p, .timeline-card p, .paper-card p { margin:0; color:#65767c; font-size:13px; line-height:1.75; }
  .timeline-card.latest { border-color:#f59e0b; background:#fff8e6; }
  .resource-link-grid { display:grid; grid-template-columns: repeat(2,minmax(0,1fr)); gap:10px; }
  .analysis-tag { display:inline-block; background:#fff4e8; color:#c2410c; border-radius:999px; padding:5px 10px; font-size:12px; font-weight:720; margin-bottom:10px; }
  .tip-box { border-radius:8px; padding:15px 17px; margin: 15px 0; border:1px solid #dce9e5; line-height:1.85; }
  .tip-box.info { background:#eef6ff; border-color:#cfe2ff; color:#284b69; }
  .tip-box.warning { background:#fff8e8; border-color:#fbd8a2; color:#7c2d12; }
  .tip-box.danger { background:#fff1f1; border-color:#fecaca; color:#8f1f1f; }
  .tip-box.success { background:#edfdf5; border-color:#c9f2dd; color:#145c40; }
  .tip-title { font-weight:820; margin-bottom: 6px; }
  .tip-body { color: inherit; }
  .shot { border:1px solid #e1e8e6; border-radius:8px; overflow:hidden; background:#fff; margin: 15px 0; box-shadow:0 18px 38px rgba(112,130,121,0.08); }
  .shot-head { display:flex; align-items:center; gap:8px; background:#f1f3f4; padding:9px 13px; border-bottom:1px solid #d8e0dd; }
  .dot { width:11px; height:11px; border-radius:999px; display:inline-block; } .red{background:#ef4444;} .yellow{background:#f59e0b;} .green{background:#10b981;}
  .urlbar { flex:1; background:#fff; border-radius:7px; padding:6px 10px; color:#66777d; font-size:12px; font-family: Consolas, monospace; overflow:hidden; text-overflow:ellipsis; white-space:nowrap; }
  .shot-body { background:#fbfdff; padding:18px; }
  .shot-title { color:#075985; font-weight:820; margin-bottom:12px; font-size:16px; }
  .mock-tabs { display:flex; gap:0; border-bottom:2px solid #cbd5e1; margin: 8px 0 16px; flex-wrap:wrap; }
  .mock-tab { padding:10px 18px; font-size:12px; color:#64748b; }
  .mock-tab.active { background:#0ea5e9; color:white; font-weight:700; border-radius:6px 6px 0 0; }
  .file-item { display:grid; grid-template-columns: 54px 1fr 70px 90px; align-items:center; gap:12px; background:#fff; border:1px solid #d9e4ec; border-radius:8px; padding:13px; margin-bottom:8px; }
  .file-icon { width:36px; height:36px; border-radius:7px; background:#0ea5e9; color:#fff; display:flex; align-items:center; justify-content:center; font-size:12px; font-weight:820; }
  .file-name { font-weight:820; color:#1d4ed8; font-family:Consolas, monospace; }
  .file-desc { font-size:12px; color:#64748b; margin-top:2px; }
  .file-size { font-size:12px; color:#7c8a98; }
  .file-dl { background:#ea580c; color:#fff; border:0; border-radius:7px; padding:7px 10px; font-size:12px; font-weight:760; }
  .need-grid { display:grid; grid-template-columns:1fr 1fr; gap:10px; }
  .file-rec-grid { display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:12px; margin:10px 0 16px; }
  .file-rec-card { background:rgba(255,255,255,.82); border:1px solid rgba(225,236,232,.95); border-radius:12px; padding:14px; box-shadow:0 12px 26px rgba(98,126,118,.07); }
  .file-rec-card.recommended-file-card { border-color:#b9ddd4; box-shadow:0 18px 38px rgba(47,119,117,.12); }
  .file-rec-top { display:flex; justify-content:space-between; gap:8px; align-items:center; margin-bottom:8px; }
  .file-rec-module { font-size:12px; font-weight:840; color:#ea580c; }
  .file-rec-pos { font-size:11px; color:#6b7c82; background:#eef7f3; border-radius:999px; padding:4px 8px; white-space:nowrap; }
  .file-rec-card h4 { margin:0 0 6px; font-size:16px; color:#0f2533; font-weight:850; }
  .file-rec-card p { margin:0 0 8px; color:#607177; line-height:1.55; font-size:13px; }
  .file-rec-vars { font-size:12px; color:#40555c; background:#f7fbfa; border-radius:8px; padding:8px; margin-bottom:10px; }
  .file-rec-vars.muted { color:#6d7f85; background:#fbfdfc; border:1px dashed #e1ece8; }
  .file-rec-actions { display:grid; grid-template-columns:1fr 1fr; gap:8px; }
  .file-rec-actions a { text-align:center; border:1px solid #dce8e4; border-radius:9px; padding:8px; color:#36515a; background:#fff; font-weight:800; text-decoration:none; }
  .file-rec-actions a:hover { background:#edf7f3; color:#ea580c; }
  .download-link.external-link { display:block; text-align:center; border:1px solid #dce8e4; border-radius:9px; padding:10px 12px; color:#36515a; background:#fff; font-weight:820; text-decoration:none; margin-top:10px; }
  .download-link.external-link:hover { background:#edf7f3; color:#ea580c; }
  .download-plan { background:rgba(255,255,255,.78); border:1px solid rgba(226,236,232,.94); border-radius:12px; padding:16px; margin-bottom:16px; box-shadow:0 16px 32px rgba(98,126,118,.07); }
  .download-plan-head { display:flex; align-items:center; justify-content:space-between; gap:12px; margin-bottom:8px; }
  .muted-line { margin:4px 0 0; color:#687b82; font-size:13px; line-height:1.6; }
  .mini-link { color:#ea580c; border:1px solid #fed7aa; background:#fff7ed; border-radius:999px; padding:7px 12px; font-size:12px; font-weight:840; text-decoration:none; white-space:nowrap; }
  .mini-link:hover { background:#ffedd5; color:#9a3412; text-decoration:none; }
  .keyword-strip { display:flex; flex-wrap:wrap; gap:7px; margin:9px 0 13px; }
  .keyword-pill { display:inline-flex; align-items:center; border:1px solid #dce8e4; background:#f7fbfa; color:#40555c; border-radius:999px; padding:6px 10px; font-size:12px; font-weight:760; }
  .route-steps { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:10px; }
  .route-step { background:linear-gradient(180deg,#fbfdfc,#fff); border:1px solid #e3ece9; border-radius:10px; padding:12px; min-height:124px; display:flex; gap:10px; align-items:flex-start; }
  .route-num { flex:0 0 auto; width:30px; height:30px; border-radius:999px; background:linear-gradient(135deg,#eaf6f2,#fff1e7); color:#ea580c; display:flex; align-items:center; justify-content:center; font-weight:900; }
  .route-step strong { color:#0f2533; font-size:14px; }
  .route-step p { color:#607177; font-size:12px; line-height:1.55; margin:5px 0 0; }
  .compact-tip { margin-bottom:0; }
  .cdc-guide { border:1px solid #d8e7e2; border-radius:12px; overflow:hidden; background:#fff; box-shadow:0 18px 38px rgba(112,130,121,0.08); margin:12px 0 16px; }
  .cdc-top { background:#0b67a6; color:#fff; padding:13px 18px; font-size:18px; font-weight:800; }
  .cdc-body { position:relative; display:grid; grid-template-columns:250px 1fr; min-height:360px; background:#fbfdff; }
  .cdc-side { border-right:1px solid #dce8ef; padding:18px 14px; background:#fff; }
  .cdc-side-title { font-size:15px; font-weight:850; color:#1d3340; margin-bottom:14px; }
  .cdc-side-item { padding:11px 12px; border-bottom:1px solid #edf2f5; color:#4e6570; font-size:13px; }
  .cdc-side-item.selected { background:#eef6ff; color:#0065a8; font-weight:850; border-left:4px solid #0b67a6; }
  .cdc-main { padding:24px; }
  .cdc-banner { background:#b9dcf4; color:#125d92; font-size:23px; font-weight:850; padding:13px 20px; margin-bottom:18px; }
  .cdc-main h3 { margin:0 0 16px; font-size:24px; color:#111827; font-weight:500; }
  .cdc-table { border:1px solid #d9e2e8; }
  .cdc-row { display:grid; grid-template-columns:1.6fr .9fr 1.2fr; min-height:42px; align-items:center; border-top:1px solid #d9e2e8; background:#f4f4f4; }
  .cdc-row:nth-child(odd) { background:#fff; }
  .cdc-row.head { background:#0b67a6; color:#fff; font-weight:850; border-top:0; }
  .cdc-row span, .cdc-row a { padding:10px 12px; color:#005ea8; }
  .cdc-row span:first-child { color:#111827; }
  .guide-mark { position:absolute; width:36px; height:36px; border-radius:999px; background:#ea580c; color:#fff; display:flex; align-items:center; justify-content:center; font-weight:900; box-shadow:0 0 0 6px rgba(234,88,12,.18); z-index:3; }
  .guide-callout { position:absolute; background:#fff; border:2px solid #ea580c; color:#7c2d12; border-radius:999px; padding:8px 13px; font-size:13px; font-weight:850; z-index:3; box-shadow:0 12px 26px rgba(124,45,18,.10); }
  .guide-mark.side { left:196px; top:218px; } .guide-callout.side { left:86px; top:256px; }
  .guide-mark.doc { right:302px; top:210px; } .guide-callout.doc { right:250px; top:250px; }
  .guide-mark.data { right:92px; top:210px; } .guide-callout.data { right:56px; top:250px; }
  .report-panel { background:rgba(255,255,255,.82); border:1px solid rgba(224,236,232,.94); border-radius:12px; padding:16px; margin:12px 0; }
  .report-panel h4 { margin:0 0 10px; font-size:16px; font-weight:850; color:#0f2533; }
  .report-grid { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:10px; }
  .report-pill { background:#f7fbfa; border:1px solid #e2ece8; border-radius:10px; padding:10px; }
  .report-pill .k { color:#6c7d83; font-size:12px; }
  .report-pill .v { color:#263a40; font-size:20px; font-weight:850; margin-top:3px; }
  .download-row { display:grid; grid-template-columns:repeat(3,minmax(0,1fr)); gap:10px; margin-top:12px; }
  .merge-flow { background:#fff6e8; border:1px solid #fed7aa; border-radius:8px; padding:18px; margin:16px 0; }
  .merge-title { text-align:center; font-weight:820; color:#9a3412; margin-bottom:18px; }
  .merge-diagram { display:grid; grid-template-columns: 1fr 40px 1fr 40px 1fr 40px 1fr; gap:12px; align-items:center; }
  .merge-box { background:white; border:2px solid #fb5a18; border-radius:8px; padding:14px; text-align:center; }
  .merge-box .name { color:#ea580c; font-weight:820; font-family:Consolas, monospace; }
  .merge-box .desc { color:#687a80; font-size:12px; margin-top:7px; line-height:1.6; }
  .merge-arrow { color:#fb5a18; font-size:24px; text-align:center; font-weight:820; }
  .merge-key { grid-column: 1 / span 7; text-align:center; color:#e22b2b; font-weight:820; font-size:13px; margin-top:8px; }
  .merge-result { grid-column: 1 / span 7; background:linear-gradient(135deg,#10b981,#059669); color:white; border-radius:8px; padding:16px; text-align:center; box-shadow:0 10px 24px rgba(16,185,129,.18); }
  .code-panel { border:1px solid #e4ebe8; border-radius:8px; overflow:hidden; margin:14px 0; background:#0f172a; }
  .code-head { background:#1f2937; color:#fff; padding:11px 14px; font-weight:760; font-size:13px; }
  .code-panel pre { margin:0; padding:16px; color:#e5eef8; background:#0f172a; border:0; border-radius:0; white-space:pre-wrap; font-size:12px; line-height:1.75; max-height:500px; overflow:auto; }
  .metric-grid { display:grid; grid-template-columns: repeat(4, minmax(0,1fr)); gap:12px; }
  .metric-card { background:linear-gradient(180deg,#fbfdfc,#fff); border:1px solid #e6efec; border-radius:8px; padding:15px; min-height:104px; }
  .metric-label { font-size:13px; color:#718288; margin-bottom:8px; }
  .metric-value { font-size:24px; font-weight:820; color:#34474d; line-height:1.2; overflow-wrap:anywhere; }
  .metric-sub { font-size:12px; color:#8a9a9f; margin-top:6px; line-height:1.5; }
  .table-scroll { overflow-x:auto; border:1px solid #e5eeeb; border-radius:8px; max-height:440px; }
  .table { color:#3f5056; font-size:14px; margin-bottom:0; }
  .table thead th { color:#3c5056; background:#f2f8f6; border-bottom:1px solid #dfe9e5; position:sticky; top:0; z-index:2; white-space:nowrap; }
  .clean-list { padding-left:18px; margin-bottom:0; }
  .clean-list li { margin-bottom:8px; color:#607177; line-height:1.75; }
  .plot-wrap { border:1px solid #e5eeeb; border-radius:8px; background:white; padding:8px; }
  .template-box { background:#fbfdfc; border:1px solid #e3ece9; border-left:4px solid #ea580c; border-radius:8px; color:#273941; padding:16px 18px; font-size:13px; white-space:pre-wrap; line-height:1.9; }
  .template-card { background:#fbfdfc; border:1px solid #e3ece9; border-radius:8px; margin-bottom:14px; overflow:hidden; }
  .template-card-head { display:flex; justify-content:space-between; align-items:center; gap:12px; padding:13px 15px; background:linear-gradient(135deg,#f7fbfa,#fffaf6); border-bottom:1px solid #e3ece9; }
  .template-card-head h4 { margin:0; font-size:15px; color:#0f2533; font-weight:820; }
  .template-tag { display:inline-block; background:#fff1e7; color:#9b4f1f; border-radius:999px; padding:5px 10px; font-size:12px; font-weight:760; white-space:nowrap; }
  .template-card-body { padding:15px 17px; color:#273941; font-size:13px; line-height:1.9; white-space:pre-wrap; }
  .blank { background:#fff0bd; color:#9a3412; padding:1px 6px; border-radius:4px; font-weight:760; }
  .error-box { background:#fff8f8; border:1px solid #f0d0cc; color:#9c6159; border-radius:8px; padding:12px 14px; margin-bottom:14px; font-size:14px; line-height:1.8; }
  .upload-status { border-radius:10px; padding:11px 13px; margin:10px 0 12px; font-size:13px; line-height:1.65; border:1px solid #dce9e5; }
  .upload-status.idle { background:#f7fbfa; color:#607177; }
  .upload-status.success { background:#edfdf5; border-color:#c9f2dd; color:#145c40; }
  .upload-status.error { background:#fff1f1; border-color:#fecaca; color:#8f1f1f; }
  .upload-status.cancel { background:#fff8e8; border-color:#fbd8a2; color:#7c2d12; }
  .role-modal .form-group { margin-bottom: 12px; }
  .role-chip-grid { display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:10px; margin:10px 0 12px; }
  .role-chip { background:rgba(255,255,255,.82); border:1px solid #e2ece8; border-radius:10px; padding:11px 12px; min-height:70px; }
  .role-chip span { display:block; color:#73858a; font-size:12px; margin-bottom:5px; }
  .role-chip strong { color:#22363d; font-size:13px; line-height:1.55; overflow-wrap:anywhere; }
  .compact-table { max-height:300px; background:#fff; }
  .compact-downloads { grid-template-columns: minmax(0,1fr); align-items:center; }
  .decision-grid { display:grid; grid-template-columns: repeat(3,minmax(0,1fr)); gap:12px; margin:14px 0 4px; }
  .decision-card { background:rgba(255,255,255,.76); border:1px solid rgba(231,239,236,.92); border-radius:10px; padding:15px; min-height:126px; transition: transform .18s ease, box-shadow .18s ease; }
  .decision-card:hover { transform: translateY(-2px); box-shadow:0 14px 28px rgba(98,126,118,.10); }
  .decision-card .num { display:inline-flex; width:30px; height:30px; align-items:center; justify-content:center; border-radius:999px; background:#edf7f3; color:#5c7f76; font-weight:820; margin-bottom:8px; }
  .decision-card h4 { margin:0 0 6px; font-size:15px; font-weight:820; color:#0f2533; }
  .decision-card p { margin:0; color:#65767c; font-size:13px; line-height:1.65; }
  .detail-panel { border:1px solid rgba(226,236,232,.92); background:rgba(255,255,255,.66); border-radius:14px; padding:0; margin-top:14px; overflow:hidden; box-shadow:0 14px 32px rgba(92,125,116,.06); }
  .detail-panel summary { cursor:pointer; padding:17px 18px; font-size:17px; font-weight:880; color:#253d44; background:linear-gradient(135deg,rgba(247,251,250,.86),rgba(255,250,246,.78)); }
  .detail-panel summary:hover { color:#ea580c; }
  .detail-body { padding:18px; }
  @media (max-width:1180px){ .module-grid,.analysis-grid,.resource-grid,.info-grid,.timeline-grid,.metric-grid,.guide-grid,.module-compass,.mistake-grid,.topic-grid{grid-template-columns:repeat(2,minmax(0,1fr));} .hero-stats{min-width:100%;} .cycle-design{grid-template-columns:1fr;} }
  @media (max-width:1180px){ .learning-rail{grid-template-columns:repeat(2,minmax(0,1fr));} .home-runway{grid-template-columns:1fr;} .runway-steps{grid-template-columns:repeat(5,minmax(0,1fr));} .runway-arrow{display:none;} .visual-flow{grid-template-columns:repeat(3,minmax(0,1fr));} .visual-flow .flow-arrow{display:none;} .action-grid-lite{grid-template-columns:1fr;} .file-rec-grid{grid-template-columns:1fr;} .route-steps{grid-template-columns:repeat(2,minmax(0,1fr));} .cdc-body{grid-template-columns:1fr;} .cdc-side{border-right:0;border-bottom:1px solid #dce8ef;} .guide-mark,.guide-callout{display:none;} .report-grid,.download-row{grid-template-columns:1fr 1fr;} }
  @media (max-width:1180px){ .decision-grid{grid-template-columns:1fr;} }
  @media (max-width:768px){ .module-grid,.analysis-grid,.resource-grid,.info-grid,.timeline-grid,.resource-link-grid,.metric-grid,.merge-diagram,.learning-rail,.visual-flow,.need-grid,.report-grid,.download-row,.route-steps,.guide-grid,.module-compass,.design-kit,.mistake-grid,.topic-grid,.runway-steps{grid-template-columns:1fr;} .merge-arrow,.merge-key,.merge-result{grid-column:1;} .download-plan-head,.result-intro,.analysis-section-head,.guide-intro,.cycle-pill{display:block;} .result-order,.mini-link{display:inline-block; margin-top:8px;} .hero-title{font-size:24px;} .step-title{font-size:22px;} .hero-actions{display:grid;} .hero-action{width:100%;} .guide-mini{display:inline-block; margin-top:10px;} .cycle-pill strong{display:block; min-width:0; margin-bottom:6px;} }
"))


# ---- 统一风格层：对齐 mlhigh_zhong / jichutongji_zhong ----
statdesc_style_block <- tags$style(HTML("
:root {
  --sd-blue: #3f73c8;
  --sd-blue-strong: #2f62b2;
  --sd-blue-soft: #edf4ff;
  --sd-blue-gradient: linear-gradient(135deg, #2d8cff 0%, #145fe8 100%);
  --sd-ink: #223142;
  --sd-muted: #6f7f90;
  --sd-line: #dbe5f2;
  --sd-paper: #ffffff;
  --sd-panel: #f5f7fb;
}

/* ===== 全局重置：无滚轮（对齐 jichutongji_zhong）===== */
* { box-sizing: border-box; }
html, body { height: 100%; overflow: hidden; }
body {
  margin: 0 !important;
  background: #f5f7fb !important;
  color: var(--sd-ink) !important;
  font-family: 'Microsoft YaHei', 'Noto Sans SC', Arial, sans-serif !important;
  font-size: 16px;
  line-height: 1.55;
  -webkit-font-smoothing: antialiased;
}
body > .container-fluid {
  height: 100vh !important; padding: 0 !important; margin: 0 !important; width: 100% !important;
}
button, input, select, textarea { font: inherit; }
button { cursor: pointer; }

/* ===== Shell：左侧导航 + 右侧主工作区 ===== */
.app-shell {
  max-width: none !important; width: 100% !important; height: 100vh !important;
  margin: 0 !important; padding: 0 !important;
  display: grid !important;
  grid-template-columns: 360px minmax(0, 1fr) !important;
  background: var(--sd-panel) !important;
}
.app-shell > .hero,
.app-shell > .difficulty { display: none !important; }

/* ===== 左侧导航栏 ===== */
.side-nav {
  background: #fff; color: #26394f;
  border-right: 1px solid #e8edf5;
  padding: 28px 18px; gap: 14px;
  display: flex; flex-direction: column; justify-content: flex-start;
  min-height: 100vh; overflow-y: auto;
}
.side-nav::-webkit-scrollbar { width: 5px; }
.side-nav::-webkit-scrollbar-thumb { background: rgba(63,115,200,0.22); border-radius: 999px; }
.brand-mark {
  font-size: 22px; font-weight: 800; line-height: 1.2; color: #24364c;
  padding: 0 6px 18px; border-bottom: 1px solid #edf1f6; white-space: nowrap;
}
.brand-subtitle { display: block; color: #6f7f90; font-size: 12px; font-weight: 600; margin-top: 7px; white-space: normal; }
.step-list { display: flex; flex-direction: column; gap: 4px; align-items: stretch; }
.step-item { display: flex; flex-direction: column; }
.nav-step {
  width: 100%; border: 0; background: transparent;
  color: #5d7086; font-size: 18px; line-height: 1.2;
  padding: 12px 12px; text-align: left; border-radius: 10px;
  box-shadow: none !important; transition: all .16s ease; cursor: pointer;
}
.nav-step.active { color: #1f6fff; background: #eef5ff; font-weight: 800; box-shadow: inset 4px 0 0 #1f73ff !important; }
.nav-step:hover:not(.active) { color: #2f6fc7; background: rgba(238,245,255,.5); }
.side-step-panel, .side-note, .data-source-meta.side-only { display: none !important; }

/* ===== 右侧主工作区 ===== */
.app-shell > .tabbable {
  min-width: 0; height: 100vh; padding: 16px 18px 20px;
  display: flex; flex-direction: column; gap: 0; overflow: hidden;
}
.app-shell > .tabbable > .nav-pills { display: none !important; }
.app-shell > .tabbable > .tab-content {
  flex: 1 1 auto; min-height: 0; overflow-y: auto; overflow-x: hidden;
}
.app-shell > .tabbable > .tab-content::-webkit-scrollbar { width: 4px; }
.app-shell > .tabbable > .tab-content::-webkit-scrollbar-thumb { background: rgba(63,115,200,.18); border-radius: 999px; }
.app-shell > .tabbable > .tab-content > .tab-pane { padding-bottom: 24px; }

/* ===== 卡片统一底色 ===== */
.soft-card, .card-input, .card-note, .result-dock, .analysis-section, .report-panel, .detail-panel,
.module-card, .analysis-card, .resource-card, .guide-panel, .download-plan {
  background: #fff !important; border: 1px solid #e8edf5 !important;
  border-radius: 8px !important; box-shadow: 0 4px 12px rgba(42,77,125,.03) !important;
  backdrop-filter: none !important; -webkit-backdrop-filter: none !important;
}
.soft-card { padding: 14px 16px !important; margin-bottom: 14px !important; }
.card-input, .card-note { padding: 14px 16px !important; }

/* ===== 标题栏（不含 STEP badge —— 已删除）===== */
.analysis-section-head, .result-intro, .section-head {
  display: flex; align-items: center; justify-content: space-between;
  gap: 14px; padding-bottom: 10px !important; margin-bottom: 10px !important;
  border-bottom: 1px solid #edf1f6 !important;
}
.section-title { color: var(--sd-blue) !important; font-size: 16px !important; font-weight: 800 !important; margin-bottom: 8px !important; }

/* ===== 表单控件 ===== */
.form-label, .control-label { display: block; margin-bottom: 4px; font-size: 13px !important; font-weight: 650 !important; color: var(--sd-muted) !important; }
.form-control, .form-select, select, textarea {
  border-radius: 6px !important; border: 1px solid #cdd9e6 !important;
  min-height: 38px !important; background: #fff !important; color: var(--sd-ink) !important; box-shadow: none !important;
}
.form-control:focus, select:focus, textarea:focus {
  border-color: var(--sd-blue) !important; box-shadow: 0 0 0 3px rgba(63,115,200,.10) !important;
}

/* ===== 按钮 ===== */
.calc-btn, .download-btn, .secondary-btn, .btn-default, .btn-primary {
  min-height: 40px !important; border-radius: 6px !important;
  font-size: 15px !important; font-weight: 700 !important;
  border: 1px solid #1d62d6 !important;
  background: var(--sd-blue-gradient) !important; color: #fff !important;
  box-shadow: 0 8px 18px rgba(31,115,255,.18) !important;
  transition: all .16s ease !important; text-decoration: none !important;
}
.calc-btn:hover, .download-btn:hover, .secondary-btn:hover, .btn-default:hover, .btn-primary:hover {
  background: linear-gradient(135deg,#1d7ef5 0%,#0f51cf 100%) !important;
  box-shadow: 0 10px 22px rgba(31,115,255,.26) !important;
  transform: translateY(-1px); color: #fff !important;
}
.nav-btn {
  display: inline-flex; align-items: center; justify-content: center; gap: 6px;
  width: 100%; min-height: 42px; padding: 10px 14px;
  border: 1px solid #cdd9e6; border-radius: 6px; font-size: 15px; font-weight: 650;
  transition: all .16s ease; background: #fff; color: var(--sd-ink); text-decoration: none;
}
.nav-btn:hover { transform: translateY(-1px); border-color: var(--sd-blue); color: var(--sd-blue); background: var(--sd-blue-soft); text-decoration: none; }
.nav-btn-primary {
  color: #fff !important; background: var(--sd-blue-gradient) !important;
  border: 1px solid #1d62d6 !important; box-shadow: 0 8px 18px rgba(31,115,255,.22) !important;
}

/* ===== 表格 ===== */
.table-scroll { overflow: auto !important; border: 1px solid #edf1f6 !important; border-radius: 6px !important; background: #fff !important; max-height: 460px; }
.table, .shiny-table, table { color: var(--sd-ink) !important; font-size: 13px !important; }
table thead th, .table > thead > tr > th, .shiny-table > thead > tr > th {
  background: #f4f7fb !important; color: #223142 !important; padding: 9px 10px !important;
  border-bottom: 2px solid #dbe5f2 !important; white-space: nowrap !important; font-weight: 750 !important;
}
table tbody td, .table > tbody > tr > td, .shiny-table > tbody > tr > td {
  padding: 8px 10px !important; color: var(--sd-ink) !important; vertical-align: middle !important;
  border-bottom: 1px solid #eef2f8 !important;
}
.table-striped > tbody > tr:nth-of-type(odd) { background: #fff !important; }
.table-striped > tbody > tr:nth-of-type(even) { background: #fafbfd !important; }
.table-hover > tbody > tr:hover { background: #edf4ff !important; }

/* ===== 空状态 / 提示 ===== */
.empty-state {
  min-height: 48px; display: grid; place-items: center; padding: 14px;
  border: 1px dashed #d7e5f2 !important; border-radius: 6px !important;
  background: #fafbfd !important; color: var(--sd-muted) !important; text-align: center; font-size: 14px;
}
.tip-box, .upload-status, .error-box { border-radius: 6px !important; box-shadow: none !important; font-size: 14px !important; }
.tip-box.info, .upload-status.idle { background: var(--sd-blue-soft) !important; border-color: rgba(63,115,200,.14) !important; color: var(--sd-blue-strong) !important; }
.tip-box.success, .upload-status.success { background: #eefaf4 !important; border-color: #cdeee0 !important; color: #176346 !important; }
.tip-box.warning, .upload-status.warning, .upload-status.cancel { background: #fff7e6 !important; border-color: #f3d796 !important; color: #8a5a12 !important; }
.tip-box.danger, .upload-status.error, .error-box { background: #fff1f3 !important; border-color: #edc3ca !important; color: #843642 !important; }

/* ===== Badge / Chip ===== */
.soft-badge, .keyword-pill, .template-tag, .guide-chip, .module-key, .action-badge {
  border-radius: 999px !important; background: var(--sd-blue-soft) !important;
  color: var(--sd-blue-strong) !important; border: 1px solid rgba(63,115,200,.12) !important;
}

/* ===== 分析工作区 Tab 切换 ===== */
/* 分析页（STEP 03）占满整屏 — no-scrollbar */
.analysis-page-card {
  display: flex; flex-direction: column;
}
.analysis-page-card > .result-dock {
  flex: 1 1 auto; min-height: 0; overflow: hidden; display: flex; flex-direction: column;
}
.analysis-page-card > .detail-panel {
  flex: 0 0 auto;
}
.analysis-workspace { display: flex; flex-direction: column; flex: 1 1 auto; min-height: 0; }
.analysis-workspace > .tabbable { display: flex; flex-direction: column; flex: 1 1 auto; min-height: 0; }
.analysis-workspace > .tabbable > .nav-pills {
  display: flex; flex-wrap: wrap; gap: 6px; flex: 0 0 auto;
  padding-bottom: 10px !important; margin-bottom: 12px !important; border-bottom: 1px solid #edf1f6;
}
.analysis-workspace > .tabbable > .nav-pills > li { margin: 0 !important; }
.analysis-workspace > .tabbable > .nav-pills > li > a {
  display: inline-flex; align-items: center; padding: 8px 14px !important;
  border: 1px solid #dbe5f2 !important; border-radius: 5px !important;
  background: #fff !important; font-size: 14px !important; font-weight: 650 !important;
  color: var(--sd-ink) !important; transition: all .16s ease;
}
.analysis-workspace > .tabbable > .nav-pills > li.active > a,
.analysis-workspace > .tabbable > .nav-pills > li.active > a:hover,
.analysis-workspace > .tabbable > .nav-pills > li.active > a:focus {
  border-color: var(--sd-blue) !important; background: var(--sd-blue) !important;
  color: #fff !important; box-shadow: none !important;
}
.analysis-workspace > .tabbable > .nav-pills > li > a:hover {
  border-color: var(--sd-blue) !important; background: var(--sd-blue-soft) !important; color: var(--sd-blue) !important;
}
.analysis-workspace > .tabbable > .tab-content { flex: 1 1 auto; min-height: 0; overflow: hidden; }
.analysis-workspace > .tabbable > .tab-content > .tab-pane.active {
  display: flex; flex-direction: column; flex: 1 1 auto; min-height: 0; height: 100%; overflow: hidden;
}

/* ===== Variant 切换（图/表小标签） ===== */
.result-view-stack { display: flex; flex-direction: column; flex: 1 1 auto; min-height: 0; overflow: hidden; }
.variant-pane-host { flex: 1 1 auto; min-height: 0; overflow: hidden; position: relative; }
.variant-pane { display: none; height: 100%; min-height: 0; }
.variant-pane.active { display: flex; flex-direction: column; flex: 1 1 auto; min-height: 0; }
.variant-pane > div { display: flex; flex-direction: column; flex: 1 1 auto; min-height: 0; }
.chart-variant-tabs { display: flex; flex-wrap: wrap; gap: 8px; flex: 0 0 auto; margin-bottom: 12px; }
.chart-variant-tab {
  min-height: 36px; padding: 7px 15px; border: 1px solid #d8e3f1; border-radius: 9px;
  background: #fff; color: #5d7086; font-size: 13.5px; font-weight: 760; cursor: pointer; transition: .16s ease;
}
.chart-variant-tab:hover { border-color: var(--sd-blue); color: var(--sd-blue); background: var(--sd-blue-soft); }
.chart-variant-tab.active { border-color: var(--sd-blue); color: #fff; background: var(--sd-blue-gradient); box-shadow: 0 8px 18px rgba(31,115,255,.22); }

/* ===== 图表工作台：左图 + 右参数（对齐参考项目）===== */
.chart-workbench {
  display: grid; grid-template-columns: minmax(0, 1fr) 300px; gap: 16px;
  flex: 1 1 auto; min-height: 0; overflow: hidden; align-items: stretch;
}
.chart-preview-main {
  position: relative; display: flex; flex-direction: column; min-height: 500px;
  overflow: hidden; padding: 12px 14px;
  border: 1px solid #eef2f8; border-radius: 8px; background: #fff;
}
.chart-card-toolbar { display: flex; justify-content: flex-end; flex: 0 0 auto; margin-bottom: 8px; }
.chart-active-plot {
  flex: 1 1 auto; min-height: 0;
  display: flex; align-items: center; justify-content: center;
  overflow: hidden;
}
.chart-active-plot .shiny-plot-output { width: 100% !important; height: 100% !important; }
.chart-active-plot img { max-width: 100%; max-height: 100%; object-fit: contain; }

/* ===== 右侧参数面板 ===== */
.chart-settings-panel {
  display: flex; flex-direction: column; min-height: 0; overflow-y: auto; overflow-x: hidden;
  padding: 14px; border: 1px solid #e8edf5; border-radius: 8px;
  background: linear-gradient(180deg, rgba(255,255,255,.98), rgba(248,251,255,.96));
  scrollbar-width: none; -ms-overflow-style: none;
}
.chart-settings-panel::-webkit-scrollbar { width: 0; height: 0; display: none; }
.chart-settings-panel h4 { margin: 0 0 12px; font-size: 16px; font-weight: 850; color: var(--sd-ink); }
.appearance-section { margin-bottom: 12px; }
.appearance-label { display: block; margin-bottom: 6px; font-size: 12.5px; font-weight: 700; color: #455a72; }
.appearance-controls { display: flex; flex-direction: column; }
.chart-settings-panel .form-select { min-height: 36px !important; font-size: 13px; width: 100%; }
.slider-row { display: grid; grid-template-columns: minmax(0,1fr) 42px; align-items: center; gap: 10px; }
.app-slider {
  width: 100%; height: 4px; appearance: none; -webkit-appearance: none;
  background: #e3e9f2; border-radius: 2px; outline: none; cursor: pointer;
}
.app-slider::-webkit-slider-thumb {
  -webkit-appearance: none; width: 15px; height: 15px; border-radius: 50%;
  background: var(--sd-blue); border: 2px solid #fff; box-shadow: 0 1px 4px rgba(31,115,255,.4); cursor: pointer;
}
.app-slider::-moz-range-thumb { width: 15px; height: 15px; border-radius: 50%; background: var(--sd-blue); border: 2px solid #fff; cursor: pointer; }
.slider-val {
  min-width: 42px; text-align: center; font-size: 12px; font-weight: 800; color: var(--sd-ink);
  background: #eef3fb; padding: 3px 6px; border-radius: 5px;
}

/* ===== 下载图像下拉菜单 ===== */
.chart-download-wrap { position: relative; }
.download-menu-btn {
  background: linear-gradient(135deg, #4D9BFF 0%, #1F73FF 100%) !important;
  border-color: #1F73FF !important;
  color: #FFFFFF !important;
  min-height: 36px; display: inline-flex; align-items: center; gap: 8px; padding: 5px 10px 5px 6px;
  border: 1px solid rgba(63,115,200,.20); border-radius: 8px;
  background: #fff; color: var(--sd-blue-strong); box-shadow: 0 2px 8px rgba(42,77,125,.05);
  cursor: pointer; transition: .16s ease;
}
.download-menu-btn:hover { border-color: var(--sd-blue); box-shadow: 0 6px 16px rgba(31,115,255,.16); }
.download-menu-icon {
  width: 24px; height: 24px; display: grid; place-items: center; border-radius: 6px;
  background: var(--sd-blue-soft); color: var(--sd-blue); font-size: 14px;
}
.download-menu-copy { display: grid; gap: 1px; text-align: left; line-height: 1.1; }
.download-menu-copy strong { color: #1e3a8a; font-size: 13px; font-weight: 800; }
.download-menu-copy small { color: var(--sd-muted); font-size: 10.5px; font-weight: 650; }
.download-menu-caret { color: var(--sd-blue); font-size: 11px; transition: transform .18s ease; }
.download-menu-btn.open .download-menu-caret { transform: rotate(180deg); }
.download-menu {
  position: absolute; top: calc(100% + 6px); right: 0; z-index: 60; width: 230px; padding: 6px;
  border: 1px solid rgba(111,127,144,.18); border-radius: 10px;
  background: rgba(255,255,255,.97); box-shadow: 0 14px 36px rgba(34,49,66,.14);
  display: none;
}
.download-menu.open { display: block; }
.download-option {
  background: linear-gradient(135deg, #6EAEFF 0%, #2E82FF 100%) !important;
  border: 1px solid #2E82FF !important;
  color: #FFFFFF !important;
  display: grid; grid-template-columns: 48px 1fr; align-items: center; gap: 8px;
  width: 100%; padding: 8px; border: 0; border-radius: 7px;
  background: transparent; cursor: pointer; text-align: left; font: inherit;
}
.download-option:hover { filter: brightness(0.97); }
.download-option-badge {
  background: rgba(255,255,255,.18) !important;
  color: #FFFFFF !important;
  display: inline-grid; place-items: center; min-height: 28px; border-radius: 6px;
  background: var(--sd-blue-soft); color: var(--sd-blue-strong); font-size: 12px; font-weight: 800;
}
.download-option small { color: rgba(255,255,255,.88) !important; font-size: 11px; font-weight: 600; }
.download-hidden-link { display: none !important; }

/* ===== 文本区 / 辅助区 ===== */
.variant-body-text { overflow-y: auto; overflow-x: hidden; scrollbar-width: none; -ms-overflow-style: none; }
.variant-body-text::-webkit-scrollbar { width: 0; height: 0; display: none; }
.variant-aux { flex: 0 0 auto; margin-top: 12px; }
.variant-aux .table-scroll { max-height: 220px; }

/* ===== 结果讨论区：对齐参考项目 ===== */
.template-box {
  border-left: 0 !important;
  border-color: #dbeafe !important;
  background: radial-gradient(circle at 8% 0%, rgba(110,174,255,.18), rgba(110,174,255,0) 26%), linear-gradient(135deg, #ffffff 0%, #f7fbff 54%, #eef6ff 100%) !important;
  color: #26384d !important;
  font-size: 15px !important; line-height: 1.78 !important; padding: 22px 24px !important;
}
.template-card { border-radius: 7px !important; border-color: #e8edf5 !important; box-shadow: none !important; }
.template-card-head { background: linear-gradient(135deg, #f7fbff, #eef5ff) !important; border-bottom: 1px solid #e8edf5 !important; }
.template-card-head h4 { color: var(--sd-ink) !important; }
.template-card-body { color: #26384d !important; font-size: 15px !important; line-height: 1.78 !important; padding: 20px 24px !important; }
.detail-panel summary { font-size: 16px !important; color: var(--sd-ink) !important; background: linear-gradient(135deg, #f7fbff, #eef5ff) !important; }
.detail-panel summary:hover { color: var(--sd-blue) !important; }
.detail-body { padding: 22px 24px !important; }
.result-dock { background: #fff !important; border: 1px solid #e8edf5 !important; box-shadow: 0 4px 12px rgba(42,77,125,.03) !important; }
.code-panel { background: #0f172a !important; border-radius: 7px !important; border-color: #e8edf5 !important; }
.modal-content { border-radius: 10px !important; border: 1px solid #e8edf5 !important; box-shadow: 0 14px 36px rgba(34,49,66,.14) !important; }
.modal-header, .modal-footer { border-color: #edf1f6 !important; }

/* ===== Metric cards / Badges / Misc ===== */
.metric-grid, .report-grid, .download-row, .decision-grid, .guide-grid, .module-grid, .analysis-grid,
.resource-grid, .info-grid, .timeline-grid, .module-compass, .mistake-grid, .topic-grid,
.role-chip-grid, .action-grid-lite, .file-rec-grid, .route-steps { gap: 10px !important; }
.metric-card, .report-pill, .decision-card, .guide-card, .module-compass-card, .mistake-card, .topic-card,
.file-rec-card, .action-card-lite, .path-card, .flow-node, .design-chip, .cycle-pill, .role-chip {
  background: #fff !important; border: 1px solid #eef2f8 !important;
  border-radius: 7px !important; box-shadow: none !important;
}
.metric-value, .report-pill .v { color: var(--sd-blue) !important; }
.metric-label, .metric-sub, .muted-line, .path-text, .decision-card p, .guide-card p, .module-copy p { color: var(--sd-muted) !important; }
.guide-card:after, .topic-card:after, .decision-card:after, .path-card:after, .runway-step:after { display: none !important; }
.guide-card, .decision-card, .module-compass-card, .mistake-card, .topic-card { background: #fff !important; border-color: #eef2f8 !important; border-radius: 7px !important; box-shadow: none !important; }
.guide-card:hover, .decision-card:hover, .module-compass-card:hover, .mistake-card:hover, .topic-card:hover { transform: none !important; box-shadow: none !important; border-color: #dbe5f2 !important; }
.download-link, .external-link, a.download-link {
  display: inline-flex; align-items: center; justify-content: center; gap: 6px;
  width: 100%; padding: 9px 10px !important; border: 1px solid #e0e6f0 !important;
  border-radius: 5px !important; background: #fff !important; color: var(--sd-blue) !important;
  font-size: 14px !important; font-weight: 650 !important; text-decoration: none !important;
}
.download-link:hover { border-color: var(--sd-blue) !important; background: var(--sd-blue-soft) !important; }

/* ===== 响应式 ===== */
@media (max-width: 1100px) {
  html, body { overflow: auto; }
  .app-shell { grid-template-columns: 1fr !important; height: auto !important; min-height: 100vh !important; }
  .side-nav { min-height: auto; position: static; border-right: 0; border-bottom: 1px solid #e8edf5; }
  .app-shell > .tabbable { height: auto; min-height: 70vh; }
  .chart-workbench { grid-template-columns: 1fr; overflow-y: auto; }
}
"))

side_nav_ui <- function() {
  tab_button <- function(step, label, tab, active = FALSE) {
    tags$button(
      type = "button",
      class = paste("nav-step nhanes-side-step", if (active) "active" else ""),
      `data-step` = step,
      `data-tab` = tab,
      onclick = paste0("Shiny.setInputValue('side_nav', '", tab, "', {priority: 'event'});"),
      label
    )
  }
  div(
    class = "side-nav",
    div(class = "brand-mark", "NHANES分析工具", span(class = "brand-subtitle", "数据下载 · 清洗 · 结果")),
    div(
      class = "step-list",
      div(class = "step-item", tab_button("download", "1. 数据下载", "STEP 01 数据下载", TRUE)),
      div(class = "step-item", tab_button("preprocess", "2. 数据预处理", "STEP 02 数据预处理")),
      div(class = "step-item", tab_button("analysis", "3. 结果", "STEP 03 结果"))
    )
  )
}

statdesc_sync_script <- tags$script(HTML("
(function(){
  var tabToStep = {
    'STEP 01 数据下载': 'download',
    'STEP 02 数据预处理': 'preprocess',
    'STEP 03 结果': 'analysis'
  };
  window.syncNhanesSideNav = function(tab) {
    var step = tabToStep[tab] || 'download';
    document.querySelectorAll('.nhanes-side-step').forEach(function(btn){
      btn.classList.toggle('active', btn.getAttribute('data-step') === step);
    });
    document.querySelectorAll('.side-step-panel').forEach(function(panel){
      panel.style.display = panel.getAttribute('data-step') === step ? 'flex' : 'none';
    });
  };
  document.addEventListener('shiny:inputchanged', function(event){
    if (event && event.name === 'main_tab') window.syncNhanesSideNav(event.value);
  });
  document.addEventListener('click', function(event){
    var link = event.target && event.target.closest ? event.target.closest('.app-shell > .tabbable > .nav-pills a') : null;
    if (!link) return;
    setTimeout(function(){ window.syncNhanesSideNav((link.textContent || '').trim()); }, 60);
  });
  Shiny.addCustomMessageHandler('syncSideNav', function(tab){ window.syncNhanesSideNav(tab); });

  // 协变量下拉框选择后强制收起：不再用 CSS 强行显示 dropdown
  function closeCovarSelectize(){
    try {
      var el = document.getElementById('role_covars');
      if (el && el.selectize) {
        el.selectize.close();
        el.selectize.blur();
        if (el.selectize.$control_input) el.selectize.$control_input.blur();
        if (el.selectize.$dropdown) el.selectize.$dropdown.hide();
      }
      document.querySelectorAll('.covar-picker-card .selectize-dropdown').forEach(function(dd){ dd.style.display = 'none'; });
      document.querySelectorAll('.covar-picker-card .selectize-input').forEach(function(inp){ inp.classList.remove('focus','input-active','dropdown-active'); });
      if (document.activeElement && document.activeElement.blur) document.activeElement.blur();
    } catch(e) {}
  }
  document.addEventListener('mousedown', function(event){
    var opt = event.target && event.target.closest ? event.target.closest('.covar-picker-card .selectize-dropdown .option') : null;
    if (opt) setTimeout(closeCovarSelectize, 60);
    if (event.target && event.target.closest && !event.target.closest('.covar-picker-card')) setTimeout(closeCovarSelectize, 40);
  }, true);
  document.addEventListener('mouseup', function(event){
    var opt = event.target && event.target.closest ? event.target.closest('.covar-picker-card .selectize-dropdown .option') : null;
    if (opt) setTimeout(closeCovarSelectize, 80);
  }, true);
  document.addEventListener('change', function(event){
    if (event.target && event.target.id === 'role_covars') setTimeout(closeCovarSelectize, 80);
  });
  document.addEventListener('keydown', function(event){ if (event.key === 'Escape') closeCovarSelectize(); });
  function installCovarSelectizeAutoClose(){
    try {
      var el = document.getElementById('role_covars');
      if (!el || !el.selectize || el.selectize.__nhanesAutoCloseBound) return;
      var sz = el.selectize;
      sz.__nhanesAutoCloseBound = true;
      sz.settings.closeAfterSelect = true;
      sz.on('item_add', function(){ setTimeout(closeCovarSelectize, 60); });
      sz.on('item_remove', function(){ setTimeout(closeCovarSelectize, 60); });
      sz.on('change', function(){ setTimeout(closeCovarSelectize, 60); });
      sz.on('dropdown_close', function(){ if (sz.$dropdown) sz.$dropdown.hide(); });
    } catch(e) {}
  }
  setInterval(installCovarSelectizeAutoClose, 400);
  document.addEventListener('shiny:value', function(){ setTimeout(installCovarSelectizeAutoClose, 80); });

  // ===== 图表工作台交互：变量切换 / 下载菜单 / 滑块值 =====
  // 图表切换小标签：点击后只显示对应的 variant-pane（同组互斥）。
  document.addEventListener('click', function(event){
    var tab = event.target && event.target.closest ? event.target.closest('.chart-variant-tab') : null;
    if (!tab) return;
    var group = tab.getAttribute('data-group');
    var target = tab.getAttribute('data-target');
    document.querySelectorAll('.chart-variant-tab[data-group=\"' + group + '\"]').forEach(function(b){
      b.classList.toggle('active', b === tab);
    });
    document.querySelectorAll('.variant-pane[data-group=\"' + group + '\"]').forEach(function(p){
      p.classList.toggle('active', p.id === target);
    });
    window.dispatchEvent(new Event('resize'));  // 让新显示的图按容器重新尺寸
    setTimeout(function(){ window.dispatchEvent(new Event('resize')); }, 80);
    setTimeout(function(){ window.dispatchEvent(new Event('resize')); }, 220);
  });

  // 下载菜单开合 + 所见即所得导出（参考 mlhigh_zhong / jichutongji_zhong 的下拉导出逻辑）
  function closeAllDownloadMenus(){
    document.querySelectorAll('.download-menu.open').forEach(function(m){ m.classList.remove('open'); });
    document.querySelectorAll('.download-menu-btn.open').forEach(function(b){ b.classList.remove('open'); });
  }
  function safeDownloadName(prefix, fmt){
    var stamp = new Date().toISOString().replace(/[.:]/g, '-');
    return 'nhanes_' + (prefix || 'chart') + '_' + stamp + '.' + fmt;
  }
  function getWorkbenchPlotEl(trigger){
    var root = trigger && trigger.closest ? trigger.closest('.chart-workbench') : null;
    if (!root) return null;
    var holder = root.querySelector('.chart-active-plot');
    if (!holder) return null;
    return holder.querySelector('img, canvas, svg');
  }
  function getElementSize(el){
    var rect = el.getBoundingClientRect();
    return { width: Math.max(320, Math.round(rect.width || el.clientWidth || 860)), height: Math.max(320, Math.round(rect.height || el.clientHeight || 700)) };
  }
  function loadImage(src){
    return new Promise(function(resolve, reject){
      var img = new Image();
      img.crossOrigin = 'anonymous';
      img.onload = function(){ resolve(img); };
      img.onerror = function(){ reject(new Error('图像加载失败')); };
      img.src = src;
    });
  }
  function svgToDataUrl(svgText){
    return 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(svgText);
  }
  function serializeSvg(svgEl){
    var cloned = svgEl.cloneNode(true);
    if (!cloned.getAttribute('xmlns')) cloned.setAttribute('xmlns', 'http://www.w3.org/2000/svg');
    return new XMLSerializer().serializeToString(cloned);
  }
  async function elementToCanvas(el, scale){
    scale = scale || 2.5;
    var size = getElementSize(el);
    var canvas = document.createElement('canvas');
    canvas.width = Math.round(size.width * scale);
    canvas.height = Math.round(size.height * scale);
    var ctx = canvas.getContext('2d', { willReadFrequently: true });
    ctx.fillStyle = '#FFFFFF';
    ctx.fillRect(0, 0, canvas.width, canvas.height);
    var src = null;
    if (el.tagName && el.tagName.toLowerCase() === 'img') {
      src = el.currentSrc || el.src;
    } else if (el.tagName && el.tagName.toLowerCase() === 'canvas') {
      src = el.toDataURL('image/png');
    } else if (el.tagName && el.tagName.toLowerCase() === 'svg') {
      src = svgToDataUrl(serializeSvg(el));
    }
    if (!src) throw new Error('未找到可导出的当前图像');
    var img = await loadImage(src);
    ctx.drawImage(img, 0, 0, canvas.width, canvas.height);
    return { canvas: canvas, width: size.width, height: size.height, src: src };
  }
  function downloadBlob(blob, filename){
    var url = URL.createObjectURL(blob);
    var a = document.createElement('a');
    a.href = url; a.download = filename; document.body.appendChild(a); a.click();
    setTimeout(function(){ URL.revokeObjectURL(url); a.remove(); }, 200);
  }
  function encodeCanvasAsTiff(canvas) {
    var width = canvas.width, height = canvas.height;
    var ctx = canvas.getContext('2d', { willReadFrequently: true });
    var rgba = ctx.getImageData(0, 0, width, height).data;
    var pixelBytes = width * height * 3;
    var entryCount = 12, ifdOffset = 8;
    var ifdSize = 2 + entryCount * 12 + 4;
    var bitsOffset = ifdOffset + ifdSize;
    var xResOffset = bitsOffset + 6;
    var yResOffset = xResOffset + 8;
    var pixelOffset = yResOffset + 8;
    var totalBytes = pixelOffset + pixelBytes;
    var buffer = new ArrayBuffer(totalBytes);
    var view = new DataView(buffer);
    var bytes = new Uint8Array(buffer);
    bytes[0] = 0x49; bytes[1] = 0x49;
    view.setUint16(2, 42, true); view.setUint32(4, ifdOffset, true); view.setUint16(ifdOffset, entryCount, true);
    var entry = ifdOffset + 2;
    function writeEntry(tag, type, count, value) {
      view.setUint16(entry, tag, true); view.setUint16(entry + 2, type, true); view.setUint32(entry + 4, count, true);
      if (type === 3 && count === 1) { view.setUint16(entry + 8, value, true); view.setUint16(entry + 10, 0, true); }
      else { view.setUint32(entry + 8, value, true); }
      entry += 12;
    }
    writeEntry(256, 4, 1, width); writeEntry(257, 4, 1, height); writeEntry(258, 3, 3, bitsOffset); writeEntry(259, 3, 1, 1);
    writeEntry(262, 3, 1, 2); writeEntry(273, 4, 1, pixelOffset); writeEntry(277, 3, 1, 3); writeEntry(278, 4, 1, height);
    writeEntry(279, 4, 1, pixelBytes); writeEntry(282, 5, 1, xResOffset); writeEntry(283, 5, 1, yResOffset); writeEntry(296, 3, 1, 2);
    view.setUint32(ifdOffset + 2 + entryCount * 12, 0, true);
    view.setUint16(bitsOffset, 8, true); view.setUint16(bitsOffset + 2, 8, true); view.setUint16(bitsOffset + 4, 8, true);
    view.setUint32(xResOffset, 300, true); view.setUint32(xResOffset + 4, 1, true); view.setUint32(yResOffset, 300, true); view.setUint32(yResOffset + 4, 1, true);
    var p = pixelOffset; for (var y = 0; y < height; y++) { for (var x = 0; x < width; x++) {
      var i = ((y * width) + x) * 4; bytes[p++] = rgba[i]; bytes[p++] = rgba[i + 1]; bytes[p++] = rgba[i + 2];
    }}
    return bytes;
  }
  function encodeCanvasAsPdf(canvas, cssWidth, cssHeight) {
    var jpegData = canvas.toDataURL('image/jpeg', 0.98).split(',')[1];
    var imageBinary = atob(jpegData);
    var imgLen = imageBinary.length;
    var pdf = [];
    function push(s){ pdf.push(s); }
    push('%PDF-1.4\\n');
    var offsets = [];
    function obj(n, body){ offsets[n] = pdf.join('').length; push(n + ' 0 obj\\n' + body + '\\nendobj\\n'); }
    obj(1, '<< /Type /Catalog /Pages 2 0 R >>');
    obj(2, '<< /Type /Pages /Kids [3 0 R] /Count 1 >>');
    obj(3, '<< /Type /Page /Parent 2 0 R /MediaBox [0 0 ' + cssWidth + ' ' + cssHeight + '] /Resources << /XObject << /Im0 4 0 R >> >> /Contents 5 0 R >>');
    obj(4, '<< /Type /XObject /Subtype /Image /Width ' + canvas.width + ' /Height ' + canvas.height + ' /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter /DCTDecode /Length ' + imgLen + ' >>\\nstream\\n' + imageBinary + '\\nendstream');
    var stream = 'q\\n' + cssWidth + ' 0 0 ' + cssHeight + ' 0 0 cm\\n/Im0 Do\\nQ';
    obj(5, '<< /Length ' + stream.length + ' >>\\nstream\\n' + stream + '\\nendstream');
    var xrefStart = pdf.join('').length;
    push('xref\\n0 6\\n0000000000 65535 f \\n');
    for (var i = 1; i <= 5; i++) push(String(offsets[i]).padStart(10, '0') + ' 00000 n \\n');
    push('trailer\\n<< /Size 6 /Root 1 0 R >>\\nstartxref\\n' + xrefStart + '\\n%%EOF');
    var bytes = new Uint8Array(pdf.join('').split('').map(function(c){ return c.charCodeAt(0) & 255; }));
    return bytes;
  }
  async function exportCurrentChart(btn){
    var fmt = String(btn.getAttribute('data-fmt') || '').toLowerCase();
    var prefix = btn.getAttribute('data-prefix') || 'chart';
    var el = getWorkbenchPlotEl(btn);
    if (!el) { alert('请先生成图像后再下载。'); return; }
    var out = await elementToCanvas(el, 2.5);
    if (fmt === 'png') {
      out.canvas.toBlob(function(blob){ downloadBlob(blob, safeDownloadName(prefix, 'png')); }, 'image/png');
      return;
    }
    if (fmt === 'svg') {
      if (el.tagName && el.tagName.toLowerCase() === 'svg') {
        downloadBlob(new Blob([serializeSvg(el)], {type: 'image/svg+xml;charset=utf-8'}), safeDownloadName(prefix, 'svg'));
      } else {
        var svg = '<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"' + out.width + '\" height=\"' + out.height + '\" viewBox=\"0 0 ' + out.width + ' ' + out.height + '\"><rect width=\"100%\" height=\"100%\" fill=\"#ffffff\"/><image href=\"' + out.src + '\" width=\"' + out.width + '\" height=\"' + out.height + '\" preserveAspectRatio=\"xMidYMid meet\"/></svg>';
        downloadBlob(new Blob([svg], {type: 'image/svg+xml;charset=utf-8'}), safeDownloadName(prefix, 'svg'));
      }
      return;
    }
    if (fmt === 'tiff') {
      downloadBlob(new Blob([encodeCanvasAsTiff(out.canvas)], {type: 'image/tiff'}), safeDownloadName(prefix, 'tiff'));
      return;
    }
    if (fmt === 'pdf') {
      downloadBlob(new Blob([encodeCanvasAsPdf(out.canvas, out.width, out.height)], {type: 'application/pdf'}), safeDownloadName(prefix, 'pdf'));
      return;
    }
  }
  document.addEventListener('click', function(event){
    var btn = event.target && event.target.closest ? event.target.closest('.download-menu-btn') : null;
    if (btn) {
      var menuId = btn.getAttribute('data-menu');
      var menu = document.getElementById(menuId);
      var isOpen = menu && menu.classList.contains('open');
      closeAllDownloadMenus();
      if (menu && !isOpen) { menu.classList.add('open'); btn.classList.add('open'); }
      event.preventDefault();
      return;
    }
    var opt = event.target && event.target.closest ? event.target.closest('.download-option.export-btn') : null;
    if (opt) {
      event.preventDefault();
      exportCurrentChart(opt).catch(function(err){ console.error(err); alert('导出失败：' + (err.message || err)); });
      closeAllDownloadMenus();
      return;
    }
    if (!event.target.closest || !event.target.closest('.chart-download-wrap')) closeAllDownloadMenus();
  });

  // 滑块拖动时更新右侧数值 chip，并把值回传给 Shiny（input$<id>）
  document.addEventListener('input', function(event){
    var s = event.target;
    if (s && s.classList && s.classList.contains('app-slider')) {
      var valId = s.getAttribute('data-val');
      var chip = valId ? document.getElementById(valId) : null;
      if (chip) chip.textContent = s.value;
      if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(s.id, s.value, {priority: 'event'});
    }
    if (s && s.classList && s.classList.contains('app-color')) {
      var cId = 'chip_' + s.id;
      var cchip = document.getElementById(cId);
      if (cchip) cchip.textContent = String(s.value || '').toUpperCase();
      if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(s.id, s.value, {priority: 'event'});
    }
  });

  // 把原生的图形参数控件（select 主题 / text 标题）绑定为 Shiny 输入。
  function bindChartParam(el){
    if (!el || !el.id || !/^sty_/.test(el.id)) return;
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(el.id, el.value, {priority: 'event'});
  }
  document.addEventListener('change', function(event){
    var el = event.target;
    if (el && el.id && /^sty_/.test(el.id)) bindChartParam(el);
  });
  document.addEventListener('input', function(event){
    var el = event.target;
    if (el && el.id && /^sty_.*_title$/.test(el.id)) bindChartParam(el);
  });
  // 初次出现时推送一次默认值（含滑块），保证服务端拿到初始样式。
  document.addEventListener('shiny:value', function(){
    setTimeout(function(){
      document.querySelectorAll('[id^=\"sty_\"]').forEach(function(el){
        if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(el.id, el.value);
      });
    }, 30);
  });
})();
"))


# ---- 最终对齐层：锁定 mlhigh_zhong / jichutongji_zhong 结果页横向工作台 ----
zhong_final_alignment_style <- tags$style(HTML("
/* Final zhong alignment: result page only */
.app-shell { grid-template-columns: 285px minmax(0, 1fr) !important; }
.side-nav { padding: 22px 14px !important; overflow: hidden !important; }
.brand-mark { font-size: 18px !important; padding: 0 4px 16px !important; }
.brand-subtitle { display: none !important; }
.nav-step { font-size: 16px !important; padding: 12px 12px !important; border-radius: 8px !important; }
.app-shell > .tabbable { padding: 12px 14px !important; }
.app-shell > .tabbable > .tab-content { overflow: hidden !important; }
.zhong-clean-page { height: calc(100vh - 24px) !important; min-height: 0 !important; padding: 12px !important; margin: 0 !important; display: flex !important; flex-direction: column !important; overflow: hidden !important; }
.analysis-page-card > .result-dock, .analysis-page-card > .detail-panel, .result-intro, .result-order, .compact-result-downloads { display: none !important; }
.zhong-analysis-workspace, .zhong-analysis-workspace > .tabbable, .zhong-analysis-workspace > .tabbable > .tab-content, .zhong-analysis-workspace > .tabbable > .tab-content > .tab-pane.active { height: 100% !important; min-height: 0 !important; overflow: hidden !important; }
.zhong-analysis-workspace > .tabbable > .nav-pills { height: 42px !important; min-height: 42px !important; padding: 0 0 8px !important; margin: 0 0 10px !important; display: flex !important; align-items: center !important; gap: 8px !important; flex-wrap: nowrap !important; overflow: hidden !important; border-bottom: 1px solid #edf1f6 !important; }
.zhong-analysis-workspace > .tabbable > .nav-pills > li > a { min-height: 34px !important; padding: 7px 17px !important; border-radius: 8px !important; font-size: 14px !important; }
.result-view-stack { height: 100% !important; min-height: 0 !important; overflow: hidden !important; }
.chart-variant-tabs { min-height: 38px !important; height: 38px !important; margin-bottom: 10px !important; flex-wrap: nowrap !important; overflow: hidden !important; }
.chart-variant-tab { min-height: 32px !important; padding: 6px 13px !important; border-radius: 999px !important; font-size: 12.5px !important; white-space: nowrap !important; }
.variant-pane-host, .variant-pane, .variant-pane.active { height: auto !important; min-height: 0 !important; overflow: visible !important; }
.chart-workbench, .text-workbench { display: grid !important; grid-template-columns: minmax(0, 1fr) 320px !important; gap: 14px !important; height: auto !important; min-height: 680px !important; overflow: visible !important; align-items: stretch !important; }
.chart-preview-main, .text-preview-main { position: relative !important; min-height: 620px !important; height: auto !important; padding: 16px 18px 18px !important; border: 1px solid #e8edf5 !important; border-radius: 10px !important; background: #fff !important; overflow: visible !important; box-shadow: none !important; }
.chart-card-toolbar { position: absolute !important; top: 12px !important; right: 14px !important; z-index: 20 !important; margin: 0 !important; }
.chart-active-plot { height: auto !important; min-height: 560px !important; padding-top: 42px !important; display: flex !important; align-items: center !important; justify-content: center !important; overflow: hidden !important; }
.chart-active-plot .shiny-plot-output { width: 100% !important; height: auto !important; min-height: 560px !important; display: flex !important; align-items: center !important; justify-content: center !important; padding-top: 8px !important; }
.chart-active-plot img { max-width: min(100%, 980px) !important; max-height: min(100%, 760px) !important; object-fit: contain !important; margin: auto !important; }
.chart-settings-panel { height: 100% !important; max-height: none !important; overflow-y: auto !important; overflow-x: hidden !important; padding: 14px !important; border-radius: 10px !important; border: 1px solid #e8edf5 !important; background: #fff !important; box-shadow: none !important; align-self: stretch !important; }
.chart-settings-panel h4 { font-size: 15px !important; margin: 0 0 12px !important; }
.appearance-section { margin-bottom: 11px !important; }
.appearance-label { font-size: 12px !important; margin-bottom: 5px !important; }
.slider-row { grid-template-columns: minmax(0,1fr) 52px !important; gap: 10px !important; }
.color-input-row { display: grid !important; grid-template-columns: 46px minmax(0,1fr) !important; gap: 10px !important; align-items: center !important; }
.app-color { width: 46px !important; height: 34px !important; border: 1px solid #d9e4f1 !important; border-radius: 8px !important; padding: 2px !important; background: #fff !important; cursor: pointer !important; }
.color-chip { display: inline-flex !important; align-items: center !important; justify-content: center !important; min-height: 34px !important; padding: 0 10px !important; border: 1px solid #dce7f3 !important; border-radius: 8px !important; background: #f8fbff !important; color: #536579 !important; font-size: 11.5px !important; font-weight: 700 !important; letter-spacing: .02em !important; }
.result-view-stack { display:flex !important; flex-direction:column !important; min-height: 740px !important; }
.qc-horizontal .text-preview-main { min-height: 540px !important; }
.qc-horizontal .text-settings-panel { min-width: 320px !important; }
.qc-horizontal .side-download-stack .download-btn { font-size: 14px !important; }
.chart-preview-main { box-shadow: 0 2px 8px rgba(23,43,77,0.04) !important; }
.download-menu-icon, .download-btn .glyphicon, .btn .glyphicon, .download-btn i, .btn i.fa-download, .btn i.glyphicon-download { display:none !important; }
.download-menu-copy strong, .download-menu-copy small { color:#FFFFFF !important; }
.chart-download-wrap .download-menu-btn { box-shadow: 0 8px 16px rgba(31,115,255,.20) !important; }
.chart-download-wrap .download-menu { border-color:#D6E6FF !important; box-shadow:0 14px 28px rgba(31,115,255,.14) !important; }
.side-download-stack .btn:hover, .side-download-stack a:hover, .side-download-stack .download-btn:hover { filter:brightness(.98) !important; }

.chart-active-plot img { image-rendering: auto !important; }
.chart-settings-panel h4 { color:#13315c !important; }
.metric-card { border-color:#dbe8fb !important; box-shadow:0 8px 18px rgba(31,115,255,.08) !important; }
.tip-box.info { border-left: 4px solid #1F73FF !important; background: #F5F9FF !important; }


.download-menu-btn {
  background: linear-gradient(135deg, #4D9BFF 0%, #1F73FF 100%) !important;
  border: 1px solid #1F73FF !important;
  color: #FFFFFF !important;
  min-height: 36px !important;
  border-radius: 10px !important;
  box-shadow: 0 8px 18px rgba(31,115,255,.22) !important;
  padding: 6px 12px !important;
  display:inline-flex !important; align-items:center !important; gap:8px !important;
}
.download-menu-btn:hover { filter: brightness(1.02) !important; }
.download-menu-copy strong { font-size: 12.5px !important; color:#FFFFFF !important; font-weight: 800 !important; }
.download-menu-copy small { font-size: 10px !important; color:rgba(255,255,255,.92) !important; }
.download-menu-caret { color:#FFFFFF !important; }
.download-menu, .download-menu.open { z-index: 999 !important; }
.download-option { background: linear-gradient(135deg, #68A9FF 0%, #1F73FF 100%) !important; border:1px solid #2E82FF !important; color:#FFFFFF !important; text-decoration:none !important; }
.download-option-badge { background: rgba(255,255,255,.18) !important; color:#FFFFFF !important; }
.download-menu-icon, .download-btn .glyphicon, .btn .glyphicon, .download-btn i, .btn i.fa-download, .btn i.glyphicon-download { display:none !important; }
.table-scroll { max-height: 720px !important; height: auto !important; overflow: auto !important; }
.variant-body-text { overflow: auto !important; height: auto !important; min-height: 0 !important; }
.metric-grid { grid-template-columns: repeat(2, minmax(0,1fr)) !important; gap: 12px !important; }
.metric-card { min-height: 88px !important; padding: 12px !important; }
.metric-value { font-size: 22px !important; }
.side-download-stack { display: grid !important; gap: 8px !important; }
.side-download-stack .btn, .side-download-stack a, .side-download-stack .download-btn { width: 100% !important; margin: 0 !important; white-space: normal !important; line-height: 1.25 !important; padding-top: 10px !important; padding-bottom: 10px !important; background: linear-gradient(135deg, #6EAEFF 0%, #2E82FF 100%) !important; border-color: #2E82FF !important; color: #FFFFFF !important; }
.side-help { border: 1px solid #e8edf5; background: #f7fbff; border-radius: 8px; padding: 10px; color: #66758a; font-size: 12px; line-height: 1.55; }
.writing-page-card .text-workbench { height: auto !important; min-height: 760px !important; }
.writing-pane { height: 100% !important; overflow: hidden !important; display: flex !important; flex-direction: column !important; gap: 10px !important; }
.template-card { margin-bottom: 10px !important; overflow: hidden !important; }
.template-card-body { font-size: 13px !important; line-height: 1.62 !important; padding: 14px 16px !important; }
.template-card-head { padding: 10px 14px !important; }
.template-box { height: 100% !important; overflow: hidden !important; font-size: 13px !important; line-height: 1.62 !important; padding: 16px !important; }
.two-table-pane { display: grid !important; grid-template-columns: 1fr 1fr; gap: 10px !important; }
.text-preview-main .result-view-stack { height: auto !important; min-height: 560px !important; }
.text-preview-main .variant-pane-host { height: auto !important; min-height: 560px !important; }
@media (max-width: 1180px) { html, body { overflow: auto !important; } .app-shell { grid-template-columns: 1fr !important; height: auto !important; } .zhong-clean-page { height: auto !important; min-height: 760px !important; } .chart-workbench, .text-workbench { grid-template-columns: 1fr !important; } }
"))

# ---- 页面专用布局样式（下载页 / 预处理页）----
nhanes_clean_refactor_style <- tags$style(HTML("
  /* 数据下载页 */
  .home-download-page { padding: 16px !important; }
  .home-study-grid { display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap: 14px; align-items: stretch; }
  .home-study-column {
    min-width: 0; display: flex; flex-direction: column; padding: 18px;
    border: 1px solid #e8edf5; border-radius: 8px; background: #fff;
    box-shadow: 0 4px 12px rgba(42,77,125,.03);
  }
  .home-study-head { display: flex; align-items: flex-start; gap: 11px; padding-bottom: 12px; border-bottom: 1px solid #edf1f6; }
  .home-study-number {
    display: inline-flex; align-items: center; justify-content: center;
    width: 30px; height: 30px; border-radius: 6px;
    background: var(--sd-blue-gradient); color: #fff; font-size: 13px; font-weight: 850;
  }
  .home-study-kicker { margin-bottom: 3px; color: var(--sd-blue); font-size: 12px; font-weight: 800; letter-spacing: .04em; }
  .home-study-head h3 { margin: 0; color: var(--sd-ink); font-size: 20px; line-height: 1.35; font-weight: 850; }
  .home-study-desc { min-height: 68px; margin: 12px 0 10px; color: var(--sd-muted); font-size: 13px; line-height: 1.65; }
  .home-study-grid > .home-study-column:nth-child(-n+2) .home-study-head { align-items: center; }
  .home-study-grid > .home-study-column:nth-child(-n+2) .home-study-number {
    width: 36px; height: 36px; font-size: 15px;
  }
  .home-study-grid > .home-study-column:nth-child(-n+2) .home-study-head > div {
    display: flex; align-items: baseline; flex-wrap: wrap; gap: 8px 16px;
  }
  .home-study-grid > .home-study-column:nth-child(-n+2) .home-study-kicker {
    margin-bottom: 0; font-size: 15px; font-weight: 900; letter-spacing: 0;
  }
  .home-study-grid > .home-study-column:nth-child(-n+2) .home-study-head h3 {
    font-size: 18px; line-height: 1.3;
  }
  .home-study-grid > .home-study-column:first-child .home-study-head h3::after {
    content: ' (2021-2023)'; color: var(--sd-muted); font-size: 15px; font-weight: 800;
  }
  .home-study-grid > .home-study-column:nth-child(2) .home-study-head h3::after {
    content: ' (2017-2023)'; color: var(--sd-muted); font-size: 15px; font-weight: 800;
  }
  .home-study-grid > .home-study-column:nth-child(-n+2) .home-study-desc { display: none; }
  .home-study-grid > .home-study-column:nth-child(-n+2) .home-study-content { margin-top: 18px; }
  .home-study-tags { display: none; flex-wrap: wrap; gap: 6px; margin-bottom: 14px; }
  .home-study-tags span {
    padding: 4px 8px; border: 1px solid rgba(63,115,200,.14); border-radius: 999px;
    background: var(--sd-blue-soft); color: var(--sd-blue-strong); font-size: 11px; font-weight: 750;
  }
  .home-study-content { flex: 1 1 auto; min-height: 0; }
  .home-study-footer { margin-top: 14px; padding-top: 12px; border-top: 1px solid #edf1f6; text-align: center; }
  .home-study-column:first-child .home-study-footer,
  .home-study-column:nth-child(2) .home-study-footer { display: none; }
  .home-study-note { margin: 0; color: var(--sd-muted); font-size: 12px; line-height: 1.55; }
  .home-file-group + .home-file-group { margin-top: 14px; }
  .home-file-cycle { margin-bottom: 7px; color: var(--sd-ink); font-size: 13px; font-weight: 800; }
  .home-file-list { display: grid; gap: 7px; }
  .home-xpt-link {
    display: grid; grid-template-columns: minmax(0, 1fr) auto; align-items: center; gap: 10px;
    min-height: 56px; padding: 9px 10px; border: 1px solid #e0e6f0; border-radius: 6px;
    background: #fff; color: var(--sd-ink); text-decoration: none !important; transition: all .16s ease;
  }
  .home-xpt-link:hover { border-color: var(--sd-blue); background: var(--sd-blue-soft); color: var(--sd-blue); transform: translateY(-1px); }
  .home-xpt-copy { min-width: 0; }
  .home-xpt-copy strong { display: block; overflow: hidden; color: inherit; font-size: 13px; font-weight: 800; text-overflow: ellipsis; white-space: nowrap; }
  .home-xpt-copy span { display: block; margin-top: 2px; color: var(--sd-muted); font-size: 11px; line-height: 1.4; }
  .home-xpt-name {
    padding: 5px 7px; border-radius: 4px; background: var(--sd-blue-soft);
    color: var(--sd-blue-strong); font-family: Consolas, monospace; font-size: 11px; font-weight: 750; white-space: nowrap;
  }
  .home-flow { position: relative; display: grid; gap: 9px; }
  .home-flow::before { content: ''; position: absolute; top: 28px; bottom: 28px; left: 15px; width: 2px; background: #dbe5f2; }
  .home-flow-step { position: relative; z-index: 1; display: grid; grid-template-columns: 30px minmax(0, 1fr); gap: 10px; align-items: start; }
  .home-flow-number {
    display: inline-flex; align-items: center; justify-content: center; width: 30px; height: 30px;
    border: 2px solid #cfe0f8; border-radius: 999px; background: #fff; color: var(--sd-blue); font-size: 12px; font-weight: 850;
  }
  .home-flow-copy { padding: 8px 10px; border: 1px solid #eef2f8; border-radius: 6px; background: #fafbfd; }
  .home-flow-copy strong { display: block; margin-bottom: 3px; color: var(--sd-ink); font-size: 13px; font-weight: 800; }
  .home-flow-copy p { margin: 0; color: var(--sd-muted); font-size: 12px; line-height: 1.55; }
  .home-flow-cta {
    display: flex; justify-content: center;
    width: 100%; margin: 10px 0 24px; transform: none;
  }
  .home-next-button {
    width: auto; min-width: 160px; max-width: 220px; margin: 0 auto !important;
    display: block;
    background: linear-gradient(135deg, #d0e4f5 0%, #acc8e8 30%, #8eb4da 100%);
    border: 1px solid #a0c0de; color: #1e3f5f;
  }
  .home-next-button:hover {
    background: linear-gradient(135deg, #c5ddf2 0%, #9cbbdb 30%, #7ca5cf 100%);
    border-color: #8bafcf; color: #15324d;
  }
  .home-next-button:active {
    background: linear-gradient(135deg, #b8d2eb 0%, #8daed0 30%, #6c98c4 100%);
    border-color: #7b9fc0;
  }
  .home-flow-column .home-study-content { display: flex; align-items: flex-start; justify-content: flex-start; width: 100%; padding-top: 10px; }
  .home-flow-column .home-study-content > div { width: 100%; }
  .home-flow-column .home-study-desc { display: none; }
  .home-flow-column .home-study-tags { display: none; }
  .home-flow-column .home-flow { width: 100%; margin-top: 2px; }

  /* 数据预处理页 */
  .beginner-preprocess-page { padding: 16px !important; }
  .beginner-preprocess-grid { display: grid; grid-template-columns: minmax(0, .9fr) minmax(0, 1.1fr); gap: 14px; align-items: start; }
  .beginner-preprocess-column {
    min-width: 0; padding: 18px; border: 1px solid #e8edf5; border-radius: 8px;
    background: #fff; box-shadow: 0 4px 12px rgba(42,77,125,.03);
  }
  .beginner-column-head { display: flex; align-items: flex-start; gap: 11px; padding-bottom: 12px; margin-bottom: 14px; border-bottom: 1px solid #edf1f6; }
  .beginner-column-number {
    display: inline-flex; align-items: center; justify-content: center;
    width: 30px; height: 30px; border-radius: 6px; background: var(--sd-blue-gradient);
    color: #fff; font-size: 13px; font-weight: 850;
  }
  .beginner-column-head h3 { margin: 0 0 3px; color: var(--sd-ink); font-size: 19px; font-weight: 850; }
  .beginner-column-head p { margin: 0; color: var(--sd-muted); font-size: 12px; line-height: 1.55; }
  .beginner-upload-help { display: none; margin: 0 0 12px; padding: 10px 12px; border-radius: 6px; background: var(--sd-blue-soft); color: var(--sd-blue-strong); font-size: 13px; line-height: 1.6; }
  .beginner-upload-actions { display: grid; grid-template-columns: 1fr auto; gap: 0 8px; align-items: end; }
  .beginner-upload-actions .form-group { grid-column: 1; margin: 0; }
  .beginner-upload-actions::after {
    content: '键盘按住 Ctrl 键进行多选';
    grid-column: 1; grid-row: 2; color: var(--sd-blue-strong); font-size: 15px; font-weight: 800; white-space: nowrap;
    align-self: start; transform: translateY(-2px);
  }
  .beginner-upload-actions .cancel-btn { grid-column: 2; grid-row: 1; }
  .beginner-upload-side { display: grid; gap: 7px; justify-items: start; align-self: end; }
  .beginner-upload-tip { color: var(--sd-blue-strong); font-size: 12px; font-weight: 800; white-space: nowrap; }
  .preprocess-subhead { margin: 16px 0 8px; color: var(--sd-ink); font-size: 14px; font-weight: 800; }
  .preprocess-file-list, .preprocess-doc-list { display: grid; gap: 7px; }
  .preprocess-file-item, .preprocess-doc-link {
    display: grid; grid-template-columns: minmax(0, 1fr) auto; align-items: center; gap: 10px;
    padding: 9px 10px; border: 1px solid #e8edf5; border-radius: 6px; background: #fafbfd;
  }
  .preprocess-file-item strong, .preprocess-doc-link strong { display: block; color: var(--sd-ink); font-size: 13px; font-weight: 800; }
  .preprocess-file-item span, .preprocess-doc-link span { display: block; margin-top: 2px; color: var(--sd-muted); font-size: 11px; }
  .preprocess-file-item small, .preprocess-doc-link small { color: var(--sd-blue); font-size: 11px; font-weight: 800; white-space: nowrap; }
  .preprocess-doc-link { color: inherit; text-decoration: none !important; }
  .preprocess-doc-link:hover { border-color: var(--sd-blue); background: var(--sd-blue-soft); }
  .preprocess-doc-empty { padding: 12px; border: 1px dashed #d7e5f2; border-radius: 6px; color: var(--sd-muted); font-size: 12px; text-align: center; }
  .beginner-role-grid { display: grid; grid-template-columns: 1fr 1fr; gap: 10px; }
  .beginner-role-grid .form-group { margin: 0; }
  .beginner-role-wide { grid-column: 1 / -1; }
  .covar-picker-card {
    display: block !important;
    padding: 12px 12px 10px;
    border: 1px solid #D9E6F4;
    border-radius: 10px;
    background: linear-gradient(180deg, #FFFFFF 0%, #F8FBFF 100%);
  }
  .covar-picker-card > .control-label {
    display: block !important;
    margin: 0 0 5px !important;
    color: var(--sd-ink);
    font-size: 13px;
    font-weight: 850;
  }
  .covar-picker-help {
    margin: 0 0 8px;
    color: var(--sd-muted);
    font-size: 11.5px;
    line-height: 1.45;
  }
  .covar-picker-card .selectize-control,
  .covar-picker-card .selectize-input {
    display: block !important;
    visibility: visible !important;
    opacity: 1 !important;
  }
  .covar-picker-card .selectize-control { min-height: 40px !important; }
  .covar-picker-card .selectize-input {
    min-height: 40px !important;
    border: 1px solid #C9DBEF !important;
    border-radius: 9px !important;
    background: #FFFFFF !important;
    box-shadow: none !important;
    padding: 8px 10px !important;
    font-size: 12.5px !important;
  }
  .covar-picker-card .selectize-input.focus {
    border-color: var(--sd-blue) !important;
    box-shadow: 0 0 0 3px rgba(31,115,255,.10) !important;
  }
  .covar-picker-card .selectize-input > div {
    border-radius: 7px !important;
    background: var(--sd-blue-soft) !important;
    color: var(--sd-blue-strong) !important;
    border: 1px solid #CFE0FF !important;
    font-weight: 750 !important;
  }
  .covar-picker-card .selectize-dropdown {
    z-index: 9999 !important;
    border-radius: 10px !important;
    border-color: #C9DBEF !important;
    box-shadow: 0 12px 28px rgba(42,77,125,.16) !important;
  }
  .beginner-start-wrap { margin-top: 16px; padding-top: 14px; border-top: 1px solid #edf1f6; display: flex !important; justify-content: flex-end !important; }
  .beginner-start-wrap .calc-btn { width: auto !important; padding-left: 28px !important; padding-right: 28px !important; }

  @media (max-width: 1180px) {
    .home-study-grid { grid-template-columns: 1fr; }
    .home-study-desc { min-height: 0; }
    .beginner-preprocess-grid { grid-template-columns: 1fr; }
  }
  @media (max-width: 760px) {
    .beginner-role-grid, .beginner-upload-actions { grid-template-columns: 1fr; }
    .beginner-upload-actions::after, .beginner-upload-actions .cancel-btn { grid-column: 1; }
    .beginner-role-wide { grid-column: auto; }
  }
"))


nhanes_v8_patch_style <- tags$style(HTML("
  .covar-picker-card .selectize-control.multi .selectize-input::after {
    content: '' !important;
    position: absolute !important;
    right: 12px !important;
    top: 50% !important;
    margin-top: -3px !important;
    border-left: 5px solid transparent !important;
    border-right: 5px solid transparent !important;
    border-top: 6px solid #2B3B4A !important;
    pointer-events: none !important;
    display: block !important;
  }
  .covar-picker-card .selectize-input { padding-right: 34px !important; }
  .covar-picker-card .selectize-dropdown { z-index: 99999 !important; }
  .shiny-plot-output.recalculating { position: relative !important; }
  .shiny-plot-output.recalculating::after {
    content: '正在生成图形，请稍候…';
    position: absolute;
    left: 50%; top: 50%; transform: translate(-50%, -50%);
    padding: 12px 18px;
    border-radius: 12px;
    background: rgba(31,115,255,.92);
    color: #fff;
    font-weight: 800;
    box-shadow: 0 12px 28px rgba(31,115,255,.22);
    z-index: 20;
  }
  #quality_metrics.recalculating::after {
    content: '正在计算样本质控，请稍候…';
    display: inline-block;
    margin: 12px 0;
    padding: 10px 16px;
    border-radius: 10px;
    background: linear-gradient(135deg, #4D9BFF, #1F73FF);
    color: #fff;
    font-weight: 800;
  }


  /* v11: overview export buttons inline, remove right export panels, emphasize preprocessing labels */
  .chart-variant-tabs-row {
    display: flex !important;
    align-items: center !important;
    justify-content: space-between !important;
    gap: 12px !important;
    width: 100% !important;
    margin-bottom: 10px !important;
  }
  .chart-variant-tabs-row .chart-variant-tabs {
    flex: 1 1 auto !important;
    margin: 0 !important;
  }
  .variant-tabs-actions {
    flex: 0 0 auto !important;
    display: grid !important;
    grid-template-columns: repeat(3, minmax(128px, 1fr)) !important;
    gap: 8px !important;
    align-items: center !important;
  }
  .variant-tabs-actions .download-btn {
    min-height: 34px !important;
    padding: 8px 12px !important;
    border-radius: 10px !important;
    font-size: 12.5px !important;
    font-weight: 850 !important;
    white-space: nowrap !important;
    background: linear-gradient(135deg, #63A8FF 0%, #1F73FF 100%) !important;
    border-color: #1F73FF !important;
    color: #FFFFFF !important;
    box-shadow: 0 8px 16px rgba(31,115,255,.14) !important;
  }
  .variant-tabs-actions .download-btn .glyphicon,
  .variant-tabs-actions .download-btn i { display: none !important; }
  .qc-no-side-panel, .no-side-panel {
    display: block !important;
    grid-template-columns: 1fr !important;
    min-height: 620px !important;
  }
  .qc-no-side-panel .text-preview-main,
  .no-side-panel .text-preview-main {
    width: 100% !important;
    min-height: 620px !important;
  }
  .beginner-role-grid > .form-group > label.control-label,
  .beginner-role-grid .control-label,
  .covar-picker-card > .control-label {
    font-size: 15.5px !important;
    color: #1F5FBF !important;
    font-weight: 900 !important;
    letter-spacing: .01em !important;
  }
  .beginner-role-grid select.form-control,
  .beginner-role-grid .selectize-input,
  .beginner-role-grid .form-control {
    font-size: 14px !important;
    color: #174A8B !important;
    font-weight: 720 !important;
  }
  .covar-picker-help {
    color: #426B9A !important;
    font-size: 12.3px !important;
  }
  .covar-picker-card .selectize-control.multi .selectize-input::after {
    right: 14px !important;
    border-top-color: #1F2D3D !important;
  }
  .covar-picker-card .selectize-dropdown {
    max-height: 220px !important;
    overflow-y: auto !important;
  }

  .result-discussion-clean h3 {
    margin: 4px 0 10px !important;
    color: #12315C !important;
    font-size: 18px !important;
    font-weight: 900 !important;
  }
  .result-discussion-clean p {
    white-space: pre-line !important;
    line-height: 1.85 !important;
    color: #1F3145 !important;
    font-size: 14px !important;
  }
  .covar-picker-card .selectize-dropdown[style*='display: none'] {
    display: none !important;
  }

  .discussion-export-inline {
    display: flex !important;
    justify-content: flex-end !important;
    gap: 10px !important;
    margin: 0 0 14px !important;
  }
  .discussion-export-inline .download-btn,
  .discussion-export-inline .btn {
    min-width: 150px !important;
    max-width: 220px !important;
  }

  /* 结果讨论：下载按钮与 nav-pills 同行，毛玻璃蓝 */
  .zhong-analysis-workspace { position: relative !important; }
  .result-download-row {
    position: absolute !important;
    top: 4px !important;
    right: 0 !important;
    z-index: 10 !important;
    display: flex !important;
    align-items: center !important;
    gap: 5px !important;
    height: 32px !important;
    margin: 0 !important;
  }
  .zhong-analysis-workspace > .tabbable > .nav-pills {
    padding-right: 440px !important;
  }
  .result-download-row .download-btn {
    min-height: 32px !important;
    padding: 5px 12px !important;
    font-size: 12.5px !important;
    font-weight: 650 !important;
    white-space: nowrap !important;
    border-radius: 8px !important;
    border: 1px solid rgba(63, 115, 200, 0.2) !important;
    background: linear-gradient(135deg, rgba(220, 235, 255, 0.92), rgba(200, 222, 255, 0.82)) !important;
    color: #1a3a5c !important;
    box-shadow: 0 1px 3px rgba(63, 115, 200, 0.08) !important;
    text-decoration: none !important;
  }
  .result-download-row .download-btn:hover {
    border-color: #3f73c8 !important;
    background: linear-gradient(135deg, rgba(200, 225, 255, 0.95), rgba(180, 210, 255, 0.88)) !important;
    color: #1f5fbf !important;
    transform: none !important;
  }

  @media (max-width: 1100px) {
    .chart-variant-tabs-row { flex-direction: column !important; align-items: stretch !important; }
    .variant-tabs-actions { grid-template-columns: 1fr !important; width: 100% !important; }
  }
"))

ui <- fluidPage(
  tags$head(
    tags$title("NHANES分析工具"),
    style_block,
    statdesc_style_block,
    zhong_final_alignment_style,
    nhanes_clean_refactor_style,
    nhanes_v8_patch_style,
    tags$script(HTML("
      Shiny.addCustomMessageHandler('clearFileInput', function(id) {
        var root = document.getElementById(id);
        if (!root) return;
        var file = root.querySelector('input[type=\"file\"]');
        if (file) {
          file.value = '';
          file.dispatchEvent(new Event('change', { bubbles: true }));
        }
        var progress = root.querySelector('.progress');
        if (progress) progress.style.display = 'none';
        var name = root.querySelector('.form-control');
        if (name && name.value !== undefined) name.value = '';
      });
    ")),
    statdesc_sync_script
  ),
  div(
    class = "app-shell",
    side_nav_ui(),
    div(
      class = "hero",
      div(
        div(class = "hero-kicker", "NHANES CLINICAL"),
        div(class = "hero-title", "Nhanes数据库全流程"),
        div(class = "hero-subtitle", "先查变量，再取数据；把清洗、图表和写作放在同一条研究路径里。"),
        div(soft_badge("Doc 查变量", "badge-mint"), soft_badge("XPT 放数据", "badge-lilac"), soft_badge("权重要对齐", "badge-sky")),
        div(
          class = "hero-actions",
          hero_action("hero_start", "开始找数", "去数据下载", "primary"),
          hero_action("hero_path", "看全流程", "四步路线", "secondary"),
          hero_action("hero_demo", "查看结果", "图表与报告", "secondary")
        )
      ),
      div(
        class = "hero-stats",
        div(class = "hero-stat", div(class = "num", "1999-"), div(class = "label", "可追溯")),
        div(class = "hero-stat", div(class = "num", "5 类"), div(class = "label", "核心模块")),
        div(class = "hero-stat", div(class = "num", "SEQN"), div(class = "label", "跨表合并")),
        div(class = "hero-stat", div(class = "num", "Table 1"), div(class = "label", "基线表"))
      )
    ),
    div(class = "difficulty", HTML("<strong>先定题，再取数。</strong>人群、变量、周期和权重对齐，后面的清洗和结果才有意义。")),

    tabsetPanel(
      id = "main_tab",
      type = "pills",

      tabPanel(
        "STEP 01 数据下载",
        div(
          class = "soft-card home-download-page",
          div(
            class = "home-study-grid",
            home_bmi_hypertension_column(),
            home_multicycle_diabetes_column(),
            home_research_flow_column()
          )
        )
      ),

      tabPanel(
        "STEP 02 数据预处理",
        div(
          class = "soft-card beginner-preprocess-page",
          div(
            class = "beginner-preprocess-grid",
            div(
              class = "beginner-preprocess-column",
              div(class = "beginner-column-head",
                span(class = "beginner-column-number", "01"),
                div(h3("批量上传数据"))
              ),
              p(class = "beginner-upload-help", "无需提前合并。系统会识别周期和模块，并按 SEQN 自动处理。"),
              div(
                class = "beginner-upload-actions",
                fileInput(
                  "user_files",
                  "选择 XPT / CSV / TXT",
                  accept = c(".csv", ".txt", ".xpt"),
                  multiple = TRUE,
                  buttonLabel = "选择文件",
                  placeholder = "未选择文件"
                ),
                actionButton("cancel_upload", "清空", class = "btn secondary-btn cancel-btn")
              ),
              uiOutput("upload_status_ui"),
              uiOutput("upload_guidance_ui"),
              div(class = "preprocess-subhead", "已识别文件"),
              uiOutput("beginner_file_summary_ui")
            ),
            div(
              class = "beginner-preprocess-column",
              div(class = "beginner-column-head",
                span(class = "beginner-column-number", "02"),
                div(h3("确认研究变量"))
              ),
              uiOutput("beginner_role_inputs_ui"),
              div(class = "preprocess-subhead", "不确定变量含义？查看官方 Doc"),
              uiOutput("official_doc_ui"),
              uiOutput("data_error_ui"),
              uiOutput("beginner_start_ui")
            )
          )
        )
      ),

      tabPanel(
        "STEP 03 结果",
        div(class = "soft-card analysis-page-card zhong-clean-page",
          uiOutput("analysis_workspace_ui")
        )
      )
    )
  )
)
server <- function(input, output, session) {
  analysis_state <- reactiveVal(NULL)
  analysis_error <- reactiveVal(NULL)
  upload_canceled <- reactiveVal(FALSE)
  upload_status <- reactiveVal(list(state = "idle", message = "未上传文件"))
  merged_state <- reactiveVal(NULL)
  role_state <- reactiveVal(NULL)

  output$figure_recipe_table <- compact_table(figure_recipe_catalog())
  output$interpretation_map_table <- compact_table(report_interpretation_map())

  output$journal_table <- compact_table(data.frame(
    方向 = c("内分泌/营养", "公共卫生", "心理/行为", "代谢/心血管", "高分目标"),
    期刊 = c("Frontiers in Endocrinology / Frontiers in Nutrition", "BMC Public Health / Frontiers in Public Health", "Journal of Affective Disorders / Sleep Medicine", "Lipids in Health and Disease / Cardiovascular Diabetology", "Diabetes Care / Hypertension"),
    写作重点 = c("变量定义清楚，RCS 和敏感性分析完整", "权重与抽样设计说明充分", "问卷变量需解释偏倚和量表定义", "机制解释和临床意义要扎实", "选题需要更强创新性和外部验证"),
    stringsAsFactors = FALSE
  ))
  output$title_templates_table <- compact_table(title_templates())
  output$reference_papers_table <- compact_table(reference_papers())
  output$submission_checklist_table <- compact_table(submission_checklist())
  output$resource_catalog_table <- compact_table(download_resource_catalog())


  observeEvent(input$side_nav, {
    req(input$side_nav)
    updateTabsetPanel(session, "main_tab", selected = input$side_nav)
    session$sendCustomMessage("syncSideNav", input$side_nav)
  }, ignoreInit = TRUE)

  observeEvent(input$go_preprocess, {
    updateTabsetPanel(session, "main_tab", selected = "STEP 02 数据预处理")
    session$sendCustomMessage("syncSideNav", "STEP 02 数据预处理")
  }, ignoreInit = TRUE)
  observeEvent(input$hero_start, {
    updateTabsetPanel(session, "main_tab", selected = "STEP 01 数据下载")
    session$sendCustomMessage("syncSideNav", "STEP 01 数据下载")
  }, ignoreInit = TRUE)
  observeEvent(input$hero_demo, {
    updateTabsetPanel(session, "main_tab", selected = "STEP 03 结果")
    session$sendCustomMessage("syncSideNav", "STEP 03 结果")
  }, ignoreInit = TRUE)
  observeEvent(input$go_results, {
    updateTabsetPanel(session, "main_tab", selected = "STEP 03 结果")
    session$sendCustomMessage("syncSideNav", "STEP 03 结果")
  }, ignoreInit = TRUE)
  observeEvent(input$hero_path, {
    showModal(modalDialog(
      title = "NHANES流程",
      div(
        class = "learning-rail",
        path_card("01", "下载", "Doc 核变量，XPT 做分析。"),
        path_card("02", "清洗", "SEQN 合并，检查缺失。"),
        path_card("03", "结果", "Table 1、模型、图表和结果讨论。")
      ),
      easyClose = TRUE,
      footer = modalButton("关闭"),
      size = "l"
    ))
  }, ignoreInit = TRUE)

  clear_analysis <- function() {
    analysis_state(NULL)
    analysis_error(NULL)
  }
  clear_upload_state <- function() {
    merged_state(NULL)
    role_state(NULL)
  }
  set_upload_status <- function(state, message) {
    upload_status(list(state = state, message = message))
  }
  observeEvent(input$user_files, {
    if (is.null(input$user_files) || nrow(input$user_files) == 0) {
      clear_analysis()
      return(invisible(NULL))
    }
    upload_canceled(FALSE)
    clear_analysis()
    clear_upload_state()
    tryCatch({
      files <- read_uploaded_files(input$user_files$datapath, input$user_files$name)
      prepared <- prepare_nhanes_upload(files)
      raw <- c(prepared, list(label = "批量上传数据"))
      merged_state(raw)
      status_type <- if (length(raw$issues) > 0) "warning" else "success"
      set_upload_status(status_type, paste0(
        "已读取 ", nrow(input$user_files), " 个文件，",
        format(nrow(raw$data), big.mark = ","), " 行。请在右侧确认变量。"
      ))
      showNotification("上传成功", type = "message", duration = 2)
    }, error = function(err) {
      clear_upload_state()
      set_upload_status("warning", paste0("暂时无法处理这些文件：", conditionMessage(err)))
      showNotification("请检查文件组合", type = "warning", duration = 3)
    })
  }, ignoreInit = FALSE)
  observeEvent(input$min_age, clear_analysis(), ignoreInit = TRUE)
  observeEvent(input$cancel_upload, {
    upload_canceled(TRUE)
    clear_analysis()
    clear_upload_state()
    set_upload_status("cancel", "已清空，请重新选择文件。")
    session$sendCustomMessage("clearFileInput", "user_files")
    showNotification("已清空", type = "message", duration = 2)
  }, ignoreInit = TRUE)

  raw_dataset <- reactive({
    stored <- merged_state()
    if (!is.null(stored) && !is.null(stored$data) && !isTRUE(upload_canceled())) return(stored)
    req(!isTRUE(upload_canceled()))
    req(input$user_files)
    files <- read_uploaded_files(input$user_files$datapath, input$user_files$name)
    c(prepare_nhanes_upload(files), list(label = "批量上传数据"))
  })

  run_current_analysis <- function() {
    tryCatch({
      if (isTRUE(upload_canceled()) || is.null(merged_state())) {
        analysis_state(NULL)
        analysis_error("请先批量上传本次研究需要的数据文件。")
        return(invisible(NULL))
      }
      raw <- raw_dataset()
      roles <- role_state()
      if (is.null(roles)) {
        roles <- role_defaults_for(raw$data)
        roles$labels <- variable_labels_for(names(raw$data))
      }
      result <- tryCatch(
        analyze_nhanes_roles(raw$data, roles, input$min_age %||% 18),
        error = function(err) {
          if (grepl("关键变量完整", conditionMessage(err), fixed = TRUE)) {
            stop("当前变量没有形成可分析样本，请核对右侧选择或官方 Doc。", call. = FALSE)
          }
          stop(err)
        }
      )
      analysis_state(result)
      analysis_error(NULL)
      set_upload_status("success", paste0("已确认变量并完成分析：", result$clean$exposure_label, " → ", result$clean$outcome_label, "；分析样本 ", result$clean$analysis_n, " 人。"))
      showNotification("分析完成，正在进入结果页", type = "message", duration = 3)
      updateTabsetPanel(session, "main_tab", selected = "STEP 03 结果")
      session$sendCustomMessage("syncSideNav", "STEP 03 结果")
    }, error = function(err) {
      analysis_state(NULL)
      analysis_error(conditionMessage(err))
    })
  }

  observeEvent(input$run_analysis, {
    tryCatch({
      raw <- raw_dataset()
      defaults <- role_defaults_for(raw$data)
      roles <- defaults
      if (nzchar(input$role_exposure %||% "")) roles$exposure <- input$role_exposure
      if (nzchar(input$role_outcome %||% "")) roles$outcome <- input$role_outcome
      roles$covars <- input$role_covars %||% defaults$covars
      roles$exposure_mode <- "auto"
      roles$outcome_mode <- "auto"
      roles$labels <- variable_labels_for(names(raw$data))
      readiness <- analysis_readiness(raw$data, roles)
      if (!isTRUE(readiness$ok)) {
        analysis_error(readiness$message)
        return(invisible(NULL))
      }
      role_state(roles)
      run_current_analysis()
    }, error = function(err) {
      analysis_state(NULL)
      analysis_error(paste0("暂时不能开始分析：", conditionMessage(err)))
    })
  }, ignoreInit = TRUE)

  result <- reactive({
    req(analysis_state())
    analysis_state()
  })

  output$data_error_ui <- renderUI({
    err <- analysis_error()
    if (is.null(err)) return(NULL)
    div(
      class = "tip-box warning",
      div(class = "tip-title", "暂未生成分析结果"),
      div(class = "tip-body", err)
    )
  })

  output$upload_status_ui <- renderUI({
    st <- upload_status()
    div(class = paste("upload-status", st$state), st$message)
  })

  output$upload_guidance_ui <- renderUI({
    raw <- merged_state()
    if (is.null(raw) || length(raw$issues %||% character(0)) == 0) return(NULL)
    div(
      class = "tip-box warning",
      div(class = "tip-title", "已安全跳过不能直接合并的文件"),
      tags$ul(lapply(raw$issues, tags$li))
    )
  })

  output$beginner_file_summary_ui <- renderUI({
    raw <- merged_state()
    beginner_file_cards(raw$files %||% NULL)
  })

  output$official_doc_ui <- renderUI({
    raw <- merged_state()
    official_doc_cards(raw$files %||% NULL)
  })

  output$beginner_role_inputs_ui <- renderUI({
    raw <- tryCatch(raw_dataset(), error = function(e) NULL)
    if (is.null(raw)) {
      return(div(
        class = "preprocess-doc-empty",
        "请先在左侧上传文件，系统会自动识别可用变量。"
      ))
    }
    defaults <- role_state() %||% role_defaults_for(raw$data)
    div(
      class = "beginner-role-grid",
      selectInput(
        "role_exposure",
        "研究因素（暴露）",
        choices = variable_choice_vector(
          raw$data,
          columns = analysis_candidate_columns(raw$data)
        ),
        selected = defaults$exposure %||% "",
        selectize = FALSE
      ),
      selectInput(
        "role_outcome",
        "研究结局",
        choices = outcome_choice_vector(raw$data),
        selected = defaults$outcome %||% "",
        selectize = FALSE
      ),
      div(
        class = "beginner-role-wide covar-picker-card",
        tags$label(class = "control-label", `for` = "role_covars", "需要校正的因素（协变量）"),
        div(class = "covar-picker-help", "可多选；建议纳入年龄、性别、BMI、吸烟、合并症、用药、抽样权重相关变量等。"),
        selectizeInput(
          "role_covars",
          label = NULL,
          choices = variable_choice_vector(
            raw$data,
            empty = FALSE,
            columns = analysis_candidate_columns(raw$data)
          ),
          selected = defaults$covars %||% character(0),
          multiple = TRUE,
          options = list(
            placeholder = "点击选择一个或多个协变量",
            plugins = list("remove_button"),
            closeAfterSelect = TRUE,
            maxOptions = 5000,
            persist = FALSE
          )
        )
      ),
      numericInput(
        "min_age",
        "最低年龄",
        value = 18,
        min = 0,
        max = 100,
        step = 1
      )
    )
  })

  output$beginner_start_ui <- renderUI({
    raw <- tryCatch(raw_dataset(), error = function(e) NULL)
    roles <- if (is.null(raw)) NULL else role_state() %||% role_defaults_for(raw$data)
    if (!is.null(roles)) {
      if (nzchar(input$role_exposure %||% "")) roles$exposure <- input$role_exposure
      if (nzchar(input$role_outcome %||% "")) roles$outcome <- input$role_outcome
    }
    readiness <- if (is.null(raw)) {
      list(ok = FALSE, message = "请先上传 NHANES 官网下载的 XPT 文件。")
    } else {
      analysis_readiness(raw$data, roles)
    }
    div(
      class = "beginner-start-wrap",
      p(class = "home-study-note", readiness$message),
      if (!isTRUE(readiness$ok)) {
        tags$button(
          type = "button",
          class = "btn calc-btn",
          disabled = "disabled",
          "暂不能开始分析"
        )
      } else {
        actionButton("run_analysis", "开始分析", class = "btn calc-btn")
      }
    )
  })

  output$analysis_empty_ui <- renderUI({
    if (!is.null(analysis_state())) return(NULL)
    empty_state("暂无结果", "上传文件并确认变量后，这里会显示质控、表格、模型和图。")
  })

  output$analysis_downloads_ui <- renderUI({
    if (is.null(analysis_state())) return(NULL)
    div(
      class = "download-row compact-result-downloads",
      downloadButton("download_clean_data", "清洗后数据 CSV", class = "download-btn"),
      downloadButton("download_clean_report", "清洗报告 TXT", class = "download-btn")
    )
  })

  output$analysis_workspace_ui <- renderUI({
    if (is.null(analysis_state())) {
      return(empty_state("暂无结果", "先在 STEP 02 上传 DEMO 和目标模块，再确认变量。"))
    }
    div(
      class = "analysis-workspace zhong-analysis-workspace",
      div(
        class = "result-download-row",
        resource_button("download_table1", "基线表"),
        resource_button("download_model", "三模型表"),
        resource_button("download_sensitivity", "敏感性表"),
        resource_button("download_causal", "因果推断"),
        resource_button("download_bkmr", "BKMR"),
        resource_button("download_mediation", "中介分析"),
        resource_button("download_analysis_report", "分析报告")
      ),
      tabsetPanel(
        id = "analysis_tab",
        type = "pills",
        tabPanel(
          "数据质控",
          variant_tabs("overview", list(
            list(id = "ov_missing", label = "变量完整率", body = chart_card(
              "missingness", "missingness_plot", controls = c("width", "height", "bar", "alpha", "color_a"),
              title_placeholder = "变量完整率", defaults = list(width = 860, height = 700, bar = 0.66, alpha = 0.96, color_a = "#1F73FF")
            )),
            list(id = "ov_flow", label = "筛选流程", body = chart_card(
              "flow", "flow_plot", controls = c("width", "height"), title_placeholder = "Figure 1. NHANES participant selection flow",
              defaults = list(width = 960, height = 1000)
            )),
            list(id = "ov_quality", label = "样本质控", body = div(
              class = "text-workbench qc-horizontal qc-no-side-panel",
              div(class = "text-preview-main",
                div(class = "variant-body variant-body-text qc-panel-left",
                  uiOutput("quality_metrics"),
                  uiOutput("method_note_ui")
                )
              )
            ))
          ), actions = tagList(
            resource_button("download_clean_data", "清洗后数据 CSV"),
            resource_button("download_clean_report", "清洗报告 TXT")
          ))
        ),
        tabPanel(
          "可视化",
          variant_tabs("viz", list(
            list(id = "viz_dist", label = "暴露分布图", body = chart_card(
              "distribution", "distribution_plot",
              settings_panel = uiOutput("distribution_settings_ui")
            )),
            list(id = "viz_ladder", label = "逐步校正森林图", body = chart_card(
              "model_plot", "model_ladder_plot", controls = c("width", "height", "point", "line", "color_a", "color_b"),
              title_placeholder = "逐步校正森林图", defaults = list(width = 860, height = 700, color_a = "#2F7775", color_b = "#D95F33")
            )),
            list(id = "viz_prev", label = "加权比例图", body = chart_card(
              "prevalence", "prevalence_plot", controls = c("width", "height", "bar", "alpha", "point", "line", "color_a", "color_b"),
              title_placeholder = "加权比例图", defaults = list(width = 860, height = 700, bar = 0.58, alpha = 0.92, color_a = "#2F7775", color_b = "#D95F33")
            )),
            list(id = "viz_rcs", label = "RCS 曲线", body = chart_card(
              "rcs", "rcs_plot", controls = c("width", "height", "alpha", "line", "color_a", "color_b"),
              title_placeholder = "RCS 曲线", defaults = list(width = 860, height = 700, alpha = 0.22, color_a = "#F4C3A1", color_b = "#C44E2B")
            )),
            list(id = "viz_forest", label = "森林图", body = chart_card(
              "forest", "forest_plot", controls = c("width", "height", "point", "line", "color_a", "color_b"),
              title_placeholder = "森林图", defaults = list(width = 860, height = 720, color_a = "#2F7775", color_b = "#D95F33")
            )),
            list(id = "viz_balance", label = "协变量平衡图", body = chart_card(
              "balance", "balance_plot", controls = c("width", "height", "point", "line", "color_a", "color_b"),
              title_placeholder = "协变量平衡图", defaults = list(width = 860, height = 720, color_a = "#2F7775", color_b = "#D95F33")
            )),
            list(id = "viz_weight", label = "权重分布图", body = chart_card(
              "weight", "weight_plot", controls = c("width", "height", "alpha", "line", "color_a", "color_b"),
              title_placeholder = "权重分布图", defaults = list(width = 860, height = 700, alpha = 0.28, color_a = "#2F7775", color_b = "#D95F33")
            )),
            list(id = "viz_trend", label = "暴露分层趋势图", body = chart_card(
              "trend", "trend_plot", controls = c("width", "height", "point", "line", "color_a", "color_b"),
              title_placeholder = "暴露分层趋势图", defaults = list(width = 860, height = 700, color_a = "#2F7775", color_b = "#D95F33")
            ))
          ))
        ),
        tabPanel(
          "结果讨论",
          variant_tabs("discussion", list(
            list(id = "disc_table1", label = "基线表", body = div(
              class = "text-workbench no-side-panel",
              div(class = "text-preview-main",
                div(class = "variant-body variant-body-text", div(class = "table-scroll", tableOutput("table1")))
              )
            )),
            list(id = "disc_model", label = "三模型表", body = div(
              class = "text-workbench no-side-panel",
              div(class = "text-preview-main",
                div(class = "variant-body variant-body-text", div(class = "table-scroll", tableOutput("model_table")))
              )
            )),
            list(id = "disc_sens", label = "敏感性表", body = div(
              class = "text-workbench no-side-panel",
              div(class = "text-preview-main",
                div(class = "variant-body variant-body-text", div(class = "table-scroll", tableOutput("sensitivity_table")))
              )
            )),
            list(id = "disc_adv", label = "因果 / BKMR / 中介", body = div(
              class = "text-workbench no-side-panel",
              div(class = "text-preview-main",
                div(class = "variant-body variant-body-text two-table-pane",
                  div(class = "table-scroll", tableOutput("causal_table")),
                  div(class = "table-scroll", tableOutput("bkmr_table")),
                  div(class = "table-scroll", tableOutput("mediation_table"))
                )
              )
            )),
            list(id = "disc_text", label = "结果讨论", body = div(
              class = "text-workbench no-side-panel",
              div(class = "text-preview-main",
                div(class = "writing-pane discussion-preview", uiOutput("interpretation_ui"))
              )
            ))
          ))
        )
      )
    )
  })
  output$quality_metrics <- renderUI({
    r <- analysis_state()
    if (is.null(r)) {
      return(empty_state("等待数据", "上传练习数据或自己的文件后显示质控。"))
    }
    clean <- r$clean
    div(class = "metric-grid",
      metric_card("原始样本量", clean$raw_n, raw_dataset()$label),
      metric_card("成人样本量", clean$adult_n, paste0("年龄 >= ", input$min_age %||% 18)),
      metric_card("进入分析", clean$analysis_n, "关键变量完整"),
      metric_card("关键缺失", clean$missing_n, "成人样本中被排除")
    )
  })

  output$method_note_ui <- renderUI({
    r <- analysis_state()
    if (is.null(r)) return(NULL)
    div(class = "tip-box info", r$method_note)
  })

  output$cleaning_report_ui <- renderUI({
    r <- analysis_state()
    if (is.null(r)) return(NULL)
    clean <- r$clean
    div(
      class = "report-panel",
      h4("清洗报告"),
      div(
        class = "report-grid",
        div(class = "report-pill", div(class = "k", "原始样本"), div(class = "v", clean$raw_n)),
        div(class = "report-pill", div(class = "k", "成人样本"), div(class = "v", clean$adult_n)),
        div(class = "report-pill", div(class = "k", "分析样本"), div(class = "v", clean$analysis_n)),
        div(class = "report-pill", div(class = "k", "缺失排除"), div(class = "v", clean$missing_n))
      ),
      div(
        class = "download-row",
        downloadButton("download_clean_data_step3", "清洗后数据 CSV", class = "download-btn"),
        downloadButton("download_clean_report_step3", "清洗报告 TXT", class = "download-btn"),
        actionButton("go_results", "进入图表与报告", class = "btn calc-btn")
      )
    )
  })

  output$table1 <- compact_table(result()$table1)
  output$flow_table <- compact_table(result()$flow)
  output$flow_table_analysis <- compact_table(result()$flow)
  output$model_table <- compact_table(result()$model$table)
  output$forest_table <- compact_table(result()$forest[, c("亚组", "N", "OR (95% CI)")])
  output$sensitivity_table <- compact_table(result()$sensitivity)
  output$causal_table <- compact_table(result()$causal)
  output$bkmr_table <- compact_table(result()$bkmr)
  output$mediation_table <- compact_table(result()$mediation)

  output$distribution_settings_ui <- renderUI({
    r <- tryCatch(result(), error = function(e) NULL)
    is_cat <- isTRUE(r$clean$exposure_categorical %||% FALSE)
    if (is_cat) {
      chart_settings_panel(
        "distribution",
        controls = c("width", "height", "bar", "alpha", "color_a", "color_b"),
        title_placeholder = "暴露分布图",
        defaults = list(width = 860, height = 700, bar = 0.62, alpha = 0.88, color_a = "#86B6F6", color_b = "#E07A5F")
      )
    } else {
      chart_settings_panel(
        "distribution",
        controls = c("width", "height", "alpha", "line", "color_a", "color_b"),
        title_placeholder = "暴露分布图",
        defaults = list(width = 860, height = 700, alpha = 0.25, line = 1, color_a = "#2F7775", color_b = "#D95F33")
      )
    }
  })

  # 读取某图右侧参数面板的当前设置，组装为 draw_* 的 style 列表。
  chart_style <- function(prefix) {
    list(
      theme = input[[paste0("sty_", prefix, "_theme")]] %||% "期刊蓝绿",
      title = input[[paste0("sty_", prefix, "_title")]] %||% "",
      width_px = input[[paste0("sty_", prefix, "_width")]],
      height_px = input[[paste0("sty_", prefix, "_height")]],
      bar_width = input[[paste0("sty_", prefix, "_bar")]],
      alpha = input[[paste0("sty_", prefix, "_alpha")]],
      point_size = input[[paste0("sty_", prefix, "_point")]],
      line_width = input[[paste0("sty_", prefix, "_line")]],
      color_a = input[[paste0("sty_", prefix, "_color_a")]],
      color_b = input[[paste0("sty_", prefix, "_color_b")]]
    )
  }

  chart_style_reactive <- function(prefix, delay = 160) {
    debounce(reactive(chart_style(prefix)), millis = delay)
  }

  flow_style_r <- chart_style_reactive("flow")
  missingness_style_r <- chart_style_reactive("missingness")
  distribution_style_r <- chart_style_reactive("distribution")
  model_style_r <- chart_style_reactive("model_plot")
  prevalence_style_r <- chart_style_reactive("prevalence")
  rcs_style_r <- chart_style_reactive("rcs")
  forest_style_r <- chart_style_reactive("forest")
  balance_style_r <- chart_style_reactive("balance")
  weight_style_r <- chart_style_reactive("weight")
  trend_style_r <- chart_style_reactive("trend")

  output$flow_plot <- renderPlot(draw_flow_plot(result(), style = flow_style_r()), res = 160,
    width = function() { as.numeric(flow_style_r()$width_px %||% 960) },
    height = function() { as.numeric(flow_style_r()$height_px %||% 1000) })
  output$missingness_plot <- renderPlot(draw_missingness_plot(result(), preview = TRUE, style = missingness_style_r()), res = 160,
    width = function() { as.numeric(missingness_style_r()$width_px %||% 860) },
    height = function() { as.numeric(missingness_style_r()$height_px %||% 700) })
  output$distribution_plot <- renderPlot(draw_exposure_distribution_plot(result(), preview = TRUE, style = distribution_style_r()), res = 160,
    width = function() { as.numeric(distribution_style_r()$width_px %||% 860) },
    height = function() { as.numeric(distribution_style_r()$height_px %||% 700) })
  output$model_ladder_plot <- renderPlot(draw_model_ladder_plot(result(), preview = TRUE, style = model_style_r()), res = 160,
    width = function() { as.numeric(model_style_r()$width_px %||% 860) },
    height = function() { as.numeric(model_style_r()$height_px %||% 700) })
  output$prevalence_plot <- renderPlot(draw_prevalence_plot(result(), preview = TRUE, style = prevalence_style_r()), res = 160,
    width = function() { as.numeric(prevalence_style_r()$width_px %||% 860) },
    height = function() { as.numeric(prevalence_style_r()$height_px %||% 700) })
  output$rcs_plot <- renderPlot(draw_rcs_plot(result(), preview = TRUE, style = rcs_style_r()), res = 160,
    width = function() { as.numeric(rcs_style_r()$width_px %||% 860) },
    height = function() { as.numeric(rcs_style_r()$height_px %||% 700) })
  output$forest_plot <- renderPlot(draw_forest_plot(result(), preview = TRUE, style = forest_style_r()), res = 160,
    width = function() { as.numeric(forest_style_r()$width_px %||% 860) },
    height = function() { as.numeric(forest_style_r()$height_px %||% 720) })
  output$balance_plot <- renderPlot(draw_balance_plot(result(), preview = TRUE, style = balance_style_r()), res = 160,
    width = function() { as.numeric(balance_style_r()$width_px %||% 860) },
    height = function() { as.numeric(balance_style_r()$height_px %||% 720) })
  output$weight_plot <- renderPlot(draw_weight_plot(result(), preview = TRUE, style = weight_style_r()), res = 160,
    width = function() { as.numeric(weight_style_r()$width_px %||% 860) },
    height = function() { as.numeric(weight_style_r()$height_px %||% 700) })
  output$trend_plot <- renderPlot(draw_trend_plot(result(), preview = TRUE, style = trend_style_r()), res = 160,
    width = function() { as.numeric(trend_style_r()$width_px %||% 860) },
    height = function() { as.numeric(trend_style_r()$height_px %||% 700) })

  lapply(c("flow_plot", "missingness_plot", "distribution_plot", "model_ladder_plot", "prevalence_plot", "rcs_plot", "forest_plot", "balance_plot", "weight_plot", "trend_plot", "table1", "model_table", "sensitivity_table", "causal_table", "bkmr_table", "mediation_table", "quality_metrics", "method_note_ui", "interpretation_ui"), function(id) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  })

  output$rcs_interpret_ui <- renderUI({
    r <- result()
    if (isTRUE(r$rcs$ok)) {
      HTML(paste0("<strong>RCS 解读：</strong>P for non-linearity = ", fmt_p(r$rcs$p_non_linear), "。曲线展示的是以中位数暴露水平为参照的 OR 变化，正式投稿建议用 <code>survey</code> + <code>rms</code> 或 replicate weights 复核。"))
    } else {
      HTML("<strong>RCS 解读：</strong>当前数据的暴露取值或样本量不足，暂不建议报告 RCS。")
    }
  })

  output$interpretation_ui <- renderUI({
    div(
      class = "template-box result-discussion-clean",
      tags$h3("结果讨论"),
      tags$p(paste(result()$interpretation, collapse = "\n\n")),
      tags$p(paste(
        "【写作展开建议】结果部分可以按“样本纳入、基线特征、主模型、非线性/亚组/敏感性分析”的顺序组织。先说明最终分析样本量和关键缺失排除，再把完全校正模型作为主结论，其余模型用于体现调整后结果是否稳定。",
        "【讨论重点】讨论部分建议先概括主要发现，再结合既往文献和可能机制解释方向；如果 OR 接近 1，即使 P 值显著，也应同时说明效应量大小和临床意义，避免把统计学显著直接写成重要临床影响。",
        "【边界说明】NHANES 横断面分析不能确认时间先后，也不能直接推断因果。正式论文中应说明残余混杂、自报变量偏倚、特殊缺失编码、权重/PSU/strata 和多周期权重处理带来的限制。",
        sep = "\n\n"
      )),
      tags$h3("论文表述提醒"),
      tags$p(paste(c(
        result()$paper$pitfalls,
        "结果表述不要只写 P 值；请同时报告 OR、95% CI、效应方向、效应量大小，以及模型调整层级。",
        "RCS、亚组和敏感性分析应服务于主结论：RCS 用于提示形态，亚组用于探索一致性，敏感性分析用于验证稳健性。",
        "投稿前请回到 CDC Doc/codebook 复核变量定义、单位、特殊缺失编码、权重适用范围和多周期合并规则。"
      ), collapse = "\n\n"))
    )
  })

  output$pitfalls_ui <- renderUI(bullet_list(result()$paper$pitfalls))

  output$download_analysis_code <- downloadHandler(
    filename = function() "nhanes_analysis.R",
    content = function(file) writeLines(make_analysis_code(), file, useBytes = TRUE)
  )
  output$download_clean_data <- downloadHandler(
    filename = function() "nhanes_clean_analysis_ready.csv",
    content = function(file) write_csv_excel(result()$clean$analysis, file)
  )
  output$download_clean_data_step3 <- downloadHandler(
    filename = function() "nhanes_clean_analysis_ready.csv",
    content = function(file) write_csv_excel(result()$clean$analysis, file)
  )
  output$download_clean_report <- downloadHandler(
    filename = function() "nhanes_cleaning_report.txt",
    content = function(file) writeLines(clean_report_lines(result()), file, useBytes = TRUE)
  )
  output$download_clean_report_step3 <- downloadHandler(
    filename = function() "nhanes_cleaning_report.txt",
    content = function(file) writeLines(clean_report_lines(result()), file, useBytes = TRUE)
  )
  output$download_analysis_report <- downloadHandler(
    filename = function() "nhanes_analysis_report.txt",
    content = function(file) writeLines(analysis_report_lines(result()), file, useBytes = TRUE)
  )
  output$download_table1 <- downloadHandler(
    filename = function() "nhanes_table1.csv",
    content = function(file) write_csv_excel(result()$table1, file)
  )
  output$download_model <- downloadHandler(
    filename = function() "nhanes_model_ladder.csv",
    content = function(file) write_csv_excel(result()$model$table, file)
  )
  output$download_sensitivity <- downloadHandler(
    filename = function() "nhanes_sensitivity.csv",
    content = function(file) write_csv_excel(result()$sensitivity, file)
  )
  output$download_causal <- downloadHandler(
    filename = function() "nhanes_causal_ipw_teaching.csv",
    content = function(file) write_csv_excel(result()$causal, file)
  )
  output$download_bkmr <- downloadHandler(
    filename = function() "nhanes_bkmr_precheck.csv",
    content = function(file) write_csv_excel(result()$bkmr, file)
  )
  output$download_mediation <- downloadHandler(
    filename = function() "nhanes_mediation_teaching.csv",
    content = function(file) write_csv_excel(result()$mediation, file)
  )
  output$download_interpretation <- downloadHandler(
    filename = function() "nhanes_result_interpretation.txt",
    content = function(file) writeLines(result()$interpretation, file, useBytes = TRUE)
  )
  # 为每张图注册 PNG/SVG/TIFF/PDF 四种下载，文件名带格式后缀，并应用右侧参数面板的当前样式。
  # 下载使用出版级（非预览）版本，但用户在面板里设置的标题/主题/外观会一并应用。
  register_chart_downloads <- function(prefix, draw_fn, basename, width = 2400, height = 1600) {
    fmts <- chart_download_formats()
    has_preview <- "preview" %in% names(formals(draw_fn))
    for (k in names(fmts)) {
      local({
        fmt <- k
        ext <- fmts[[k]]$ext
        out_id <- paste0("download_", prefix, "_", fmt)
        output[[out_id]] <- downloadHandler(
          filename = function() paste0(basename, ".", ext),
          content = function(file) {
            open_plot_device_fmt(file, fmt = fmt, width = width, height = height, res = 360)
            on.exit(grDevices::dev.off(), add = TRUE)
            if (has_preview) {
              draw_fn(result(), preview = FALSE, style = chart_style(prefix))
            } else {
              draw_fn(result(), style = chart_style(prefix))
            }
          }
        )
      })
    }
  }

  register_chart_downloads("flow", draw_flow_plot, "nhanes_participant_flow", width = 2400, height = 2500)
  register_chart_downloads("missingness", draw_missingness_plot, "nhanes_variable_completeness")
  register_chart_downloads("distribution", draw_exposure_distribution_plot, "nhanes_exposure_distribution")
  register_chart_downloads("model_plot", draw_model_ladder_plot, "nhanes_model_ladder")
  register_chart_downloads("prevalence", draw_prevalence_plot, "nhanes_weighted_prevalence")
  register_chart_downloads("rcs", draw_rcs_plot, "nhanes_rcs_curve")
  register_chart_downloads("forest", draw_forest_plot, "nhanes_subgroup_forest", width = 2400, height = 1800)
  register_chart_downloads("balance", draw_balance_plot, "nhanes_covariate_balance")
  register_chart_downloads("weight", draw_weight_plot, "nhanes_weight_distribution")
  register_chart_downloads("trend", draw_trend_plot, "nhanes_exposure_trend")
  output$download_template <- downloadHandler(
    filename = function() "nhanes_manuscript_template.txt",
    content = function(file) {
      paper <- result()$paper
      lines <- c(
        paste0("Title: ", paper$title), "",
        "Title patterns", capture.output(print(title_templates(), row.names = FALSE)), "",
        "Abstract", paper$abstract, "",
        "Methods", paper$methods, "",
        "Results", paper$results, "",
        "Discussion", discussion_template(), "",
        "Pitfalls", paste0("- ", paper$pitfalls)
      )
      writeLines(lines, file, useBytes = TRUE)
    }
  )
  output$download_checklist <- downloadHandler(
    filename = function() "nhanes_submission_checklist.csv",
    content = function(file) write_csv_excel(submission_checklist(), file)
  )
  output$download_resources <- downloadHandler(
    filename = function() "nhanes_resource_catalog.csv",
    content = function(file) write_csv_excel(download_resource_catalog(), file)
  )
}

shinyApp(ui, server)
