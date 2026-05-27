library(shiny)
library(htmltools)

options(sass.cache = FALSE, shiny.maxRequestSize = 80 * 1024^2)

source(file.path("R", "data.R"), encoding = "UTF-8")
source(file.path("R", "analysis.R"), encoding = "UTF-8")

example_columns <- names(make_example_nhanes(20))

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

open_plot_device <- function(file, width = 3600, height = 2400, res = 360) {
  if (requireNamespace("ragg", quietly = TRUE)) {
    ragg::agg_png(filename = file, width = width, height = height, units = "px", res = res, background = "white")
  } else {
    png(file, width = width, height = height, res = res, bg = "white")
  }
}

mapping_input <- function(id, label, selected = "") {
  selectInput(id, label, choices = c("未选择" = "", example_columns), selected = selected, selectize = FALSE)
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

cycle_code <- function(cycle) {
  switch(
    cycle,
    "2021-2023" = list(folder = "2021-2023", suffix = "L", prefix = FALSE),
    "2017-2018" = list(folder = "2017-2018", suffix = "J", prefix = FALSE),
    "2017-March 2020 Pre-Pandemic" = list(folder = "2017-2020", suffix = "P", prefix = TRUE),
    "多周期合并" = list(folder = "2021-2023", suffix = "L", prefix = FALSE),
    list(folder = "2021-2023", suffix = "L", prefix = FALSE)
  )
}

nhanes_cycle_param <- function(cycle) {
  switch(
    cycle,
    "2021-2023" = "2021-2023",
    "2017-March 2020 Pre-Pandemic" = "2017-2020",
    "2017-2018" = "2017-2018",
    "多周期合并" = "2021-2023",
    "2021-2023"
  )
}

nhanes_data_folder <- function(cycle) {
  switch(
    cycle,
    "2021-2023" = "2021",
    "2017-March 2020 Pre-Pandemic" = "2017-2020",
    "2017-2018" = "2017-2018",
    "多周期合并" = "2021",
    "2021"
  )
}

nhanes_file_code <- function(base, cycle) {
  info <- cycle_code(cycle)
  if (isTRUE(info$prefix)) return(paste0("P_", base))
  paste0(base, "_", info$suffix)
}

nhanes_exact_file_url <- function(file_code, cycle, ext = "htm") {
  paste0(
    "https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/",
    nhanes_data_folder(cycle),
    "/DataFiles/",
    file_code,
    ".",
    ext
  )
}

bp_exam_file_base <- function(cycle) {
  if (identical(cycle, "2017-2018")) "BPX" else "BPXO"
}

nhanes_cycle_home_url <- function(cycle) {
  paste0("https://wwwn.cdc.gov/nchs/nhanes/continuousnhanes/default.aspx?Cycle=", utils::URLencode(nhanes_cycle_param(cycle), reserved = TRUE))
}

nhanes_component_url <- function(component, cycle) {
  paste0(
    "https://wwwn.cdc.gov/nchs/nhanes/search/datapage.aspx?Component=",
    utils::URLencode(component, reserved = TRUE),
    "&Cycle=",
    utils::URLencode(nhanes_cycle_param(cycle), reserved = TRUE)
  )
}

nhanes_variable_search_url <- function(cycle) {
  "https://wwwn.cdc.gov/nchs/nhanes/search/default.aspx"
}

download_goal_catalog <- function() {
  data.frame(
    goal = c("bmi_hypertension", "uric_hypertension", "smoking_hypertension", "hba1c_diabetes", "custom"),
    title = c("BMI 与高血压", "尿酸与高血压", "吸烟与高血压", "HbA1c 与糖尿病", "自定义查找"),
    why = c(
      "文件少、差异清楚，适合完整演示。",
      "代谢主题，适合练习实验室变量。",
      "问卷变量入门，适合分类暴露。",
      "糖代谢主题，适合实验室指标和问卷结局。",
      "先查变量，再定位文件。"
    ),
    stringsAsFactors = FALSE
  )
}

official_goal_files <- function(goal = "bmi_hypertension", cycle = "2021-2023") {
  bp_file <- bp_exam_file_base(cycle)
  rows <- switch(
    goal,
    bmi_hypertension = list(
      list(module = "Demographics", base = "DEMO", title = "Demographics", role = "年龄、性别、种族、权重、PSU、Strata", vars = "SEQN, RIDAGEYR, RIAGENDR, RIDRETH3, INDFMPIR, WTMEC2YR, SDMVPSU, SDMVSTRA"),
      list(module = "Examination", base = "BMX", title = "Body Measures", role = "核心暴露 BMI", vars = "SEQN, BMXBMI"),
      list(module = "Examination", base = bp_file, title = "Blood Pressure", role = "体检血压结局", vars = "SEQN, BPXOSY1-3, BPXODI1-3"),
      list(module = "Questionnaire", base = "BPQ", title = "Blood Pressure & Cholesterol", role = "自报高血压/服药补充", vars = "SEQN, BPQ020, BPQ150 或 BPQ050A")
    ),
    uric_hypertension = list(
      list(module = "Demographics", base = "DEMO", title = "Demographics", role = "年龄、性别、种族、权重、PSU、Strata", vars = "SEQN, RIDAGEYR, RIAGENDR, WTMEC2YR"),
      list(module = "Laboratory", base = "BIOPRO", title = "Standard Biochemistry Profile", role = "核心暴露 血清尿酸", vars = "SEQN, LBXSUA"),
      list(module = "Examination", base = bp_file, title = "Blood Pressure", role = "体检血压结局", vars = "SEQN, BPXOSY1-3, BPXODI1-3"),
      list(module = "Questionnaire", base = "BPQ", title = "Blood Pressure & Cholesterol", role = "自报高血压/服药补充", vars = "SEQN, BPQ020, BPQ150 或 BPQ050A")
    ),
    smoking_hypertension = list(
      list(module = "Demographics", base = "DEMO", title = "Demographics", role = "年龄、性别、种族、权重、PSU、Strata", vars = "SEQN, RIDAGEYR, RIAGENDR, WTMEC2YR"),
      list(module = "Questionnaire", base = "SMQ", title = "Smoking - Cigarette Use", role = "核心暴露 曾吸烟", vars = "SEQN, SMQ020"),
      list(module = "Examination", base = bp_file, title = "Blood Pressure", role = "体检血压结局", vars = "SEQN, BPXOSY1-3, BPXODI1-3"),
      list(module = "Questionnaire", base = "BPQ", title = "Blood Pressure & Cholesterol", role = "自报高血压/服药补充", vars = "SEQN, BPQ020, BPQ150 或 BPQ050A")
    ),
    hba1c_diabetes = list(
      list(module = "Demographics", base = "DEMO", title = "Demographics", role = "年龄、性别、种族、权重、PSU、Strata", vars = "SEQN, RIDAGEYR, RIAGENDR, WTMEC2YR"),
      list(module = "Laboratory", base = "GHB", title = "Glycohemoglobin", role = "核心暴露 HbA1c", vars = "SEQN, LBXGH"),
      list(module = "Questionnaire", base = "DIQ", title = "Diabetes", role = "糖尿病结局", vars = "SEQN, DIQ010"),
      list(module = "Examination", base = "BMX", title = "Body Measures", role = "BMI 协变量", vars = "SEQN, BMXBMI")
    ),
    list()
  )
  if (length(rows) == 0) return(data.frame())
  out <- do.call(rbind, lapply(rows, as.data.frame, stringsAsFactors = FALSE))
  out$file_code <- vapply(out$base, nhanes_file_code, character(1), cycle = cycle)
  out$doc_url <- vapply(out$file_code, nhanes_exact_file_url, character(1), cycle = cycle, ext = "htm")
  out$data_url <- vapply(out$file_code, nhanes_exact_file_url, character(1), cycle = cycle, ext = "xpt")
  out
}

official_download_manifest <- function(goal = "bmi_hypertension", cycle = "2021-2023") {
  files <- official_goal_files(goal, cycle)
  if (nrow(files) == 0) {
    return(data.frame(
      步骤 = c("1", "2", "3"),
      任务 = c("打开变量搜索", "核对 Doc", "保存 Data XPT"),
      链接 = c(nhanes_variable_search_url(cycle), nhanes_cycle_home_url(cycle), nhanes_cycle_home_url(cycle)),
      说明 = c("用关键词确认变量位置", "记录变量名、单位和编码", "XPT 用于后续上传"),
      stringsAsFactors = FALSE
    ))
  }
  data.frame(
    顺序 = seq_len(nrow(files)),
    周期 = cycle,
    模块 = files$module,
    文件主题 = files$title,
    文件代码 = files$file_code,
    为什么下载 = files$role,
    关键变量 = files$vars,
    Doc查看链接 = files$doc_url,
    XPT下载链接 = files$data_url,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

official_file_cards <- function(goal = "bmi_hypertension", cycle = "2021-2023") {
  files <- official_goal_files(goal, cycle)
  if (nrow(files) == 0) {
    return(div(
      class = "download-plan",
      div(class = "section-title", "自定义查找"),
      div(class = "tip-box info compact-tip", "先查变量所在周期和模块，再保存对应 XPT。"),
      tags$a("打开变量搜索", href = nhanes_variable_search_url(cycle), target = "_blank", class = "download-link external-link"),
      tags$a("打开周期主页", href = nhanes_cycle_home_url(cycle), target = "_blank", class = "download-link external-link")
    ))
  }
  div(
    class = "file-rec-grid module-download-grid",
    lapply(seq_len(nrow(files)), function(i) {
      div(
        class = if (i == 1) "file-rec-card recommended-file-card" else "file-rec-card",
        div(class = "file-rec-top", span(class = "file-rec-module", files$module[[i]]), span(class = "file-rec-pos", files$file_code[[i]])),
        h4(files$title[[i]]),
        p(files$role[[i]]),
        div(class = "file-rec-vars", files$vars[[i]]),
        div(
          class = "file-rec-actions",
          tags$a("查看 Doc 变量说明", href = files$doc_url[[i]], target = "_blank"),
          tags$a("下载 Data XPT", href = files$data_url[[i]], target = "_blank")
        )
      )
    })
  )
}

nhanes_module_catalog <- function() {
  data.frame(
    component = c("Demographics", "Examination", "Laboratory", "Questionnaire", "Dietary"),
    中文模块 = c("人口学", "体检", "实验室", "问卷", "膳食"),
    什么时候用 = c(
      "几乎所有研究都需要：年龄、性别、种族、权重、PSU、Strata。",
      "体格和临床测量：血压、BMI、腰围、身体测量、部分检查项目。",
      "血液/尿液检测：尿酸、血糖、HbA1c、血脂、炎症、肾功能等。",
      "自报疾病和行为：吸烟、饮酒、疾病史、用药、体力活动等。",
      "饮食摄入：24h recall、营养素、食物组、膳食补充剂。"
    ),
    找文件时看 = c(
      "Demographic Variables and Sample Weights / DEMO",
      "Blood Pressure, Body Measures, Audiometry 等检查主题",
      "Standard Biochemistry, Glycohemoglobin, Glucose, CBC 等实验室主题",
      "Blood Pressure & Cholesterol, Smoking, Diabetes, Alcohol Use 等问卷主题",
      "Dietary Interview, Total Nutrient Intakes, Supplement Use 等"
    ),
    常见变量 = c(
      "SEQN, RIDAGEYR, RIAGENDR, RIDRETH*, WT*, SDMVPSU, SDMVSTRA",
      "BPXSY/BPXDI 或 BPXOSY/BPXODI, BMXBMI, BMXWT, BMXHT",
      "LBXSUA, LBXGH, LBXGLU, LBXTC, LBXTR, LBXSCR 等",
      "SMQ*, BPQ*, DIQ*, ALQ*, PAQ*, MCQ* 等",
      "DR1*, DR2*, DSQ*, dietary weights"
    ),
    stringsAsFactors = FALSE
  )
}

module_download_cards <- function(modules, cycle) {
  catalog <- nhanes_module_catalog()
  modules <- unique(c("Demographics", modules))
  catalog <- catalog[catalog$component %in% modules, , drop = FALSE]
  div(
    class = "file-rec-grid module-download-grid",
    lapply(seq_len(nrow(catalog)), function(i) {
      div(
        class = "file-rec-card",
        div(class = "file-rec-top", span(class = "file-rec-module", catalog$component[[i]]), span(class = "file-rec-pos", catalog$中文模块[[i]])),
        h4(catalog$中文模块[[i]]),
        p(catalog$什么时候用[[i]]),
        div(class = "file-rec-vars", catalog$找文件时看[[i]]),
        div(class = "file-rec-vars muted", catalog$常见变量[[i]]),
        div(
          class = "file-rec-actions",
          tags$a("打开模块页", href = nhanes_component_url(catalog$component[[i]], cycle), target = "_blank"),
          tags$a("变量搜索", href = nhanes_variable_search_url(cycle), target = "_blank")
        )
      )
    })
  )
}

download_keyword_suggestions <- function(question) {
  text <- tolower(paste(question, collapse = " "))
  hits <- character(0)
  add_if <- function(pattern, values) {
    if (grepl(pattern, text)) hits <<- c(hits, values)
  }
  add_if("尿酸|uric", c("uric acid", "LBXSUA", "biochemistry"))
  add_if("高血压|血压|hypertension|blood pressure", c("blood pressure", "BPQ", "BPX"))
  add_if("吸烟|smok", c("smoking", "SMQ"))
  add_if("bmi|肥胖|体重|body mass", c("body measures", "BMXBMI"))
  add_if("糖尿病|血糖|hba1c|glucose|diabetes", c("diabetes", "glycohemoglobin", "glucose", "DIQ", "GHB"))
  add_if("饮食|膳食|diet|nutrition", c("dietary", "nutrient intakes"))
  add_if("体力|活动|physical activity", c("physical activity", "PAQ"))
  unique(c(hits, "age", "sex", "sample weight", "SEQN"))
}

download_module_suggestions <- function(question) {
  text <- tolower(paste(question, collapse = " "))
  modules <- "Demographics"
  if (grepl("血压|高血压|bmi|肥胖|体重|腰围|blood pressure|body mass", text)) modules <- c(modules, "Examination")
  if (grepl("尿酸|血糖|hba1c|血脂|肌酐|炎症|实验室|uric|glucose|cholesterol|creatinine|laboratory", text)) modules <- c(modules, "Laboratory")
  if (grepl("吸烟|饮酒|糖尿病|用药|疾病史|体力|问卷|smok|alcohol|diabetes|medication|questionnaire|physical activity", text)) modules <- c(modules, "Questionnaire")
  if (grepl("饮食|膳食|营养|diet|nutrition|nutrient", text)) modules <- c(modules, "Dietary")
  unique(modules)
}

download_plan_panel <- function(goal, cycle, custom_keywords = "") {
  goal <- goal %||% "bmi_hypertension"
  cycle <- cycle %||% "2021-2023"
  goals <- download_goal_catalog()
  selected <- goals[match(goal, goals$goal), , drop = FALSE]
  if (nrow(selected) == 0 || is.na(selected$title[[1]])) selected <- goals[1, , drop = FALSE]
  files <- official_goal_files(goal, cycle)
  keyword_vec <- if (nrow(files) > 0) {
    unique(unlist(strsplit(paste(files$vars, collapse = ","), "[,/]")))
  } else {
    unique(trimws(unlist(strsplit(custom_keywords %||% "", "[,;，；]"))))
  }
  keyword_vec <- trimws(keyword_vec)
  keyword_vec <- keyword_vec[nzchar(keyword_vec)]
  modules <- if (nrow(files) > 0) unique(files$module) else c("Demographics", "按变量搜索结果决定")
  tested_note <- if (identical(goal, "bmi_hypertension") && identical(cycle, "2021-2023")) {
    "官方 2021-2023 文件已核验：成人分析样本约 6,235，高 BMI 组高血压比例更高。"
  } else {
    "先看上传后的质控，再决定是否进入完整分析。"
  }
  div(
    class = "download-plan",
    div(class = "download-plan-head",
      div(
        div(class = "section-title", selected$title[[1]]),
        p(class = "muted-line", selected$why[[1]])
      ),
      tags$a("打开 NHANES 周期主页", href = nhanes_cycle_home_url(cycle), target = "_blank", class = "mini-link")
    ),
    div(class = "keyword-strip", lapply(head(keyword_vec, 10), function(x) span(class = "keyword-pill", x))),
    div(class = "route-steps",
      div(class = "route-step", span(class = "route-num", "1"), div(strong("保存文件"), p(paste(unique(files$file_code %||% modules), collapse = "、")))),
      div(class = "route-step", span(class = "route-num", "2"), div(strong("核对 Doc"), p("变量名、单位、编码和缺失值都从这里来。"))),
      div(class = "route-step", span(class = "route-num", "3"), div(strong("上传 XPT"), p("同周期按 SEQN 合并；跨周期先分周期处理。"))),
      div(class = "route-step", span(class = "route-num", "4"), div(strong("进入结果区"), p("清洗表、Table 1、模型和图表集中查看。")))
    ),
    div(class = "tip-box info compact-tip",
      HTML(paste0(tested_note, "<br>需要模块：<strong>", paste(modules, collapse = " / "), "</strong>。"))
    )
  )
}

annotated_cdc_guide <- function() {
  div(
    class = "cdc-guide",
    div(class = "cdc-top", "National Center for Health Statistics"),
    div(class = "cdc-body",
      div(class = "cdc-side",
        div(class = "cdc-side-title", "NHANES 08/2021-08/2023"),
        div(class = "cdc-side-item active", "Demographics Data"),
        div(class = "cdc-side-item", "Examination Data"),
        div(class = "cdc-side-item", "Laboratory Data"),
        div(class = "cdc-side-item selected", "Questionnaire Data"),
        div(class = "cdc-side-item", "Limited Access Data")
      ),
      div(class = "cdc-main",
        div(class = "cdc-banner", "National Health and Nutrition Examination Survey"),
        h3("August 2021-August 2023 Questionnaire Data"),
        div(class = "cdc-table",
          div(class = "cdc-row head", span("Data File Name"), span("Doc File"), span("Data File")),
          div(class = "cdc-row", span("Blood Pressure & Cholesterol"), tags$a("BPQ_L Doc"), tags$a("BPQ_L Data [XPT]")),
          div(class = "cdc-row", span("Diabetes"), tags$a("DIQ_L Doc"), tags$a("DIQ_L Data [XPT]")),
          div(class = "cdc-row", span("Smoking"), tags$a("SMQ_L Doc"), tags$a("SMQ_L Data [XPT]"))
        )
      ),
      div(class = "guide-mark side", "1"),
      div(class = "guide-callout side", "先点左侧模块"),
      div(class = "guide-mark doc", "2"),
      div(class = "guide-callout doc", "点 Doc 看变量名"),
      div(class = "guide-mark data", "3"),
      div(class = "guide-callout data", "最后下 XPT")
    )
  )
}

variable_record_template <- function() {
  data.frame(
    研究角色 = c("暴露", "结局", "协变量", "协变量", "权重/抽样"),
    关键词 = c("BMI", "blood pressure", "age / sex / race", "smoking", "sample weight / PSU / strata"),
    周期 = c("2021-2023", "2021-2023", "2021-2023", "2021-2023", "2021-2023"),
    模块 = c("Examination", "Examination / Questionnaire", "Demographics", "Questionnaire", "Demographics"),
    Doc文件 = c("BMX_L Doc", "BPXO_L Doc / BPQ_L Doc", "DEMO_L Doc", "SMQ_L Doc", "DEMO_L Doc"),
    Data文件 = c("BMX_L.XPT", "BPXO_L.XPT / BPQ_L.XPT", "DEMO_L.XPT", "SMQ_L.XPT", "DEMO_L.XPT"),
    变量名 = c("BMXBMI", "BPXOSY1-3 / BPXODI1-3 / BPQ020 / BPQ150", "RIDAGEYR / RIAGENDR / RIDRETH3", "SMQ020", "SEQN / WTMEC2YR / SDMVPSU / SDMVSTRA"),
    编码规则 = c("连续变量；可按四分位分组", "平均血压 + 自报诊断 + 服药", "按 Doc 编码转分类", "1/2/7/9 特殊编码", "权重选择与多周期重算"),
    是否下载 = c("是", "是", "是", "可选", "是"),
    备注 = c("推荐路线暴露", "推荐路线结局", "基础协变量", "按研究需要", "所有研究必须核对"),
    stringsAsFactors = FALSE,
    check.names = FALSE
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
    "- 进入 STEP 04 生成 Table 1、模型、RCS、森林图和报告。"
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

friendly_analysis_error <- function(data, exposure_type, outcome_type) {
  available <- available_analysis_types(data)
  missing <- character(0)
  if (!nzchar(available$mapping$age) || !nzchar(available$mapping$sex)) {
    missing <- c(missing, "人口学文件 DEMO（年龄、性别）")
  }
  if (identical(exposure_type, "smoking") && !available$exposures[["smoking"]]) {
    missing <- c(missing, "吸烟文件 SMQ")
  }
  if (identical(exposure_type, "uric_acid") && !available$exposures[["uric_acid"]]) {
    missing <- c(missing, "生化文件 BIOPRO（LBXSUA）")
  }
  if (outcome_type %in% c("hypertension_140", "hypertension_130") && !available$outcomes[["hypertension_140"]]) {
    missing <- c(missing, "高血压问卷 BPQ 或血压体检 BPXO")
  }
  if (outcome_type %in% c("diabetes", "dysglycemia") && !available$outcomes[["diabetes"]]) {
    missing <- c(missing, "糖尿病问卷 DIQ 或血糖/HbA1c 文件")
  }
  if (length(missing) == 0) {
    return("已识别文件，但没有足够完整的成人样本。请确认这些文件来自同一周期，并且 SEQN 可以正确合并。")
  }
  paste0("缺少本分析需要的文件：", paste(unique(missing), collapse = "、"), "。请补充上传后再运行。")
}

analysis_choice_label <- function(exposure, outcome) {
  safe_label <- function(labels, key) {
    key <- key %||% ""
    if (nzchar(key) && key %in% names(labels)) labels[[key]] else key
  }
  exposure_label <- c(
    uric_acid = "血清尿酸",
    bmi = "BMI",
    hba1c = "HbA1c",
    obesity = "肥胖",
    smoking = "曾吸烟",
    inactivity = "体力活动不足"
  )
  outcome_label <- c(
    hypertension_140 = "高血压",
    hypertension_130 = "高血压风险",
    diabetes = "糖尿病",
    dysglycemia = "糖代谢异常"
  )
  paste0(safe_label(exposure_label, exposure), " → ", safe_label(outcome_label, outcome))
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

variable_choice_vector <- function(data, empty = TRUE) {
  cols <- names(data)
  labels <- vapply(cols, function(col) {
    x <- data[[col]]
    miss <- mean(is.na(x))
    type <- if (is.numeric(x) || sum(is.finite(safe_numeric(x)), na.rm = TRUE) >= max(5, length(x) * 0.5)) "数值" else "分类"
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
  c(composite, variable_choice_vector(data, empty = FALSE))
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

variable_catalog_table <- function(data, limit = 28) {
  cols <- names(data)
  meta <- known_variable_meta()
  out <- lapply(cols, function(col) {
    x <- data[[col]]
    hit <- meta[match(col, meta$variable), , drop = FALSE]
    data.frame(
      变量 = col,
      含义 = if (nrow(hit) == 1 && !is.na(hit$label[[1]])) hit$label[[1]] else "待确认",
      推荐用途 = if (nrow(hit) == 1 && !is.na(hit$role[[1]])) hit$role[[1]] else "可选变量",
      缺失 = fmt_pct(mean(is.na(x)), 0),
      类型 = if (is.numeric(x) || sum(is.finite(safe_numeric(x)), na.rm = TRUE) >= max(5, length(x) * 0.5)) "数值" else "分类",
      stringsAsFactors = FALSE
    )
  })
  head(do.call(rbind, out), limit)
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
  outcome_col <- switch(choice$outcome,
    hypertension_140 = "__hypertension_140",
    hypertension_130 = "__hypertension_130",
    diabetes = "__diabetes",
    dysglycemia = "__dysglycemia",
    "__hypertension_140"
  )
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

roles_from_inputs <- function(input, data) {
  roles <- list(
    seqn = input$role_seqn %||% "",
    age = input$role_age %||% "",
    sex = input$role_sex %||% "",
    race = input$role_race %||% "",
    pir = input$role_pir %||% "",
    weight = input$role_weight %||% "",
    psu = input$role_psu %||% "",
    strata = input$role_strata %||% "",
    exposure = input$role_exposure %||% "",
    outcome = input$role_outcome %||% "",
    covars = input$role_covars %||% character(0),
    exposure_mode = input$role_exposure_mode %||% "auto",
    outcome_mode = input$role_outcome_mode %||% "auto",
    mapping = auto_mapping_for(data),
    labels = variable_labels_for(names(data))
  )
  roles$mapping$seqn <- roles$seqn
  roles$mapping$age <- roles$age
  roles$mapping$sex <- roles$sex
  roles$mapping$race <- roles$race
  roles$mapping$pir <- roles$pir
  roles$mapping$weight <- roles$weight
  roles$mapping$psu <- roles$psu
  roles$mapping$strata <- roles$strata
  roles
}

simple_table_ui <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(div(class = "empty-state", "暂无可显示内容"))
  tags$table(
    class = "table shiny-table table-striped table-hover",
    tags$thead(tags$tr(lapply(names(df), tags$th))),
    tags$tbody(lapply(seq_len(nrow(df)), function(i) tags$tr(lapply(df[i, , drop = FALSE], tags$td))))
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
  steps <- list(
    list(n = "01", t = "定题", s = "人群、暴露、结局"),
    list(n = "02", t = "找数", s = "Doc 查变量，XPT 存数据"),
    list(n = "03", t = "清洗", s = "SEQN 合并，权重核对"),
    list(n = "04", t = "出图", s = "Table 1、模型、曲线"),
    list(n = "05", t = "写稿", s = "方法、结果、局限")
  )
  div(
    class = "home-runway",
    div(class = "runway-copy",
      h3("从问题到图表，按这条线走"),
      p("先把变量找准，再上传文件。清洗、质控、表格、模型和写作材料会顺着同一条路径展开。")
    ),
    div(
      class = "runway-steps",
      lapply(seq_along(steps), function(i) {
        x <- steps[[i]]
        tagList(
          div(class = "runway-step",
            span(class = "runway-num", x$n),
            div(strong(x$t), tags$small(x$s))
          ),
          if (i < length(steps)) span(class = "runway-arrow", "\u2192")
        )
      })
    )
  )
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
  .empty-ring { width:46px; height:46px; border-radius:999px; border:8px solid #e8f4f0; border-top-color:#f2a46f; margin-bottom:10px; }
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

ui <- fluidPage(
  tags$head(
    tags$title("Nhanes数据库全流程"),
    style_block,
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
    "))
  ),
  div(
    class = "app-shell",
    div(
      class = "hero",
      div(
        div(class = "hero-kicker", "NHANES CLINICAL"),
        div(class = "hero-title", "Nhanes数据库全流程"),
        div(class = "hero-subtitle", "先查变量，再取数据；把清洗、图表和写作放在同一条研究路径里。"),
        div(soft_badge("Doc 查变量", "badge-mint"), soft_badge("XPT 放数据", "badge-lilac"), soft_badge("权重要对齐", "badge-sky")),
        div(
          class = "hero-actions",
          hero_action("hero_start", "开始找数", "去 STEP 02", "primary"),
          hero_action("hero_path", "看全流程", "五步路线", "secondary"),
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
        "STEP 01 网站介绍",
        div(class = "soft-card",
          section_head("STEP 01", "认识 NHANES", "先判断这题值不值得做"),
          home_runway_ui(),
          fluidRow(
            column(
              7,
              p(HTML("<strong>NHANES</strong> 适合回答全国代表性人群中的患病率、关联和趋势问题。先把题目压成一句话：<strong>谁，什么暴露，什么结局</strong>。")),
              div(
                class = "decision-grid",
                div(class = "decision-card", div(class = "num", "1"), h4("人群清楚"), p("成人、孕妇、糖尿病患者等，先限定清楚。")),
                div(class = "decision-card", div(class = "num", "2"), h4("变量有出处"), p("Doc 里能查到变量名、单位、编码和缺失。")),
                div(class = "decision-card", div(class = "num", "3"), h4("权重能解释"), p("用到体检或实验室，优先看 MEC 权重。"))
              )
            ),
            column(
              5,
              div(class = "soft-card card-note",
                div(class = "section-title", "常用入口"),
                tags$p(tags$a("NHANES 主站", href = "https://www.cdc.gov/nchs/nhanes/", target = "_blank")),
                tags$p(tags$a("Questionnaires, Datasets, and Related Documentation", href = "https://wwwn.cdc.gov/nchs/nhanes/default.aspx", target = "_blank")),
                tags$p(tags$a("NHANES Tutorials", href = "https://wwwn.cdc.gov/nchs/nhanes/tutorials/default.aspx", target = "_blank")),
                tags$p(tags$a("Analytic Guidelines", href = "https://wwwn.cdc.gov/nchs/nhanes/analyticguidelines.aspx", target = "_blank"))
              ),
              tip_box("别踩坑", HTML("不加权、权重相加、只看 XPT、忽略子样本、把关联写成因果。"), "danger")
            )
          ),
          tags$details(class = "detail-panel",
            tags$summary("30 秒自查"),
            div(class = "detail-body", quick_check_ui())
          ),
          tags$details(class = "detail-panel",
            tags$summary("适合的题"),
            div(class = "detail-body", fit_scope_ui())
          ),
          tags$details(class = "detail-panel",
            tags$summary("模块地图"),
            div(class = "detail-body", module_compass_ui())
          ),
          tags$details(class = "detail-panel",
            tags$summary("周期与抽样"),
            div(class = "detail-body", cycle_design_ui())
          ),
          tags$details(class = "detail-panel",
            tags$summary("避坑和选题"),
            div(class = "detail-body", mistake_topic_ui())
          )
        )
      ),

      tabPanel(
        "STEP 02 数据下载",
        div(class = "soft-card",
          section_head("STEP 02", "下载数据", "先看 Doc，再保存 Data XPT"),
          fluidRow(
            column(
              4,
              div(class = "soft-card card-input",
                div(class = "section-title", "推荐路线"),
                selectInput(
                  "download_goal",
                  "分析路线",
                  choices = stats::setNames(download_goal_catalog()$goal, download_goal_catalog()$title),
                  selected = "bmi_hypertension",
                  selectize = FALSE
                ),
                selectInput("cycle_choice", "调查周期", choices = c("2021-2023", "2017-March 2020 Pre-Pandemic", "2017-2018", "多周期合并"), selected = "2021-2023", selectize = FALSE),
                conditionalPanel("input.download_goal == 'custom'", textInput("custom_keywords", "变量关键词", value = "blood pressure; BMI; smoking")),
                div(class = "tip-box success compact-tip", HTML("<strong>建议先跑 BMI 与高血压。</strong><br>文件少、样本足，图表能完整生成。")),
                actionButton("go_preprocess", "我已保存 XPT，去上传", class = "btn calc-btn"),
                tags$a("打开 NHANES 官网", href = "https://wwwn.cdc.gov/nchs/nhanes/", target = "_blank", class = "download-link external-link")
              ),
              div(class = "soft-card card-note",
                div(class = "section-title", "辅助文件"),
                resource_button("download_official_manifest", "文件表 CSV"),
                resource_button("download_example_csv", "练习数据 CSV"),
                resource_button("download_variable_template", "变量记录模板 CSV"),
                resource_button("download_preprocess_code", "清洗代码 R")
              )
            ),
            column(
              8,
              uiOutput("download_plan_ui"),
              div(class = "section-title", "官网怎么点"),
              annotated_cdc_guide(),
              div(class = "section-title section-title-spaced", "本路线需要的文件"),
              uiOutput("module_download_cards_ui"),
              tags$details(class = "detail-panel",
                tags$summary("换成自己的题"),
                div(class = "detail-body",
                  div(class = "tip-box info", "变量看 Doc，数据用 XPT。顺序别反。"),
                  div(
                    class = "action-grid-lite",
                    action_card("1. 看 Doc", "确认变量名、单位、编码、缺失。"),
                    action_card("2. 下 XPT", "只上传 Data File，不上传 Doc。"),
                    action_card("3. 用 SEQN", "同周期横向合并，跨周期先分周期。")
                  )
                )
              ),
              tags$details(class = "detail-panel",
                tags$summary("文件怎么放"),
                div(class = "detail-body",
                  visual_flow(list(
                    list(num = "1", title = "定周期", sub = "先别混周期"),
                    list(num = "2", title = "找变量", sub = "关键词或变量名"),
                    list(num = "3", title = "读 Doc", sub = "单位、编码、缺失"),
                    list(num = "4", title = "存 XPT", sub = "Data File"),
                    list(num = "5", title = "记字段", sub = "留好变量表"),
                    list(num = "6", title = "上传", sub = "进入清洗")
                  ))
                )
              ),
              tags$details(class = "detail-panel",
                tags$summary("官网示意图"),
                div(class = "detail-body",
                  browser_shot(
                    "https://wwwn.cdc.gov/nchs/nhanes/",
                    "NHANES - 选择周期与模块",
                    tagList(
                      div(class = "mock-tabs", div(class = "mock-tab active", "Demographics"), div(class = "mock-tab", "Examination"), div(class = "mock-tab", "Laboratory"), div(class = "mock-tab", "Questionnaire")),
                      div(class = "file-item", div(class = "file-icon", "XPT"), div(div(class = "file-name", "DEMO_L.XPT"), div(class = "file-desc", "Demographic Variables and Sample Weights")), div(class = "file-size", "2.5 MB"), tags$button(class = "file-dl", "Download")),
                      div(class = "file-item", div(class = "file-icon", "DOC"), div(div(class = "file-name", "DEMO_L.htm"), div(class = "file-desc", "Data Documentation & Codebook")), div(class = "file-size", "查看变量"), tags$button(class = "file-dl", "Open"))
                    )
                  )
                )
              ),
              tags$details(class = "detail-panel",
                tags$summary("Codebook 核查"),
                div(class = "detail-body",
                  div(class = "section-title", "每个变量都要查这几项"),
                  div(class = "table-scroll", tableOutput("codebook_table")),
                  div(class = "section-title section-title-spaced", "权重选择"),
                  div(class = "table-scroll", tableOutput("weight_table"))
                )
              )
            )
          )
        )
      ),

      tabPanel(
        "STEP 03 数据预处理",
        div(class = "soft-card",
          section_head("STEP 03", "清洗分析", "上传文件，确认变量，再看质控"),
          tip_box("怎么用", HTML("把 DEMO 和目标模块一起上传。缺文件时，页面会直接告诉你补哪一个。"), "info"),
          fluidRow(
            column(
              4,
              div(class = "soft-card card-input",
                div(class = "section-title", "数据来源"),
                radioButtons("data_source", NULL, choices = c("上传模块文件" = "upload_files", "上传合并数据" = "upload_merged"), selected = "upload_files"),
                conditionalPanel("input.data_source == 'upload_merged'", fileInput("user_file", "上传 CSV / TXT / XPT", accept = c(".csv", ".txt", ".xpt"), buttonLabel = "选择文件", placeholder = "未选择文件")),
                conditionalPanel("input.data_source == 'upload_files'", fileInput("user_files", "上传多个 CSV / TXT / XPT", accept = c(".csv", ".txt", ".xpt"), multiple = TRUE, buttonLabel = "选择文件", placeholder = "未选择文件")),
                actionButton("cancel_upload", "取消上传", class = "btn secondary-btn cancel-btn"),
                uiOutput("upload_status_ui"),
                div(class = "tip-box info", "推荐路线会直接匹配；自己的题可在弹窗里改变量。"),
                tags$details(class = "detail-panel compact-options",
                  tags$summary("可选：指定研究问题"),
                  div(class = "detail-body",
                    selectInput("exposure_type", "暴露", choices = c("BMI" = "bmi", "血清尿酸" = "uric_acid", "HbA1c" = "hba1c", "肥胖" = "obesity", "曾吸烟" = "smoking", "体力活动不足" = "inactivity"), selected = "bmi", selectize = FALSE),
                    selectInput("outcome_type", "结局", choices = c("高血压" = "hypertension_140", "高血压风险" = "hypertension_130", "糖尿病" = "diabetes", "糖代谢异常" = "dysglycemia"), selected = "hypertension_140", selectize = FALSE),
                    numericInput("min_age", "最低年龄", value = 18, min = 0, max = 100, step = 1)
                  )
                ),
                actionButton("run_analysis", "确认变量 / 生成分析集", class = "btn calc-btn"),
                uiOutput("merged_download_ui")
              ),
              div(class = "soft-card card-note",
                div(class = "section-title", "识别结果"),
                uiOutput("auto_mapping_ui"),
                tags$details(class = "detail-panel",
                  tags$summary("高级：手动查看字段"),
                  div(class = "detail-body",
                    div(class = "section-title", "核心变量"),
                    mapping_input("map_seqn", "SEQN 受试者 ID", "SEQN"),
                    mapping_input("map_age", "年龄", "RIDAGEYR"),
                    mapping_input("map_sex", "性别", "RIAGENDR"),
                    mapping_input("map_weight", "权重", "WTMEC2YR"),
                    mapping_input("map_psu", "PSU", "SDMVPSU"),
                    mapping_input("map_strata", "Strata", "SDMVSTRA"),
                    mapping_input("map_uric_acid", "尿酸 LBXSUA", "LBXSUA"),
                    mapping_input("map_bmi", "BMI", "BMXBMI"),
                    mapping_input("map_sbp1", "收缩压 1", "BPXOSY1"),
                    mapping_input("map_sbp2", "收缩压 2", "BPXOSY2"),
                    mapping_input("map_sbp3", "收缩压 3", "BPXOSY3"),
                    mapping_input("map_dbp1", "舒张压 1", "BPXODI1"),
                    mapping_input("map_dbp2", "舒张压 2", "BPXODI2"),
                    mapping_input("map_dbp3", "舒张压 3", "BPXODI3"),
                    mapping_input("map_self_hbp", "自报高血压", "BPQ020"),
                    mapping_input("map_hbp_med", "高血压服药", "BPQ150"),
                    div(class = "section-title section-title-spaced", "协变量与其它结局变量"),
                    mapping_input("map_race", "种族/族裔", "RIDRETH3"),
                    mapping_input("map_pir", "收入贫困比 PIR", "INDFMPIR"),
                    mapping_input("map_hba1c", "HbA1c", "LBXGH"),
                    mapping_input("map_glucose", "空腹血糖", "LBXGLU"),
                    mapping_input("map_diabetes_self", "自报糖尿病", "DIQ010"),
                    mapping_input("map_smoker", "吸烟史", "SMQ020"),
                    mapping_input("map_active", "体力活动", "PAQ605")
                  )
                )
              )
            ),
            column(
              8,
              uiOutput("data_error_ui"),
              div(class = "section-title", "预处理流程"),
              visual_flow(list(
                list(num = "UP", title = "上传", sub = "XPT/CSV"),
                list(num = "ID", title = "识别", sub = "模块 / 变量"),
                list(num = "CK", title = "确认", sub = "暴露/结局"),
                list(num = "ID", title = "合并", sub = "SEQN"),
                list(num = "CSV", title = "下载", sub = "合并数据"),
                list(num = "OK", title = "分析", sub = "图表报告")
              )),
              div(class = "soft-card",
                div(class = "section-title", "文件识别"),
                uiOutput("file_inventory_ui"),
                div(class = "section-title section-title-spaced", "变量角色"),
                uiOutput("role_summary_ui")
              ),
              div(class = "soft-card",
                div(class = "section-title", "质控概览"),
                uiOutput("quality_metrics"),
                div(class = "section-title section-title-spaced", "权重建议"),
                uiOutput("method_note_ui")
              ),
              uiOutput("cleaning_report_ui"),
              div(
                class = "action-grid-lite",
                action_card("样本量", "看原始、成人、完整样本。", "QC"),
                action_card("权重", "体检/实验室优先 MEC。", "Weight"),
                action_card("模型", "先过质控，再看模型。", "Model")
              ),
              tags$details(class = "detail-panel",
                tags$summary("字典 / 权重 / 代码"),
                div(class = "detail-body",
                  div(class = "section-title", "变量字典与清洗口径"),
                  div(class = "table-scroll", tableOutput("column_dictionary_table")),
                  div(class = "section-title section-title-spaced", "权重选择指南"),
                selectInput(
                  "weight_scenario",
                  "选择你的分析场景",
                  choices = c(
                    "只用问卷访谈变量" = "interview",
                    "包含体检或实验室变量" = "mec",
                    "空腹血糖/胰岛素子样本" = "fasting",
                    "饮食回顾分析" = "dietary",
                    "多个常规两年周期合并" = "multi_regular",
                    "包含 2017-March 2020 特殊周期" = "prepandemic"
                  ),
                  selected = "mec",
                  selectize = FALSE
                ),
                uiOutput("weight_recommendation_ui"),
                div(class = "table-scroll", tableOutput("weight_table")),
                  code_panel("多周期合并权重计算示例", make_multicycle_weight_code()),
                  div(class = "section-title section-title-spaced", "数据预览"),
                  div(class = "table-scroll", tableOutput("data_preview")),
                  code_panel("合并与预处理 R 代码模板", make_preprocess_code())
                )
              )
            )
          )
        )
      ),

      tabPanel(
        "STEP 04 质控与分析",
        div(class = "soft-card",
          section_head("STEP 04", "质控与分析", "先看总览，再看表格、模型、图形和报告"),
          div(
            class = "result-dock",
            div(class = "result-intro",
              div(
                div(class = "section-title", "结果区"),
                p("确认变量后，质控、表格、模型和图表会集中放在这里。")
              ),
              span(class = "result-order", "总览 → 表格 → 模型 → 图形 → 扩展 → 报告")
            ),
            uiOutput("analysis_workspace_ui")
          ),
          tags$details(class = "detail-panel",
            tags$summary("图表标准 / 代码"),
            div(class = "detail-body",
              div(class = "section-title", "图表标准"),
              div(class = "table-scroll", tableOutput("figure_recipe_table")),
              div(class = "section-title section-title-spaced", "解读地图"),
              div(class = "table-scroll", tableOutput("interpretation_map_table")),
              code_panel("分析代码", make_analysis_code())
            )
          )
        )
      ),

      tabPanel(
        "STEP 05 论文撰写",
        div(class = "soft-card",
          section_head("STEP 05", "论文写作", "把结果写成审稿人看得懂的结构"),
          div(class = "section-title", "写作路径"),
          visual_flow(list(
            list(num = "T", title = "题目", sub = "人群 + 暴露 + 结局"),
            list(num = "A", title = "摘要", sub = "目的 / 方法 / 结果"),
            list(num = "M", title = "方法", sub = "NHANES + 权重"),
            list(num = "R", title = "结果", sub = "表 1 + 模型 + 图"),
            list(num = "D", title = "讨论", sub = "机制 + 局限"),
            list(num = "C", title = "自查", sub = "STROBE + 可复现")
          )),
          div(
            class = "action-grid-lite",
            action_card("主线", "人群中，暴露是否关联结局。", "Story"),
            action_card("方法", "周期、权重、变量定义写清楚。", "Methods"),
            action_card("结论", "写关联和稳健性，少写因果。", "Caution")
          ),
          fluidRow(
            column(
              4,
              div(class = "soft-card card-input",
                div(class = "section-title", "下载"),
                resource_button("download_template", "论文模板 TXT"),
                resource_button("download_checklist", "投稿清单 CSV"),
                resource_button("download_analysis_code", "分析代码 R"),
                resource_button("download_resources", "资源目录 CSV")
              ),
              tags$details(class = "detail-panel",
                tags$summary("易错点"),
                div(class = "detail-body", uiOutput("pitfalls_ui"))
              ),
              tags$details(class = "detail-panel",
                tags$summary("STROBE"),
                div(class = "detail-body",
                  tags$p("横断面研究按 STROBE 自查。"),
                  tags$a("打开 STROBE Statement", href = "https://www.strobe-statement.org/", target = "_blank")
                )
              )
            ),
            column(
              8,
              div(class = "result-dock",
                div(class = "section-title", "写作区"),
                tags$details(class = "detail-panel",
                  tags$summary("论文模板"),
                  div(class = "detail-body",
                    div(class = "section-title", "标题与摘要模板"),
                    uiOutput("abstract_template_ui"),
                    div(class = "section-title section-title-spaced", "Methods 方法模板"),
                    uiOutput("methods_template_ui"),
                    div(class = "section-title section-title-spaced", "Results 结果模板"),
                    uiOutput("results_template_ui"),
                    div(class = "section-title section-title-spaced", "Discussion 讨论模板"),
                    uiOutput("discussion_template_ui")
                  )
                ),
                tags$details(class = "detail-panel",
                  tags$summary("标题 / 参考 / 清单"),
                  div(class = "detail-body",
                    div(class = "section-title", "Title 标题套路"),
                    div(class = "table-scroll", tableOutput("title_templates_table")),
                    div(class = "section-title section-title-spaced", "NHANES 高分参考论文套路"),
                    div(class = "table-scroll", tableOutput("reference_papers_table")),
                    div(class = "section-title section-title-spaced", "投稿前自查清单"),
                    div(class = "table-scroll", tableOutput("submission_checklist_table"))
                  )
                ),
                tags$details(class = "detail-panel",
                  tags$summary("资源 / 期刊"),
                  div(class = "detail-body",
                    div(class = "section-title", "资源目录与官方网址"),
                    div(class = "table-scroll", tableOutput("resource_catalog_table")),
                    div(class = "section-title section-title-spaced", "推荐期刊与参考套路"),
                    div(class = "table-scroll", tableOutput("journal_table"))
                  )
                )
              )
            )
          )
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

  output$ideas_table <- compact_table(research_ideas())
  output$download_route_table <- compact_table(download_route())
  output$column_dictionary_table <- compact_table(column_dictionary())
  output$figure_recipe_table <- compact_table(figure_recipe_catalog())
  output$interpretation_map_table <- compact_table(report_interpretation_map())
  output$pitfall_table <- compact_table(pitfall_table())
  output$sci_table <- compact_table(sci_reasons())
  output$codebook_table <- compact_table(codebook_focus())
  output$weight_table <- compact_table(weight_guide())
  output$download_plan_ui <- renderUI({
    download_plan_panel(
      input$download_goal %||% "bmi_hypertension",
      input$cycle_choice %||% "2021-2023",
      input$custom_keywords %||% ""
    )
  })
  output$module_download_cards_ui <- renderUI({
    tagList(
      official_file_cards(input$download_goal %||% "bmi_hypertension", input$cycle_choice %||% "2021-2023"),
      div(class = "tip-box info", "Doc 用来查看变量定义和编码；Data XPT 才是需要下载并上传的分析数据。按钮均指向 CDC/NCHS 官方页面。")
    )
  })
  output$weight_recommendation_ui <- renderUI({
    rec <- switch(
      input$weight_scenario %||% "mec",
      interview = c("推荐权重：WTINT2YR", "只使用家庭访谈问卷变量时可用访谈权重，样本量通常最大。"),
      mec = c("推荐权重：WTMEC2YR", "只要包含体检或多数实验室变量，就优先考虑 MEC 权重。BMI-高血压示例属于这个场景。"),
      fasting = c("推荐权重：WTSAF2YR 或对应 fasting subsample weight", "空腹血糖、胰岛素等变量只在子样本中测量，不能套用全体 MEC 权重。"),
      dietary = c("推荐权重：WTDRD1 / WTDR2D", "饮食回顾有专门权重，需按 day 1、day 2 或两日均值选择。"),
      multi_regular = c("推荐权重：原两年权重 / 周期数", "例如合并 3 个常规两年周期，通常用 WTMEC2YR / 3。"),
      prepandemic = c("推荐权重：按 CDC pre-pandemic guidance 折算", "2017-March 2020 是 3.2 年特殊周期，和 2017-2018 合并时不能机械除以周期数。")
    )
    div(class = "tip-box warning", div(class = "tip-title", rec[[1]]), div(class = "tip-body", rec[[2]]))
  })

  show_role_modal <- function(raw = NULL) {
    if (is.null(raw)) {
      raw <- tryCatch(isolate(raw_dataset()), error = function(e) NULL)
    }
    if (is.null(raw)) {
      showNotification("请先上传数据", type = "warning", duration = 2)
      return(invisible(NULL))
    }
    data <- raw$data
    current_roles <- isolate(role_state())
    requested_exposure <- isolate(input$exposure_type %||% "bmi")
    requested_outcome <- isolate(input$outcome_type %||% "hypertension_140")
    defaults <- current_roles %||% role_defaults_for(data, requested_exposure, requested_outcome)
    var_choices <- variable_choice_vector(data)
    outcome_choices <- outcome_choice_vector(data)
    file_table <- file_inventory_table(raw$files, data)
    var_table <- variable_catalog_table(data, limit = 24)
    showModal(modalDialog(
      title = "确认研究变量",
      div(
        class = "role-modal",
        div(class = "tip-box info", "文件和字段已读入。先确认核心变量、结局和协变量；默认值可以直接用。"),
        div(class = "section-title", "已识别文件"),
        div(class = "table-scroll compact-table", simple_table_ui(file_table)),
        div(class = "section-title section-title-spaced", "变量设置"),
        fluidRow(
          column(
            6,
            selectInput("role_exposure", "核心变量（暴露）", choices = var_choices, selected = defaults$exposure %||% "", selectize = FALSE),
            selectInput("role_exposure_mode", "暴露处理", choices = c("按数据判断" = "auto", "按二分类处理" = "binary", "按连续变量处理" = "continuous", "按多分类变量处理" = "categorical"), selected = defaults$exposure_mode %||% "auto", selectize = FALSE),
            selectInput("role_outcome", "结局变量", choices = outcome_choices, selected = defaults$outcome %||% "", selectize = FALSE),
            selectInput("role_outcome_mode", "结局处理", choices = c("按二分类判断" = "auto", "按高值 P75 二分类" = "high_value", "按多分类变量处理" = "categorical"), selected = defaults$outcome_mode %||% "auto", selectize = FALSE)
          ),
          column(
            6,
            selectInput("role_covars", "协变量", choices = variable_choice_vector(data, empty = FALSE), selected = defaults$covars %||% character(0), multiple = TRUE),
            selectInput("role_age", "年龄字段", choices = var_choices, selected = defaults$age %||% "", selectize = FALSE),
            selectInput("role_sex", "性别字段", choices = var_choices, selected = defaults$sex %||% "", selectize = FALSE),
            selectInput("role_weight", "权重字段", choices = var_choices, selected = defaults$weight %||% "", selectize = FALSE)
          )
        ),
        tags$details(class = "detail-panel",
          tags$summary("高级：ID、抽样设计与变量预览"),
          div(class = "detail-body",
            fluidRow(
              column(4, selectInput("role_seqn", "SEQN / ID", choices = var_choices, selected = defaults$seqn %||% "", selectize = FALSE)),
              column(4, selectInput("role_psu", "PSU", choices = var_choices, selected = defaults$psu %||% "", selectize = FALSE)),
              column(4, selectInput("role_strata", "Strata", choices = var_choices, selected = defaults$strata %||% "", selectize = FALSE))
            ),
            fluidRow(
              column(6, selectInput("role_race", "种族/族裔", choices = var_choices, selected = defaults$race %||% "", selectize = FALSE)),
              column(6, selectInput("role_pir", "收入贫困比", choices = var_choices, selected = defaults$pir %||% "", selectize = FALSE))
            ),
            div(class = "table-scroll compact-table", simple_table_ui(var_table))
          )
        )
      ),
      footer = tagList(
        modalButton("稍后设置"),
        actionButton("confirm_roles", "确认并生成分析集", class = "btn calc-btn")
      ),
      easyClose = TRUE,
      size = "l"
    ))
  }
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

  observeEvent(input$go_preprocess, {
    updateTabsetPanel(session, "main_tab", selected = "STEP 03 数据预处理")
  }, ignoreInit = TRUE)
  observeEvent(input$hero_start, {
    updateTabsetPanel(session, "main_tab", selected = "STEP 02 数据下载")
  }, ignoreInit = TRUE)
  observeEvent(input$hero_demo, {
    updateTabsetPanel(session, "main_tab", selected = "STEP 04 质控与分析")
  }, ignoreInit = TRUE)
  observeEvent(input$go_results, {
    updateTabsetPanel(session, "main_tab", selected = "STEP 04 质控与分析")
  }, ignoreInit = TRUE)
  observeEvent(input$hero_path, {
    showModal(modalDialog(
      title = "Nhanes数据库全流程",
      div(
        class = "learning-rail",
        path_card("01", "定题", "写清人群、暴露、结局。"),
        path_card("02", "找数", "Doc 查变量，Data XPT 存数据。"),
        path_card("03", "清洗", "SEQN 合并，核对权重和缺失。"),
        path_card("04", "分析", "Table 1、模型、RCS、森林图。"),
        path_card("05", "写作", "写清方法、结果和局限。")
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
  observeEvent(input$data_source, {
    upload_canceled(TRUE)
    clear_analysis()
    clear_upload_state()
    set_upload_status("idle", "未上传文件")
  }, ignoreInit = TRUE)
  observeEvent(input$user_file, {
    if (is.null(input$user_file)) {
      clear_analysis()
      return(invisible(NULL))
    }
    upload_canceled(FALSE)
    clear_analysis()
    clear_upload_state()
    tryCatch({
      data <- read_user_data(input$user_file$datapath, input$user_file$name)
      raw <- list(data = data, files = NULL, label = input$user_file$name)
      merged_state(raw)
      set_upload_status("success", paste0("上传成功：", input$user_file$name, "；", nrow(data), " 行，", ncol(data), " 列。请确认研究变量。"))
      showNotification("上传成功", type = "message", duration = 2)
      session$onFlushed(function() show_role_modal(raw), once = TRUE)
    }, error = function(err) {
      clear_upload_state()
      set_upload_status("error", paste0("上传失败：", conditionMessage(err)))
      showNotification("上传失败", type = "error", duration = 3)
    })
  }, ignoreInit = TRUE)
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
      merged <- merge_nhanes_files(files)
      raw <- list(data = merged, files = files, label = "上传模块数据")
      merged_state(raw)
      set_upload_status("success", paste0("上传成功：", nrow(input$user_files), " 个文件；合并后 ", nrow(merged), " 行，", ncol(merged), " 列。请确认研究变量。"))
      showNotification("上传成功", type = "message", duration = 2)
      session$onFlushed(function() show_role_modal(raw), once = TRUE)
    }, error = function(err) {
      clear_upload_state()
      set_upload_status("error", paste0("上传失败：", conditionMessage(err)))
      showNotification("上传失败", type = "error", duration = 3)
    })
  }, ignoreInit = TRUE)
  observeEvent(input$exposure_type, {
    clear_analysis()
    role_state(NULL)
  }, ignoreInit = TRUE)
  observeEvent(input$outcome_type, {
    clear_analysis()
    role_state(NULL)
  }, ignoreInit = TRUE)
  observeEvent(input$min_age, clear_analysis(), ignoreInit = TRUE)
  observeEvent(input$cancel_upload, {
    upload_canceled(TRUE)
    clear_analysis()
    clear_upload_state()
    set_upload_status("cancel", "已取消上传")
    session$sendCustomMessage("clearFileInput", "user_file")
    session$sendCustomMessage("clearFileInput", "user_files")
    showNotification("已取消上传", type = "message", duration = 2)
  }, ignoreInit = TRUE)

  raw_dataset <- reactive({
    stored <- merged_state()
    if (!is.null(stored) && !isTRUE(upload_canceled())) return(stored)
    if (is.null(input$data_source) || identical(input$data_source, "upload_merged")) {
      req(!isTRUE(upload_canceled()))
      req(input$user_file)
      data <- read_user_data(input$user_file$datapath, input$user_file$name)
      return(list(data = data, files = NULL, label = input$user_file$name))
    }
    req(!isTRUE(upload_canceled()))
    req(input$user_files)
    files <- read_uploaded_files(input$user_files$datapath, input$user_files$name)
    list(data = merge_nhanes_files(files), files = files, label = "上传模块数据")
  })

  observeEvent(raw_dataset(), {
    cols <- names(raw_dataset()$data)
    choices <- c("未选择" = "", cols)
    upd <- function(id, candidates) updateSelectInput(session, id, choices = choices, selected = guess_column(cols, candidates))
    upd("map_seqn", c("SEQN", "seqn", "id"))
    upd("map_age", c("RIDAGEYR", "age"))
    upd("map_sex", c("RIAGENDR", "sex", "gender"))
    upd("map_race", c("RIDRETH3", "race", "race_ethnicity"))
    upd("map_pir", c("INDFMPIR", "pir"))
    upd("map_weight", c("WTMEC2YR", "WTMECPRP", "WTINT2YR", "weight"))
    upd("map_psu", c("SDMVPSU", "psu"))
    upd("map_strata", c("SDMVSTRA", "strata"))
    upd("map_uric_acid", c("LBXSUA", "uric_acid", "ua"))
    upd("map_bmi", c("BMXBMI", "bmi"))
    upd("map_sbp1", c("BPXOSY1", "BPXSY1", "sbp1", "sbp"))
    upd("map_sbp2", c("BPXOSY2", "BPXSY2", "sbp2"))
    upd("map_sbp3", c("BPXOSY3", "BPXSY3", "sbp3"))
    upd("map_dbp1", c("BPXODI1", "BPXDI1", "dbp1", "dbp"))
    upd("map_dbp2", c("BPXODI2", "BPXDI2", "dbp2"))
    upd("map_dbp3", c("BPXODI3", "BPXDI3", "dbp3"))
    upd("map_self_hbp", c("BPQ020", "self_hbp", "hypertension_self"))
    upd("map_hbp_med", c("BPQ150", "BPQ050A", "hbp_med", "hypertension_med"))
    upd("map_hba1c", c("LBXGH", "hba1c"))
    upd("map_glucose", c("LBXGLU", "glucose"))
    upd("map_diabetes_self", c("DIQ010", "diabetes_self"))
    upd("map_smoker", c("SMQ020", "smoker", "smoking"))
    upd("map_active", c("PAQ605", "active", "physical_activity"))
  }, ignoreInit = TRUE)

  current_mapping <- reactive({
    list(
      seqn = input$map_seqn, age = input$map_age, sex = input$map_sex, race = input$map_race, pir = input$map_pir,
      weight = input$map_weight, psu = input$map_psu, strata = input$map_strata,
      uric_acid = input$map_uric_acid, bmi = input$map_bmi,
      sbp1 = input$map_sbp1, sbp2 = input$map_sbp2, sbp3 = input$map_sbp3,
      dbp1 = input$map_dbp1, dbp2 = input$map_dbp2, dbp3 = input$map_dbp3,
      self_hbp = input$map_self_hbp, hbp_med = input$map_hbp_med,
      hba1c = input$map_hba1c, glucose = input$map_glucose, diabetes_self = input$map_diabetes_self,
      smoker = input$map_smoker, active = input$map_active
    )
  })

  run_current_analysis <- function() {
    tryCatch({
      if (is.null(input$data_source) || identical(input$data_source, "upload_merged")) {
        if (isTRUE(upload_canceled()) || is.null(input$user_file)) {
          analysis_state(NULL)
          analysis_error("请先上传 CSV，再运行。")
          return(invisible(NULL))
        }
      }
      if (identical(input$data_source, "upload_files")) {
        if (isTRUE(upload_canceled()) || is.null(input$user_files) || nrow(input$user_files) == 0) {
          analysis_state(NULL)
          analysis_error("请先上传模块文件。")
          return(invisible(NULL))
        }
      }
      raw <- raw_dataset()
      roles <- role_state()
      if (is.null(roles)) {
        roles <- role_defaults_for(raw$data, input$exposure_type %||% "bmi", input$outcome_type %||% "hypertension_140")
        roles$labels <- variable_labels_for(names(raw$data))
      }
      result <- tryCatch(
        analyze_nhanes_roles(raw$data, roles, input$min_age %||% 18),
        error = function(err) {
          if (grepl("关键变量完整", conditionMessage(err), fixed = TRUE)) {
            stop("请重新确认弹窗中的核心变量、结局变量和协变量；当前选择没有形成可分析样本。", call. = FALSE)
          }
          stop(err)
        }
      )
      analysis_state(result)
      analysis_error(NULL)
      set_upload_status("success", paste0("已确认变量并完成分析：", result$clean$exposure_label, " → ", result$clean$outcome_label, "；分析样本 ", result$clean$analysis_n, " 人。"))
      showNotification("分析集已完成", type = "message", duration = 3)
    }, error = function(err) {
      analysis_state(NULL)
      analysis_error(conditionMessage(err))
    })
  }

  observeEvent(input$run_analysis, {
    show_role_modal()
  }, ignoreInit = TRUE)

  observeEvent(input$confirm_roles, {
    raw <- raw_dataset()
    roles <- roles_from_inputs(input, raw$data)
    role_state(roles)
    removeModal()
    run_current_analysis()
  }, ignoreInit = TRUE)

  result <- reactive({
    req(analysis_state())
    analysis_state()
  })

  output$data_error_ui <- renderUI({
    err <- analysis_error()
    if (is.null(err)) return(NULL)
    div(class = "error-box", paste("未生成：", err))
  })

  output$upload_status_ui <- renderUI({
    st <- upload_status()
    div(class = paste("upload-status", st$state), st$message)
  })

  output$auto_mapping_ui <- renderUI({
    if (isTRUE(upload_canceled())) {
      return(div(class = "upload-status idle", "未上传文件"))
    }
    raw <- tryCatch(raw_dataset(), error = function(e) NULL)
    if (is.null(raw)) {
      return(tagList(
        div(class = "upload-status idle", "等待上传"),
        div(class = "tip-box info", "建议一次放入 DEMO、暴露模块和结局模块。")
      ))
    }
    roles <- role_state()
    if (!is.null(roles)) {
      out_label <- if (grepl("^__", roles$outcome %||% "")) sub("^__", "", roles$outcome) else variable_label(roles$outcome)
      return(tagList(
        div(class = "upload-status success", paste0("已确认：", variable_label(roles$exposure), " → ", out_label)),
        div(class = "tip-box info", "合并 CSV 可下载；质控、图表和报告已进入结果区。")
      ))
    }
    choice <- choose_analysis_type(raw$data, input$exposure_type %||% "bmi", input$outcome_type %||% "hypertension_140")
    mapping <- choice$mapping
    exposure_ready <- choice$exposure %in% names(choice$available$exposures) && isTRUE(choice$available$exposures[[choice$exposure]])
    outcome_ready <- choice$outcome %in% names(choice$available$outcomes) && isTRUE(choice$available$outcomes[[choice$outcome]])
    detected <- c(
      if (nzchar(mapping$age) && nzchar(mapping$sex)) "人口学 DEMO",
      if (nzchar(mapping$smoker)) "吸烟 SMQ",
      if (nzchar(mapping$self_hbp) || nzchar(mapping$hbp_med)) "高血压问卷 BPQ",
      if (nzchar(mapping$sbp1) || nzchar(mapping$dbp1)) "血压体检 BPXO",
      if (nzchar(mapping$uric_acid)) "生化 BIOPRO",
      if (nzchar(mapping$bmi)) "体测 BMX",
      if (nzchar(mapping$diabetes_self)) "糖尿病 DIQ"
    )
    tagList(
      div(class = paste("upload-status", if (exposure_ready && outcome_ready) "success" else "error"), paste0(
        if (exposure_ready && outcome_ready) "已匹配：" else "还差文件：",
        analysis_choice_label(choice$exposure, choice$outcome)
      )),
      div(class = "tip-box info", paste0("已合并模块：", if (length(detected) > 0) paste(detected, collapse = "、") else "暂未识别到核心模块"))
    )
  })

  output$file_inventory_ui <- renderUI({
    raw <- tryCatch(raw_dataset(), error = function(e) NULL)
    if (is.null(raw)) return(empty_state("等待上传", "上传后显示文件类型和关键变量。"))
    div(class = "table-scroll compact-table", simple_table_ui(file_inventory_table(raw$files, raw$data)))
  })

  output$role_summary_ui <- renderUI({
    raw <- tryCatch(raw_dataset(), error = function(e) NULL)
    if (is.null(raw)) return(empty_state("等待确认", "上传后会弹出变量确认窗口。"))
    roles <- role_state()
    if (is.null(roles)) {
      defaults <- role_defaults_for(raw$data, input$exposure_type %||% "bmi", input$outcome_type %||% "hypertension_140")
      return(tagList(
        div(class = "upload-status idle", "变量待确认"),
        div(class = "tip-box info", paste0("建议：", variable_label(defaults$exposure), " → ", if (grepl("^__", defaults$outcome)) sub("^__", "", defaults$outcome) else variable_label(defaults$outcome))),
        actionButton("open_role_modal", "打开变量确认", class = "btn secondary-btn")
      ))
    }
    out_label <- if (grepl("^__", roles$outcome %||% "")) sub("^__", "", roles$outcome) else variable_label(roles$outcome)
    tagList(
      div(class = "upload-status success", "变量已确认"),
      div(class = "role-chip-grid",
        div(class = "role-chip", span("核心变量"), strong(variable_label(roles$exposure))),
        div(class = "role-chip", span("结局变量"), strong(out_label)),
        div(class = "role-chip", span("协变量"), strong(if (length(roles$covars) > 0) paste(vapply(roles$covars, variable_label, character(1)), collapse = "、") else "未选择")),
        div(class = "role-chip", span("权重"), strong(variable_label(roles$weight)))
      ),
      actionButton("open_role_modal", "重新确认变量", class = "btn secondary-btn")
    )
  })

  observeEvent(input$open_role_modal, {
    show_role_modal()
  }, ignoreInit = TRUE)

  output$merged_download_ui <- renderUI({
    raw <- merged_state()
    if (is.null(raw) || isTRUE(upload_canceled())) return(NULL)
    div(
      class = "download-row compact-downloads",
      downloadButton("download_merged_data", "下载合并 CSV", class = "download-btn"),
      span(class = "metric-sub", paste0(nrow(raw$data), " 行 / ", ncol(raw$data), " 列"))
    )
  })

  output$data_preview <- compact_table({
    head(raw_dataset()$data, 12)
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
      downloadButton("download_clean_report", "清洗报告 TXT", class = "download-btn"),
      downloadButton("download_analysis_report", "分析报告 TXT", class = "download-btn")
    )
  })

  output$analysis_workspace_ui <- renderUI({
    if (is.null(analysis_state())) {
      return(empty_state("暂无结果", "先在 STEP 03 上传 DEMO 和目标模块，再确认变量。"))
    }
    div(
      class = "analysis-workspace",
      uiOutput("analysis_downloads_ui"),
      tabsetPanel(
        id = "analysis_tab",
        type = "pills",
        tabPanel(
          "总览",
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("样本质控"), span("先确认样本量、缺失和权重")),
            uiOutput("quality_metrics"),
            uiOutput("method_note_ui")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("变量完整率"), span("关键字段缺失一眼看清")),
            div(class = "plot-wrap", plotOutput("missingness_plot", height = "620px")),
            br(),
            downloadButton("download_missingness", "下载完整率图 PNG", class = "download-btn")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("筛选流程"), span("Figure 1")),
            div(class = "plot-wrap plot-wrap-flow", plotOutput("flow_plot", height = "620px")),
            br(),
            div(class = "table-scroll", tableOutput("flow_table_analysis")),
            br(),
            downloadButton("download_flow", "下载 Figure 1 PNG", class = "download-btn")
          )
        ),
        tabPanel(
          "Table 1",
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("暴露分布图"), span("先看数据形状，再看 P 值")),
            div(class = "plot-wrap", plotOutput("distribution_plot", height = "620px")),
            br(),
            downloadButton("download_distribution", "下载暴露分布图 PNG", class = "download-btn")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("基线表"), span("按暴露分组描述人群")),
            div(class = "table-scroll", tableOutput("table1")),
            br(),
            downloadButton("download_table1", "下载 Table 1 CSV", class = "download-btn")
          )
        ),
        tabPanel(
          "模型",
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("模型阶梯图"), span("三模型逐步校正后的稳定性")),
            div(class = "plot-wrap", plotOutput("model_ladder_plot", height = "620px")),
            br(),
            downloadButton("download_model_plot", "下载模型阶梯图 PNG", class = "download-btn")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("三模型结果"), span("未校正、人口学校正、完全校正")),
            div(class = "table-scroll", tableOutput("model_table")),
            br(),
            downloadButton("download_model", "下载三模型结果 CSV", class = "download-btn")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("加权比例图"), span("方向判断")),
            div(class = "plot-wrap", plotOutput("prevalence_plot", height = "620px")),
            br(),
            div(class = "tip-box info", "比例图只用于快速看方向；正式结论以复杂抽样设计复核后的模型为准。"),
            downloadButton("download_prevalence", "下载比例图 PNG", class = "download-btn")
          )
        ),
        tabPanel(
          "图形",
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("RCS 曲线"), span("连续暴露的非线性")),
            div(class = "plot-wrap", plotOutput("rcs_plot", height = "620px")),
            br(),
            div(class = "tip-box info", uiOutput("rcs_interpret_ui")),
            downloadButton("download_rcs", "下载 RCS 图片 PNG", class = "download-btn")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("森林图"), span("亚组方向是否一致")),
            div(class = "plot-wrap", plotOutput("forest_plot", height = "660px")),
            br(),
            div(class = "table-scroll", tableOutput("forest_table")),
            br(),
            downloadButton("download_forest", "下载森林图 PNG", class = "download-btn")
          )
        ),
        tabPanel(
          "扩展",
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("敏感性森林图"), span("不同方案下方向是否稳定")),
            div(class = "plot-wrap", plotOutput("sensitivity_plot", height = "620px")),
            br(),
            downloadButton("download_sensitivity_plot", "下载敏感性图 PNG", class = "download-btn")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("敏感性分析"), span("稳健性检查")),
            div(class = "table-scroll", tableOutput("sensitivity_table")),
            br(),
            downloadButton("download_sensitivity", "下载敏感性分析 CSV", class = "download-btn")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("因果推断 / BKMR / 中介"), span("教学型进阶模块")),
            tip_box("边界提醒", HTML("NHANES 横断面数据不能仅凭这些模块证明因果；正式论文需写清假设和局限。"), "warning"),
            div(class = "section-title", "因果推断"),
            div(class = "table-scroll", tableOutput("causal_table")),
            br(),
            downloadButton("download_causal", "下载因果推断 CSV", class = "download-btn"),
            div(class = "section-title section-title-spaced", "BKMR 混合暴露预检"),
            div(class = "table-scroll", tableOutput("bkmr_table")),
            br(),
            downloadButton("download_bkmr", "下载 BKMR 预检 CSV", class = "download-btn"),
            div(class = "section-title section-title-spaced", "中介分析"),
            div(class = "table-scroll", tableOutput("mediation_table")),
            br(),
            downloadButton("download_mediation", "下载中介分析 CSV", class = "download-btn")
          )
        ),
        tabPanel(
          "报告",
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("详细解读"), span("可直接改写进结果段")),
            uiOutput("interpretation_ui"),
            br(),
            downloadButton("download_interpretation", "下载结果解读 TXT", class = "download-btn")
          )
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

  output$flow_plot <- renderPlot(draw_flow_plot(result()), res = 144, execOnResize = TRUE)
  output$missingness_plot <- renderPlot(draw_missingness_plot(result(), preview = TRUE), res = 144, execOnResize = TRUE)
  output$distribution_plot <- renderPlot(draw_exposure_distribution_plot(result(), preview = TRUE), res = 144, execOnResize = TRUE)
  output$model_ladder_plot <- renderPlot(draw_model_ladder_plot(result(), preview = TRUE), res = 144, execOnResize = TRUE)
  output$prevalence_plot <- renderPlot(draw_prevalence_plot(result(), preview = TRUE), res = 144, execOnResize = TRUE)
  output$rcs_plot <- renderPlot(draw_rcs_plot(result(), preview = TRUE), res = 144, execOnResize = TRUE)
  output$forest_plot <- renderPlot(draw_forest_plot(result(), preview = TRUE), res = 144, execOnResize = TRUE)
  output$sensitivity_plot <- renderPlot(draw_sensitivity_plot(result(), preview = TRUE), res = 144, execOnResize = TRUE)

  output$rcs_interpret_ui <- renderUI({
    r <- result()
    if (isTRUE(r$rcs$ok)) {
      HTML(paste0("<strong>RCS 解读：</strong>P for non-linearity = ", fmt_p(r$rcs$p_non_linear), "。曲线展示的是以中位数暴露水平为参照的 OR 变化，正式投稿建议用 <code>survey</code> + <code>rms</code> 或 replicate weights 复核。"))
    } else {
      HTML("<strong>RCS 解读：</strong>当前数据的暴露取值或样本量不足，暂不建议报告 RCS。")
    }
  })

  output$interpretation_ui <- renderUI({
    div(class = "template-box", paste(result()$interpretation, collapse = "\n\n"))
  })

  output$pitfalls_ui <- renderUI(bullet_list(result()$paper$pitfalls))

  output$abstract_template_ui <- renderUI({
    paper <- result()$paper
    tagList(
      template_card("标题模板（Title）", "Template", paper$title),
      template_card("摘要模板（Abstract）", "4 段式", paste(paper$abstract, collapse = "\n\n"))
    )
  })

  output$methods_template_ui <- renderUI({
    template_card("Methods 方法学模板", "6 小节", paste(result()$paper$methods, collapse = "\n\n"))
  })

  output$results_template_ui <- renderUI({
    template_card("Results 结果写作模板", "4 段式", paste(result()$paper$results, collapse = "\n\n"))
  })

  output$discussion_template_ui <- renderUI({
    template_card("Discussion 讨论模板", "5 段式", paste(discussion_template(), collapse = "\n\n"))
  })

  output$download_example_csv <- downloadHandler(
    filename = function() "nhanes_bmi_hypertension_local_demo.csv",
    content = function(file) write_csv_excel(make_example_nhanes(), file)
  )
  output$download_official_manifest <- downloadHandler(
    filename = function() "nhanes_official_bmi_hypertension_download_plan.csv",
    content = function(file) write_csv_excel(official_download_manifest(input$download_goal %||% "bmi_hypertension", input$cycle_choice %||% "2021-2023"), file)
  )
  output$download_variable_template <- downloadHandler(
    filename = function() "nhanes_variable_record_template.csv",
    content = function(file) write_csv_excel(variable_record_template(), file)
  )
  output$download_preprocess_code <- downloadHandler(
    filename = function() "nhanes_preprocess.R",
    content = function(file) writeLines(make_preprocess_code(), file, useBytes = TRUE)
  )
  output$download_analysis_code <- downloadHandler(
    filename = function() "nhanes_analysis.R",
    content = function(file) writeLines(make_analysis_code(), file, useBytes = TRUE)
  )
  output$download_merged_data <- downloadHandler(
    filename = function() "nhanes_merged_uploaded_data.csv",
    content = function(file) {
      raw <- merged_state()
      if (is.null(raw)) stop("暂无合并数据。")
      write_csv_excel(raw$data, file)
    }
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
  output$download_flow <- downloadHandler(
    filename = function() "nhanes_participant_flow.png",
    content = function(file) {
      open_plot_device(file, width = 3600, height = 2500, res = 360)
      draw_flow_plot(result())
      dev.off()
    }
  )
  output$download_missingness <- downloadHandler(
    filename = function() "nhanes_variable_completeness.png",
    content = function(file) {
      open_plot_device(file, width = 3600, height = 2400, res = 360)
      draw_missingness_plot(result())
      dev.off()
    }
  )
  output$download_distribution <- downloadHandler(
    filename = function() "nhanes_exposure_distribution.png",
    content = function(file) {
      open_plot_device(file, width = 3600, height = 2400, res = 360)
      draw_exposure_distribution_plot(result())
      dev.off()
    }
  )
  output$download_model_plot <- downloadHandler(
    filename = function() "nhanes_model_ladder.png",
    content = function(file) {
      open_plot_device(file, width = 3600, height = 2400, res = 360)
      draw_model_ladder_plot(result())
      dev.off()
    }
  )
  output$download_prevalence <- downloadHandler(
    filename = function() "nhanes_weighted_prevalence.png",
    content = function(file) {
      open_plot_device(file, width = 3600, height = 2400, res = 360)
      draw_prevalence_plot(result())
      dev.off()
    }
  )
  output$download_rcs <- downloadHandler(
    filename = function() "nhanes_rcs_curve.png",
    content = function(file) {
      open_plot_device(file, width = 3600, height = 2400, res = 360)
      draw_rcs_plot(result())
      dev.off()
    }
  )
  output$download_forest <- downloadHandler(
    filename = function() "nhanes_subgroup_forest.png",
    content = function(file) {
      open_plot_device(file, width = 3600, height = 2600, res = 360)
      draw_forest_plot(result())
      dev.off()
    }
  )
  output$download_sensitivity_plot <- downloadHandler(
    filename = function() "nhanes_sensitivity_forest.png",
    content = function(file) {
      open_plot_device(file, width = 3600, height = 2400, res = 360)
      draw_sensitivity_plot(result())
      dev.off()
    }
  )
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
