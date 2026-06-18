`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
}

fmt_num <- function(x, digits = 2) {
  if (length(x) == 0) return("")
  ifelse(is.na(x), "", formatC(x, format = "f", digits = digits, big.mark = ","))
}

fmt_pct <- function(x, digits = 1) {
  if (length(x) == 0) return("")
  ifelse(is.na(x), "", paste0(formatC(100 * x, format = "f", digits = digits), "%"))
}

fmt_p <- function(p) {
  if (length(p) == 0) return("")
  ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3)))
}

make_example_nhanes <- function(n = 960, seed = 20260513) {
  set.seed(seed)
  age <- round(pmin(80, pmax(20, rnorm(n, mean = 48, sd = 17))))
  sex <- sample(c(1, 2), n, replace = TRUE, prob = c(0.49, 0.51))
  race <- sample(c(1, 2, 3, 4, 6), n, replace = TRUE, prob = c(0.12, 0.18, 0.37, 0.23, 0.10))
  bmi <- pmax(17, rnorm(n, 27.2 + 0.045 * (age - 45) + ifelse(sex == 2, 0.8, 0), 5.6))
  smoke <- rbinom(n, 1, plogis(-0.45 + 0.018 * (age - 45) + ifelse(sex == 1, 0.35, -0.15)))
  activity <- rbinom(n, 1, plogis(0.65 - 0.015 * (age - 45) - 0.06 * (bmi - 27)))
  uric_acid <- rnorm(n, 5.35 + ifelse(sex == 1, 0.78, 0) + 0.035 * (bmi - 27) + 0.010 * (age - 45), 1.15)
  uric_acid <- pmin(11.5, pmax(2.1, uric_acid))
  hba1c <- rnorm(n, 5.35 + 0.018 * (age - 45) + 0.05 * pmax(0, bmi - 25) + 0.22 * smoke, 0.55)
  glucose <- rnorm(n, 94 + 0.42 * (age - 45) + 1.15 * pmax(0, bmi - 25) + 3.5 * smoke, 16)
  sbp_base <- 114 + 0.56 * (age - 45) + 0.92 * pmax(0, bmi - 25) + 1.6 * (uric_acid - 5.5) + 3.0 * smoke
  dbp_base <- 72 + 0.16 * (age - 45) + 0.42 * pmax(0, bmi - 25) + 0.90 * (uric_acid - 5.5) + 1.6 * smoke
  sbp <- rnorm(n, sbp_base, 12.5)
  dbp <- rnorm(n, dbp_base, 8.5)
  diabetes_probability <- plogis(-4.25 + 0.040 * age + 0.105 * (bmi - 25) + 0.55 * smoke)
  diabetes_self <- rbinom(n, 1, diabetes_probability)
  hypertension_probability <- plogis(-5.65 + 0.052 * age + 0.118 * (bmi - 25) + 0.18 * (uric_acid - 5.5) + 0.28 * smoke)
  self_hbp <- rbinom(n, 1, hypertension_probability)
  hbp_med <- rbinom(n, 1, pmax(0.02, hypertension_probability * 0.55))
  exam_weight <- round(runif(n, 2200, 14500), 2)

  miss <- function(x, p) {
    idx <- sample.int(length(x), size = floor(length(x) * p))
    x[idx] <- NA
    x
  }

  data.frame(
    SEQN = seq_len(n) + 100000,
    cycle = sample(c("2015-2016", "2017-2018", "2017-March 2020"), n, replace = TRUE),
    RIDAGEYR = age,
    RIAGENDR = sex,
    RIDRETH3 = race,
    INDFMPIR = round(pmax(0.2, pmin(5, rlnorm(n, log(2.2), 0.55))), 2),
    BMXBMI = round(miss(bmi, 0.035), 1),
    LBXSUA = round(miss(uric_acid, 0.040), 1),
    LBXGH = round(miss(hba1c, 0.045), 1),
    LBXGLU = round(miss(glucose, 0.060), 0),
    BPXSY1 = round(miss(sbp + rnorm(n, 0, 2.1), 0.050), 0),
    BPXSY2 = round(miss(sbp + rnorm(n, 0, 2.1), 0.055), 0),
    BPXSY3 = round(miss(sbp + rnorm(n, 0, 2.1), 0.060), 0),
    BPXOSY1 = round(miss(sbp + rnorm(n, 0, 2.1), 0.050), 0),
    BPXOSY2 = round(miss(sbp + rnorm(n, 0, 2.1), 0.055), 0),
    BPXOSY3 = round(miss(sbp + rnorm(n, 0, 2.1), 0.060), 0),
    BPXODI1 = round(miss(dbp + rnorm(n, 0, 1.7), 0.050), 0),
    BPXODI2 = round(miss(dbp + rnorm(n, 0, 1.7), 0.055), 0),
    BPXODI3 = round(miss(dbp + rnorm(n, 0, 1.7), 0.060), 0),
    DIQ010 = ifelse(diabetes_self == 1, 1, 2),
    BPQ020 = ifelse(self_hbp == 1, 1, 2),
    BPQ150 = ifelse(hbp_med == 1, 1, 2),
    BPQ050A = ifelse(hbp_med == 1, 1, 2),
    SMQ020 = ifelse(smoke == 1, 1, 2),
    PAQ605 = ifelse(activity == 1, 1, 2),
    WTINT2YR = exam_weight,
    WTMEC2YR = exam_weight * runif(n, 0.78, 1.18),
    WTMECPRP = exam_weight * runif(n, 0.70, 1.25),
    SDMVPSU = sample(1:2, n, replace = TRUE),
    SDMVSTRA = sample(120:155, n, replace = TRUE),
    stringsAsFactors = FALSE
  )
}

module_guide <- function() {
  data.frame(
    模块 = c("Demographics", "Examination", "Laboratory", "Questionnaire", "Dietary"),
    常用文件 = c("DEMO", "BMX, BPXO/BPX", "GHB, BIOPRO, HDL, TRIGLY", "BPQ, SMQ, DIQ, PAQ", "DR1TOT, DR2TOT"),
    适合问题 = c(
      "年龄、性别、种族、收入、权重、PSU、Strata",
      "BMI、血压、腰围、体测指标",
      "HbA1c、尿酸、血脂、肾功能等检测指标",
      "疾病史、用药、吸烟、糖尿病、活动",
      "24h 回顾、营养素和能量摄入"
    ),
    合并键 = c("SEQN", "SEQN", "SEQN", "SEQN", "SEQN"),
    stringsAsFactors = FALSE
  )
}

research_ideas <- function() {
  data.frame(
    方向 = c("慢病患病率", "暴露与结局关联", "营养与代谢", "趋势分析", "亚组与交互", "预测模型"),
    适合问题 = c(
      "估计肥胖、糖尿病、高血压、肾功能异常等在美国非机构化人群中的加权患病率",
      "评估 BMI、吸烟、饮酒、体力活动、重金属、炎症指标与临床结局之间的关联",
      "研究膳食结构、营养素、维生素、血脂或糖代谢指标之间的关系",
      "比较多个 NHANES 周期中疾病负担或实验室指标的变化",
      "探索性别、年龄、种族、合并症或生活方式是否改变暴露和结局的关系",
      "构建或验证诊断、筛查、风险分层模型，重点报告区分度、校准和临床可用性"
    ),
    不适合情况 = c(
      "需要确证单中心治疗效果或罕见临床终点",
      "暴露和结局时间顺序无法建立时，不应写成因果结论",
      "跨周期实验室方法变化明显但没有桥接方程时",
      "样本量过小、缺失过多或未处理抽样权重时",
      "过度数据挖掘后只报告显著结果时",
      "没有外部验证或临床问题不清楚时"
    ),
    stringsAsFactors = FALSE
  )
}

download_route <- function() {
  data.frame(
    步骤 = paste0("步骤 ", 1:6),
    操作 = c(
      "搜索 CDC NHANES，进入 National Health and Nutrition Examination Survey 主站",
      "点击 About the Data 或直接进入 Questionnaires, Datasets, and Related Documentation",
      "选择研究周期，例如 2017-2018、2017-March 2020 或 2021-2023",
      "按 Demographics、Examination、Laboratory、Questionnaire、Dietary 找到目标数据文件",
      "先打开 Doc 查看变量名、编码和跳题逻辑；再保存 Data File 的 XPT 文件",
      "用 SEQN 合并同一周期内的数据，跨周期合并时重新计算权重并检查实验室方法是否一致"
    ),
    质量提醒 = c(
      "使用 CDC/NCHS 页面，避免二次转载数据",
      "变量搜索适合先确认变量在哪个周期、哪个模块中出现",
      "多周期趋势研究要确认变量名称、检测方法和人群范围一致",
      "权重变量通常来自 Demographics 或特定实验室/膳食模块",
      "Doc 是变量说明网页，不是分析数据；不要把 7、9、777、999 等特殊编码直接当成真实数值",
      "保留原始文件、清洗脚本和合并记录"
    ),
    stringsAsFactors = FALSE
  )
}

column_dictionary <- function() {
  data.frame(
    变量 = c("SEQN", "RIDAGEYR", "RIAGENDR", "BMXBMI", "LBXSUA", "LBXGH", "LBXGLU", "BPXOSY1-3", "BPXODI1-3", "BPQ020", "BPQ150", "BPQ050A", "DIQ010", "SMQ020", "PAQ605", "WTMEC2YR", "SDMVPSU", "SDMVSTRA"),
    含义 = c(
      "受试者唯一编号，用于合并多个模块",
      "年龄，常用于成人筛选和模型调整",
      "性别，常见编码 1=男性，2=女性",
      "身体质量指数 BMI",
      "血清尿酸，单位 mg/dL，可作为代谢类扩展暴露",
      "糖化血红蛋白 HbA1c",
      "空腹血糖",
      "收缩压多次读数，正式研究常取多次血压均值",
      "舒张压多次读数，正式研究常取多次血压均值",
      "医生是否告知高血压，常见编码 1=是，2=否",
      "是否因高血压服药，2021-2023 常见变量名",
      "是否因高血压服药，常见编码 1=是，2=否",
      "医生是否告知糖尿病，常见编码 1=是，2=否",
      "是否至少吸过 100 支烟，常见编码 1=是，2=否",
      "是否进行高强度工作或娱乐活动，常见编码 1=是，2=否",
      "体检中心权重，含体检/实验室变量时常用",
      "PSU 抽样单元",
      "分层变量"
    ),
    数据模块 = c("Demographics", "Demographics", "Demographics", "Examination", "Laboratory", "Laboratory", "Laboratory", "Examination", "Examination", "Questionnaire", "Questionnaire", "Questionnaire", "Questionnaire", "Questionnaire", "Questionnaire", "Demographics", "Demographics", "Demographics"),
    stringsAsFactors = FALSE
  )
}

example_file_manifest <- function() {
  data.frame(
    模块 = c("Demographics", "Examination", "Examination", "Questionnaire"),
    文件名 = c("DEMO_L.XPT", "BMX_L.XPT", "BPXO_L.XPT", "BPQ_L.XPT"),
    含义 = c("人口学、权重、分层和 PSU", "体测项目，含 BMI", "血压测量，多次 SBP/DBP 读数", "高血压问卷，自报诊断和服药"),
    关键变量 = c("SEQN, RIDAGEYR, RIAGENDR, RIDRETH3, WTMEC2YR", "SEQN, BMXBMI", "SEQN, BPXOSY1-3, BPXODI1-3", "SEQN, BPQ020, BPQ150"),
    下载位置 = c("Demographics Data", "Examination Data", "Examination Data", "Questionnaire Data"),
    stringsAsFactors = FALSE
  )
}

weight_guide <- function() {
  data.frame(
    场景 = c("只使用问卷访谈变量", "包含体检或实验室变量", "空腹血糖、胰岛素等空腹子样本", "24 小时饮食回顾第 1 天", "合并 k 个常规两年周期", "合并 2017-2018 与 2017-March 2020"),
    推荐权重 = c("WTINT2YR", "WTMEC2YR", "WTSAF2YR", "WTDRD1", "WTMEC2YR / k", "按 CDC pre-pandemic guidance 重新折算"),
    说明 = c(
      "家庭访谈权重，样本量通常最大",
      "NHANES 临床变量最常见场景，BMI-高血压路线使用此类权重",
      "只能代表完成空腹抽血的子样本人群",
      "饮食分析不能随意套用 MEC 权重",
      "常规多周期合并不能直接相加原权重",
      "2017-March 2020 是特殊 3.2 年周期，不能机械除以周期数"
    ),
    stringsAsFactors = FALSE
  )
}

download_resource_catalog <- function() {
  data.frame(
    资源 = c("文件表 CSV", "练习数据 CSV", "变量记录模板 CSV", "清洗代码 R", "论文模板 TXT", "投稿清单 CSV"),
    用途 = c("列出 BMI-高血压路线的 Doc 与 XPT 链接", "本地跑通清洗、Table 1、模型和图形", "记录 Doc、XPT、变量名、编码和权重", "替换本地路径即可在 RStudio 复现", "摘要、Methods、Results、Discussion 句式", "投稿前核对 STROBE、权重、伦理和数据可用性"),
    stringsAsFactors = FALSE
  )
}

cycle_timeline <- function() {
  data.frame(
    周期 = c("2021-2023", "2017-March 2020", "1999-2018", "多周期合并"),
    文件特点 = c("本路线周期，文件后缀 L", "特殊 3.2 年周期，常见 P_ 文件", "常规两年周期", "同变量、同定义、再折算权重"),
    研究提示 = c("先用 DEMO_L/BMX_L/BPXO_L/BPQ_L 跑通流程", "按 CDC pre-pandemic guidance 处理权重", "适合趋势和扩样本", "变量和检测方法不一致时不要硬合并"),
    stringsAsFactors = FALSE
  )
}

sampling_design_cards <- function() {
  data.frame(
    概念 = c("SEQN", "Weight", "Strata", "PSU"),
    解释 = c("跨模块合并键。", "把样本推回美国总体。", "复杂抽样分层变量。", "初级抽样单元。"),
    错误后果 = c("文件合不起来。", "患病率和 OR 可能偏。", "标准误不对。", "P 值和 CI 不稳。"),
    stringsAsFactors = FALSE
  )
}

pitfall_table <- function() {
  data.frame(
    易错点 = c("直接 t 检验/卡方/普通回归", "多周期权重直接相加", "混用 WTINT2YR 和 WTMEC2YR", "忽略实验室子样本权重", "只下载 XPT 不看 Doc", "把横断面写成因果"),
    为什么错 = c(
      "NHANES 是复杂抽样，普通模型无法正确处理权重、分层和聚集。",
      "权重代表目标总体，合并周期需要重新折算。",
      "访谈变量和体检/实验室变量目标样本不同。",
      "空腹、重金属、特定实验室项目常有自己的子样本权重。",
      "变量编码、目标人群、缺失值和单位都在 Doc 里。",
      "暴露和结局多数同一时间测量，无法确认时间顺序。"
    ),
    正确做法 = c(
      "用 survey 设计对象或明确说明教学近似。",
      "按 CDC analytic guidelines 计算合并权重。",
      "按分析中最小共同样本选择合适权重。",
      "查对应实验室文档和权重说明。",
      "保存每个变量的 Doc/codebook。",
      "使用 association/correlation，不写 causal effect。"
    ),
    stringsAsFactors = FALSE
  )
}

sci_reasons <- function() {
  data.frame(
    原因 = c("变量极其丰富", "数据质量高", "套路成熟", "方法组合好看", "公开可复现"),
    怎么用 = c(
      "A 暴露 + B 结局 + C 亚组，可以形成大量临床问题。",
      "CDC/NCHS 维护，抽样、实验室和文档规范，审稿人认可。",
      "Table 1、三模型、RCS、亚组、敏感性分析已经有成熟范式。",
      "RCS 曲线和森林图能展示非线性和效应修饰，结果呈现更完整。",
      "数据和代码可公开，便于审稿复核。"
    ),
    写作提醒 = c(
      "题目要有清楚的临床解释。",
      "Methods 里一定要写清权重和变量定义。",
      "不要只报显著结果，要解释模型层级和稳健性。",
      "图表脚注要说明模型、调整变量和参考值。",
      "Data availability 中附 CDC 下载入口。"
    ),
    stringsAsFactors = FALSE
  )
}

readiness_questions <- function() {
  data.frame(
    自查问题 = c("题目", "变量", "周期", "权重", "边界"),
    判断标准 = c("人群 + 暴露 + 结局，一句话说清。", "Doc 能查到定义、单位、编码和缺失。", "暴露、结局、协变量同周期或可比。", "访谈用 WTINT，体检/实验室优先 WTMEC。", "写关联和患病率，不直接写因果。"),
    产出物 = c("PECO", "变量字典", "文件路径", "Methods", "Discussion"),
    stringsAsFactors = FALSE
  )
}

database_fit_table <- function() {
  data.frame(
    适配程度 = c("推荐", "谨慎", "探索", "不建议"),
    研究类型 = c("患病率、横断面关联、营养/代谢/环境暴露", "趋势、亚组、预测、死亡链接", "因果、中介、罕见终点", "药物疗效、手术比较、病程细节"),
    为什么 = c("变量丰富、权重规范、可复现。", "要处理周期、权重和方法假设。", "时间顺序和事件数常受限。", "NHANES 不是试验或病历系统。"),
    写作边界 = c("association / prevalence / non-linear relationship", "补敏感性分析，写清局限。", "只作假设生成。", "换队列、试验或真实世界数据库。"),
    stringsAsFactors = FALSE
  )
}

figure_recipe_catalog <- function() {
  data.frame(
    图表 = c("Figure 1 样本筛选流程图", "Figure 2 变量完整率图", "Figure 3 暴露分布图", "Figure 4 模型阶梯图", "Figure 5 加权比例图", "Figure 6 RCS 曲线", "Figure 7 亚组森林图", "Supplement 敏感性森林图"),
    作用 = c(
      "让读者看到从原始 NHANES 样本到最终分析集的每一步排除。",
      "快速判断关键变量缺失是否会影响样本代表性。",
      "查看暴露在不同结局人群中的分布是否有明显位移。",
      "说明结果在逐步校正后是否稳定，是论文主结论核心。",
      "用加权结局比例快速判断暴露组间方向。",
      "呈现非线性或阈值关系，提升图形表现力和临床解释空间。",
      "检查性别、年龄、BMI、吸烟等亚组中方向是否一致。",
      "证明结论不是由极端值、权重缺失或某个调整变量驱动。"
    ),
    图注要写 = c(
      "说明初始样本、年龄限制、关键变量缺失和最终 N。",
      "说明缺失率的计算人群和关键变量定义。",
      "说明密度曲线或构成比例的分组依据。",
      "说明 Model 1/2/3 的调整变量和 OR 单位。",
      "说明比例、近似 95%CI 和是否纳入抽样权重。",
      "说明节点数、参考值、阴影代表 95%CI、P for non-linearity。",
      "说明每个亚组的调整变量和 P for interaction 是否检验。",
      "说明敏感性方案与主分析结论是否一致。"
    ),
    stringsAsFactors = FALSE
  )
}

report_interpretation_map <- function() {
  data.frame(
    结果模块 = c("样本筛选", "Table 1", "主模型", "RCS", "森林图", "敏感性分析", "中介分析"),
    该怎么看 = c(
      "先看最终 N 是否足够，排除是否主要来自暴露/结局缺失。",
      "看暴露组与参照组在年龄、性别、BMI、吸烟等混杂因素上是否差异明显。",
      "看完全校正模型方向、95%CI 和 P 值是否稳定。",
      "看曲线是否穿过 OR=1、是否存在阈值或非线性。",
      "看亚组方向是否一致，不要只挑显著亚组写。",
      "看不同定义或排除方案后 OR 是否明显改变。",
      "只作为进阶教学，横断面数据中不要过度因果解释。"
    ),
    论文句式 = c(
      "A total of [N] participants were included after applying exclusion criteria.",
      "Baseline characteristics differed across exposure groups, particularly for ...",
      "The association remained robust after multivariable adjustment.",
      "Restricted cubic spline analysis suggested a [linear/non-linear] association.",
      "The association was generally consistent across prespecified subgroups.",
      "Sensitivity analyses yielded similar estimates, supporting robustness.",
      "Mediation findings should be interpreted cautiously due to the cross-sectional design."
    ),
    stringsAsFactors = FALSE
  )
}

codebook_focus <- function() {
  data.frame(
    项目 = c("Variable Name", "SAS Label", "Target", "Units", "Valid Range", "Missing", "Skip Pattern", "Sample Weight"),
    示例 = c("LBXSUA", "Uric acid (mg/dL)", "Both males and females 6 YEARS - 150 YEARS", "mg/dL", "0.6 to 13.6", ". / refused / don't know", "部分问卷变量会因前题跳过", "体检/实验室通常优先查 WTMEC2YR 或特定子样本权重"),
    研究动作 = c(
      "写进变量字典和清洗脚本。",
      "确认变量确实是你要的暴露/结局。",
      "决定纳入人群和年龄限制。",
      "决定是否需要标准化或单位转换。",
      "识别极端值和生理不合理值。",
      "设置 NA，不要当作真实值。",
      "解释缺失来源，避免误删太多样本。",
      "Methods 中说明权重选择依据。"
    ),
    stringsAsFactors = FALSE
  )
}

make_multicycle_weight_code <- function() {
  paste(
    "# 常规 k 个两年周期合并：以 MEC 权重为例",
    "df_all <- bind_rows(df_2011_2012, df_2013_2014, df_2015_2016) %>%",
    "  mutate(weight_6yr = WTMEC2YR / 3)",
    "",
    "# 2017-2018 + 2017-March 2020 属于特殊合并，需要按 CDC pre-pandemic guidance 处理",
    "# 下面展示思路，正式分析请以对应周期 analytic guidelines 为准",
    "df_2017_2018 <- df_2017_2018 %>%",
    "  mutate(cycle = '2017-2018', weight_new = WTMEC2YR * 2 / 5.2)",
    "",
    "df_pre_pandemic <- df_pre_pandemic %>%",
    "  mutate(cycle = '2017-March 2020', weight_new = WTMECPRP * 3.2 / 5.2)",
    "",
    "df_combined <- bind_rows(df_2017_2018, df_pre_pandemic)",
    "",
    "nhanes_design <- svydesign(",
    "  ids = ~SDMVPSU, strata = ~SDMVSTRA, weights = ~weight_new,",
    "  nest = TRUE, data = df_combined",
    ")",
    sep = "\n"
  )
}

title_templates <- function() {
  data.frame(
    类型 = c("核心关联型", "非线性型", "亚组型", "新型指数型"),
    模板 = c(
      "Association between [exposure] and [outcome] in US adults: a cross-sectional analysis of NHANES [cycle]",
      "Non-linear association of [exposure] with [outcome]: evidence from NHANES",
      "[Exposure] and [outcome] risk: findings from NHANES, with sex-specific effects",
      "Association between [index, e.g., SII/TyG] and [outcome]: a population-based study from NHANES"
    ),
    适用场景 = c("最通用，适合初稿", "RCS P_non-linear 显著时", "交互作用或森林图有亮点时", "炎症指数、代谢指数、营养指数等热门方向"),
    stringsAsFactors = FALSE
  )
}

discussion_template <- function() {
  c(
    "1. 主要发现总结：In this large nationally representative study of US adults, we found that ...",
    "2. 与既往研究比较：Our findings are consistent with previous studies reporting ... However, discrepancies may be due to differences in population, exposure assessment and covariate adjustment.",
    "3. 机制解释：Several biological mechanisms may explain this association. First, ... Second, ... Third, ...",
    "4. 临床意义：Our findings have important clinical implications. Clinicians and public health practitioners should pay attention to ...",
    "5. 优势与局限：Strengths include large sample size, national representativeness and standardized measurements. Limitations include cross-sectional design, residual confounding, recall bias in self-reported variables and limited generalizability outside the US population."
  )
}

reference_papers <- function() {
  data.frame(
    参考方向 = c("膳食炎症指数与死亡", "SII 与抑郁", "TyG 与心血管", "睡眠时长与 CKD", "尿酸/代谢与高血压"),
    可借鉴套路 = c(
      "暴露分位数 + 加权 Cox/Logistic + RCS + 亚组",
      "新型指数 + 横断面结局 + 三模型 + 敏感性分析",
      "代谢指数 + 心血管结局 + 非线性和阈值讨论",
      "U/J 型关系 + RCS 图作为核心图",
      "实验室暴露 + 问卷/体检结局 + 权重说明"
    ),
    写作亮点 = c(
      "强调公共卫生意义和死亡风险分层。",
      "强调炎症机制和心理健康交叉。",
      "强调简单指标的筛查价值。",
      "突出非线性关系，避免只写线性趋势。",
      "适合教学入门，变量路径清晰。"
    ),
    stringsAsFactors = FALSE
  )
}

submission_checklist <- function() {
  data.frame(
    项目 = c("STROBE 22 项", "样本筛选流程图", "权重声明", "PSU/Strata", "变量定义", "缺失处理", "RCS 说明", "亚组与交互", "敏感性分析", "伦理声明", "数据可用性", "代码可复现"),
    检查内容 = c(
      "标题、摘要、方法、结果、讨论均符合横断面报告规范。",
      "写清初始样本、年龄排除、缺失排除、最终分析样本。",
      "说明 WTINT2YR/WTMEC2YR/子样本权重选择依据。",
      "正式模型纳入 SDMVPSU 和 SDMVSTRA。",
      "暴露、结局、协变量来自 CDC codebook 或指南/文献。",
      "说明特殊编码如何设为 NA。",
      "说明节点数、参考值、P for non-linearity。",
      "说明分层变量和 P for interaction。",
      "至少包含不同定义或排除极端值方案。",
      "说明 NHANES 已获 NCHS Research Ethics Review Board 批准。",
      "提供 CDC 官方公开数据链接。",
      "保存文件表、清洗脚本、分析脚本和版本信息。"
    ),
    stringsAsFactors = FALSE
  )
}

make_example_files <- function(n = 960, seed = 20260513) {
  df <- make_example_nhanes(n, seed)
  list(
    DEMO_L = df[, c("SEQN", "RIDAGEYR", "RIAGENDR", "RIDRETH3", "INDFMPIR", "WTINT2YR", "WTMEC2YR", "WTMECPRP", "SDMVPSU", "SDMVSTRA")],
    BMX_L = df[, c("SEQN", "BMXBMI")],
    BPXO_L = df[, c("SEQN", "BPXOSY1", "BPXOSY2", "BPXOSY3", "BPXODI1", "BPXODI2", "BPXODI3")],
    BPQ_L = df[, c("SEQN", "BPQ020", "BPQ150", "BPQ050A", "DIQ010", "SMQ020", "PAQ605")]
  )
}

read_user_data <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  if (ext %in% c("csv", "txt")) {
    first_try <- try(read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8-BOM"), silent = TRUE)
    if (!inherits(first_try, "try-error")) return(first_try)
    return(read.csv(path, stringsAsFactors = FALSE, check.names = FALSE))
  }
  if (ext == "xpt") {
    if (requireNamespace("haven", quietly = TRUE)) {
      return(as.data.frame(haven::read_xpt(path), stringsAsFactors = FALSE))
    }
    if (requireNamespace("foreign", quietly = TRUE)) {
      return(as.data.frame(foreign::read.xport(path), stringsAsFactors = FALSE))
    }
    stop("当前 R 环境缺少 haven 或 foreign 包，无法读取 XPT 文件。请先安装 haven，或上传 CSV。")
  }
  stop("暂时支持 CSV、TXT 和 NHANES 常用的 XPT 文件。")
}

read_uploaded_files <- function(datapaths, names) {
  if (length(datapaths) == 0) return(list())
  out <- vector("list", length(datapaths))
  for (i in seq_along(datapaths)) {
    out[[i]] <- read_user_data(datapaths[[i]], names[[i]])
    attr(out[[i]], "source_name") <- names[[i]]
  }
  names(out) <- tools::file_path_sans_ext(basename(names))
  out
}

detect_nhanes_cycle <- function(file_name) {
  name <- toupper(tools::file_path_sans_ext(basename(file_name %||% "")))
  if (grepl("^P_", name)) return("2017-March 2020")
  suffix <- sub("^.*_([A-Z])$", "\\1", name)
  if (!identical(suffix, name)) {
    return(switch(
      suffix,
      L = "2021-2023",
      K = "2019-2020",
      J = "2017-2018",
      I = "2015-2016",
      H = "2013-2014",
      G = "2011-2012",
      F = "2009-2010",
      E = "2007-2008",
      D = "2005-2006",
      C = "2003-2004",
      B = "2001-2002",
      A = "1999-2000",
      paste0("Cycle_", suffix)
    ))
  }
  "未识别周期"
}

detect_nhanes_module <- function(file_name) {
  name <- toupper(tools::file_path_sans_ext(basename(file_name %||% "")))
  name <- sub("^P_", "", name)
  name <- sub("_[A-Z]$", "", name)
  if (nzchar(name)) name else "UNKNOWN"
}

merge_one_cycle <- function(file_list) {
  if (length(file_list) == 0) stop("没有可合并的数据文件。")
  if (length(file_list) == 1) return(file_list[[1]])
  has_seqn <- vapply(file_list, function(x) "SEQN" %in% names(x), logical(1))
  if (!all(has_seqn)) {
    bad <- names(file_list)[!has_seqn]
    stop(paste0("以下文件缺少 SEQN，无法按受试者横向合并：", paste(bad, collapse = ", ")))
  }
  order_idx <- order(!grepl("demo", names(file_list), ignore.case = TRUE), names(file_list))
  ordered <- file_list[order_idx]
  Reduce(function(left, right) {
    duplicate_cols <- setdiff(intersect(names(left), names(right)), "SEQN")
    if (length(duplicate_cols) > 0) {
      right <- right[, setdiff(names(right), duplicate_cols), drop = FALSE]
    }
    merge(left, right, by = "SEQN", all.x = TRUE, all.y = FALSE, sort = FALSE)
  }, ordered)
}

rbind_fill_base <- function(items) {
  all_cols <- unique(unlist(lapply(items, names), use.names = FALSE))
  aligned <- lapply(items, function(x) {
    missing <- setdiff(all_cols, names(x))
    for (col in missing) x[[col]] <- NA
    x[, all_cols, drop = FALSE]
  })
  do.call(rbind, aligned)
}

merge_nhanes_files <- function(file_list) {
  if (length(file_list) == 0) stop("没有可合并的数据文件。")
  file_names <- names(file_list)
  if (is.null(file_names) || any(!nzchar(file_names))) file_names <- paste0("file_", seq_along(file_list))
  cycles <- vapply(file_names, detect_nhanes_cycle, character(1))
  if (length(file_list) == 1) {
    out <- file_list[[1]]
    out$.cycle <- cycles[[1]]
    out$.merge_strategy <- "单文件"
    return(out)
  }
  unknown <- cycles == "未识别周期"
  if (all(unknown) || length(unique(cycles[!unknown])) <= 1) {
    out <- merge_one_cycle(file_list)
    out$.cycle <- if (all(unknown)) "未识别周期" else unique(cycles[!unknown])[[1]]
    out$.merge_strategy <- "同周期横向合并"
    return(out)
  }
  grouped <- split(seq_along(file_list), cycles)
  merged_by_cycle <- lapply(names(grouped), function(cyc) {
    idx <- grouped[[cyc]]
    one <- merge_one_cycle(file_list[idx])
    one$.cycle <- cyc
    one
  })
  out <- rbind_fill_base(merged_by_cycle)
  rownames(out) <- NULL
  out$.merge_strategy <- "跨周期纵向合并"
  out
}

prepare_nhanes_upload <- function(file_list) {
  if (length(file_list) == 0) {
    return(list(data = NULL, files = file_list, issues = "没有读取到可用文件。", excluded = character(0)))
  }
  file_names <- names(file_list)
  if (is.null(file_names)) file_names <- rep("", length(file_list))
  missing_names <- !nzchar(trimws(file_names))
  file_names[missing_names] <- paste0("file_", which(missing_names))
  names(file_list) <- make.unique(file_names)

  has_seqn <- vapply(file_list, function(x) "SEQN" %in% names(x), logical(1))
  repeated_seqn <- vapply(file_list, function(x) {
    if (!"SEQN" %in% names(x)) return(FALSE)
    ids <- x$SEQN[!is.na(x$SEQN)]
    anyDuplicated(ids) > 0
  }, logical(1))
  person_level <- has_seqn & !repeated_seqn
  issues <- character(0)
  excluded <- character(0)

  if (any(person_level)) {
    selected <- file_list[person_level]
    data <- tryCatch(
      merge_nhanes_files(selected),
      error = function(e) {
        sizes <- vapply(selected, nrow, integer(1))
        selected[[which.max(sizes)]]
      }
    )
    if (any(!has_seqn)) {
      names_no_id <- names(file_list)[!has_seqn]
      excluded <- c(excluded, names_no_id)
      issues <- c(issues, paste0(
        "未合并缺少 SEQN 的文件：",
        paste(names_no_id, collapse = "、"),
        "。这些文件仍保留在文件列表中。"
      ))
    }
    if (any(repeated_seqn)) {
      names_long <- names(file_list)[repeated_seqn]
      excluded <- c(excluded, names_long)
      issues <- c(issues, paste0(
        "未直接合并一人多行的文件：",
        paste(names_long, collapse = "、"),
        "。这类明细数据需先按 SEQN 汇总。"
      ))
    }
  } else {
    sizes <- vapply(file_list, nrow, integer(1))
    selected_name <- names(file_list)[[which.max(sizes)]]
    data <- file_list[[which.max(sizes)]]
    excluded <- setdiff(names(file_list), selected_name)
    issues <- c(issues, paste0(
      "这些文件不能按 SEQN 自动合并，当前使用 ",
      selected_name,
      " 进行变量选择。"
    ))
  }

  if (!".cycle" %in% names(data)) {
    selected_source <- attr(data, "source_name") %||% names(file_list)[[1]]
    data$.cycle <- detect_nhanes_cycle(selected_source)
  }
  if (!".merge_strategy" %in% names(data)) {
    data$.merge_strategy <- if (length(file_list) == 1) "单文件" else "安全预处理"
  }
  list(data = data, files = file_list, issues = unique(issues), excluded = unique(excluded))
}

make_preprocess_code <- function() {
  paste(
    "library(haven)",
    "library(dplyr)",
    "library(survey)",
    "",
    "# 1. 读取 NHANES 2021-2023 BMI-高血压路线文件",
    "# 下载链接来自 CDC/NCHS：DEMO_L、BMX_L、BPXO_L、BPQ_L",
    "demo <- read_xpt('DEMO_L.XPT')",
    "bmx  <- read_xpt('BMX_L.XPT')",
    "bpxo <- read_xpt('BPXO_L.XPT')",
    "bpq  <- read_xpt('BPQ_L.XPT')",
    "",
    "# 2. 只保留研究需要字段，降低合并后混乱",
    "demo_sub <- demo %>%",
    "  select(SEQN, RIDAGEYR, RIAGENDR, RIDRETH3, INDFMPIR, WTMEC2YR, SDMVSTRA, SDMVPSU)",
    "bmx_sub <- bmx %>% select(SEQN, BMXBMI)",
    "bpxo_sub <- bpxo %>%",
    "  select(SEQN, BPXOSY1, BPXOSY2, BPXOSY3, BPXODI1, BPXODI2, BPXODI3) %>%",
    "  mutate(SBP = rowMeans(cbind(BPXOSY1, BPXOSY2, BPXOSY3), na.rm = TRUE),",
    "         DBP = rowMeans(cbind(BPXODI1, BPXODI2, BPXODI3), na.rm = TRUE))",
    "bpq_sub <- bpq %>%",
    "  select(SEQN, BPQ020, BPQ150) %>%",
    "  mutate(self_hbp = ifelse(BPQ020 == 1, 1, 0),",
    "         on_med = ifelse(BPQ150 == 1, 1, 0))",
    "",
    "# 3. 通过 SEQN 左连接合并",
    "df_merged <- demo_sub %>%",
    "  left_join(bmx_sub, by = 'SEQN') %>%",
    "  left_join(bpxo_sub, by = 'SEQN') %>%",
    "  left_join(bpq_sub, by = 'SEQN')",
    "",
    "# 4. 定义结局、暴露和排除标准",
    "df_final <- df_merged %>%",
    "  mutate(hypertension = ifelse(SBP >= 140 | DBP >= 90 | self_hbp == 1 | on_med == 1, 1, 0),",
    "         BMI_Q = ntile(BMXBMI, 4),",
    "         sex = factor(RIAGENDR, labels = c('Male', 'Female')),",
    "         race = factor(RIDRETH3)) %>%",
    "  filter(RIDAGEYR >= 18, !is.na(BMXBMI), !is.na(SBP), !is.na(DBP), WTMEC2YR > 0)",
    "",
    "# 5. 复杂抽样设计对象",
    "nhanes_design <- svydesign(ids = ~SDMVPSU, strata = ~SDMVSTRA, weights = ~WTMEC2YR, nest = TRUE, data = df_final)",
    "",
    "# 6. 加权 Logistic 回归",
    "fit <- svyglm(hypertension ~ BMXBMI + RIDAGEYR + sex + race + INDFMPIR,",
    "              design = nhanes_design, family = quasibinomial())",
    "exp(cbind(OR = coef(fit), confint(fit)))",
    sep = "\n"
  )
}

make_analysis_code <- function() {
  paste(
    "# 加权 Table 1",
    "svymean(~RIDAGEYR + BMXBMI, nhanes_design, na.rm = TRUE)",
    "svyby(~hypertension, ~BMI_Q, nhanes_design, svymean, na.rm = TRUE)",
    "",
    "# 三个逐步校正模型",
    "model1 <- svyglm(hypertension ~ BMXBMI, design = nhanes_design, family = quasibinomial())",
    "model2 <- svyglm(hypertension ~ BMXBMI + RIDAGEYR + sex + race, design = nhanes_design, family = quasibinomial())",
    "model3 <- svyglm(hypertension ~ BMXBMI + RIDAGEYR + sex + race + INDFMPIR, design = nhanes_design, family = quasibinomial())",
    "",
    "# RCS 分析建议使用 rms::rcs；复杂抽样下需说明近似处理或使用 replicate weights",
    "library(rms)",
    "dd <- datadist(df_final); options(datadist = 'dd')",
    "fit_rcs <- lrm(hypertension ~ rcs(BMXBMI, 4) + RIDAGEYR + sex + race, data = df_final, weights = WTMEC2YR)",
    "anova(fit_rcs)",
    "plot(Predict(fit_rcs, BMXBMI, fun = exp), xlab = 'BMI (kg/m2)', ylab = 'OR for hypertension')",
    sep = "\n"
  )
}

guess_column <- function(names_vec, candidates) {
  if (length(names_vec) == 0) return("")
  low <- tolower(names_vec)
  for (candidate in candidates) {
    hit <- which(low == tolower(candidate))
    if (length(hit) > 0) return(names_vec[hit[1]])
  }
  ""
}
