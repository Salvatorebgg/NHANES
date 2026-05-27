# Nhanes数据库全流程

面向临床研究教学的 NHANES 工具页：找变量、合并数据、查质控、出图表、写报告。

## 当前主线

默认示例使用 NHANES 2021-2023 官方文件，主题为 **BMI 与成人高血压**：

- `DEMO_L`：人口学、权重、PSU、Strata
- `BMX_L`：BMI
- `BPXO_L`：体检血压
- `BPQ_L`：自报高血压和服药

官方 XPT 合并后，成人分析样本约 `6235`，高低 BMI 组差异清楚，Table 1、回归、RCS、森林图和报告均可生成。

## 功能

- STEP 01：判断研究问题是否适合 NHANES
- STEP 02：按分析路线打开 CDC Doc，保存 Data XPT
- STEP 03：上传多个 XPT/CSV/TXT，识别周期、模块和变量
- STEP 04：生成清洗报告、Table 1、模型阶梯图、暴露分布图、加权比例图、RCS、森林图、敏感性森林图和进阶分析表
- STEP 05：生成摘要、Methods、Results、Discussion 和投稿检查清单

## 目录

```text
NHANES/
  app.R                 # Shiny 页面和交互逻辑
  R/
    data.R              # 练习数据、文件读取、下载路线、教学字典
    analysis.R          # 清洗、分析、绘图、报告和论文模板
  scripts/
    run_shiny.R         # 命令行启动脚本
    launch_shiny.ps1    # Windows 启动脚本
  tests/                # 上传、合并、角色确认、多周期等工作流测试
  docs/
    INTEGRATION.md      # 网站接入说明
```

## 运行

```powershell
Rscript scripts/run_shiny.R 3842 127.0.0.1
```

打开：

```text
http://127.0.0.1:3842
```

## 测试

```powershell
Rscript tests/smoke.R
Rscript tests/upload_workflow.R
Rscript tests/module_upload_autorun.R
Rscript tests/questionnaire_workflow.R
Rscript tests/role_confirmation_workflow.R
Rscript tests/multicycle_categorical_workflow.R
```

## 依赖

```r
install.packages(c(
  "shiny", "htmltools", "jsonlite",
  "haven", "foreign",
  "ggplot2", "scales", "ragg"
))
```

正式论文复核建议额外安装：

```r
install.packages(c("survey", "rms", "dplyr"))
```

`survey` 用于复杂抽样设计，`rms` 用于正式 RCS，`dplyr` 用于复现清洗脚本。
