# NHANES statistical_description 风格迁移说明

本版本以 statistical_description 项目的界面设计为模板，对 NHANES 项目进行了界面风格迁移。

## 已完成的界面调整

1. **整体布局**
   - 改为 statistical_description 的“左侧步骤导航 + 右侧工作区”结构。
   - 左侧包含 1-5 步流程导航：网站介绍、数据下载、数据预处理、质控与分析、论文撰写。
   - 右侧保留 NHANES 原来的五个核心工作区，并使用顶部标签页展示。

2. **颜色系统**
   - 统一使用 statistical_description 的蓝白灰配色：#3f73c8、#2f62b2、#edf4ff、#f5f7fb。
   - 去除了原来的大面积渐变磨砂风格，改为更清爽、扁平、卡片式的工作站界面。

3. **组件样式**
   - 按照 statistical_description 的风格重写了按钮、顶部标签、左侧步骤、卡片、表格、下载按钮、空状态、提示框、图形预览容器等样式。
   - 表格统一为三线/浅条纹风格，表头浅蓝灰背景，hover 为淡蓝色。
   - 图形区域统一为白底、浅边框、圆角容器。

4. **导航交互**
   - 左侧步骤导航与右侧 Shiny tabsetPanel 同步。
   - 点击左侧步骤会切换到对应工作区。
   - 点击右侧顶部标签时，左侧激活状态也会同步。

## 未改动的核心分析代码

以下核心分析文件保持原样，未修改：

- `R/analysis.R`
- `R/data.R`

因此，数据读取、NHANES 变量识别、清洗、合并、Table 1、模型、RCS、森林图、敏感性分析、因果/BKMR/中介教学模块等核心分析逻辑均保持原项目逻辑。

## 主要修改文件

- `app.R`

在 `app.R` 中新增了：

- `statdesc_style_block`：statistical_description 风格迁移 CSS。
- `side_nav_ui()`：左侧流程导航 UI。
- `statdesc_sync_script`：左侧步骤与右侧标签同步脚本。
- `observeEvent(input$side_nav, ...)`：左侧导航切换右侧工作区。

## 运行方式

```r
shiny::runApp()
```

或使用原项目脚本：

```powershell
Rscript scripts/run_shiny.R
```
