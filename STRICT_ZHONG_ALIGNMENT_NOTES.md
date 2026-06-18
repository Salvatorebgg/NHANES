# STRICT_ZHONG_ALIGNMENT_NOTES

本版本对 `NHANES_statdesc_style` 的 STEP 03「质控与分析」和 STEP 04「论文撰写」进行了严格的横向工作台重构，参照 `mlhigh_zhong` 与 `jichutongji_zhong` 的结果页逻辑。

## 修改重点

1. STEP 03 去除旧版冗余结果说明、图表标准、代码折叠区和额外说明块。
2. STEP 03 改为顶部结果标签 + 子图标签 + 左侧主图/表 + 右侧参数面板。
3. 每张结果图保留右上角「下载图像」下拉菜单，支持 PNG / SVG / TIFF / PDF。
4. 每张结果图右侧统一「图形参数」面板，包括主题、标题、点大小、线宽、透明度、柱宽等。
5. 表格类结果也采用同样的左侧预览 + 右侧导出/参数栏布局。
6. STEP 04 论文撰写区改为横向排布，左侧显示模板/表格，右侧为写作参数和导出按钮。
7. 新增最终 CSS 锁定层 `zhong_final_alignment_style`，统一控制图片大小、位置、下载按钮、右侧参数栏、无内部滚轮布局。

## 主要改动文件

- `app.R`
  - 新增 `text_workbench()`
  - 新增 `writing_side_panel()`
  - 重写 STEP 03 UI
  - 重写 STEP 04 UI
  - 重写 `output$analysis_workspace_ui`
  - 新增 `zhong_final_alignment_style`

## 注意

当前运行环境中没有 R/Rscript，无法在沙盒内实际启动 Shiny 进行浏览器级验证。已尽量按现有 Shiny 语法和原项目已有函数进行静态改造。
