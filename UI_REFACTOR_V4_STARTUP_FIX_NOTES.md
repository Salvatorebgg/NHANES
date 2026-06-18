# V4 启动修复说明

本版在 V3 的界面重构基础上修复启动脚本。

## 修复点

- 保留 `app.R`、`R/data.R`、`R/analysis.R` 的分析逻辑。
- 修改 `scripts/run_shiny.R`：不再让 `shiny::runApp(appDir=项目目录)` 自动 source `app.R`，而是先用 `source(..., encoding = "UTF-8")` 显式读取 `app.R`，再把生成的 Shiny app 对象交给 `runApp()`。
- 这样可以避开 Windows 中文路径/UTF-8 源文件下 Shiny source 诊断误报的 `Possible missing comma` 和 `Error in value[3L]`。
- 新增 `scripts/check_app_source.R`，用于单独检查 `app.R` 是否能按 UTF-8 正常 source。

## 运行

```powershell
Rscript scripts/check_app_source.R
Rscript scripts/run_shiny.R 3842 127.0.0.1
```
