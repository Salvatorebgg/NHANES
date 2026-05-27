# 网站接入说明

本项目是一个独立 Shiny 工具页，界面风格与 `clinical_samplesize_calculator` 保持一致，可直接嵌入现有临床工具站。

## 启动

```powershell
Rscript scripts/run_shiny.R 3842 0.0.0.0
```

生产环境通常由反向代理映射到固定路径，例如：

```text
/tools/nhanes-workflow/
```

## 嵌入

```html
<iframe
  src="https://your-domain.example/tools/nhanes-workflow/"
  title="Nhanes数据库全流程"
  style="width: 100%; min-height: 1500px; border: 0;"
></iframe>
```

## 部署检查

- 必需：`shiny`、`htmltools`、`jsonlite`、`haven`、`foreign`、`ggplot2`、`scales`。
- 推荐：`ragg`，用于更清晰的 PNG 输出。
- 论文复核：`survey`、`rms`、`dplyr`。
- 上传限制：Shiny 与反向代理都要允许较大的 XPT 文件。
- 文件格式：支持 CSV、TXT、XPT；XPT 优先由 `haven::read_xpt()` 读取。
- 页面内不要展示端口、iframe 或部署路径，避免干扰教学用户。

## 推荐演示路线

默认演示为 NHANES 2021-2023 `BMI -> 高血压`：

```text
DEMO_L + BMX_L + BPXO_L + BPQ_L
```

这条路线文件少、样本足，适合演示从上传到图表报告的完整流程。
