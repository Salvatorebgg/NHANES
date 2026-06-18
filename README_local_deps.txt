项目内置了本地依赖安装脚本。
首次部署到自己网站或服务器前，可在项目根目录运行：

Rscript scripts/install_local_deps.R

它会把绘图和分析需要的包安装到项目自己的 vendor/R_libs 目录，
这样后续迁移项目时可以继续复用本地依赖路径。
