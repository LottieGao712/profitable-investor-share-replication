## run_all.R —— 一键运行
## 用法：Rscript run_all.R --simulate   （用模拟数据自测，不覆盖真实数据）
##       Rscript run_all.R              （用 data/analysis_n500.csv）

args <- commandArgs(trailingOnly = TRUE)
source(file.path("R", "00_setup.R"))

if ("--simulate" %in% args) {
  source(file.path("R", "03_simulate.R"))
  file.rename(file.path(DATA_DIR, "analysis_simulated.csv"), file.path(DATA_DIR, "analysis_n500.csv"))
  cat("  (真实数据文件被临时替换，请用 git checkout 还原)\n")
}

source(file.path("R", "01_tables.R"))
source(file.path("R", "02_robustness.R"))
cat("\n完成。结果在 output/。\n")
