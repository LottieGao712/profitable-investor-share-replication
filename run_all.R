## run_all.R —— 一键运行
## 用法：Rscript run_all.R --simulate   （先跑模拟数据）
##       Rscript run_all.R              （再跑真实数据）

args <- commandArgs(trailingOnly = TRUE)
source(file.path("R", "00_setup.R"))
if ("--simulate" %in% args) source(file.path("R", "99_simulate.R"))
source(file.path("R", "01_clean.R"))
source(file.path("R", "02_tables.R"))
source(file.path("R", "03_robustness.R"))
cat("\n完成。结果在 output/。\n")
