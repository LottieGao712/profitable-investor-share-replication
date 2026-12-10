## 99_simulate.R —— 生成结构相同的模拟导出，用于冒烟测试
## 输出：data/cbm_export.csv
## 注意：仅用于验证代码能否跑通，**不能**用于报告任何结果

set.seed(20261209)
n <- 525
id <- sprintf("R%04d", seq_len(n))
treat <- rbinom(n, 1, 0.47)

start <- sort(as.POSIXct("2026-12-07 13:05:00", tz = "Asia/Shanghai") + runif(n, 0, 36 * 3600))
dur   <- pmax(120, round(rlnorm(n, log(420), 0.45)))

## 前 14 条设为平台模拟：13:00 前开始且 ≤ 80 秒
start[1:14] <- start[1:14] - 3600
dur[1:14]   <- sample(30:80, 14, replace = TRUE)

alloc1 <- pmin(99, pmax(1, round(rnorm(n, ifelse(treat == 1, 44.7, 56.7), 17.2))))
alloc2 <- pmin(99, pmax(1, round(alloc1 + rnorm(n, 0.5, 12))))
alloc3 <- pmin(99, pmax(1, round(alloc1 + rnorm(n, 0.8, 12))))

sim <- data.frame(
  id = id, treat = treat, start_time = format(start, "%Y-%m-%d %H:%M:%S"),
  duration_sec = round(dur), consent = 1, q1_purchase = 1,
  q2_skill = sample(1:5, n, TRUE, prob = c(.08, .2, .4, .24, .08)),
  q3_breakeven = pmin(100, pmax(0, round(rnorm(n, 43, 15)))),
  q15_years = sample(1:5, n, TRUE, prob = c(.1, .3, .28, .29, .03)),
  q16_holding = sample(1:6, n, TRUE, prob = c(.08, .22, .33, .21, .08, .08)),
  q9_pass = 1, layout1 = sample(1:2, n, TRUE), order23 = sample(1:2, n, TRUE),
  layout2 = sample(1:2, n, TRUE), layout3 = sample(1:2, n, TRUE),
  alloc1 = alloc1, alloc2 = alloc2, alloc3 = alloc3,
  q5_pa = pmin(100, pmax(0, round(rnorm(n, ifelse(treat == 1, 48.3, 51.5), 15)))),
  q6_pb = pmin(100, pmax(0, round(rnorm(n, ifelse(treat == 1, 48.3, 52.9), 15)))),
  q7_ra = round(rnorm(n, ifelse(treat == 1, 17.3, 19.3), 9), 1),
  q8_rb = round(rnorm(n, ifelse(treat == 1, 17.5, 20.2), 9), 1),
  q10_exposure = ifelse(treat == 1, sample(1:4, n, TRUE), NA),
  q11a = ifelse(treat == 1, sample(1:5, n, TRUE), NA),
  q11b = ifelse(treat == 1, sample(1:5, n, TRUE), NA),
  q11c = ifelse(treat == 1, sample(1:5, n, TRUE), NA),
  q11d = ifelse(treat == 1, sample(1:5, n, TRUE), NA),
  q12_correct = sample(0:1, n, TRUE, prob = c(.44, .56)),
  age = ifelse(treat == 1, sample(20:45, n, TRUE), NA),
  edu = ifelse(treat == 1, sample(1:5, n, TRUE, prob = c(.05, .2, .55, .18, .02)), NA),
  is_sim = as.integer(seq_len(n) <= 14),
  stringsAsFactors = FALSE)

dir.create(file.path(DATA_DIR), showWarnings = FALSE, recursive = TRUE)
write.csv(sim, file.path(DATA_DIR, "cbm_export.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("  已生成模拟导出 data/cbm_export.csv（", n, "行）\n", sep = "")
