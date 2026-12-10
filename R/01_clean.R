## 01_clean.R —— 剔除规则与样本流程（Table A1）
## 输入：data/cbm_export.csv（列名见 codebook.csv）
## 输出：output/tableA1.csv，data/analysis.rds

raw <- read.csv(file.path(DATA_DIR, "cbm_export.csv"),
                stringsAsFactors = FALSE, fileEncoding = "UTF-8")
raw$start_time <- as.POSIXct(raw$start_time, tz = "Asia/Shanghai")
raw <- raw[order(raw$start_time), ]

flow <- data.frame(step = character(), n = integer(), control = integer(),
                   treatment = integer(), removed = integer(),
                   stringsAsFactors = FALSE)
add_flow <- function(name, d, removed) {
  flow <<- rbind(flow, data.frame(step = name, n = nrow(d),
                                  control = sum(d$treat == 0),
                                  treatment = sum(d$treat == 1),
                                  removed = removed))
}
add_flow("累计导出", raw, NA)

## (i) 平台模拟/预览：优先用平台标记；否则用「12-07 13:00 前开始且时长 ≤ 80 秒」
if ("is_sim" %in% names(raw)) {
  sim <- raw$is_sim == 1
} else {
  sim <- raw$start_time < as.POSIXct("2026-12-07 13:00:00", tz = "Asia/Shanghai") &
         raw$duration_sec <= 80
}
d <- raw[!sim, ]; add_flow("剔除模拟与预览", d, sum(sim))

## (ii) 同意与筛选（在随机化之前）
keep <- d$consent == 1 & d$q1_purchase == 1
d <- d[keep, ]; add_flow("同意=是且 Q1=是", d, sum(!keep))

## (iii) 重复答卷（保留最早一份）
dup <- duplicated(d$id)
d <- d[!dup, ]; add_flow("剔除重复", d, sum(dup))

## (iv) 注意力检验
keep <- d$q9_pass == 1
d <- d[keep, ]; add_flow("注意力检验", d, sum(!keep))

## (v) 速答：预调查中位数 417 秒的三分之一
keep <- d$duration_sec >= 139
d <- d[keep, ]; add_flow("总时长 ≥ 139 秒", d, sum(!keep))

## 结果有效
keep <- !is.na(d$alloc1) & d$alloc1 >= 0 & d$alloc1 <= 100
d <- d[keep, ]; add_flow("第一轮配置有效", d, sum(!keep))

## 预先设定的 500 上限：按开始时间取前 500
if (nrow(d) > 500) {
  d <- d[order(d$start_time), ][1:500, ]
}
add_flow("前 500 份（分析样本）", d, NA)

save_tab(flow, "tableA1")
saveRDS(d, file.path(DATA_DIR, "analysis.rds"))
cat("  分析样本 N =", nrow(d), "（对照", sum(d$treat == 0), "/ 处理", sum(d$treat == 1), "）\n")
