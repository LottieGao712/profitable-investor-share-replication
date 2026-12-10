## 03_robustness.R —— 五项稳健性 + 四项正文尚未使用数据的分析
## 输出：output/robustness.csv、output/unexploited.csv

d <- readRDS(file.path(DATA_DIR, "analysis.rds"))
d$over50 <- as.integer(d$alloc1 > 50)
COVS <- "layout1 + factor(q2_skill) + q3_breakeven + factor(q15_years) + factor(q16_holding)"
main_model <- as.formula(paste("alloc1 ~ treat +", COVS))
b_main <- coef(lm(main_model, data = d))["treat"]

## ---------- R1 Wilcoxon 秩和 ----------
w1 <- wilcox.test(alloc1 ~ treat, data = d)

## ---------- R2 去掉整十值 ----------
d2 <- d[d$alloc1 %% 10 != 0, ]
b2 <- coef(lm(main_model, data = d2))["treat"]

## ---------- R3 只用补充招募前的 495 人（按开始时间近似） ----------
d3 <- d[order(d$start_time), ][1:min(495, nrow(d)), ]
b3 <- coef(lm(main_model, data = d3))["treat"]

## ---------- R4 缩尾 1% ----------
q <- quantile(d$alloc1, c(.01, .99))
d4 <- d; d4$alloc1 <- pmin(pmax(d4$alloc1, q[1]), q[2])
b4 <- coef(lm(main_model, data = d4))["treat"]

## ---------- R5 随机化推断（5,000 次重排） ----------
set.seed(20261209)
obs <- mean(d$alloc1[d$treat == 1]) - mean(d$alloc1[d$treat == 0])
perms <- replicate(5000, {
  g <- sample(d$treat)
  mean(d$alloc1[g == 1]) - mean(d$alloc1[g == 0])
})
p_ri <- mean(abs(perms) >= abs(obs))

rob <- data.frame(
  spec = c("基准（含协变量）", "Mann-Whitney", "去整十值", "n = 495", "缩尾 1%", "随机化推断"),
  est  = c(b_main, NA, b2, b3, b4, obs),
  p    = c(NA, w1$p.value, NA, NA, NA, p_ri),
  n    = c(nrow(d), nrow(d), nrow(d2), nrow(d3), nrow(d4), nrow(d))
)
save_tab(rob, "robustness")

## ================= 正文尚未使用的四项 =================

## U1 基线乐观（Q3 三分位）× 处理
d$q3_terc <- cut(d$q3_breakeven, quantile(d$q3_breakeven, c(0, 1/3, 2/3, 1)),
                  include.lowest = TRUE, labels = c("低", "中", "高"))
u1 <- hc2_tab(alloc1 ~ treat * factor(q3_terc) + layout1, d)

## U2 个体内对「占比差」的斜率（47 / 35 / 26）
pair2 <- ifelse(d$order23 == 1, 35, 26)
pair3 <- ifelse(d$order23 == 1, 26, 35)
slope <- vapply(seq_len(nrow(d)), function(i) {
  gap <- c(47, pair2[i], pair3[i])
  y   <- c(d$alloc1[i], d$alloc2[i], d$alloc3[i])
  if (anyNA(y)) return(NA_real_)
  coef(lm(y ~ gap))[2]
}, numeric(1))
d$slope_gap <- slope
u2 <- welch(d$slope_gap, d$treat)   # 处理组斜率是否更负

## U3 位置效应（基金 A 在左/右）
u3 <- hc2_tab(alloc1 ~ treat * factor(layout1), d)

## U4 页面停留时长 × 处理（若导出含时长）
u4 <- hc2_tab(alloc1 ~ treat * log(duration_sec), d)

unexpl <- rbind(
  cbind(analysis = "U1 Q3 三分位 × 处理", u1[grepl("treat", u1$term), c("term", "est", "se", "lo", "hi", "p")]),
  cbind(analysis = "U3 位置 × 处理",     u3[grepl("treat", u3$term), c("term", "est", "se", "lo", "hi", "p")]),
  cbind(analysis = "U4 ln(时长) × 处理", u4[grepl("treat", u4$term), c("term", "est", "se", "lo", "hi", "p")])
)
save_tab(u2, "U2_slope_welch")
save_tab(unexpl, "unexploited")
cat("稳健性与补充分析完成。\n")
