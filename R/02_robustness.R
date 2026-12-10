## 02_robustness.R —— 稳健性检验 + 正文未使用的三项分析
## 输出：output/robustness.csv、output/unexploited.csv

d <- read.csv(file.path(DATA_DIR, "analysis_n500.csv"), stringsAsFactors = FALSE)
d$over50 <- as.integer(d$alloc_r1 > 50)
COVS <- "factor(layout_r1) + factor(q2_skill) + q3_conf + factor(q15_exp) + factor(q16_hold)"
main_fml <- as.formula(paste("alloc_r1 ~ treat +", COVS))
b_main <- coef(lm(main_fml, data = d))["treat"]

## R1 Wilcoxon 秩和
w1 <- wilcox.test(alloc_r1 ~ treat, data = d)

## R2 去掉整十值
d2 <- d[d$alloc_r1 %% 10 != 0, ]
b2 <- coef(lm(main_fml, data = d2))["treat"]

## R3 缩尾 1%
q <- quantile(d$alloc_r1, c(.01, .99))
d4 <- d; d4$alloc_r1 <- pmin(pmax(d4$alloc_r1, q[1]), q[2])
b4 <- coef(lm(main_fml, data = d4))["treat"]

## R4 随机化推断（5,000 次重排）
set.seed(20261209)
obs <- mean(d$alloc_r1[d$treat == 1]) - mean(d$alloc_r1[d$treat == 0])
perms <- replicate(5000, {
  g <- sample(d$treat)
  mean(d$alloc_r1[g == 1]) - mean(d$alloc_r1[g == 0])
})
p_ri <- mean(abs(perms) >= abs(obs))

rob <- data.frame(
  spec = c("Baseline (with covariates)", "Mann-Whitney", "Dropping round tens",
           "Winsorised 1%", "Randomisation inference", "LPM: allocation > 50%"),
  est = c(b_main, NA, b2, b4, obs,
          coef(lm(as.formula(paste("over50 ~ treat +", COVS)), data = d))["treat"]),
  p = c(NA, w1$p.value, NA, NA, p_ri, NA),
  n = c(nrow(d), nrow(d), nrow(d2), nrow(d4), nrow(d), nrow(d)))
save_tab(rob, "robustness")

## ---------- 正文未使用的三项 ----------
## U1 基线乐观（Q3 三分位）× 处理
d$q3_terc <- cut(d$q3_conf, quantile(d$q3_conf, c(0, 1/3, 2/3, 1)),
                 include.lowest = TRUE, labels = c("low", "mid", "high"))
u1 <- hc2_tab(alloc_r1 ~ treat * factor(q3_terc) + factor(layout_r1), d)

## U2 个体内对「占比差」的斜率（47 / 35 / 26）
gap <- c(47, 35, 26)
slope <- vapply(seq_len(nrow(d)), function(i) {
  y <- c(d$alloc_pair_AB[i], d$alloc_pair_CD[i], d$alloc_pair_EF[i])
  if (anyNA(y)) return(NA_real_)
  coef(lm(y ~ gap))[2]
}, numeric(1))
d$slope_gap <- slope
u2 <- welch(d$slope_gap, d$treat)

## U3 位置效应、U4 作答时长 × 处理
u3 <- hc2_tab(alloc_r1 ~ treat * factor(layout_r1), d)
u4 <- hc2_tab(alloc_r1 ~ treat * log(duration_sec), d)

save_tab(u2, "U2_slope_welch")
save_tab(rbind(
  cbind(analysis = "U1 Q3 tercile x treatment", u1[grepl("treat", u1$term), c("term", "est", "se", "lo", "hi", "p")]),
  cbind(analysis = "U3 layout x treatment",      u3[grepl("treat", u3$term), c("term", "est", "se", "lo", "hi", "p")]),
  cbind(analysis = "U4 ln(duration) x treatment", u4[grepl("treat", u4$term), c("term", "est", "se", "lo", "hi", "p")])
), "unexploited")

cat("Robustness done.\n")
