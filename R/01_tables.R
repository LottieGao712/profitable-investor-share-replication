## 01_tables.R —— Table 2 至 Table 7
## 输入：data/analysis_n500.csv（n = 500，32 个变量）
## 输出：output/table2.csv … table7.csv

d <- read.csv(file.path(DATA_DIR, "analysis_n500.csv"), stringsAsFactors = FALSE)
d$treat_f <- factor(d$treat, levels = c(0, 1), labels = c("Control", "Treatment"))
cat("N =", nrow(d), "| control", sum(d$treat == 0), "| treatment", sum(d$treat == 1), "\n")

COVS <- "factor(layout_r1) + factor(q2_skill) + q3_conf + factor(q15_exp) + factor(q16_hold)"
fmt_n <- function(n, pct) sprintf("%d (%.1f)", as.integer(n), as.numeric(pct))

## ================= Table 2 处理前平衡（含 SMD） =================
t2 <- list()
for (v in c("layout_r1", "pair_order", "q2_skill", "q15_exp", "q16_hold")) {
  tab <- table(d$treat_f, d[[v]])
  ch  <- suppressWarnings(chisq.test(tab))
  smd <- smd_cat(d[[v]], d$treat)[colnames(tab)]
  t2[[v]] <- data.frame(
    variable = v, level = colnames(tab),
    control = fmt_n(tab[1, ], 100 * tab[1, ] / sum(tab[1, ])),
    treatment = fmt_n(tab[2, ], 100 * tab[2, ] / sum(tab[2, ])),
    smd = round(as.numeric(smd), 3),
    test = sprintf("chi2(%d)", ch$parameter), p = round(ch$p.value, 3),
    row.names = NULL)
}
w3 <- welch(d$q3_conf, d$treat)
t2[["q3"]] <- data.frame(
  variable = "q3_conf", level = "mean (SD)",
  control = sprintf("%.1f (%.1f)", mean(d$q3_conf[d$treat == 0]), sd(d$q3_conf[d$treat == 0])),
  treatment = sprintf("%.1f (%.1f)", mean(d$q3_conf[d$treat == 1]), sd(d$q3_conf[d$treat == 1])),
  smd = round(smd_cont(d$q3_conf, d$treat), 3),
  test = "Welch", p = round(w3$p, 3), row.names = NULL)
save_tab(do.call(rbind, t2), "table2")

## ================= Table 3 主回归（三列） =================
d$over50 <- as.integer(d$alloc_r1 > 50)
m1 <- hc2_tab(alloc_r1 ~ treat, d)
m2 <- hc2_tab(as.formula(paste("alloc_r1 ~ treat +", COVS)), d)
m3 <- hc2_tab(as.formula(paste("over50 ~ treat +", COVS)), d)
t3 <- data.frame(
  model = c("(1) No covariates", "(2) With covariates (primary)", "(3) LPM: allocation > 50%"),
  est = c(m1$est[2], m2$est[2], m3$est[2]),
  se  = c(m1$se[2],  m2$se[2],  m3$se[2]),
  lo  = c(m1$lo[2],  m2$lo[2],  m3$lo[2]),
  hi  = c(m1$hi[2],  m2$hi[2],  m3$hi[2]),
  p   = c(m1$p[2],   m2$p[2],   m3$p[2]),
  n   = nrow(d),
  r2  = round(c(m1$r2[1], m2$r2[1], m3$r2[1]), 3))
save_tab(t3, "table3")
cat("  Table 3 主效应：", sprintf("%.2f", m2$est[2]), "（SE", sprintf("%.2f", m2$se[2]), "）\n")

## ================= Table 4 三轮与配对 =================
## Panel A：三轮均值
mA <- hc2_tab(as.formula(paste("alloc_mean ~ treat + factor(pair_order) + factor(layout_r1) + factor(layout_r2) + factor(layout_r3) +", COVS)), d)
save_tab(data.frame(model = "Panel A: three-round mean", est = mA$est[2], se = mA$se[2],
                    lo = mA$lo[2], hi = mA$hi[2], p = mA$p[2],
                    n = nrow(d), adj_r2 = round(mA$adj_r2[1], 3)), "table4_panelA")

## Panel B：长数据 + 受访者聚类
longB <- rbind(
  data.frame(id = d$id, treat = d$treat, round = 1, alloc = d$alloc_r1, layout = d$layout_r1),
  data.frame(id = d$id, treat = d$treat, round = 2, alloc = d$alloc_r2, layout = d$layout_r2),
  data.frame(id = d$id, treat = d$treat, round = 3, alloc = d$alloc_r3, layout = d$layout_r3))
mB  <- lm(alloc ~ treat * factor(round) + factor(layout), data = longB)
ctB <- coeftest(mB, vcov. = vcovCL(mB, cluster = longB$id, type = "HC1", cadjust = TRUE))
dfB <- length(unique(longB$id)) - 1
pB  <- 2 * pt(abs(ctB[, 1] / ctB[, 2]), df = dfB, lower.tail = FALSE)
save_tab(data.frame(term = rownames(ctB), est = ctB[, 1], se = ctB[, 2],
                    lo = ctB[, 1] - qt(.975, dfB) * ctB[, 2],
                    hi = ctB[, 1] + qt(.975, dfB) * ctB[, 2],
                    p = pB, sig = star(pB), row.names = NULL), "table4_panelB")

## Panel C：按配对 Welch（数据已给出三个配对的配置）
panelC <- do.call(rbind, lapply(c("alloc_pair_AB", "alloc_pair_CD", "alloc_pair_EF"), function(v) {
  cbind(pair = sub("alloc_pair_", "", v), welch(d[[v]], d$treat))
}))
save_tab(panelC, "table4_panelC")

## ================= Table 5 第一轮信念 =================
d$d_pa <- d$q5_pA - d$q6_pB
d$d_er <- d$q7_rA - d$q8_rB
t5 <- do.call(rbind, lapply(
  list(c("q5_pA", "Q5 P(profit) Fund A"), c("q6_pB", "Q6 P(profit) Fund B"),
       c("d_pa",  "Q5 - Q6"),            c("q7_rA", "Q7 E[return] Fund A"),
       c("q8_rB", "Q8 E[return] Fund B"), c("d_er",  "Q7 - Q8")),
  function(x) cbind(outcome = x[2], welch(d[[x[1]]], d$treat))))
save_tab(t5, "table5")

## ================= Table 6 分位数处理效应 =================
## 5000 次自助法较慢；可用环境变量 BOOT 调小
library(quantreg)
set.seed(20261209)
B <- as.integer(Sys.getenv("BOOT", "5000"))
taus <- seq(.1, .9, .1)
est <- vapply(taus, function(tau) coef(rq(alloc_r1 ~ treat, data = d, tau = tau))[2], numeric(1))
bootm <- sapply(seq_len(B), function(b) {
  idx <- sample(nrow(d), replace = TRUE)
  vapply(taus, function(tau) coef(rq(alloc_r1 ~ treat, data = d[idx, ], tau = tau))[2], numeric(1))
})
save_tab(data.frame(tau = taus, qte = est,
                    lo = apply(bootm, 1, quantile, .025, na.rm = TRUE),
                    hi = apply(bootm, 1, quantile, .975, na.rm = TRUE),
                    ctrl_q = as.numeric(quantile(d$alloc_r1[d$treat == 0], taus)),
                    trt_q  = as.numeric(quantile(d$alloc_r1[d$treat == 1], taus))), "table6")

## ================= Table 7 Q11 归因（仅处理组） =================
q11 <- d[d$treat == 1, ]
mat <- as.matrix(q11[, c("q11_a", "q11_b", "q11_c", "q11_d")])
n_top <- apply(mat, 1, function(r) sum(r == max(r, na.rm = TRUE), na.rm = TRUE))
lab <- c("(a) manager ability", "(b) holders' chasing", "(c) drawdown", "(d) high risk, high reward")
grp <- ifelse(n_top > 1, "tied", lab[max.col(mat, ties.method = "first")])
ctrl_mean <- mean(d$alloc_r1[d$treat == 0])
save_tab(do.call(rbind, lapply(c(lab, "tied"), function(g) {
  y <- q11$alloc_r1[grp == g]
  tt <- t.test(y, d$alloc_r1[d$treat == 0])
  data.frame(group = g, n = length(y), mean = round(mean(y), 2), median = median(y),
             over50 = round(100 * mean(y > 50), 1), diff = round(mean(y) - ctrl_mean, 2),
             lo = round(tt$conf.int[1], 2), hi = round(tt$conf.int[2], 2), row.names = NULL)
})), "table7")
cat("Tables 2-7 done.\n")
