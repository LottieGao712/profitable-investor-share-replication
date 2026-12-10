## 02_tables.R —— Table 2 至 Table 7
## 输入：data/analysis.rds   输出：output/table2..7.csv

d <- readRDS(file.path(DATA_DIR, "analysis.rds"))
d$treat_f <- factor(d$treat)
d$alloc_mean3 <- rowMeans(cbind(d$alloc1, d$alloc2, d$alloc3))
d$over50 <- as.integer(d$alloc1 > 50)

COVS <- "layout1 + factor(q2_skill) + q3_breakeven + factor(q15_years) + factor(q16_holding)"
fmt_n <- function(n, pct) sprintf("%d (%.1f)", as.integer(n), as.numeric(pct))

## ================= Table 2 处理前平衡（含 SMD） =================
t2 <- list()
for (v in c("layout1", "order23", "q2_skill", "q15_years", "q16_holding")) {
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
w3 <- welch(d$q3_breakeven, d$treat)
t2[["q3"]] <- data.frame(
  variable = "q3_breakeven", level = "mean (SD)",
  control = sprintf("%.1f (%.1f)", mean(d$q3_breakeven[d$treat == 0]), sd(d$q3_breakeven[d$treat == 0])),
  treatment = sprintf("%.1f (%.1f)", mean(d$q3_breakeven[d$treat == 1]), sd(d$q3_breakeven[d$treat == 1])),
  smd = round(smd_cont(d$q3_breakeven, d$treat), 3),
  test = "Welch", p = round(w3$p, 3), row.names = NULL)
save_tab(do.call(rbind, t2), "table2")

## ================= Table 3 主回归（三列） =================
m1 <- hc2_tab(alloc1 ~ treat, d)
m2 <- hc2_tab(as.formula(paste("alloc1 ~ treat +", COVS)), d)
m3 <- hc2_tab(as.formula(paste("over50 ~ treat +", COVS)), d)
t3 <- data.frame(
  model = c("(1) 无协变量", "(2) 含协变量（主模型）", "(3) LPM: 配置>50%"),
  est = c(m1$est[2], m2$est[2], m3$est[2]),
  se  = c(m1$se[2],  m2$se[2],  m3$se[2]),
  lo  = c(m1$lo[2],  m2$lo[2],  m3$lo[2]),
  hi  = c(m1$hi[2],  m2$hi[2],  m3$hi[2]),
  p   = c(m1$p[2],   m2$p[2],   m3$p[2]),
  n   = c(m1$n[1],   m2$n[1],   m3$n[1]),
  r2  = round(c(m1$r2[1], m2$r2[1], m3$r2[1]), 3))
save_tab(t3, "table3")

## ================= Table 4 三轮与配对 =================
## Panel A：三轮均值
mA <- hc2_tab(as.formula(paste("alloc_mean3 ~ treat + factor(order23) + layout1 + layout2 + layout3 +", COVS)), d)

## Panel B：长数据 + 受访者聚类
longB <- rbind(
  data.frame(id = d$id, treat = d$treat, round = 1, alloc = d$alloc1, layout = d$layout1),
  data.frame(id = d$id, treat = d$treat, round = 2, alloc = d$alloc2, layout = d$layout2),
  data.frame(id = d$id, treat = d$treat, round = 3, alloc = d$alloc3, layout = d$layout3))
mB  <- lm(alloc ~ treat * factor(round) + factor(layout), data = longB)
ctB <- coeftest(mB, vcov. = vcovCL(mB, cluster = longB$id, type = "HC1", cadjust = TRUE))
G   <- length(unique(longB$id))
dfB <- G - 1
pB  <- 2 * pt(abs(ctB[, 1] / ctB[, 2]), df = dfB, lower.tail = FALSE)
panelB <- data.frame(term = rownames(ctB), est = ctB[, 1], se = ctB[, 2],
                     lo = ctB[, 1] - qt(.975, dfB) * ctB[, 2],
                     hi = ctB[, 1] + qt(.975, dfB) * ctB[, 2],
                     p = pB, sig = star(pB), row.names = NULL)

## Panel C：按配对 Welch（第二三轮回合按 order23 归并）
pair2 <- ifelse(d$order23 == 1, "C/D", "E/F")
pair3 <- ifelse(d$order23 == 1, "E/F", "C/D")
longC <- rbind(
  data.frame(treat = d$treat, pair = "A/B", alloc = d$alloc1),
  data.frame(treat = d$treat, pair = pair2, alloc = d$alloc2),
  data.frame(treat = d$treat, pair = pair3, alloc = d$alloc3))
panelC <- do.call(rbind, lapply(c("A/B", "C/D", "E/F"), function(p) {
  s <- longC[longC$pair == p, ]
  cbind(pair = p, welch(s$alloc, s$treat))
}))

save_tab(panelB, "table4_panelB")
save_tab(panelC, "table4_panelC")
save_tab(data.frame(model = "Panel A: 三轮均值", est = mA$est[2], se = mA$se[2],
                    lo = mA$lo[2], hi = mA$hi[2], p = mA$p[2],
                    n = mA$n[1], adj_r2 = round(mA$adj_r2[1], 3)), "table4_panelA")

## ================= Table 5 第一轮信念 =================
d$d_pa  <- d$q5_pa - d$q6_pb
d$d_er  <- d$q7_ra - d$q8_rb
t5 <- do.call(rbind, lapply(
  list(c("q5_pa", "Q5 P(profit) A"), c("q6_pb", "Q6 P(profit) B"),
       c("d_pa", "Q5-Q6"), c("q7_ra", "Q7 E[return] A"),
       c("q8_rb", "Q8 E[return] B"), c("d_er", "Q7-Q8")),
  function(x) cbind(outcome = x[2], welch(d[[x[1]]], d$treat))))
save_tab(t5, "table5")

## ================= Table 6 分位数处理效应 =================
## 注意：5000 次自助法在普通笔记本上需 10–30 分钟；可用环境变量 BOOT 调小
library(quantreg)
set.seed(20261209)
B <- as.integer(Sys.getenv("BOOT", "5000"))
taus <- seq(.1, .9, .1)
est <- vapply(taus, function(tau) coef(rq(alloc1 ~ treat, data = d, tau = tau))[2], numeric(1))
bootm <- sapply(seq_len(B), function(b) {
  idx <- sample(nrow(d), replace = TRUE)
  vapply(taus, function(tau) coef(rq(alloc1 ~ treat, data = d[idx, ], tau = tau))[2], numeric(1))
})
t6 <- data.frame(tau = taus, qte = est,
                 lo = apply(bootm, 1, quantile, .025, na.rm = TRUE),
                 hi = apply(bootm, 1, quantile, .975, na.rm = TRUE),
                 ctrl_q = quantile(d$alloc1[d$treat == 0], taus),
                 trt_q  = quantile(d$alloc1[d$treat == 1], taus))
save_tab(t6, "table6")

## ================= Table 7 Q11 归因（仅处理组） =================
q11 <- d[d$treat == 1, ]
mat <- as.matrix(q11[, c("q11a", "q11b", "q11c", "q11d")])
top <- apply(mat, 1, function(r) max(r, na.rm = TRUE))
n_top <- apply(mat, 1, function(r) sum(r == max(r, na.rm = TRUE), na.rm = TRUE))
lab <- c("(a) 能力不足", "(b) 追涨杀跌", "(c) 波动回撤", "(d) 高风险高回报")
grp <- ifelse(n_top > 1, "并列最高", lab[max.col(mat, ties.method = "first")])
ctrl_mean <- mean(d$alloc1[d$treat == 0])
t7 <- do.call(rbind, lapply(c(lab, "并列最高"), function(g) {
  y <- q11$alloc1[grp == g]
  tt <- t.test(y, d$alloc1[d$treat == 0])
  data.frame(group = g, n = length(y), mean = round(mean(y), 2),
             median = median(y), over50 = round(100 * mean(y > 50), 1),
             diff = round(mean(y) - ctrl_mean, 2),
             lo = round(tt$conf.int[1], 2), hi = round(tt$conf.int[2], 2),
             row.names = NULL)
}))
save_tab(t7, "table7")
cat("表 2–7 完成。\n")
