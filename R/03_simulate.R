## 03_simulate.R —— 生成与 data/analysis_n500.csv 结构相同的模拟数据
## 用途：在没有真实数据时验证脚本能否跑通。**不得用于报告任何结果。**

set.seed(20261209)
n <- 500
treat <- rbinom(n, 1, 0.476)
alloc_r1 <- pmin(99, pmax(1, round(rnorm(n, ifelse(treat == 1, 44.7, 56.7), 17.2))))
sim <- data.frame(
  id = seq_len(n),
  arm = ifelse(treat == 1, "Treatment", "Control"),
  treat = treat,
  layout_r1 = sample(c("L", "R"), n, TRUE),
  layout_r2 = sample(c("L", "R"), n, TRUE),
  layout_r3 = sample(c("L", "R"), n, TRUE),
  pair_order = sample(c("CD_first", "EF_first"), n, TRUE),
  q2_skill = sample(c("Much worse", "Slightly worse", "About the same", "Slightly better", "Much better"),
                    n, TRUE, prob = c(.08, .2, .4, .24, .08)),
  q2_skill_code = NA_integer_,
  q2_high = NA_integer_,
  q3_conf = round(pmin(58, pmax(24, rnorm(n, 43, 5)))),
  q15_exp = sample(c("<1 year", "1-3 years", "3-5 years", "5+ years", "Prefer not to say"),
                   n, TRUE, prob = c(.1, .3, .28, .29, .03)),
  q16_hold = sample(c("None held", "<10k RMB", "10k-100k RMB", "100k-500k RMB", ">500k RMB", "Prefer not to say"),
                    n, TRUE, prob = c(.08, .22, .33, .21, .08, .08)),
  alloc_r1 = alloc_r1,
  alloc_r2 = pmin(99, pmax(1, round(alloc_r1 + rnorm(n, 0.5, 12)))),
  alloc_r3 = pmin(99, pmax(1, round(alloc_r1 + rnorm(n, 0.8, 12)))),
  q5_pA = round(pmin(92, pmax(15, rnorm(n, ifelse(treat == 1, 48.3, 51.5), 15)))),
  q6_pB = round(pmin(96, pmax(9,  rnorm(n, ifelse(treat == 1, 48.3, 52.9), 15)))),
  q7_rA = round(rnorm(n, ifelse(treat == 1, 17.3, 19.3), 9), 1),
  q8_rB = round(rnorm(n, ifelse(treat == 1, 17.5, 20.2), 9), 1),
  q10_prior = ifelse(treat == 1, sample(c("Never seen", "Heard of it, did not notice figures",
                                          "Seen and noticed figures", "Not sure"), n, TRUE), NA),
  q11_a = ifelse(treat == 1, sample(1:5, n, TRUE), NA),
  q11_b = ifelse(treat == 1, sample(1:5, n, TRUE), NA),
  q11_c = ifelse(treat == 1, sample(1:5, n, TRUE), NA),
  q11_d = ifelse(treat == 1, sample(1:5, n, TRUE), NA),
  q12_comp = sample(c("By number of investors (correct)", "By amount of money",
                      "Probability the fund NAV rose", "Not sure"), n, TRUE, prob = c(.54, .12, .09, .25)),
  q12_correct = NA_integer_,
  duration_sec = round(pmax(165, rnorm(n, 209, 30))),
  stringsAsFactors = FALSE)
sim$q2_skill_code <- match(sim$q2_skill, c("Much worse", "Slightly worse", "About the same", "Slightly better", "Much better"))
sim$q2_high <- as.integer(sim$q2_skill_code >= 4)
sim$q12_correct <- as.integer(sim$q12_comp == "By number of investors (correct)")
sim$alloc_mean <- rowMeans(sim[, c("alloc_r1", "alloc_r2", "alloc_r3")])
sim$alloc_pair_AB <- sim$alloc_r1
sim$alloc_pair_CD <- ifelse(sim$pair_order == "CD_first", sim$alloc_r2, sim$alloc_r3)
sim$alloc_pair_EF <- ifelse(sim$pair_order == "CD_first", sim$alloc_r3, sim$alloc_r2)
sim <- sim[, c("id", "arm", "treat", "layout_r1", "layout_r2", "layout_r3", "pair_order",
               "q2_skill", "q2_skill_code", "q2_high", "q3_conf", "q15_exp", "q16_hold",
               "alloc_r1", "alloc_r2", "alloc_r3", "alloc_mean", "alloc_pair_AB",
               "alloc_pair_CD", "alloc_pair_EF", "q5_pA", "q6_pB", "q7_rA", "q8_rB",
               "q10_prior", "q11_a", "q11_b", "q11_c", "q11_d", "q12_comp",
               "q12_correct", "duration_sec")]
write.csv(sim, file.path(DATA_DIR, "analysis_simulated.csv"), row.names = FALSE)
cat("  simulated data -> data/analysis_simulated.csv\n")
