## 00_setup.R —— 依赖、路径与工具函数
## 约定：工作目录为 06-数据与代码/

pkgs <- c("sandwich", "lmtest", "quantreg")
need <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(need)) {
  stop("缺少包：", paste(need, collapse = ", "),
       "\n请先运行 install.packages(c(\"sandwich\", \"lmtest\", \"quantreg\"))")
}
suppressPackageStartupMessages({ library(sandwich); library(lmtest) })

DATA_DIR <- file.path(getwd(), "data")
OUT_DIR  <- file.path(getwd(), "output")
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

star <- function(p) ifelse(is.na(p), "",
                    ifelse(p < .001, "***",
                    ifelse(p < .01,  "**",
                    ifelse(p < .05,  "*", ""))))

## OLS + HC2，返回 est/se/95%CI/p
hc2_tab <- function(fml, dat) {
  m  <- lm(fml, data = dat)
  ct <- coeftest(m, vcov. = vcovHC(m, type = "HC2"))
  df <- df.residual(m)
  b <- ct[, 1]; se <- ct[, 2]; p <- ct[, 4]
  data.frame(term = rownames(ct), est = b, se = se,
             lo = b - qt(.975, df) * se, hi = b + qt(.975, df) * se,
             p = p, sig = star(p), n = nobs(m),
             r2 = summary(m)$r.squared, adj_r2 = summary(m)$adj.r.squared,
             row.names = NULL)
}

## Welch 两样本差（1 = 处理组，0 = 对照组）
welch <- function(y, g) {
  ok <- !is.na(y) & !is.na(g)
  y <- y[ok]; g <- g[ok]
  tt <- t.test(y ~ g)
  data.frame(n0 = sum(g == 0), n1 = sum(g == 1),
             mean0 = mean(y[g == 0]), mean1 = mean(y[g == 1]),
             diff = unname(tt$estimate[2] - tt$estimate[1]),
             se = unname(tt$stderr),
             lo = tt$conf.int[1], hi = tt$conf.int[2],
             p = tt$p.value, sig = star(tt$p.value),
             row.names = NULL)
}

## 标准化均值差
smd_cat <- function(x, g) {
  lev <- sort(unique(x[!is.na(x)]))
  out <- vapply(lev, function(l) {
    p1 <- mean(x[g == 1] == l, na.rm = TRUE)
    p0 <- mean(x[g == 0] == l, na.rm = TRUE)
    (p1 - p0) / sqrt((p1 * (1 - p1) + p0 * (1 - p0)) / 2)
  }, numeric(1))
  names(out) <- as.character(lev)
  out
}
smd_cont <- function(x, g) {
  (mean(x[g == 1], na.rm = TRUE) - mean(x[g == 0], na.rm = TRUE)) /
    sqrt((var(x[g == 1], na.rm = TRUE) + var(x[g == 0], na.rm = TRUE)) / 2)
}

## 保存
save_tab <- function(x, name) {
  write.csv(x, file.path(OUT_DIR, paste0(name, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
  cat("  -> output/", name, ".csv\n", sep = "")
  invisible(x)
}
