# 從專案根目錄執行 Rscript.exe --vanilla analysis/w04.R
# 範本：https://drjackchang.github.io/advstat/week04.html

if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
}

# 載入套件
library(tidyverse)
library(gt)

# 前處理
source("analysis/00_preprocessing.R", encoding = "UTF-8")

# 圖1
mu <- mean(hiv$cd420)
sigma <- sd(hiv$cd420)
x  <- seq(mu - 4*sigma, mu + 4*sigma, length.out = 500)
df_norm <- data.frame(x = x, y = dnorm(x, mu, sigma))

figure1 <- ggplot(df_norm, aes(x, y)) +
  geom_area(data = subset(df_norm,
              x >= mu - 3*sigma & x <= mu + 3*sigma),
            fill = "#CBE0F5", alpha = 0.6) +
  geom_area(data = subset(df_norm,
              x >= mu - 2*sigma & x <= mu + 2*sigma),
            fill = "#85B7EB", alpha = 0.6) +
  geom_area(data = subset(df_norm,
              x >= mu - sigma  & x <= mu + sigma),
            fill = "#378ADD", alpha = 0.6) +
  geom_line(linewidth = 1, color = "#0C447C") +
  geom_vline(xintercept = mu,
             linetype = "dashed",
             color = "#D85A30", linewidth = 0.8) +
  annotate("text", x = mu, y = max(df_norm$y) * 1.05,
           label = paste0("μ = ", round(mu, 2)),
           color = "#D85A30", size = 3.5) +
  annotate("text", x = mu, y = max(df_norm$y) * 0.55,
           label = "68.3%", color = "white",
           size = 3.5, fontface = "bold") +
  annotate("text", x = mu + 1.6*sigma,
           y = max(df_norm$y) * 0.2,
           label = "95.4%", color = "#185FA5",
           size = 3.2) +
  annotate("text", x = mu + 2.6*sigma,
           y = max(df_norm$y) * 0.05,
           label = "99.7%", color = "#185FA5",
           size = 3.0) +
  labs(
    title   = "圖1. 常態分布示意與 68–95–99.7 法則",
    x       = "第20 ± 5週 CD4（cells/mm³）",
    y       = "機率密度",
    caption = "註. 深藍 = μ±1σ（68.3%）；中藍 = μ±2σ（95.4%）；淺藍 = μ±3σ（99.7%）。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title   = element_text(face = "bold", size = 12),
    plot.caption = element_text(hjust = 0, size = 9,
                                color = "gray40")
  )

# 圖2
x <- seq(-4, 4, length.out = 500)
df_t <- bind_rows(
  data.frame(x = x, y = dnorm(x),
             dist = "標準常態 Z"),
  data.frame(x = x, y = dt(x, df = 5),
             dist = "t 分布（df=5）"),
  data.frame(x = x, y = dt(x, df = 30),
             dist = "t 分布（df=30）")
)

figure2 <- ggplot(df_t, aes(x, y, color = dist, linetype = dist)) +
  geom_line(linewidth = 0.9) +
  scale_color_manual(
    values = c("標準常態 Z"   = "#0C447C",
               "t 分布（df=5）"  = "#D85A30",
               "t 分布（df=30）" = "#1D9E75"),
    name = "分布"
  ) +
  scale_linetype_manual(
    values = c("標準常態 Z"   = "solid",
               "t 分布（df=5）"  = "dashed",
               "t 分布（df=30）" = "dotdash"),
    name = "分布"
  ) +
  labs(
    title   = "圖2. t 分布與標準常態分布的比較",
    x       = "標準化值",
    y       = "機率密度",
    caption = "註. df 越小，尾部越厚；df ≥ 30 時 t 分布近似標準常態。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title   = element_text(face = "bold", size = 12),
    plot.caption = element_text(hjust = 0, size = 9,
                                color = "gray40"),
    legend.position = "bottom"
  )

# 圖3
set.seed(2025)

simulate_clt <- function(n_sample, n_sim = 1000) {
  means <- replicate(n_sim,
                     mean(rexp(n_sample, rate = 0.1)))
  data.frame(mean = means,
             n    = paste0("n = ", n_sample))
}

clt_df <- bind_rows(
  simulate_clt(5),
  simulate_clt(10),
  simulate_clt(30),
  simulate_clt(100)
)
clt_df$n <- factor(clt_df$n,
  levels = c("n = 5","n = 10","n = 30","n = 100"))

figure3 <- ggplot(clt_df, aes(x = mean)) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = 40, fill = "#85B7EB",
                 color = "white", alpha = 0.8) +
  geom_density(color = "#D85A30", linewidth = 0.8) +
  facet_wrap(~ n, scales = "free") +
  labs(
    title    = "圖3. 中央極限定理示範",
    subtitle = "母體為指數分布（右偏），隨樣本數增加樣本均值趨近常態",
    x        = "樣本平均數",
    y        = "密度",
    caption  = "註. 每個情境模擬 1,000 次抽樣。紅色曲線為核密度估計。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title    = element_text(face = "bold", size = 12),
    plot.subtitle = element_text(color = "gray40", size = 10),
    plot.caption  = element_text(hjust = 0, size = 9,
                                 color = "gray40")
  )

# 整體信賴區間
n    <- nrow(hiv)
xbar <- mean(hiv$cd420)
s    <- sd(hiv$cd420)
se   <- s / sqrt(n)
t_cv <- qt(0.975, df = n - 1)

ci_lower <- xbar - t_cv * se
ci_upper <- xbar + t_cv * se

cat("樣本平均數：", round(xbar, 2), "cells/mm³\n")
cat("標準差（SD）：", round(s, 2), "\n")
cat("標準誤差（SE）：", round(se, 3), "\n")
cat("t 臨界值（df=", n-1, "）：", round(t_cv, 3), "\n")
cat("95% CI：[", round(ci_lower, 2), ",",
    round(ci_upper, 2), "]\n")

# 表1
table1_data <- hiv |>
  group_by(trt) |>
  summarise(
    n    = n(),
    Mean = round(mean(cd420), 2),
    SD   = round(sd(cd420), 2),
    SE   = round(sd(cd420) / sqrt(n()), 3),
    CI_L = round(t.test(cd420)$conf.int[1], 2),
    CI_U = round(t.test(cd420)$conf.int[2], 2),
    .groups = "drop"
  ) |>
  mutate(`95% CI` = paste0("[", CI_L, ", ", CI_U, "]")) |>
  select(trt, n, Mean, SD, SE, `95% CI`) |>
  rename(治療組別 = trt)

table1 <- table1_data |>
  gt() |>
  tab_header(
    title = "表1. 各治療組別第20 ± 5週 CD4平均數與 95% 信賴區間"
  ) |>
  tab_source_note(
    source_note = "註. 單位：cells/mm³。SE = 標準誤差；CI = 信賴區間。"
  ) |>
  cols_align(align = "center", columns = -治療組別) |>
  cols_align(align = "left",   columns = 治療組別) |>
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) |>
  tab_options(
    table.border.top.style            = "hidden",
    heading.border.bottom.style       = "solid",
    column_labels.border.top.style    = "solid",
    column_labels.border.bottom.style = "solid",
    table.border.bottom.style         = "solid",
    table.font.size                   = px(13),
    heading.title.font.size           = px(14),
    heading.align                     = "left"
  )

# 圖4
figure4 <- hiv |>
  group_by(trt) |>
  summarise(
    mean = mean(cd420),
    ci_l = t.test(cd420)$conf.int[1],
    ci_u = t.test(cd420)$conf.int[2],
    .groups = "drop"
  ) |>
  ggplot(aes(x = trt, y = mean, color = trt)) +
  geom_point(size = 4) +
  geom_errorbar(aes(ymin = ci_l, ymax = ci_u),
                width = 0.15, linewidth = 0.8) +
  scale_color_manual(
    values = c("ZDV" = "#D85A30", "ZDV+ddI" = "#1D9E75",
               "ZDV+Zal" = "#185FA5", "ddI" = "#7C55A3")
  ) +
  labs(
    title   = "圖4. 各治療組別第20 ± 5週 CD4平均數與 95% 信賴區間",
    x       = "治療組別",
    y       = "第20 ± 5週 CD4（cells/mm³）",
    caption = "註. 點 = 樣本平均數；誤差線 = 95% 信賴區間。N = 2,139。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title      = element_text(face = "bold", size = 12),
    legend.position = "none",
    plot.caption    = element_text(hjust = 0, size = 9,
                                   color = "gray40")
  )

# 成果保存
dir.create("results/W04", recursive = TRUE, showWarnings = FALSE)

ggsave("results/W04/figure1.png", figure1,
       width = 7, height = 4.5, dpi = 300, bg = "white")
ggsave("results/W04/figure2.png", figure2,
       width = 7, height = 4.5, dpi = 300, bg = "white")
ggsave("results/W04/figure3.png", figure3,
       width = 7, height = 4.5, dpi = 300, bg = "white")
gtsave(table1, "table1.html", path = "results/W04")
write.csv(table1_data, "results/W04/table1.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
ggsave("results/W04/figure4.png", figure4,
       width = 7, height = 4.5, dpi = 300, bg = "white")

# 原始輸出
writeLines(enc2utf8(capture.output({
  cat(R.version.string, "\n", sep = "")
  cat("tidyverse ", as.character(packageVersion("tidyverse")), "\n", sep = "")
  cat("gt ", as.character(packageVersion("gt")), "\n", sep = "")
  cat("資料維度：", nrow(hiv), " × ", ncol(hiv), "\n", sep = "")
  cat("Factor：", sum(vapply(hiv, is.factor, logical(1))), "，數值型：",
      sum(vapply(hiv, is.numeric, logical(1))), "，缺失值：", sum(is.na(hiv)), "\n", sep = "")
  cat("\n整體第20 ± 5週 CD4（cells/mm³）\n")
  print(c(n = n, Mean = xbar, SD = s, SE = se, t = t_cv, CI_L = ci_lower, CI_U = ci_upper), digits = 12)
  cat("\n表1. 各治療組\n")
  print(as.data.frame(table1_data))
})), "results/W04/w04-output.txt", useBytes = TRUE)

stopifnot(all(file.copy(c("analysis/00_preprocessing.R", "analysis/w04.R"),
                        "results/W04", overwrite = TRUE)))
