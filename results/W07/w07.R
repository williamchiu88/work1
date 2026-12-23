# 從專案根目錄執行 Rscript.exe --vanilla analysis/w07.R
# 範本：https://drjackchang.github.io/advstat/week07.html

if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
}

# 載入套件
library(tidyverse)
library(gt)
library(effectsize)
library(car)
library(rstatix)

# 前處理
source("analysis/00_preprocessing.R", encoding = "UTF-8")

# 圖1
hiv$delta_cd4 <- hiv$cd420 - hiv$cd40

figure1 <- hiv |>
  group_by(trt) |>
  mutate(mean_rt = mean(delta_cd4)) |>
  ggplot(aes(x = trt, y = delta_cd4, fill = trt)) +
  geom_boxplot(alpha = 0.6,
               outlier.shape = 21,
               outlier.fill  = "white",
               outlier.size  = 2) +
  geom_jitter(width = 0.15, alpha = 0.25, size = 1.2) +
  stat_summary(fun = mean, geom = "point",
               shape = 23, size = 3,
               fill = "white", color = "black") +
  scale_fill_manual(
    values = c("ZDV" = "#F5C4B3", "ZDV+ddI" = "#9FE1CB",
               "ZDV+Zal" = "#85B7EB", "ddI" = "#C6B7E6")
  ) +
  labs(
    title   = "圖1. 各治療組別CD4 變化量分布",
    x       = "治療組別",
    y       = "CD4 變化量（cells/mm³）",
    caption = "註. 中線 = 中位數；菱形 = 平均數；盒子範圍 = IQR。N = 2,139。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title      = element_text(face = "bold", size = 12),
    legend.position = "none",
    plot.caption    = element_text(hjust = 0, size = 9,
                                   color = "gray40")
  )

# 表1
table1_data <- hiv |>
  group_by(trt) |>
  summarise(
    n      = n(),
    Mean   = round(mean(delta_cd4), 2),
    SD     = round(sd(delta_cd4), 2),
    Median = round(median(delta_cd4), 2),
    Q1     = round(quantile(delta_cd4, 0.25), 2),
    Q3     = round(quantile(delta_cd4, 0.75), 2),
    .groups = "drop"
  ) |>
  rename(治療組別 = trt)

table1 <- table1_data |>
  gt() |>
  tab_header(
    title = "表1. 各治療組別CD4 變化量描述統計"
  ) |>
  tab_spanner(
    label   = "集中趨勢",
    columns = c(Mean, Median)
  ) |>
  tab_spanner(
    label   = "四分位數",
    columns = c(Q1, Q3)
  ) |>
  tab_source_note(
    source_note = "註. 單位：cells/mm³。"
  ) |>
  cols_align(align = "center", columns = -治療組別) |>
  cols_align(align = "left",   columns = 治療組別) |>
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) |>
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_spanners()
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

# 表2
# 常態性
sw_results <- hiv |>
  group_by(trt) |>
  summarise(
    W = round(shapiro.test(delta_cd4)$statistic, 3),
    p = ifelse(shapiro.test(delta_cd4)$p.value < .001, "< .001",
               round(shapiro.test(delta_cd4)$p.value, 3)),
    結論 = ifelse(shapiro.test(delta_cd4)$p.value > .05,
                  "不拒絕常態", "拒絕常態"),
    .groups = "drop"
  ) |>
  rename(組別 = trt)

table2 <- sw_results |>
  gt() |>
  tab_header(
    title = "表2. 各組 Shapiro-Wilk 常態性檢定"
  ) |>
  tab_source_note(
    source_note = "註. p > .05 表示不拒絕常態假設。"
  ) |>
  cols_align(align = "center", columns = c(W, p)) |>
  cols_align(align = "left",   columns = c(組別, 結論)) |>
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

# 表3
levene_result <- leveneTest(delta_cd4 ~ trt, data = hiv)
lev_p <- levene_result[1, "Pr(>F)"]

table3_data <- data.frame(
  檢定 = "Levene",
  F值 = round(levene_result[1, "F value"], 3),
  df1 = levene_result$Df[1],
  df2 = levene_result$Df[2],
  p = ifelse(lev_p < .001, "< .001", round(lev_p, 3)),
  結論 = ifelse(lev_p > .05, "未拒絕方差同質假設", "方差不同質（採 Welch ANOVA）")
)

table3 <- table3_data |>
  gt() |>
  tab_header(
    title = "表3. Levene 方差同質性檢定"
  ) |>
  tab_source_note(
    source_note = "註. p > .05 表示未拒絕方差同質的假設。"
  ) |>
  cols_align(align = "center",
             columns = c(F值, df1, df2, p)) |>
  cols_align(align = "left",
             columns = c(檢定, 結論)) |>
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

# 表4
welch_result <- oneway.test(delta_cd4 ~ trt, data = hiv, var.equal = FALSE)

# 依教材以平方和計算描述性 eta squared
aov_result  <- aov(delta_cd4 ~ trt, data = hiv)
aov_summary <- summary(aov_result)

ss_between <- aov_summary[[1]]$`Sum Sq`[1]
ss_within  <- aov_summary[[1]]$`Sum Sq`[2]
ss_total   <- ss_between + ss_within
eta2 <- ss_between / ss_total

table4_data <- data.frame(
  方法 = "Welch ANOVA",
  F = round(welch_result$statistic, 3),
  df1 = unname(welch_result$parameter[1]),
  df2 = round(welch_result$parameter[2], 2),
  eta2 = round(eta2, 3),
  p = ifelse(welch_result$p.value < .001, "< .001", round(welch_result$p.value, 3))
)

table4 <- table4_data |>
  gt() |>
  tab_header(title = "表4. Welch 單因子 ANOVA") |>
  tab_source_note(
    source_note = paste0(
      "註. F 與自由度來自 Welch ANOVA；",
      "η² = 組間平方和／總平方和，另作樣本的描述性效果量。"
    )
  ) |>
  cols_label(eta2 = "η²") |>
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

# 表5
gh_result <- hiv |> games_howell_test(delta_cd4 ~ trt)

table5_data <- gh_result |>
  transmute(
    比較組合 = paste(group2, "−", group1),
    diff = round(estimate, 2),
    CI = paste0("[", round(conf.low, 2), ", ", round(conf.high, 2), "]"),
    `p adj` = ifelse(p.adj < .001, "< .001", round(p.adj, 3)),
    顯著 = ifelse(p.adj < .05, "✓", "")
  )

table5 <- table5_data |>
  gt() |>
  tab_header(
    title = "表5. Games–Howell 事後比較結果"
  ) |>
  tab_source_note(
    source_note = paste0(
      "註. diff = 平均數差值；CI = 95% 信賴區間；",
      "p adj = Games–Howell 校正後 p 值。✓ = p < .05。"
    )
  ) |>
  cols_label(
    比較組合 = "比較組合",
    diff     = "平均差（cells/mm³）",
    CI       = "95% CI",
    `p adj`  = "p（校正後）",
    顯著     = "顯著"
  ) |>
  cols_align(align = "center",
             columns = c(diff, CI, `p adj`, 顯著)) |>
  cols_align(align = "left", columns = 比較組合) |>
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

# 圖2
figure2 <- hiv |>
  group_by(trt) |>
  summarise(
    mean = mean(delta_cd4),
    ci_l = t.test(delta_cd4)$conf.int[1],
    ci_u = t.test(delta_cd4)$conf.int[2],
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
    title   = "圖2. 各組 CD4 變化量平均數與 95% CI",
    x       = "治療組別",
    y       = "CD4 變化量（cells/mm³）",
    caption = "註. 誤差線為各組平均的 95% CI；成對比較見表5。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title      = element_text(face = "bold", size = 12),
    legend.position = "none",
    plot.caption    = element_text(hjust = 0, size = 9,
                                   color = "gray40")
  )

# 成果保存
dir.create("results/W07", recursive = TRUE, showWarnings = FALSE)

set.seed(175)
ggsave("results/W07/figure1.png", figure1,
       width = 7, height = 4.5, dpi = 300, bg = "white")
ggsave("results/W07/figure2.png", figure2,
       width = 7, height = 4.5, dpi = 300, bg = "white")
gtsave(table1, "table1.html", path = "results/W07")
write.csv(table1_data, "results/W07/table1.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table2, "table2.html", path = "results/W07")
write.csv(sw_results,"results/W07/table2.csv",row.names=FALSE,fileEncoding="UTF-8")
gtsave(table3, "table3.html", path = "results/W07")
write.csv(table3_data, "results/W07/table3.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table4, "table4.html", path = "results/W07")
write.csv(table4_data, "results/W07/table4.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table5, "table5.html", path = "results/W07")
write.csv(table5_data, "results/W07/table5.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

# 原始輸出
writeLines(enc2utf8(capture.output({
  cat(R.version.string, "\n", sep = "")
  cat("tidyverse ", as.character(packageVersion("tidyverse")), "\n", sep = "")
  cat("gt ", as.character(packageVersion("gt")), "\n", sep = "")
  cat("effectsize ", as.character(packageVersion("effectsize")), "\n", sep = "")
  cat("car ", as.character(packageVersion("car")), "\n", sep = "")
  cat("rstatix ", as.character(packageVersion("rstatix")), "\n", sep = "")
  cat("原始資料維度：", nrow(hiv), " × ", ncol(hiv) - 1L, "\n", sep = "")
  cat("Factor：", sum(vapply(hiv, is.factor, logical(1))), "，數值型：",
      sum(vapply(hiv, is.numeric, logical(1))), "，缺失值：", sum(is.na(hiv)), "\n", sep = "")
  print(as.data.frame(table1_data))
  print(sw_results)
  print(levene_result)
  print(welch_result)
  cat("描述性平方和與 eta squared\n")
  cat("ss_between = ", format(ss_between, digits = 12), "\n", sep = "")
  cat("ss_within = ", format(ss_within, digits = 12), "\n", sep = "")
  cat("ss_total = ", format(ss_total, digits = 12), "\n", sep = "")
  cat("eta2 = ", format(eta2, digits = 12), "\n", sep = "")
  print(table4_data)
  print(as.data.frame(gh_result))
})), "results/W07/w07-output.txt", useBytes = TRUE)

stopifnot(all(file.copy(c("analysis/00_preprocessing.R", "analysis/w07.R"),
                        "results/W07", overwrite = TRUE)))
