# 從專案根目錄執行 Rscript.exe --vanilla analysis/w08.R
# 範本：https://drjackchang.github.io/advstat/week08.html

if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
}

# 載入套件
library(tidyverse)
library(gt)
library(rstatix)

# 前處理
source("analysis/00_preprocessing.R", encoding = "UTF-8")

# 圖1
figure1 <- ggplot(hiv, aes(x = treat, y = cd420,
                fill = treat)) +
  geom_boxplot(alpha = 0.6,
               outlier.shape = 21,
               outlier.fill  = "white") +
  geom_jitter(width = 0.15, alpha = 0.3, size = 1.5) +
  scale_fill_manual(
    values = c("僅ZDV" = "#85B7EB", "其他療法" = "#F5C4B3")
  ) +
  labs(
    title   = "圖1. 兩類治療追蹤 CD4 比較",
    x       = "治療類型",
    y       = "追蹤 CD4（cells/mm³）",
    caption = "註. 中線 = 中位數；盒子範圍 = IQR。N = 2,139。"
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
  group_by(treat) |>
  summarise(
    n      = n(),
    Median = round(median(cd420), 2),
    Q1     = round(quantile(cd420, 0.25), 2),
    Q3     = round(quantile(cd420, 0.75), 2),
    Mean   = round(mean(cd420), 2),
    SD     = round(sd(cd420), 2),
    .groups = "drop"
  ) |>
  rename(治療類型 = treat)

table1 <- table1_data |>
  gt() |>
  tab_header(
    title = "表1. 兩類治療追蹤 CD4 描述統計"
  ) |>
  tab_spanner(
    label   = "主要指標",
    columns = c(Median, Q1, Q3)
  ) |>
  tab_spanner(
    label   = "參考指標",
    columns = c(Mean, SD)
  ) |>
  tab_source_note(
    source_note = paste0(
       "註. 單位：cells/mm³。",
      "偏態資料以中位數（IQR）為主要報告指標。"
    )
  ) |>
  cols_align(align = "center", columns = -治療類型) |>
  cols_align(align = "left",   columns = 治療類型) |>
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
mw_result <- wilcox.test(cd420 ~ treat,
                          data    = hiv,
                          exact   = FALSE,
                          correct = TRUE)

# 效果量 r = Z / sqrt(N)
z_val <- qnorm(mw_result$p.value / 2)
r_val <- abs(z_val) / sqrt(nrow(hiv))

table2_data <- data.frame(
  比較     = "僅 ZDV vs 其他療法",
  W        = round(mw_result$statistic, 1),
  Z        = round(z_val, 3),
  p        = ifelse(mw_result$p.value < .001,
                    "< .001",
                    round(mw_result$p.value, 3)),
  r        = round(r_val, 3),
  效果量   = case_when(
    r_val >= .50 ~ "大",
    r_val >= .30 ~ "中",
    TRUE ~ "小"
  )
)

table2 <- table2_data |>
  gt() |>
  tab_header(
    title = "表2. Mann-Whitney U 檢定結果：兩類治療追蹤 CD4比較"
  ) |>
  tab_source_note(
    source_note = paste0(
      "註. W = Wilcoxon 統計量（即 Mann-Whitney U）；",
      "r = |Z| / √N；依教材由雙尾 p 值反推 Z，符號不表示差異方向。N = 2,139。"
    )
  ) |>
  cols_label(
    比較 = "比較", W = "W", Z = "Z",
    p = "p", r = "r", 效果量 = "效果量"
  ) |>
  cols_align(align = "center",
             columns = c(W, Z, p, r, 效果量)) |>
  cols_align(align = "left", columns = 比較) |>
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
figure2 <- data.frame(
  pre  = hiv$cd40,
  post = hiv$cd420
) |>
  pivot_longer(everything(),
               names_to  = "time",
               values_to = "score") |>
  mutate(time = factor(time,
                        levels = c("pre", "post"),
                        labels = c("基線", "第20 ± 5週"))) |>
  ggplot(aes(x = score, fill = time)) +
  geom_histogram(binwidth = 50, boundary = 0, position = "dodge", alpha = 0.8) +
  scale_fill_manual(
    values = c("基線" = "#85B7EB",
               "第20 ± 5週" = "#F5C4B3"),
    name = "時間點"
  ) +
  labs(
    title   = "圖2. 兩時點 CD4 分布",
    x       = "CD4（cells/mm³）",
    y       = "人數（n）",
    caption = "註. 各柱以相同 50 cells/mm³ 分箱。N = 2,139。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title   = element_text(face = "bold", size = 12),
    plot.caption = element_text(hjust = 0, size = 9,
                                color = "gray40")
  )

# 配對差值
pair_diff <- hiv$cd420 - hiv$cd40
pair_quantiles <- quantile(pair_diff, c(.05, .25, .50, .75, .95))
print(pair_quantiles)

# 表3
wx_result <- wilcox.test(hiv$cd420, hiv$cd40,
                          paired  = TRUE,
                          exact   = FALSE,
                          correct = TRUE)

z_wx  <- qnorm(wx_result$p.value / 2)
r_wx  <- abs(z_wx) / sqrt(nrow(hiv))

table3_data <- data.frame(
  比較     = "第20 ± 5週 vs 基線",
  V        = round(wx_result$statistic, 1),
  Z        = round(z_wx, 3),
  p        = ifelse(wx_result$p.value < .001,
                    "< .001",
                    round(wx_result$p.value, 3)),
  r        = round(r_wx, 3),
  效果量   = case_when(
    r_wx >= .50 ~ "大",
    r_wx >= .30 ~ "中",
    TRUE ~ "小"
  )
)

table3 <- table3_data |>
  gt() |>
  fmt_number(columns = V, decimals = 1, use_seps = FALSE) |>
  tab_header(
    title = "表3. Wilcoxon Signed-Rank 檢定結果：追蹤與基線 CD4 比較"
  ) |>
  tab_source_note(
    source_note = paste0(
      "註. V = Wilcoxon Signed-Rank 統計量；",
      "r = |Z| / √N；N 為完整配對數 2,139，沿用教材。Z 的符號不表示差異方向。"
    )
  ) |>
  cols_label(
    比較 = "比較", V = "V", Z = "Z",
    p = "p", r = "r", 效果量 = "效果量"
  ) |>
  cols_align(align = "center",
             columns = c(V, Z, p, r, 效果量)) |>
  cols_align(align = "left", columns = 比較) |>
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

# 圖3
hiv$delta_cd4 <- pair_diff

figure3 <- ggplot(hiv, aes(x = trt, y = delta_cd4,
                fill = trt)) +
  geom_boxplot(alpha = 0.6,
               outlier.shape = 21,
               outlier.fill  = "white") +
  geom_jitter(width = 0.15, alpha = 0.25, size = 1.2) +
  scale_fill_manual(
    values = c("ZDV" = "#F5C4B3", "ZDV+ddI" = "#9FE1CB",
               "ZDV+Zal" = "#85B7EB", "ddI" = "#C6B7E6")
  ) +
  labs(
    title   = "圖3. 各治療組別CD4 變化量分布",
    x       = "治療組別",
    y       = "CD4 變化量（cells/mm³）",
    caption = "註. 中線 = 中位數；盒子範圍 = IQR。N = 2,139。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title      = element_text(face = "bold", size = 12),
    legend.position = "none",
    plot.caption    = element_text(hjust = 0, size = 9,
                                   color = "gray40")
  )

# 表4
table4_data <- hiv |>
  group_by(trt) |>
  summarise(
    n         = n(),
    Median    = round(median(delta_cd4), 2),
    Q1        = round(quantile(delta_cd4, 0.25), 2),
    Q3        = round(quantile(delta_cd4, 0.75), 2),
    Mean      = round(mean(delta_cd4), 2),
    SD        = round(sd(delta_cd4), 2),
    .groups   = "drop"
  ) |>
  rename(治療組別 = trt)

table4 <- table4_data |>
  gt() |>
  tab_header(
    title = "表4. 各治療組別CD4 變化量描述統計"
  ) |>
  tab_spanner(
    label   = "主要指標",
    columns = c(Median, Q1, Q3)
  ) |>
  tab_spanner(
    label   = "參考指標",
    columns = c(Mean, SD)
  ) |>
  tab_source_note(
    source_note = "註. 差值為追蹤減基線，單位 cells/mm³。"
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

# 表5
kw_result <- kruskal.test(delta_cd4 ~ trt, data = hiv)

# 效果量 epsilon squared
n   <- nrow(hiv)
k   <- length(levels(hiv$trt))
eps2 <- (kw_result$statistic - k + 1) / (n - k)

table5_data <- data.frame(
  H        = round(kw_result$statistic, 3),
  df       = kw_result$parameter,
  p        = ifelse(kw_result$p.value < .001,
                    "< .001",
                    round(kw_result$p.value, 3)),
  epsilon2 = round(eps2, 3),
  效果量   = case_when(
    eps2 >= .14 ~ "大",
    eps2 >= .06 ~ "中",
    TRUE ~ "小"
  )
)

table5 <- table5_data |>
  gt() |>
  tab_header(
    title = "表5. Kruskal-Wallis 檢定結果：各治療組別CD4 變化量比較"
  ) |>
  tab_source_note(
    source_note = paste0(
      "註. H = Kruskal-Wallis 統計量（近似 χ²）；",
      "ε² = Epsilon-squared 效果量。N = 2,139。"
    )
  ) |>
  cols_label(
    H = "H", df = "df", p = "p",
    epsilon2 = "ε²", 效果量 = "效果量"
  ) |>
  cols_align(align = "center", columns = everything()) |>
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

# 表6
dunn_result <- hiv |>
  dunn_test(delta_cd4 ~ trt,
            p.adjust.method = "bonferroni")

table6_data <- dunn_result |>
  select(group1, group2, statistic, p.adj, p.adj.signif) |>
  mutate(
    statistic = round(statistic, 3),
    p.adj     = ifelse(p.adj < .001, "< .001",
                       round(p.adj, 3))
  )

table6 <- table6_data |>
  gt() |>
  tab_header(
    title = "表6. Dunn's Test 事後比較（Bonferroni 校正）"
  ) |>
  tab_source_note(
    source_note = paste0(
      "註. p.adj = Bonferroni 校正後 p 值；",
      "p.adj.signif：ns = 不顯著，* p < .05，",
      "** p < .01，*** p < .001。"
    )
  ) |>
  cols_label(
    group1       = "組別1",
    group2       = "組別2",
    statistic    = "Z 統計量",
    p.adj        = "p（校正後）",
    p.adj.signif = "顯著性"
  ) |>
  cols_align(align = "center",
             columns = c(statistic, p.adj, p.adj.signif)) |>
  cols_align(align = "left",
             columns = c(group1, group2)) |>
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

# 成果保存
dir.create("results/W08", recursive = TRUE, showWarnings = FALSE)

set.seed(175)
ggsave("results/W08/figure1.png", figure1,
       width = 7, height = 4.5, dpi = 300, bg = "white")
ggsave("results/W08/figure2.png", figure2,
       width = 7, height = 4.5, dpi = 300, bg = "white")
set.seed(175)
ggsave("results/W08/figure3.png", figure3,
       width = 7, height = 4.5, dpi = 300, bg = "white")
gtsave(table1, "table1.html", path = "results/W08")
write.csv(table1_data, "results/W08/table1.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table2, "table2.html", path = "results/W08")
write.csv(table2_data, "results/W08/table2.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table3, "table3.html", path = "results/W08")
write.csv(table3_data, "results/W08/table3.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table4, "table4.html", path = "results/W08")
write.csv(table4_data, "results/W08/table4.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table5, "table5.html", path = "results/W08")
write.csv(table5_data, "results/W08/table5.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table6, "table6.html", path = "results/W08")
write.csv(table6_data, "results/W08/table6.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

# 原始輸出
writeLines(enc2utf8(capture.output({
  cat(R.version.string, "\n", sep = "")
  cat("tidyverse ", as.character(packageVersion("tidyverse")), "\n", sep = "")
  cat("gt ", as.character(packageVersion("gt")), "\n", sep = "")
  cat("rstatix ", as.character(packageVersion("rstatix")), "\n", sep = "")
  cat("資料維度：", nrow(hiv), " × ", ncol(hiv), "\n", sep = "")
  cat("Factor：", sum(vapply(hiv, is.factor, logical(1))), "，數值型：",
      sum(vapply(hiv, is.numeric, logical(1))), "，缺失值：", sum(is.na(hiv)), "\n", sep = "")
  print(table1_data)
  print(mw_result)
  print(table2_data)
  print(pair_quantiles)
  cat("非零配對差值數：", sum(pair_diff != 0), "\n")
  print(wx_result)
  print(table3_data)
  print(table4_data)
  print(kw_result)
  print(table5_data)
  print(as.data.frame(dunn_result))
})), "results/W08/w08-output.txt", useBytes = TRUE)

stopifnot(all(file.copy(c("analysis/00_preprocessing.R", "analysis/w08.R"),
                        "results/W08", overwrite = TRUE)))
