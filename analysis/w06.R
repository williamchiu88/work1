# 從專案根目錄執行 Rscript.exe --vanilla analysis/w06.R
# 範本：https://drjackchang.github.io/advstat/week06.html

if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
}

# 載入套件
library(tidyverse)
library(gt)
library(effectsize)

# 前處理
source("analysis/00_preprocessing.R", encoding = "UTF-8")

# 圖1
figure1 <- ggplot(hiv, aes(x = treat, y = cd420,
                fill = treat)) +
  geom_boxplot(alpha = 0.6,
               outlier.shape = 21,
               outlier.fill  = "white",
               outlier.size  = 2) +
  geom_jitter(width = 0.15, alpha = 0.3, size = 1.5) +
  scale_fill_manual(
    values = c("僅ZDV" = "#85B7EB", "其他療法" = "#F5C4B3")
  ) +
  labs(
    title   = "圖1. 兩類治療第20 ± 5週 CD4比較",
    x       = "治療類型",
    y       = "第20 ± 5週 CD4（cells/mm³）",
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
    Mean   = round(mean(cd420), 2),
    SD     = round(sd(cd420), 2),
    Median = round(median(cd420), 2),
    Q1     = round(quantile(cd420, 0.25), 2),
    Q3     = round(quantile(cd420, 0.75), 2),
    .groups = "drop"
  ) |>
  rename(治療類型 = treat)

table1 <- table1_data |>
  gt() |>
  tab_header(
    title = "表1. 兩類治療第20 ± 5週 CD4描述統計"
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
sw_zdv <- shapiro.test(hiv$cd420[hiv$treat == "僅ZDV"])
sw_other <- shapiro.test(hiv$cd420[hiv$treat == "其他療法"])

table2_data <- data.frame(
  組別 = c("僅 ZDV", "其他療法"),
  W    = c(round(sw_zdv$statistic, 3),
            round(sw_other$statistic, 3)),
  p    = c(ifelse(sw_zdv$p.value < .001, "< .001", round(sw_zdv$p.value, 3)),
            ifelse(sw_other$p.value < .001, "< .001", round(sw_other$p.value, 3))),
  結論 = c(ifelse(sw_zdv$p.value > .05,
                  "不拒絕常態", "拒絕常態"),
            ifelse(sw_other$p.value > .05,
                  "不拒絕常態", "拒絕常態"))
)

table2 <- table2_data |>
  gt() |>
  tab_header(
    title = "表2. Shapiro-Wilk 常態性檢定"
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
t_ind <- t.test(cd420 ~ treat,
                data      = hiv,
                var.equal = FALSE)

d_ind <- cohens_d(cd420 ~ treat, data = hiv)

table3_data <- data.frame(
  比較組別  = "僅 ZDV − 其他療法",
  t         = round(t_ind$statistic, 3),
  df        = round(t_ind$parameter, 1),
  p         = ifelse(t_ind$p.value < .001,
                     "< .001",
                     round(t_ind$p.value, 3)),
  CI        = paste0("[",
                round(t_ind$conf.int[1], 2), ", ",
                round(t_ind$conf.int[2], 2), "]"),
  d         = round(abs(d_ind$Cohens_d), 3),
  效果量    = case_when(
    abs(d_ind$Cohens_d) >= .80 ~ "大",
    abs(d_ind$Cohens_d) >= .50 ~ "中",
    abs(d_ind$Cohens_d) >= .20 ~ "小",
    TRUE ~ "低於小效果門檻"
  )
)

table3 <- table3_data |>
  gt() |>
  tab_header(
    title = "表3. 獨立樣本 t 檢定結果：兩類治療的追蹤 CD4 比較"
  ) |>
  tab_source_note(
    source_note = paste0(
      "註. 採用 Welch t 檢定（var.equal = FALSE）。",
      "CI = 平均數差值的 95% 信賴區間。",
      "d = Cohen's d 效果量。"
    )
  ) |>
  cols_label(
    比較組別 = "比較組別", t = "t", df = "df",
    p = "p", CI = "95% CI", d = "d", 效果量 = "效果量"
  ) |>
  cols_align(align = "center",
             columns = c(t, df, p, CI, d, 效果量)) |>
  cols_align(align = "left", columns = 比較組別) |>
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
hiv_long <- hiv |>
  mutate(id = row_number()) |>
  select(id, cd40, cd420) |>
  pivot_longer(c(cd40, cd420),
               names_to  = "time",
               values_to = "score") |>
  mutate(time = factor(time,
                        levels = c("cd40", "cd420"),
                        labels = c("基線", "第20 ± 5週")))

figure2 <- ggplot(hiv_long, aes(x = time, y = score, group = id)) +
  geom_line(alpha = 0.2, color = "steelblue") +
  geom_point(alpha = 0.3, size = 1.2) +
  stat_summary(aes(group = 1),
               fun = mean,
               geom = "line",
               color = "#D85A30",
               linewidth = 1.3) +
  stat_summary(aes(group = 1),
               fun = mean,
               geom = "point",
               color = "#D85A30",
               size  = 4) +
  labs(
    title   = "圖2. 同一受試者的基線與第20 ± 5週 CD4",
    x       = "測量時間點",
    y       = "CD4（cells/mm³）",
    caption = "註. 藍線連接個別受試者的兩次測量，橘線連接兩次平均。N = 2,139。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title   = element_text(face = "bold", size = 12),
    plot.caption = element_text(hjust = 0, size = 9,
                                color = "gray40")
  )

# 表4
table4_data <- data.frame(
  時間點 = c("基線", "第20 ± 5週", "差值（後－前）"),
  n      = c(nrow(hiv), nrow(hiv), nrow(hiv)),
  Mean   = c(round(mean(hiv$cd40), 2),
              round(mean(hiv$cd420), 2),
              round(mean(hiv$cd420 - hiv$cd40), 2)),
  SD     = c(round(sd(hiv$cd40), 2),
              round(sd(hiv$cd420), 2),
              round(sd(hiv$cd420 - hiv$cd40), 2)),
  Min    = c(round(min(hiv$cd40), 2),
              round(min(hiv$cd420), 2),
              round(min(hiv$cd420 - hiv$cd40), 2)),
  Max    = c(round(max(hiv$cd40), 2),
              round(max(hiv$cd420), 2),
              round(max(hiv$cd420 - hiv$cd40), 2))
)

table4 <- table4_data |>
  gt() |>
  tab_header(
    title = "表4. 基線與第20 ± 5週 CD4 描述統計"
  ) |>
  tab_source_note(
    source_note = "註. 單位：cells/mm³。差值 = 第20 ± 5週 CD4 − 基線 CD4。"
  ) |>
  cols_align(align = "center", columns = -時間點) |>
  cols_align(align = "left",   columns = 時間點) |>
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) |>
  tab_style(
    style     = cell_fill(color = "#F0F5FA"),
    locations = cells_body(rows = 3)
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

# 成對差值常態性
stopifnot(all(complete.cases(hiv$cd40, hiv$cd420)))
sw_diff <- shapiro.test(hiv$cd420 - hiv$cd40)
print(sw_diff)

# 表5
t_pair <- t.test(hiv$cd420, hiv$cd40,
                 paired = TRUE)

d_pair <- cohens_d(hiv$cd420, hiv$cd40,
                   paired = TRUE)

table5_data <- data.frame(
  比較    = "第20 ± 5週 vs 基線",
  t       = round(t_pair$statistic, 3),
  df      = t_pair$parameter,
  p       = ifelse(t_pair$p.value < .001,
                   "< .001",
                   round(t_pair$p.value, 3)),
  差值均值 = round(t_pair$estimate, 2),
  CI      = paste0("[",
              round(t_pair$conf.int[1], 2), ", ",
              round(t_pair$conf.int[2], 2), "]"),
  d       = round(abs(d_pair$Cohens_d), 3),
  效果量  = case_when(
    abs(d_pair$Cohens_d) >= .80 ~ "大",
    abs(d_pair$Cohens_d) >= .50 ~ "中",
    abs(d_pair$Cohens_d) >= .20 ~ "小",
    TRUE ~ "低於小效果門檻"
  )
)

table5 <- table5_data |>
  gt() |>
  tab_header(
    title = "表5. 成對 t 檢定結果：第20 ± 5週與基線 CD4 比較"
  ) |>
  tab_source_note(
    source_note = paste0(
      "註. N = 2,139。差值均值 = 第20 ± 5週 − 基線平均差。",
      "CI = 差值的 95% 信賴區間。d = Cohen's d 效果量。"
    )
  ) |>
  cols_label(
    比較    = "比較",
    t       = "t",
    df      = "df",
    p       = "p",
    差值均值 = "差值均值",
    CI      = "95% CI",
    d       = "d",
    效果量  = "效果量"
  ) |>
  cols_align(align = "center",
             columns = c(t, df, p, 差值均值, CI, d, 效果量)) |>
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

# 成果保存
dir.create("results/W06", recursive = TRUE, showWarnings = FALSE)

set.seed(175)
ggsave("results/W06/figure1.png", figure1,
       width = 7, height = 4.5, dpi = 300, bg = "white")
gtsave(table1, "table1.html", path = "results/W06")
write.csv(table1_data, "results/W06/table1.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table2, "table2.html", path = "results/W06")
write.csv(table2_data, "results/W06/table2.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table3, "table3.html", path = "results/W06")
write.csv(table3_data, "results/W06/table3.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
ggsave("results/W06/figure2.png", figure2,
       width = 7, height = 4.5, dpi = 300, bg = "white")
gtsave(table4, "table4.html", path = "results/W06")
write.csv(table4_data, "results/W06/table4.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table5, "table5.html", path = "results/W06")
write.csv(table5_data, "results/W06/table5.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

# 原始輸出
writeLines(enc2utf8(capture.output({
  cat(R.version.string, "\n", sep = "")
  cat("tidyverse ", as.character(packageVersion("tidyverse")), "\n", sep = "")
  cat("gt ", as.character(packageVersion("gt")), "\n", sep = "")
  cat("effectsize ", as.character(packageVersion("effectsize")), "\n", sep = "")
  cat("資料維度：", nrow(hiv), " × ", ncol(hiv), "\n", sep = "")
  cat("Factor：", sum(vapply(hiv, is.factor, logical(1))), "，數值型：",
      sum(vapply(hiv, is.numeric, logical(1))), "，缺失值：", sum(is.na(hiv)), "\n", sep = "")
  cat("\n獨立樣本描述統計\n")
  print(as.data.frame(table1_data))
  print(sw_zdv)
  print(sw_other)
  print(t_ind)
  print(d_ind)
  cat("\n配對描述統計\n")
  print(table4_data)
  print(sw_diff)
  print(t_pair)
  print(d_pair)
})), "results/W06/w06-output.txt", useBytes = TRUE)

stopifnot(all(file.copy(c("analysis/00_preprocessing.R", "analysis/w06.R"),
                        "results/W06", overwrite = TRUE)))
