# 從專案根目錄執行 Rscript.exe --vanilla analysis/w02.R

if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
}

# 套件與共用格式
library(tidyverse)
library(gt)
library(psych)

apa_table <- function(data, title, note) {
  data |>
    gt() |>
    tab_header(title = title) |>
    tab_source_note(source_note = note) |>
    cols_align(align = "center") |>
    cols_align(align = "left", columns = 1) |>
    tab_style(style = cell_text(weight = "bold"), locations = cells_column_labels()) |>
    tab_style(style = cell_text(weight = "bold"), locations = cells_column_spanners()) |>
    tab_options(
      table.border.top.style = "hidden",
      heading.border.bottom.style = "solid",
      column_labels.border.top.style = "solid",
      column_labels.border.bottom.style = "solid",
      table.border.bottom.style = "solid",
      table.font.size = px(13),
      heading.title.font.size = px(14),
      heading.align = "left"
    )
}

plot_theme <- theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    legend.position = "none",
    plot.caption = element_text(hjust = 0, size = 9, color = "gray40")
  )

# 匯入
source("analysis/00_preprocessing.R", encoding = "UTF-8")

# 表1
desc_raw <- describe(hiv |> select(age, wtkg, cd40, cd420))
table1_data <- data.frame(
  變項 = c("基線年齡（歲）", "基線體重（kg）",
           "基線 CD4（cells/mm³）", "第20 ± 5週 CD4（cells/mm³）"),
  n = as.integer(desc_raw$n),
  Mean = desc_raw$mean,
  SD = desc_raw$sd,
  Median = desc_raw$median,
  Q1 = vapply(hiv[rownames(desc_raw)], quantile, numeric(1), probs = 0.25),
  Q3 = vapply(hiv[rownames(desc_raw)], quantile, numeric(1), probs = 0.75),
  IQR = vapply(hiv[rownames(desc_raw)], IQR, numeric(1)),
  Min = desc_raw$min,
  Max = desc_raw$max,
  Skewness = desc_raw$skew,
  row.names = NULL
)
table1 <- table1_data |>
  apa_table(
    "表1. 主要連續變項描述統計",
    sprintf("註. N = %s。|Skewness| > 1 為明顯偏態的參考。IQR = Q3 − Q1。", nrow(hiv))
  ) |>
  tab_spanner(label = "集中趨勢", columns = c(Mean, Median)) |>
  tab_spanner(label = "離散程度", columns = c(SD, Min, Max)) |>
  tab_spanner(label = "四分位數與四分位距", columns = c(Q1, Q3, IQR)) |>
  fmt_number(columns = c(Mean, SD, Median, Q1, Q3, IQR, Min, Max, Skewness),
             decimals = 2)

# 表2
table2_data <- hiv |>
  group_by(trt) |>
  summarise(
    n = n(),
    Mean = mean(cd40),
    SD = sd(cd40),
    Median = median(cd40),
    Q1 = quantile(cd40, 0.25),
    Q3 = quantile(cd40, 0.75),
    .groups = "drop"
  ) |>
  rename(治療組別 = trt)
table2 <- table2_data |>
  apa_table(
    "表2. 各治療組的基線 CD4 描述統計",
    "註. 單位為 cells/mm³。Q1 和 Q3 分別為第25及第75百分位。"
  ) |>
  tab_spanner(label = "集中趨勢", columns = c(Mean, Median)) |>
  tab_spanner(label = "四分位數", columns = c(Q1, Q3)) |>
  fmt_number(columns = c(Mean, SD, Median, Q1, Q3), decimals = 2)

# 表3
table3_data <- hiv |>
  count(strat) |>
  mutate(
    百分比 = n / sum(n) * 100,
    累積百分比 = cumsum(n) / sum(n) * 100
  ) |>
  rename(先前治療經驗 = strat, 人數 = n)
table3 <- table3_data |>
  apa_table(
    "表3. 先前治療經驗分層分布",
    sprintf("註. N = %s。累積百分比依先前治療時間由短至長計算。", nrow(hiv))
  ) |>
  fmt_number(columns = c(百分比, 累積百分比), decimals = 1) |>
  cols_label(百分比 = "百分比（%）", 累積百分比 = "累積百分比（%）")

# 圖1
cd4_mean <- mean(hiv$cd40)
cd4_median <- median(hiv$cd40)
figure1 <- ggplot(hiv, aes(x = cd40)) +
  geom_histogram(bins = 20, fill = "#85B7EB", color = "white") +
  geom_vline(xintercept = cd4_mean, color = "#D85A30", linetype = "dashed",
             linewidth = 0.9) +
  geom_vline(xintercept = cd4_median, color = "#1D9E75", linetype = "dashed",
             linewidth = 0.9) +
  labs(
    title = "圖1. 基線 CD4 分布",
    x = "基線 CD4（cells/mm³）",
    y = "人數（人）",
    caption = sprintf("橘線為平均數（%.1f），綠線為中位數（%.1f）。N = %s。",
                      cd4_mean, cd4_median, nrow(hiv))
  ) +
  plot_theme

# 圖2
figure2 <- ggplot(hiv, aes(x = trt, y = cd40, fill = trt)) +
  geom_boxplot(alpha = 0.6, outlier.shape = 21, outlier.fill = "white",
               outlier.size = 2) +
  geom_jitter(position = position_jitter(width = 0.15, height = 0, seed = 175),
              alpha = 0.25, size = 1.2) +
  scale_fill_manual(values = c("ZDV" = "#F5C4B3", "ZDV+ddI" = "#9FE1CB",
                               "ZDV+Zal" = "#85B7EB", "ddI" = "#C6B7E6")) +
  labs(
    title = "圖2. 各治療組的基線 CD4 分布",
    x = "治療組別",
    y = "基線 CD4（cells/mm³）",
    caption = sprintf("盒內中線為中位數，盒子涵蓋 Q1 至 Q3，點代表個別受試者。N = %s。", nrow(hiv))
  ) +
  plot_theme

# 圖3
figure3 <- hiv |>
  count(strat) |>
  mutate(pct = n / sum(n) * 100) |>
  ggplot(aes(x = strat, y = pct, fill = strat)) +
  geom_col(alpha = 0.8, width = 0.6) +
  geom_text(aes(label = sprintf("%.1f%%\n(n = %s)", pct, n)),
            vjust = -0.4, size = 3.5, family = "Microsoft JhengHei") +
  scale_fill_manual(values = c("#F5C4B3", "#9FE1CB", "#85B7EB")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(
    title = "圖3. 先前治療經驗分層分布",
    x = "先前治療經驗",
    y = "百分比（%）",
    caption = sprintf("長條上方標示該層的百分比及人數。N = %s。", nrow(hiv))
  ) +
  plot_theme

# 表4
n_stop <- sum(hiv$offtrt == "是")
n_total <- nrow(hiv)
stop_proportion <- n_stop / n_total

tbl_2x2 <- table(治療史 = hiv$str2, 停止指定治療 = hiv$offtrt)
group_totals <- rowSums(tbl_2x2)
rate_prior <- tbl_2x2["有治療史", "是"] / group_totals["有治療史"]
rate_none <- tbl_2x2["無治療史", "是"] / group_totals["無治療史"]
RR <- rate_prior / rate_none

table4_data <- data.frame(
  指標 = c("全體停止指定治療比例", "有治療史組停止指定治療比例",
           "無治療史組停止指定治療比例", "相對危險性（RR）"),
  事件數 = c(n_stop, tbl_2x2["有治療史", "是"], tbl_2x2["無治療史", "是"], NA),
  人數 = c(n_total, group_totals["有治療史"], group_totals["無治療史"], NA),
  比值 = c(stop_proportion, rate_prior, rate_none, RR),
  row.names = NULL
)
table4 <- data.frame(
  指標 = table4_data$指標,
  數值 = c(
    sprintf("%.1f%%（%s/%s）", 100 * table4_data$比值[1:3],
            table4_data$事件數[1:3], table4_data$人數[1:3]),
    sprintf("%.2f", RR)
  ),
  說明 = c("試驗中記錄為第96 ± 5週前停止指定治療",
           "試驗前有抗反轉錄病毒治療史",
           "試驗前無抗反轉錄病毒治療史",
           "有治療史組比例 ÷ 無治療史組比例")
) |>
  apa_table(
    "表4. 停止指定治療的事件比例與相對危險性",
    "註. RR 為未調整的相對危險性。百分比分母是全體或該組受試者人數。"
  ) |>
  cols_align(align = "left")

# 成果保存
result_dir <- "results/W02"
dir.create(result_dir, recursive = TRUE, showWarnings = FALSE)
for (i in 1:4) {
  filename <- paste0("table", i)
  gtsave(get(filename), paste0(filename, ".html"), path = result_dir)
  write.csv(get(paste0(filename, "_data")),
            file.path(result_dir, paste0(filename, ".csv")),
            row.names = FALSE, na = "", fileEncoding = "UTF-8")
}
for (i in 1:3) {
  filename <- paste0("figure", i)
  ggsave(file.path(result_dir, paste0(filename, ".png")),
         plot = get(filename), device = ragg::agg_png,
         width = 8, height = 4.7, dpi = 300, bg = "white")
}

writeLines(enc2utf8(capture.output({
  cat(R.version.string, "\n")
  for (package in c("tidyverse", "gt", "psych", "ragg")) {
    cat(package, as.character(packageVersion(package)), "\n")
  }
  cat("\n資料維度：", dim(hiv), "\n")
  cat("Factor：", sum(vapply(hiv, is.factor, logical(1))),
      "數值型：", sum(vapply(hiv, is.numeric, logical(1))),
      "缺失值：", sum(is.na(hiv)), "\n")
  print(lapply(hiv[vapply(hiv, is.factor, logical(1))], levels))
  cat("\npsych::describe() 原始輸出\n")
  print(desc_raw, digits = 8)
  cat("\n表1\n")
  print(table1_data, digits = 12)
  cat("\n表2\n")
  print(as.data.frame(table2_data), digits = 12)
  cat("\n表3\n")
  print(as.data.frame(table3_data), digits = 12)
  cat("\n表4 及 2×2 次數表\n")
  print(tbl_2x2)
  print(table4_data, digits = 12)
})), file.path(result_dir, "w02-output.txt"), useBytes = TRUE)

stopifnot(all(file.copy(
  c("analysis/00_preprocessing.R", "analysis/w02.R"), result_dir, overwrite = TRUE
)))
