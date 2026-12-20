# 從專案根目錄執行 Rscript.exe --vanilla analysis/w02.R
# 範本：https://drjackchang.github.io/advstat/week02.html

if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
}

# 載入套件與資料
library(tidyverse)
library(gt)
library(psych)

source("analysis/00_preprocessing.R", encoding = "UTF-8")

# 表1
desc_raw <- describe(
  hiv |> select(age, wtkg, cd40, cd420)
)

table1_data <- data.frame(
  變項     = c("基線年齡（歲）", "基線體重（kg）",
               "基線 CD4（cells/mm³）", "第20 ± 5週 CD4（cells/mm³）"),
  n        = as.integer(desc_raw$n),
  Mean     = round(desc_raw$mean, 2),
  SD       = round(desc_raw$sd, 2),
  Median   = round(desc_raw$median, 2),
  Min      = round(desc_raw$min, 2),
  Max      = round(desc_raw$max, 2),
  Skewness = round(desc_raw$skew, 2)
)

table1 <- table1_data |>
  gt() |>
  tab_header(
    title = "表1. 主要連續變項描述統計"
  ) |>
  tab_spanner(
    label   = "集中趨勢",
    columns = c(Mean, Median)
  ) |>
  tab_spanner(
    label   = "離散程度",
    columns = c(SD, Min, Max)
  ) |>
  tab_source_note(
    source_note = "註. N = 2,139。偏態係數絕對值大於 1 時視為明顯偏態。"
  ) |>
  cols_label(
    變項     = "變項",
    n        = "n",
    Mean     = "Mean",
    SD       = "SD",
    Median   = "Median",
    Min      = "Min",
    Max      = "Max",
    Skewness = "Skewness"
  ) |>
  cols_align(align = "center", columns = -變項) |>
  cols_align(align = "left",   columns = 變項) |>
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
table2_data <- hiv |>
  group_by(trt) |>
  summarise(
    n      = n(),
    Mean   = round(mean(cd40), 2),
    SD     = round(sd(cd40), 2),
    Median = round(median(cd40), 2),
    Q1     = round(quantile(cd40, 0.25), 2),
    Q3     = round(quantile(cd40, 0.75), 2),
    .groups = "drop"
  ) |>
  rename(治療組別 = trt)

table2 <- table2_data |>
  gt() |>
  tab_header(
    title = "表2. 各治療組基線 CD4 描述統計"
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
    source_note = "註. 單位為 cells/mm³。Q1、Q3 分別是第25及第75百分位。"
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

# 表3
table3_data <- hiv |>
  count(strat) |>
  mutate(
    百分比     = round(n / sum(n) * 100, 1),
    累積百分比 = round(cumsum(百分比), 1)
  ) |>
  rename(先前治療經驗 = strat, 人數 = n)

table3 <- table3_data |>
  gt() |>
  tab_header(
    title = "表3. 先前治療經驗分布"
  ) |>
  tab_source_note(
    source_note = "註. N = 2,139。百分比以 % 表示，依先前治療時間由短至長累加。"
  ) |>
  cols_align(align = "center", columns = -先前治療經驗) |>
  cols_align(align = "left",   columns = 先前治療經驗) |>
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

# 圖1
figure1 <- ggplot(hiv, aes(x = cd40)) +
  geom_histogram(bins = 20,
                 fill = "#85B7EB",
                 color = "white") +
  geom_vline(xintercept = mean(hiv$cd40),
             color = "#D85A30",
             linetype = "dashed",
             linewidth = 0.9) +
  geom_vline(xintercept = median(hiv$cd40),
             color = "#1D9E75",
             linetype = "dashed",
             linewidth = 0.9) +
  annotate("text",
           x     = mean(hiv$cd40) + 120,
           y     = 465,
           label = paste0("平均數 = ",
                          round(mean(hiv$cd40), 1)),
           color = "#D85A30", size = 3.5, family = "Microsoft JhengHei") +
  annotate("text",
           x     = median(hiv$cd40) - 120,
           y     = 430,
           label = paste0("中位數 = ",
                          round(median(hiv$cd40), 1)),
           color = "#1D9E75", size = 3.5, family = "Microsoft JhengHei") +
  labs(
    title   = "圖1. 基線 CD4 分布",
    x       = "基線 CD4（cells/mm³）",
    y       = "人數（人）",
    caption = "註. 橘線標示平均數，綠線標示中位數。N = 2,139。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title   = element_text(face = "bold", size = 12),
    plot.caption = element_text(hjust = 0, size = 9,
                                color = "gray40")
  )

# 圖2
figure2 <- ggplot(hiv, aes(x = trt, y = cd40,
                            fill = trt)) +
  geom_boxplot(alpha = 0.6,
               outlier.shape = 21,
               outlier.fill  = "white",
               outlier.size  = 2) +
  geom_jitter(width = 0.15, alpha = 0.25, size = 1.2) +
  scale_fill_manual(
    values = c("ZDV"     = "#F5C4B3",
               "ZDV+ddI" = "#9FE1CB",
               "ZDV+Zal" = "#85B7EB",
               "ddI"     = "#C6B7E6")
  ) +
  labs(
    title   = "圖2. 各治療組基線 CD4 分布",
    x       = "治療組別",
    y       = "基線 CD4（cells/mm³）",
    caption = "註. 中線是中位數，盒子涵蓋 Q1 至 Q3，散點代表個別受試者。N = 2,139。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title      = element_text(face = "bold", size = 12),
    legend.position = "none",
    plot.caption    = element_text(hjust = 0, size = 9,
                                   color = "gray40")
  )

# 圖3
figure3 <- hiv |>
  count(strat) |>
  mutate(pct = round(n / sum(n) * 100, 1)) |>
  ggplot(aes(x = strat, y = pct, fill = strat)) +
  geom_col(alpha = 0.8, width = 0.6) +
  geom_text(
    aes(label = paste0(pct, "%\n(n=", n, ")")),
    vjust = -0.4, size = 3.5
  ) +
  scale_fill_manual(
    values = c("未曾治療"       = "#F5C4B3",
               "超過1週至52週"  = "#9FE1CB",
               "超過52週"       = "#85B7EB")
  ) +
  scale_y_continuous(limits = c(0, 65)) +
  labs(
    title   = "圖3. 先前治療經驗分布",
    x       = "先前治療經驗",
    y       = "百分比（%）",
    caption = "註. N = 2,139。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title      = element_text(face = "bold", size = 12),
    legend.position = "none",
    plot.caption    = element_text(hjust = 0, size = 9,
                                   color = "gray40")
  )

# 表4
n_stop          <- sum(hiv$offtrt == "是", na.rm = TRUE)
n_total         <- nrow(hiv)
stop_proportion <- n_stop / n_total

hiv_rr <- hiv |>
  mutate(prior = ifelse(str2 == "有治療史",
                        "有治療史", "無治療史"))

tbl_2x2    <- table(hiv_rr$prior, hiv_rr$offtrt)
rate_prior <- tbl_2x2["有治療史", "是"] /
              rowSums(tbl_2x2)["有治療史"]
rate_none  <- tbl_2x2["無治療史", "是"] /
              rowSums(tbl_2x2)["無治療史"]
RR         <- rate_prior / rate_none

table4_data <- data.frame(
  指標 = c("全體停止指定治療比例",
            "有治療史組停止指定治療比例",
            "無治療史組停止指定治療比例",
            "相對危險性（RR）"),
  數值 = c(
    paste0(round(stop_proportion * 100, 1),
           "% (", n_stop, "/", n_total, ")"),
    paste0(round(rate_prior * 100, 1), "%"),
    paste0(round(rate_none  * 100, 1), "%"),
    as.character(round(RR, 2))
  ),
  說明 = c(
    "第96 ± 5週前曾停止指定治療的受試者",
    "試驗前有抗反轉錄病毒治療史",
    "試驗前無抗反轉錄病毒治療史",
    "有治療史組相對於無治療史組的風險倍數"
  )
)

table4 <- table4_data |>
  gt() |>
  tab_header(
    title = "表4. 停止指定治療比例與相對危險性"
  ) |>
  tab_source_note(
    source_note = "註. RR 為未調整的相對危險性，以有治療史組比例除以無治療史組比例。"
  ) |>
  cols_align(align = "left", columns = everything()) |>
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
result_dir <- "results/W02"
dir.create(result_dir, recursive = TRUE, showWarnings = FALSE)

gtsave(table1, "table1.html", path = result_dir)
gtsave(table2, "table2.html", path = result_dir)
gtsave(table3, "table3.html", path = result_dir)
gtsave(table4, "table4.html", path = result_dir)
write.csv(table1_data, file.path(result_dir, "table1.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(table2_data, file.path(result_dir, "table2.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(table3_data, file.path(result_dir, "table3.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(
  data.frame(
    指標 = table4_data$指標,
    事件數 = c(n_stop, tbl_2x2["有治療史", "是"], tbl_2x2["無治療史", "是"], NA),
    人數 = c(n_total, rowSums(tbl_2x2)[c("有治療史", "無治療史")], NA),
    比值 = c(stop_proportion, rate_prior, rate_none, RR)
  ),
  file.path(result_dir, "table4.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8"
)

ggsave(file.path(result_dir, "figure1.png"), figure1, device = "png",
       width = 8, height = 4.7, dpi = 300, bg = "white")
set.seed(175)
ggsave(file.path(result_dir, "figure2.png"), figure2, device = "png",
       width = 8, height = 4.7, dpi = 300, bg = "white")
ggsave(file.path(result_dir, "figure3.png"), figure3, device = "png",
       width = 8, height = 4.7, dpi = 300, bg = "white")

writeLines(enc2utf8(capture.output({
  cat(R.version.string, "\n", sep = "")
  cat("tidyverse ", as.character(packageVersion("tidyverse")), "\n", sep = "")
  cat("gt ", as.character(packageVersion("gt")), "\n", sep = "")
  cat("psych ", as.character(packageVersion("psych")), "\n", sep = "")
  cat("\n資料維度：", nrow(hiv), " × ", ncol(hiv), "\n", sep = "")
  cat("Factor：", sum(vapply(hiv, is.factor, logical(1))), sep = "")
  cat("，數值型：", sum(vapply(hiv, is.numeric, logical(1))), sep = "")
  cat("，缺失值：", sum(is.na(hiv)), "\n", sep = "")
  print(lapply(hiv[vapply(hiv, is.factor, logical(1))], levels))
  cat("\npsych::describe() 原始輸出\n")
  print(desc_raw, digits = 8)
  cat("\n表1\n")
  print(table1_data)
  cat("\n表2\n")
  print(as.data.frame(table2_data))
  cat("\n表3\n")
  print(as.data.frame(table3_data))
  cat("\n表4\n")
  print(table4_data)
  cat("\n2×2 次數表與未四捨五入的比例\n")
  print(tbl_2x2)
  print(c(全體 = stop_proportion, 有治療史 = unname(rate_prior),
          無治療史 = unname(rate_none), RR = unname(RR)), digits = 12)
})), file.path(result_dir, "w02-output.txt"), useBytes = TRUE)

stopifnot(all(file.copy(
  c("analysis/00_preprocessing.R", "analysis/w02.R"), result_dir, overwrite = TRUE
)))
