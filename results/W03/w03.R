# 從專案根目錄執行 Rscript.exe --vanilla analysis/w03.R
# 範本：https://drjackchang.github.io/advstat/week03.html

if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
}

# 載入套件與資料
library(tidyverse)
library(gt)
library(ggplot2)

source("analysis/00_preprocessing.R", encoding = "UTF-8")

# 圖1
figure1 <- ggplot(hiv, aes(x = cd420)) +
  geom_histogram(bins = 20,
                 fill = "#85B7EB",
                 color = "white") +
  geom_vline(xintercept = mean(hiv$cd420),
             color = "#D85A30",
             linetype = "dashed",
             linewidth = 0.9) +
  geom_vline(xintercept = median(hiv$cd420),
             color = "#1D9E75",
             linetype = "dashed",
             linewidth = 0.9) +
  annotate("text",
           x     = mean(hiv$cd420) + 145,
           y     = 420,
           label = paste0("平均數 = ",
                          round(mean(hiv$cd420), 1)),
           color = "#D85A30", size = 3.5, family = "Microsoft JhengHei") +
  annotate("text",
           x     = median(hiv$cd420) - 145,
           y     = 385,
           label = paste0("中位數 = ",
                          round(median(hiv$cd420), 1)),
           color = "#1D9E75", size = 3.5, family = "Microsoft JhengHei") +
  labs(
    title   = "圖1. 第20 ± 5週 CD4 分布",
    x       = "第20 ± 5週 CD4（cells/mm³）",
    y       = "人數（人）",
    caption = "註. 橘線標示平均數，綠線標示中位數。N = 2,139。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title   = element_text(face = "bold", size = 12),
    plot.margin  = margin(5.5, 14, 5.5, 5.5),
    plot.caption = element_text(hjust = 0, size = 9,
                                color = "gray40")
  )

# 圖2
figure2 <- ggplot(hiv, aes(x = cd420, fill = trt)) +
  geom_density(alpha = 0.5) +
  scale_fill_manual(
    values = c("ZDV"     = "#F5C4B3",
               "ZDV+ddI" = "#9FE1CB",
               "ZDV+Zal" = "#85B7EB",
               "ddI"     = "#C6B7E6"),
    name = "治療組別"
  ) +
  labs(
    title   = "圖2. 各治療組第20 ± 5週 CD4 密度分布",
    x       = "第20 ± 5週 CD4（cells/mm³）",
    y       = "密度",
    caption = "註. 各色曲線顯示各組 CD4 數值分布的相對集中程度。N = 2,139。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title   = element_text(face = "bold", size = 12),
    plot.caption = element_text(hjust = 0, size = 9,
                                color = "gray40")
  )

# 圖3
figure3 <- ggplot(hiv, aes(x = trt, y = cd420,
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
    title   = "圖3. 各治療組第20 ± 5週 CD4 比較",
    x       = "治療組別",
    y       = "第20 ± 5週 CD4（cells/mm³）",
    caption = "註. 盒內中線是中位數，盒子涵蓋 Q1 至 Q3，散點代表個別受試者。N = 2,139。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title      = element_text(face = "bold", size = 12),
    legend.position = "none",
    plot.caption    = element_text(hjust = 0, size = 9,
                                   color = "gray40")
  )

# 圖4
figure4 <- hiv |>
  count(trt) |>
  mutate(pct = round(n / sum(n) * 100, 1)) |>
  ggplot(aes(x = trt, y = pct, fill = trt)) +
  geom_col(alpha = 0.8, width = 0.6) +
  geom_text(
    aes(label = paste0(pct, "%\n(n=", n, ")")),
    vjust = -0.4, size = 3.5
  ) +
  scale_fill_manual(
    values = c("ZDV"     = "#F5C4B3",
               "ZDV+ddI" = "#9FE1CB",
               "ZDV+Zal" = "#85B7EB",
               "ddI"     = "#C6B7E6")
  ) +
  scale_y_continuous(limits = c(0, 65)) +
  labs(
    title   = "圖4. 各治療組人數分布",
    x       = "治療組別",
    y       = "百分比（%）",
    caption = "註. 百分比以全體受試者為分母。N = 2,139。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title      = element_text(face = "bold", size = 12),
    legend.position = "none",
    plot.caption    = element_text(hjust = 0, size = 9,
                                   color = "gray40")
  )

# 圖5
figure5 <- ggplot(hiv, aes(x = cd40, y = cd420,
                            color = trt)) +
  geom_point(alpha = 0.5, size = 1.8) +
  geom_smooth(method = "lm", se = TRUE,
              color = "#333333", linewidth = 0.8,
              aes(group = 1)) +
  scale_color_manual(
    values = c("ZDV"     = "#D85A30",
               "ZDV+ddI" = "#1D9E75",
               "ZDV+Zal" = "#185FA5",
               "ddI"     = "#7C55A3"),
    name = "治療組別"
  ) +
  labs(
    title   = "圖5. 基線與第20 ± 5週 CD4 的關係",
    x       = "基線 CD4（cells/mm³）",
    y       = "第20 ± 5週 CD4（cells/mm³）",
    caption = "註. 深色線為全體線性趨勢，灰帶為平均趨勢的 95% 信賴區間。N = 2,139。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title   = element_text(face = "bold", size = 12),
    plot.caption = element_text(hjust = 0, size = 9,
                                color = "gray40")
  )

# 表1
table1_data <- hiv |>
  group_by(trt) |>
  summarise(
    n      = n(),
    Mean   = round(mean(cd420), 2),
    SD     = round(sd(cd420), 2),
    Median = round(median(cd420), 2),
    Q1     = round(quantile(cd420, 0.25), 2),
    Q3     = round(quantile(cd420, 0.75), 2),
    .groups = "drop"
  ) |>
  rename(治療組別 = trt)

table1 <- table1_data |>
  gt() |>
  tab_header(
    title = "表1. 各治療組第20 ± 5週 CD4 描述統計"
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

# 成果保存
dir.create("results/W03", recursive = TRUE, showWarnings = FALSE)

ggsave("results/W03/figure1.png", figure1,
       width = 7, height = 4.5, dpi = 300, bg = "white")
ggsave("results/W03/figure2.png", figure2,
       width = 7, height = 4.5, dpi = 300, bg = "white")
set.seed(175)
ggsave("results/W03/figure3.png", figure3,
       width = 7, height = 4.5, dpi = 300, bg = "white")
ggsave("results/W03/figure4.png", figure4,
       width = 7, height = 4.5, dpi = 300, bg = "white")
ggsave("results/W03/figure5.png", figure5,
       width = 7, height = 4.5, dpi = 300, bg = "white")

gtsave(table1, "table1.html", path = "results/W03")
write.csv(table1_data, "results/W03/table1.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

# 保存圖中的摘要與對應表格，不匯出受試者逐筆資料。
writeLines(enc2utf8(capture.output({
  cat(R.version.string, "\n", sep = "")
  cat("tidyverse ", as.character(packageVersion("tidyverse")), "\n", sep = "")
  cat("gt ", as.character(packageVersion("gt")), "\n", sep = "")
  cat("ggplot2 ", as.character(packageVersion("ggplot2")), "\n", sep = "")
  cat("\n資料維度：", nrow(hiv), " × ", ncol(hiv), "\n", sep = "")
  cat("Factor：", sum(vapply(hiv, is.factor, logical(1))), sep = "")
  cat("，數值型：", sum(vapply(hiv, is.numeric, logical(1))), sep = "")
  cat("，缺失值：", sum(is.na(hiv)), "\n", sep = "")
  print(lapply(hiv[vapply(hiv, is.factor, logical(1))], levels))
  cat("\n圖1. 第20 ± 5週 CD4 的標註數值\n")
  print(c(平均數 = mean(hiv$cd420), 中位數 = median(hiv$cd420)), digits = 12)
  cat("\n圖2和圖3. 各組中位數及四分位數\n")
  print(as.data.frame(table1_data[, c("治療組別", "Median", "Q1", "Q3")]))
  cat("\n圖4. 各組百分比及人數\n")
  hiv |>
    count(trt) |>
    mutate(pct = round(n / sum(n) * 100, 1)) |>
    print()
  cat("\n圖5. 全體趨勢線的兩端（由圖層讀取）\n")
  trend <- layer_data(figure5, 2)
  print(trend[c(1L, nrow(trend)), c("x", "y", "ymin", "ymax")])
  cat("\n表1. 各治療組描述統計\n")
  print(as.data.frame(table1_data))
})), "results/W03/w03-output.txt", useBytes = TRUE)

stopifnot(all(file.copy(
  c("analysis/00_preprocessing.R", "analysis/w03.R"), "results/W03", overwrite = TRUE
)))
