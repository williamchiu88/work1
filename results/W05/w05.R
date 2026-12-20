# 從專案根目錄執行 Rscript.exe --vanilla analysis/w05.R
# 範本：https://drjackchang.github.io/advstat/week05.html

if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
}

# 載入套件
library(tidyverse)
library(gt)
library(corrplot)

# 前處理
source("analysis/00_preprocessing.R", encoding = "UTF-8")

# 圖1
figure1 <- ggplot(hiv, aes(x = cd40, y = cd420)) +
  geom_point(alpha = 0.5, color = "#85B7EB", size = 2) +
  geom_smooth(method = "lm", se = TRUE,
              color = "#D85A30", linewidth = 0.9) +
  labs(
    title   = "圖1. 基線 CD4與第20 ± 5週 CD4的散點圖",
    x       = "基線 CD4（cells/mm³）",
    y       = "第20 ± 5週 CD4（cells/mm³）",
    caption = "註. 紅線 = 線性趨勢線（含 95% CI）。N = 2,139。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title   = element_text(face = "bold", size = 12),
    plot.caption = element_text(hjust = 0, size = 9,
                                color = "gray40")
  )

# 表1
sw_baseline <- shapiro.test(hiv$cd40)
sw_followup    <- shapiro.test(hiv$cd420)

table1_data <- data.frame(
  變項   = c("基線 CD4（cd40）",
              "第20 ± 5週 CD4（cd420）"),
  W      = c(round(sw_baseline$statistic, 3),
              round(sw_followup$statistic, 3)),
  p      = c(ifelse(sw_baseline$p.value < .001, "< .001", round(sw_baseline$p.value, 3)),
              ifelse(sw_followup$p.value < .001, "< .001", round(sw_followup$p.value, 3))),
  結論   = c(ifelse(sw_baseline$p.value > .05,
                    "不拒絕常態假設", "拒絕常態假設"),
              ifelse(sw_followup$p.value > .05,
                    "不拒絕常態假設", "拒絕常態假設"))
)

table1 <- table1_data |>
  gt() |>
  tab_header(
    title = "表1. Shapiro-Wilk 常態性檢定結果"
  ) |>
  tab_source_note(
    source_note = "註. p > .05 表示不拒絕常態假設。N = 2,139。"
  ) |>
  cols_label(
    變項 = "變項", W = "W", p = "p", 結論 = "結論"
  ) |>
  cols_align(align = "center", columns = c(W, p)) |>
  cols_align(align = "left",   columns = c(變項, 結論)) |>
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

# Pearson 適用性
pearson_ok <- sw_baseline$p.value > .05 && sw_followup$p.value > .05
if (pearson_ok) {
  print(cor.test(hiv$cd40, hiv$cd420, method = "pearson"))
} else {
  message("常態性條件不符，略過 Pearson 相關檢定。")
}

# 表3
sr <- cor.test(hiv$cd40, hiv$cd420,
               method = "spearman", exact = FALSE)

table3_data <- data.frame(
  變項組合 = "基線 CD4 × 第20 ± 5週 CD4",
  方法     = "Spearman",
  rho      = round(sr$estimate, 3),
  S        = round(sr$statistic, 1),
  p        = ifelse(sr$p.value < .001,
                    "< .001",
                    round(sr$p.value, 3)),
  效果量   = case_when(
    abs(sr$estimate) >= .50 ~ "大",
    abs(sr$estimate) >= .30 ~ "中",
    TRUE ~ "小"
  )
)

table3 <- table3_data |>
  gt() |>
  fmt_number(columns = S, decimals = 1, use_seps = FALSE) |>
  tab_header(
    title = "表3. 基線 CD4與第20 ± 5週 CD4的 Spearman 相關分析"
  ) |>
  tab_source_note(
    source_note = "註. N = 2,139。Spearman ρ 適用於非常態或次序資料。"
  ) |>
  cols_label(
    變項組合 = "變項組合", 方法 = "方法",
    rho = "ρ", S = "S", p = "p", 效果量 = "效果量"
  ) |>
  cols_align(align = "center",
             columns = c(方法, rho, S, p, 效果量)) |>
  cols_align(align = "left", columns = 變項組合) |>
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
cor_vars <- hiv |>
  select(cd40, cd420, cd80, cd820, age, wtkg)

cor_mat <- cor(cor_vars,
               method = "spearman",
               use    = "complete.obs")

cor_df <- as.data.frame(round(cor_mat, 2))
cor_df <- tibble::rownames_to_column(cor_df, "變項")
cor_df$變項 <- c("1. 基線 CD4", "2. 追蹤 CD4", "3. 基線 CD8",
                 "4. 追蹤 CD8", "5. 年齡", "6. 體重")
names(cor_df) <- c("變項","1","2","3","4","5","6")

table4 <- cor_df |>
  gt() |>
  tab_header(
    title = "表4. 主要研究變項相關矩陣"
  ) |>
  tab_source_note(
    source_note = paste0(
      "註. N = 2,139。表中數值為 Spearman 等級相關係數 ρ。",
      "|ρ| ≥ .50 為大效果；|ρ| ≥ .30 為中效果；",
      "|ρ| ≥ .10 為小效果（Cohen, 1988）。"
    )
  ) |>
  cols_align(align = "center", columns = -變項) |>
  cols_align(align = "left",   columns = 變項) |>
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
dir.create("results/W05", recursive = TRUE, showWarnings = FALSE)
png("results/W05/figure2.png", width = 7, height = 4.5, units = "in",
    res = 300, type = "cairo", family = "Microsoft JhengHei")
rownames(cor_mat) <- c("基線 CD4", "追蹤 CD4", "基線 CD8",
                       "追蹤 CD8", "年齡", "體重")
colnames(cor_mat) <- rownames(cor_mat)

corrplot(cor_mat,
         method      = "color",
         type        = "upper",
         order       = "hclust",
         addCoef.col = "black",
         tl.col      = "black",
         tl.cex      = 0.85,
         tl.srt      = 45,
         number.cex  = 0.75,
         col         = colorRampPalette(
           c("#D85A30","white","#185FA5"))(200),
         mar         = c(0.5, 0, 3.5, 0))
title("圖2. 主要變項相關矩陣熱圖",
      cex.main = 1.0, font.main = 2)
invisible(dev.off())

# 成果保存
ggsave("results/W05/figure1.png", figure1,
       width = 7, height = 4.5, dpi = 300, bg = "white")
gtsave(table1, "table1.html", path = "results/W05")
write.csv(table1_data, "results/W05/table1.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table3, "table3.html", path = "results/W05")
write.csv(table3_data, "results/W05/table3.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table4, "table4.html", path = "results/W05")
write.csv(cor_df, "results/W05/table4.csv",
          row.names = FALSE, fileEncoding = "UTF-8")


# 原始輸出
writeLines(enc2utf8(capture.output({
  cat(R.version.string, "\n", sep = "")
  cat("tidyverse ", as.character(packageVersion("tidyverse")), "\n", sep = "")
  cat("gt ", as.character(packageVersion("gt")), "\n", sep = "")
  cat("corrplot ", as.character(packageVersion("corrplot")), "\n", sep = "")
  cat("資料維度：", nrow(hiv), " × ", ncol(hiv), "\n", sep = "")
  cat("Factor：", sum(vapply(hiv, is.factor, logical(1))), "，數值型：",
      sum(vapply(hiv, is.numeric, logical(1))), "，缺失值：", sum(is.na(hiv)), "\n", sep = "")
  print(sw_baseline)
  print(sw_followup)
  cat("Pearson 常態性條件通過：", pearson_ok, "\n")
  print(sr)
  print(cor_mat, digits = 10)
  print(table3_data)
})), "results/W05/w05-output.txt", useBytes = TRUE)

stopifnot(all(file.copy(c("analysis/00_preprocessing.R", "analysis/w05.R"),
                        "results/W05", overwrite = TRUE)))
