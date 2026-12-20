# 從專案根目錄執行 Rscript.exe --vanilla analysis/w10.R
# 範本：https://drjackchang.github.io/advstat/week10.html

if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
}

# 載入套件
library(tidyverse)
library(gt)
library(pROC)
library(ResourceSelection)

# 前處理
source("analysis/00_preprocessing.R", encoding = "UTF-8")

# 圖1
hiv$event01 <- as.integer(hiv$label == "發生研究終點事件")
stopifnot(!anyNA(hiv$event01), setequal(hiv$event01, c(0L, 1L)))

figure1 <- hiv |>
  group_by(treat) |>
  summarise(
    event_pct = mean(event01) * 100,
    n = n(),
    .groups = "drop"
  ) |>
  ggplot(aes(x = treat, y = event_pct, fill = treat)) +
  geom_col(alpha = 0.8, width = 0.6) +
  geom_text(aes(label = paste0(round(event_pct, 1), "%")),
            vjust = -0.5, size = 3.5) +
  scale_fill_manual(
    values = c("僅ZDV" = "#F5C4B3", "其他療法" = "#85B7EB")
  ) +
  scale_y_continuous(limits = c(0, 40)) +
  labs(
    title   = "圖1. 兩類治療的複合研究終點觀察比例",
    x       = "治療類型",
    y       = "複合研究終點觀察比例（%）",
    caption = "註. 分母為該治療類型的受試者。N = 2,139。"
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
  count(event01) |>
  mutate(
    狀態    = c("未觀察到事件", "發生研究終點事件"),
    百分比  = round(n / sum(n) * 100, 1)
  ) |>
  select(狀態, n, 百分比)

table1 <- table1_data |>
  gt() |>
  tab_header(
    title = "表1. 複合研究終點發生分布"
  ) |>
  tab_source_note(
    source_note = "註. N = 2,139。event01 = 1 表示觀察到 ACTG 175 複合研究終點。"
  ) |>
  cols_align(align = "center", columns = c(n, 百分比)) |>
  cols_align(align = "left",   columns = 狀態) |>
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

# 模型
logit_model <- glm(event01 ~ cd40 + age + wtkg + treat,
                   data = hiv, family = binomial(link = "logit"))
logit_sum <- summary(logit_model)
stopifnot(logit_model$converged, all(is.finite(coef(logit_model))))

# 表2
coef_df  <- as.data.frame(logit_sum$coefficients)
coef_df  <- tibble::rownames_to_column(coef_df, "變項")
ci_vals  <- confint(logit_model)

var_labels <- c("截距", "基線 CD4", "基線年齡",
                "基線體重", "其他療法（相對僅 ZDV）")

table2_data <- data.frame(
  變項   = var_labels,
  B      = round(coef_df$Estimate, 3),
  SE     = signif(coef_df$`Std. Error`, 3),
  OR     = round(exp(coef_df$Estimate), 3),
  CI_L   = round(exp(ci_vals[, 1]), 3),
  CI_U   = round(exp(ci_vals[, 2]), 3),
  p      = ifelse(coef_df$`Pr(>|z|)` < .001,
                  "< .001",
                  round(coef_df$`Pr(>|z|)`, 3))
) |>
  mutate(
    `95% CI` = paste0("[", CI_L, ", ", CI_U, "]")
  ) |>
  select(變項, B, SE, OR, `95% CI`, p)

table2 <- table2_data |>
  gt() |>
  tab_header(
    title = "表2. 羅吉斯回歸結果：複合研究終點預測因子"
  ) |>
  tab_source_note(
    source_note = paste0(
      "註. B = 非標準化 logit 係數；SE = 標準誤；",
      "OR = 勝算比（= e^B）；CI = OR 的 95% 信賴區間。",
      "N = 2,139。CI 為剖面概似區間，p 為 Wald 檢定。"
    )
  ) |>
  cols_align(align = "center",
             columns = c(B, SE, OR, `95% CI`, p)) |>
  cols_align(align = "left", columns = 變項) |>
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
# Nagelkerke R²
null_model  <- glm(event01 ~ 1,
                   data   = hiv,
                   family = binomial)
nagel_r2    <- 1 - exp((logit_model$deviance -
                         null_model$deviance) / nrow(hiv))
nagel_r2_max <- 1 - exp(-null_model$deviance / nrow(hiv))
nagel_r2_n  <- nagel_r2 / nagel_r2_max

# Hosmer-Lemeshow
hl_test <- hoslem.test(hiv$event01,
                        fitted(logit_model), g = 10)

table3_data <- data.frame(
  指標  = c("AIC", "Nagelkerke R²",
            "Hosmer-Lemeshow χ²", "Hosmer-Lemeshow p"),
  數值  = c(round(AIC(logit_model), 2),
             round(nagel_r2_n, 3),
             round(hl_test$statistic, 3),
             round(hl_test$p.value, 3)),
  說明  = c("越小越好，用於模型比較",
             "類 R²，模型解釋力（0–1）",
             "適配度檢定統計量",
             "p > .05 表示未拒絕校準的虛無假設")
)

table3 <- table3_data |>
  gt() |>
  tab_header(
    title = "表3. 羅吉斯回歸模型適配度指標"
  ) |>
  tab_source_note(
    source_note = "註. N = 2,139。"
  ) |>
  cols_align(align = "center", columns = 數值) |>
  cols_align(align = "left",   columns = c(指標, 說明)) |>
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
roc_obj <- roc(hiv$event01,
               fitted(logit_model),
               levels = c(0, 1), direction = "<", quiet = TRUE)

auc_val <- auc(roc_obj)

figure2 <- ggroc(roc_obj, legacy.axes = TRUE, color = "#185FA5", linewidth = 1) +
  geom_abline(slope = 1, intercept = 0,
              linetype = "dashed",
              color = "gray60") +
  annotate("text", x = 0.35, y = 0.15,
           label = paste0("AUC = ",
                          round(auc_val, 3)),
           size = 4.5, color = "#185FA5",
           fontface = "bold") +
  labs(
    title   = "圖2. ROC 曲線：複合研究終點模型",
    x       = "1 − 特異度（False Positive Rate）",
    y       = "敏感度（True Positive Rate）",
    caption = "註. 虛線 = 隨機猜測基準線（AUC = 0.50）。本樣本內評估，N = 2,139。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title   = element_text(face = "bold", size = 12),
    plot.caption = element_text(hjust = 0, size = 9,
                                color = "gray40")
  )

# 表4
ci_auc <- ci.auc(roc_obj)

table4_data <- data.frame(
  指標  = c("AUC", "95% CI 下界", "95% CI 上界", "判別能力"),
  數值  = c(round(auc_val, 3),
             round(ci_auc[1], 3),
             round(ci_auc[3], 3),
             case_when(
               auc_val >= .90 ~ "優秀",
               auc_val >= .80 ~ "良好",
               auc_val >= .70 ~ "尚可",
               TRUE           ~ "不佳"
             ))
)

table4 <- table4_data |>
  gt() |>
  tab_header(
    title = "表4. ROC 曲線分析摘要"
  ) |>
  tab_source_note(
    source_note = paste0(
      "註. AUC = Area Under Curve；",
      "CI = 95% 信賴區間（DeLong method）。",
      "AUC ≥ .80 為良好判別能力。N = 2,139。"
    )
  ) |>
  cols_align(align = "center", columns = 數值) |>
  cols_align(align = "left",   columns = 指標) |>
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
dir.create("results/W10", recursive = TRUE, showWarnings = FALSE)

ggsave("results/W10/figure1.png", figure1,
       width = 7, height = 4.5, dpi = 300, bg = "white")
ggsave("results/W10/figure2.png", figure2,
       width = 7, height = 4.5, dpi = 300, bg = "white")
gtsave(table1, "table1.html", path = "results/W10")
write.csv(table1_data, "results/W10/table1.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table2, "table2.html", path = "results/W10")
write.csv(table2_data, "results/W10/table2.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table3, "table3.html", path = "results/W10")
write.csv(table3_data, "results/W10/table3.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table4, "table4.html", path = "results/W10")
write.csv(table4_data, "results/W10/table4.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

# 原始輸出
writeLines(enc2utf8(capture.output({
  cat(R.version.string, "\n", sep = "")
  cat("tidyverse ", as.character(packageVersion("tidyverse")), "\n", sep = "")
  cat("gt ", as.character(packageVersion("gt")), "\n", sep = "")
  cat("pROC ", as.character(packageVersion("pROC")), "\n", sep = "")
  cat("ResourceSelection ", as.character(packageVersion("ResourceSelection")), "\n", sep = "")
  cat("原始資料維度：", nrow(hiv), " × ", ncol(hiv) - 1L, "\n", sep = "")
  cat("Factor：", sum(vapply(hiv, is.factor, logical(1))), "，數值型：",
      sum(vapply(hiv, is.numeric, logical(1))), "，缺失值：", sum(is.na(hiv)), "\n", sep = "")
  print(table(hiv$treat,hiv$event01))
  print(logit_sum)
  print(ci_vals)
  print(hl_test)
  print(table3_data)
  print(roc_obj)
  print(ci_auc)
  cat("預測機率範圍：\n")
  print(range(fitted(logit_model)))
})), "results/W10/w10-output.txt", useBytes = TRUE)

stopifnot(all(file.copy(c("analysis/00_preprocessing.R", "analysis/w10.R"),
                        "results/W10", overwrite = TRUE)))
