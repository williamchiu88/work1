# 從專案根目錄執行 Rscript.exe --vanilla analysis/w09.R
# 範本：https://drjackchang.github.io/advstat/week09.html

if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
}

# 載入套件
library(tidyverse)
library(gt)
library(car)
library(lm.beta)

# 前處理
source("analysis/00_preprocessing.R", encoding = "UTF-8")

# 圖1
figure1 <- ggplot(hiv, aes(x = cd40, y = cd420)) +
  geom_point(alpha = 0.4, color = "#85B7EB", size = 2) +
  geom_smooth(method = "lm", se = TRUE,
              color = "#D85A30", linewidth = 1) +
  labs(
    title   = "圖1. 基線 CD4對追蹤 CD4的預測關係",
    x       = "基線 CD4（cells/mm³）",
    y       = "第20 ± 5週 CD4（cells/mm³）",
    caption = "註. 紅線 = 回歸線（含 95% CI）。N = 2,139。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title   = element_text(face = "bold", size = 12),
    plot.caption = element_text(hjust = 0, size = 9,
                                color = "gray40")
  )

# 簡單線性回歸
model1 <- lm(cd420 ~ cd40, data = hiv)
sum1   <- summary(model1)

# 表1
coef1 <- as.data.frame(sum1$coefficients)
coef1 <- tibble::rownames_to_column(coef1, "變項")

beta_std <- lm.beta(model1)$standardized.coefficients

table1_data <- data.frame(
  變項   = c("截距", "基線 CD4（cd40）"),
  B      = round(coef1$Estimate, 3),
  SE_B   = round(coef1$`Std. Error`, 3),
  beta   = c(NA, round(beta_std["cd40"], 3)),
  t      = round(coef1$`t value`, 3),
  p      = ifelse(coef1$`Pr(>|t|)` < .001, "< .001",
                  round(coef1$`Pr(>|t|)`, 3))
)

table1 <- table1_data |>
  gt() |>
  tab_header(
    title = "表1. 簡單線性回歸：基線 CD4預測追蹤 CD4"
  ) |>
  tab_source_note(
    source_note = paste0(
      "註. B = 非標準化係數；SE_B = 標準誤；",
      "β = 標準化係數；N = 2,139。",
      sprintf("R² = %.3f，F(%d, %d) = %.2f，p %s。",
              sum1$r.squared, sum1$fstatistic[2], sum1$fstatistic[3], sum1$fstatistic[1],
              format.pval(pf(sum1$fstatistic[1], sum1$fstatistic[2], sum1$fstatistic[3], lower.tail = FALSE), eps = .001))
    )
  ) |>
  cols_label(
    變項 = "變項", B = "B", SE_B = "SE",
    beta = "β*", t = "t", p = "p"
  ) |>
  cols_align(align = "center",
             columns = c(B, SE_B, beta, t, p)) |>
  cols_align(align = "left", columns = 變項) |>
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) |>
  sub_missing(missing_text = "") |>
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

# 多元線性回歸
model2 <- lm(cd420 ~ cd40 + age + wtkg + treat, data = hiv)
sum2 <- summary(model2)

# 表2
coef2     <- as.data.frame(sum2$coefficients)
coef2     <- tibble::rownames_to_column(coef2, "變項")
beta_std2 <- lm.beta(model2)$standardized.coefficients

var_names <- c("截距", "基線 CD4", "年齡",
               "體重", "治療類型（其他療法相對僅 ZDV）")
beta_vals <- c(NA,
               round(beta_std2["cd40"], 3),
               round(beta_std2["age"], 3),
               round(beta_std2["wtkg"], 3),
               round(beta_std2["treat其他療法"], 3))

table2_data <- data.frame(
  變項  = var_names,
  B     = round(coef2$Estimate, 3),
  SE_B  = round(coef2$`Std. Error`, 3),
  beta  = beta_vals,
  t     = round(coef2$`t value`, 3),
  p     = ifelse(coef2$`Pr(>|t|)` < .001, "< .001",
                 round(coef2$`Pr(>|t|)`, 3))
)

table2 <- table2_data |>
  gt() |>
  tab_header(
    title = "表2. 多元線性回歸：追蹤 CD4的預測因子"
  ) |>
  tab_source_note(
    source_note = paste0(
      "註. B = 非標準化係數；SE = 標準誤；β* = 標準化係數。N = 2,139。",
      sprintf("R² = %.3f，Adjusted R² = %.3f，",
              sum2$r.squared, sum2$adj.r.squared),
      sprintf("F(%d, %d) = %.2f，p %s。",
              sum2$fstatistic[2], sum2$fstatistic[3], sum2$fstatistic[1],
              format.pval(pf(sum2$fstatistic[1], sum2$fstatistic[2], sum2$fstatistic[3], lower.tail = FALSE), eps = .001))
    )
  ) |>
  cols_label(
    變項 = "變項", B = "B", SE_B = "SE",
    beta = "β*", t = "t", p = "p"
  ) |>
  cols_align(align = "center",
             columns = c(B, SE_B, beta, t, p)) |>
  cols_align(align = "left", columns = 變項) |>
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) |>
  sub_missing(missing_text = "") |>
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
table3_data <- data.frame(
  模型   = c("模型1：簡單回歸", "模型2：多元回歸"),
  預測變項 = c("基線 CD4", "基線 CD4、年齡、體重、治療類型（其他療法相對僅 ZDV）"),
  R2     = round(c(sum1$r.squared,
                   sum2$r.squared), 3),
  Adj_R2 = round(c(sum1$adj.r.squared,
                   sum2$adj.r.squared), 3),
  F值    = round(c(sum1$fstatistic[1],
                   sum2$fstatistic[1]), 2),
  df     = c(paste(sum1$fstatistic[2:3], collapse = ", "),
             paste(sum2$fstatistic[2:3], collapse = ", "))
)

table3 <- table3_data |>
  gt() |>
  tab_header(
    title = "表3. 回歸模型比較"
  ) |>
  tab_source_note(
    source_note = "註. R² = 解釋變異量；Adj R² = 調整後解釋變異量。"
  ) |>
  cols_label(
    模型 = "模型", 預測變項 = "預測變項",
    R2 = "R²", Adj_R2 = "Adj. R²",
    F值 = "F", df = "df"
  ) |>
  cols_align(align = "center",
             columns = c(R2, Adj_R2, F值, df)) |>
  cols_align(align = "left",
             columns = c(模型, 預測變項)) |>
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
vif_vals <- vif(model2)

table4_data <- data.frame(
  變項  = c("基線 CD4", "年齡", "體重", "治療類型（其他療法相對僅 ZDV）"),
  VIF   = round(vif_vals, 3),
  判斷  = case_when(
    vif_vals > 10 ~ "嚴重共線性",
    vif_vals > 5  ~ "需注意",
    TRUE          ~ "可接受"
  )
)

table4 <- table4_data |>
  gt() |>
  tab_header(
    title = "表4. 多元共線性診斷（VIF）"
  ) |>
  tab_source_note(
    source_note = "註. VIF < 5 = 可接受；VIF 5–10 = 需注意；VIF > 10 = 嚴重共線性問題。"
  ) |>
  cols_align(align = "center", columns = c(VIF)) |>
  cols_align(align = "left",   columns = c(變項, 判斷)) |>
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
dir.create("results/W09", recursive = TRUE, showWarnings = FALSE)
png("results/W09/figure2.png", width = 7, height = 4.5, units = "in", res = 300)
par(mfrow = c(2, 2))
plot(model2, which = 1:4,
     cex.main = 0.9,
     col      = "#85B7EB",
     pch      = 16)
par(mfrow = c(1, 1))
invisible(dev.off())

# 階層回歸
block1 <- lm(cd420 ~ age + wtkg, data = hiv)
block2 <- lm(cd420 ~ age + wtkg + cd40, data = hiv)
block3 <- lm(cd420 ~ age + wtkg + cd40 + treat, data = hiv)

sum_b1 <- summary(block1)
sum_b2 <- summary(block2)
sum_b3 <- summary(block3)

# F change 檢定
f_change <- anova(block1, block2, block3)

# 表5
delta_r2_b2 <- sum_b2$r.squared - sum_b1$r.squared
delta_r2_b3 <- sum_b3$r.squared - sum_b2$r.squared

table5_data <- data.frame(
  Block     = c("Block 1：基線背景",
                "Block 2：基線免疫",
                "Block 3：治療類型"),
  變項      = c("年齡、體重",
                "基線 CD4",
                "治療類型"),
  R2        = round(c(sum_b1$r.squared,
                       sum_b2$r.squared,
                       sum_b3$r.squared), 3),
  Adj_R2    = round(c(sum_b1$adj.r.squared,
                       sum_b2$adj.r.squared,
                       sum_b3$adj.r.squared), 3),
  Delta_R2  = c(NA,
                round(delta_r2_b2, 3),
                round(delta_r2_b3, 3)),
  F_change  = c(NA,
                round(f_change$F[2], 3),
                round(f_change$F[3], 3)),
  p_change  = c(NA,
                ifelse(f_change$`Pr(>F)`[2] < .001,
                       "< .001",
                       round(f_change$`Pr(>F)`[2], 3)),
                ifelse(f_change$`Pr(>F)`[3] < .001,
                       "< .001",
                       round(f_change$`Pr(>F)`[3], 3)))
)

table5 <- table5_data |>
  gt() |>
  tab_header(
    title = "表5. 階層回歸 ΔR² 摘要表：追蹤 CD4的預測因子"
  ) |>
  tab_source_note(
    source_note = paste0(
      "註. R² = 解釋變異量；Adj. R² = 調整後解釋變異量；",
      "ΔR² = R² 增量；F change = ΔR² 的 F 檢定。N = 2,139。"
    )
  ) |>
  cols_label(
    Block    = "Block",
    變項     = "納入變項",
    R2       = "R²",
    Adj_R2   = "Adj. R²",
    Delta_R2 = "ΔR²",
    F_change = "F change",
    p_change = "p"
  ) |>
  cols_align(align = "center",
             columns = c(R2, Adj_R2, Delta_R2,
                         F_change, p_change)) |>
  cols_align(align = "left",
             columns = c(Block, 變項)) |>
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) |>
  sub_missing(missing_text = "") |>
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
b1_beta <- lm.beta(block1)$standardized.coefficients
b2_beta <- lm.beta(block2)$standardized.coefficients
b3_beta <- lm.beta(block3)$standardized.coefficients

get_p <- function(model_sum, varname) {
  if (varname %in% rownames(model_sum$coefficients)) {
    p <- model_sum$coefficients[varname, "Pr(>|t|)"]
    ifelse(p < .001, "< .001", round(p, 3))
  } else { NA }
}

get_beta <- function(beta_vec, varname) {
  if (varname %in% names(beta_vec)) {
    round(beta_vec[varname], 3)
  } else { NA }
}

vars <- c("age", "wtkg", "cd40", "treat其他療法")
var_labels <- c("基線年齡", "基線體重", "基線 CD4", "其他療法（相對僅 ZDV）")

table6_data <- data.frame(
  變項     = var_labels,
  B1_beta  = sapply(vars, get_beta, beta_vec = b1_beta),
  B1_p     = sapply(vars, get_p, model_sum = sum_b1),
  B2_beta  = sapply(vars, get_beta, beta_vec = b2_beta),
  B2_p     = sapply(vars, get_p, model_sum = sum_b2),
  B3_beta  = sapply(vars, get_beta, beta_vec = b3_beta),
  B3_p     = sapply(vars, get_p, model_sum = sum_b3)
)

table6 <- table6_data |>
  gt() |>
  tab_header(
    title = "表6. 階層回歸各 Block 標準化係數（β*）比較"
  ) |>
  tab_spanner(label = "Block 1", columns = c(B1_beta, B1_p)) |>
  tab_spanner(label = "Block 2", columns = c(B2_beta, B2_p)) |>
  tab_spanner(label = "Block 3", columns = c(B3_beta, B3_p)) |>
  cols_label(
    變項    = "預測變項",
    B1_beta = "β*", B1_p = "p",
    B2_beta = "β*", B2_p = "p",
    B3_beta = "β*", B3_p = "p"
  ) |>
  tab_source_note(
    source_note = paste0(
      "註. β* = 標準化回歸係數。",
      "空格表示該變項尚未納入該 Block。N = 2,139。"
    )
  ) |>
  cols_align(align = "center",
             columns = c(B1_beta, B1_p,
                         B2_beta, B2_p,
                         B3_beta, B3_p)) |>
  cols_align(align = "left", columns = 變項) |>
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) |>
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_spanners()
  ) |>
  sub_missing(missing_text = "") |>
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
dir.create("results/W09", recursive = TRUE, showWarnings = FALSE)

ggsave("results/W09/figure1.png", figure1,
       width = 7, height = 4.5, dpi = 300, bg = "white")
gtsave(table1, "table1.html", path = "results/W09")
write.csv(table1_data, "results/W09/table1.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table2, "table2.html", path = "results/W09")
write.csv(table2_data, "results/W09/table2.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table3, "table3.html", path = "results/W09")
write.csv(table3_data, "results/W09/table3.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table4, "table4.html", path = "results/W09")
write.csv(table4_data, "results/W09/table4.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table5, "table5.html", path = "results/W09")
write.csv(table5_data, "results/W09/table5.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
gtsave(table6, "table6.html", path = "results/W09")
write.csv(table6_data, "results/W09/table6.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

# 原始輸出
writeLines(enc2utf8(capture.output({
  cat(R.version.string, "\n", sep = "")
  cat("tidyverse ", as.character(packageVersion("tidyverse")), "\n", sep = "")
  cat("gt ", as.character(packageVersion("gt")), "\n", sep = "")
  cat("car ", as.character(packageVersion("car")), "\n", sep = "")
  cat("lm.beta ", as.character(packageVersion("lm.beta")), "\n", sep = "")
  cat("資料維度：", nrow(hiv), " × ", ncol(hiv), "\n", sep = "")
  cat("Factor：", sum(vapply(hiv, is.factor, logical(1))), "，數值型：",
      sum(vapply(hiv, is.numeric, logical(1))), "，缺失值：", sum(is.na(hiv)), "\n", sep = "")
  print(sum1)
  print(sum2)
  print(vif_vals)
  cat("\n殘差摘要與 Cook 距離最大值\n")
  print(summary(residuals(model2)))
  print(max(cooks.distance(model2)))
  print(f_change)
  print(table5_data)
  print(table6_data)
})), "results/W09/w09-output.txt", useBytes = TRUE)

stopifnot(all(file.copy(c("analysis/00_preprocessing.R", "analysis/w09.R"),
                        "results/W09", overwrite = TRUE)))
