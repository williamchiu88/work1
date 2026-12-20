# 從專案根目錄執行。每次從原始 CSV 重新建立 hiv。
hiv <- read.csv("hiv.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE)
missing_before <- is.na(hiv)

# 共用 Factor 轉換
hiv$trt     <- factor(hiv$trt, levels = c(0, 1, 2, 3),
                      labels = c("ZDV", "ZDV+ddI", "ZDV+Zal", "ddI"))
hiv$hemo    <- factor(hiv$hemo, levels = c(0, 1), labels = c("否", "是"))
hiv$homo    <- factor(hiv$homo, levels = c(0, 1), labels = c("否", "是"))
hiv$drugs   <- factor(hiv$drugs, levels = c(0, 1), labels = c("無", "有"))
hiv$oprior  <- factor(hiv$oprior, levels = c(0, 1), labels = c("無", "有"))
hiv$z30     <- factor(hiv$z30, levels = c(0, 1), labels = c("否", "是"))
hiv$zprior  <- factor(hiv$zprior, levels = c(0, 1), labels = c("否", "是"))
hiv$race    <- factor(hiv$race, levels = c(0, 1), labels = c("白人", "非白人"))
hiv$gender  <- factor(hiv$gender, levels = c(0, 1), labels = c("女", "男"))
hiv$str2    <- factor(hiv$str2, levels = c(0, 1), labels = c("無治療史", "有治療史"))
hiv$strat   <- factor(hiv$strat, levels = c(1, 2, 3),
                      labels = c("未曾治療", "超過1週至52週", "超過52週"))
hiv$symptom <- factor(hiv$symptom, levels = c(0, 1), labels = c("無症狀", "有症狀"))
hiv$treat   <- factor(hiv$treat, levels = c(0, 1), labels = c("僅ZDV", "其他療法"))
hiv$offtrt  <- factor(hiv$offtrt, levels = c(0, 1), labels = c("否", "是"))
# label 對應 UCI cid，記錄是否觀察到 ACTG 175 研究終點。
hiv$label   <- factor(hiv$label, levels = c(0, 1),
                      labels = c("未觀察到事件", "發生研究終點事件"))

# 檢查資料維度、型態及缺失值位置
stopifnot(
  identical(dim(hiv), c(2139L, 24L)),
  sum(vapply(hiv, is.factor, logical(1))) == 15L,
  sum(vapply(hiv, is.numeric, logical(1))) == 9L,
  identical(is.na(hiv), missing_before)
)
rm(missing_before)
