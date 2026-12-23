# 從專案根目錄執行 Rscript.exe --vanilla analysis/w01.R
# 範本：https://drjackchang.github.io/advstat/week01.html

if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
}

hiv <- read.csv("hiv.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE)

# 依 W01 教材檢視已匯入資料
raw_output <- capture.output({
  dim(hiv)
  head(hiv)
  str(hiv)
  summary(hiv)
})

# 各欄位逐一轉換 Factor，並確認資料型態與缺失值
source("analysis/00_preprocessing.R", encoding = "UTF-8")

# 驗證與成果保存
validation_output <- capture.output({
  cat(R.version.string, "\n", sep = "")
  cat("資料維度：", nrow(hiv), " × ", ncol(hiv), "\n", sep = "")
  cat("Factor：", sum(vapply(hiv, is.factor, logical(1))), "，數值型：",
      sum(vapply(hiv, is.numeric, logical(1))), "，缺失值：", sum(is.na(hiv)), "\n", sep = "")
  print(table(hiv$trt))
  print(table(hiv$label))
  print(colSums(is.na(hiv)))
})

dir.create("results/W01", recursive = TRUE, showWarnings = FALSE)
writeLines(enc2utf8(c(raw_output, "", validation_output)),
           "results/W01/w01-output.txt", useBytes = TRUE)
stopifnot(all(file.copy(c("analysis/00_preprocessing.R", "analysis/w01.R"),
                        "results/W01", overwrite = TRUE)))
