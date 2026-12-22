# 從專案根目錄執行 Rscript.exe --vanilla analysis/w04_distribution.R
if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
}

library(ggplot2)
source("analysis/00_preprocessing.R", encoding = "UTF-8")

# 圖1-1：實測值與參考常態曲線
mu <- mean(hiv$cd420)
sigma <- sd(hiv$cd420)

figure1_1 <- ggplot(hiv, aes(x = cd420)) +
  geom_histogram(aes(y = after_stat(density)), bins = 20,
                 fill = "#85B7EB", color = "white") +
  stat_function(fun = dnorm, args = list(mean = mu, sd = sigma),
                color = "#D85A30", linewidth = 1) +
  labs(
    title = "圖1-1. 追蹤 CD4 實際分布與理論常態分布比較",
    x = "第 20 ± 5 週 CD4 細胞數（cells/mm³）",
    y = "密度",
    caption = "註. 藍柱為實測值，橘紅線為依樣本平均與標準差繪製的常態曲線。"
  ) +
  theme_minimal(base_size = 12, base_family = "Microsoft JhengHei") +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    plot.margin = margin(5.5, 14, 5.5, 5.5),
    plot.caption = element_text(hjust = 0, size = 9, color = "gray40")
  )

# 成果保存
ggsave("results/W04/figure1-1.png", figure1_1,
       width = 7, height = 4.5, dpi = 300, bg = "white")
writeLines(c(R.version.string, paste("ggplot2", packageVersion("ggplot2")),
             capture.output(print(c(n = nrow(hiv), mean = mu, sd = sigma,
                                    median = median(hiv$cd420)), digits = 12))),
           "results/W04/w04-distribution-output.txt")
stopifnot(file.copy("analysis/w04_distribution.R", "results/W04", overwrite = TRUE))
