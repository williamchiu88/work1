本次稽核以 GitHub `main` 的 `c27a602` 為基準，主要修訂 `index.html`。六大主題及 W01～W10 分類保留，修訂已獲使用者確認，納入本次發布。

原始 `hiv.csv` 的 SHA-256 為 `E063855F0502C9C505EA616A64B0D64AC4E2089C296D2920ACB1BD899480A032`。R 4.6.1 實測為 2,139 筆、24 欄、15 個 Factor、9 個數值欄位，缺失值為 0。原始 CSV 仍由 Git 排除。

**逐週教材一致性**

| 週次與教材 | 核對結果與必要差異 |
| --- | --- |
| [W01](https://drjackchang.github.io/advstat/week01.html) | 沿用 `dim()`、`head()`、`str()`、`summary()`。15 欄逐一 `factor()`，明列 `levels` 與 `labels`。補存 `analysis/w01.R`、原始文字輸出及前處理副本。網站維持省略讀檔指令。 |
| [W02](https://drjackchang.github.io/advstat/week02.html) | `tidyverse`、`gt`、`psych::describe()`、分組摘要、次數與累積百分比、2×2 次數表及 RR 與教材相符。RR 使用有治療史組相對無治療史組。CD4 明列為離散計數，描述統計可使用；停止指定治療以試驗期間觀察比例解讀。 |
| [W03](https://drjackchang.github.io/advstat/week03.html) | 沿用 20 組直方圖、密度圖、盒鬚圖及抖點、百分比長條圖、含線性趨勢的散點圖與分組表。四個治療組補足顏色，文字座標、中文標籤與單位依 HIV 資料調整。 |
| [W04](https://drjackchang.github.io/advstat/week04.html) | 常態曲線、自由度 5／30 的 t 分布、`set.seed(2025)` 的指數分布抽樣模擬、`qt()` 與 `t.test()` 信賴區間沿用教材。額外的實測密度直方圖疊加同一個 `dnorm()` 理論曲線，`stat_function()` 僅用來畫線，沒有新增統計檢定。理論示範預設收合，註明實際資料與模擬的來源。 |
| [W05](https://drjackchang.github.io/advstat/week05.html) | 依散點圖、Shapiro–Wilk 檢定與教材決策流程採 Spearman，`exact = FALSE` 處理同值。矩陣也使用 Spearman，與主分析一致。`.10／.30／.50` 效果量門檻沿用教材；略過 Pearson 推論有交代原因。 |
| [W06](https://drjackchang.github.io/advstat/week06.html) | `t.test(var.equal = FALSE)`、`cohens_d()`、`paired = TRUE` 與教材相符。大樣本近似的條件及偏態限制保留。網站獨立組差值方向統一為 R 的「僅 ZDV − 其他療法」，成對差維持「追蹤 − 基線」。成對 d = .170 低於 .20 小效果門檻。 |
| [W07](https://drjackchang.github.io/advstat/week07.html) | Levene 顯示異方差，保留教材所述 Welch／Games–Howell 分支。補上教材 `aov()` 平方和的 `η² = SS_between / SS_total`，實測 .043。η² 單獨標為樣本的描述性效果量；推論的 F、自由度與 p 仍使用 Welch 結果。未套用新的 Welch 效果量公式。 |
| [W08](https://drjackchang.github.io/advstat/week08.html) | 保留 `wilcox.test(exact = FALSE, correct = TRUE)`、Kruskal–Wallis、Dunn–Bonferroni。恢復教材的 `Z = qnorm(p/2)` 和 `r = abs(Z)/sqrt(N)`，配對 N 改回完整配對數 2,139。配對 r 由 .155 改為 .154。Kruskal–Wallis 保留教材命名與公式 `ε² = (H-k+1)/(n-k)`，結果 .043。雙尾 p 反推的 Z 符號不能用來判斷實際差異方向。教材載入的 `coin` 未用於這些函數，本專案使用 `stats` 與 `rstatix` 的同一套檢定。 |
| [W09](https://drjackchang.github.io/advstat/week09.html) | `lm()`、`lm.beta`、VIF、四格殘差診斷、階層模型及 `anova(block1, block2, block3)` 符合教材。分析腳本原本已有 F change；網站漏了建立 `f_change`，本次補齊。表 11 補列既有成果的 F change 1133.107、73.218，兩者 p < .001。維持探索性解讀，不新增殘差修正方法。 |
| [W10](https://drjackchang.github.io/advstat/week10.html) | `glm(family = binomial(link = "logit"))`、`confint()`、Hosmer–Lemeshow 的 g = 10、Nagelkerke R²、ROC／AUC 與教材相符。事件編碼明確由中文標籤轉為 0／1。教材範例的 `ggroc()` 預設橫軸是反向特異度；本報告採 `legacy.axes = TRUE`，在本機 pROC 1.19.1 實測映射為 1 − 特異度，因此搭配斜率 1、截距 0 的基準線。此設定已驗證，保留現有圖形與 AUC。 |

**實際修訂**

- 每週先說明「我想知道什麼？」及「為什麼選擇這個統計方法？」，接續可收合的完整 R 程式、圖表及結果。合併原本摘要與完整程式兩個區塊，補齊 W08 效果量、W09 F change、W10 模型配適等遺漏指令。完整圖表製作沿用分析腳本，網頁程式移除讀檔及檔案輸出步驟，於末段顯示已建立的圖表。
- W07 表 4 新增描述性 η²，更新 HTML、CSV、R 原始輸出和腳本副本。W08 表 2／表 3 的 Z、配對 r 與註解依教材更新，並同步 HTML、CSV、原始輸出、網站及腳本副本。
- W01 補存資料檢查成果。網站補上 W04 圖形來源、W06 平均差方向及效果量門檻、W09 F change 與診斷限制、W10 ROC 軸向及校準檢定的精確說法。
- `course.html`、`report.html` 和原始 CSV 保留。網站的編輯、增刪區塊、上傳圖片與匯出程式逐字維持原版本。

**R 執行與驗證**

- 執行 `analysis/w01.R` 補存資料驗證；重跑 `analysis/w07.R`、`analysis/w08.R` 更新必要成果。
- 從修訂後的 HTML 擷取 W02～W10 的套件／Factor 與完整分析程式，在獨立 R 4.6.1 程序以原始 CSV 執行。暫存輸出與保存的統計表核對一致。W02 的 RR 表依原腳本分為顯示文字和 CSV 原始比例，已按顯示精度核對。
- W10 另以 `ggplot_build()` 確認橫軸為 1 − 特異度、縱軸為敏感度，基準線 slope = 1、intercept = 0；既有 PNG 的軸向及對角線亦已檢視。
- 35 組成果 HTML／CSV 已依欄位與顯示精度核對，六大主題、十週問題／方法段落及相對資源路徑通過靜態檢查；編輯與剪貼簿 JavaScript 通過語法檢查。
- 重新執行驗證使用暫存圖形裝置。W07、W08 重跑的 PNG 與既有檔案相同，無須替換圖片。

**尚待確認**

- 本機瀏覽器的 `file:` 網址遭安全政策阻擋，尚未完成實際點選、上傳及匯出的介面驗證。已確認相關 JavaScript 與原版本逐字相同，並檢查頁面結構與資源路徑。
- `course.html`、`report.html` 是保留的歷史版本，其中內嵌的舊效果量尚未回寫；本次修訂以 `index.html` 為準。兩頁引用的共用成果目錄則會讀到修訂後的 W07／W08 結果。
- 既有 Kaggle／UCI 逐筆比對的歷史紀錄保留，本次未重新取得 UCI 資料做第二次比對。原始 CSV 的公開授權、CD8 單位的推定仍沿用專案紀錄的限制。
- W08 配對差的正側尾端較長，符號秩結果作敏感性參考；W09 殘差偏態及異方差限制常規推論；W10 未檢查各連續項 logit 線性，且使用樣本內評估，未分析追蹤時間、設限或外部驗證。本次沿用課程方法及既有解讀範圍。

使用者已確認發布以上修訂，本次不再新增分析或重複驗證。
