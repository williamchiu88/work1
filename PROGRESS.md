# 專案進度

## Phase 1｜專案初始化

| 項目 | 檢查結果 |
| --- | --- |
| 既有檔案 | 根目錄原有 `work1.htm` 和 `hiv.csv`。網站副檔名為 `.htm`。 |
| 資料 | Rscript 將 CSV 讀為 `hiv`，確認 2,139 筆、24 欄。欄位依原始順序列於下方。 |
| R 環境 | Windows x64 的 R 4.6.1。以完整路徑實測 `R.exe` 可執行 R 指令、`Rscript.exe` 可讀取 CSV。兩者位於 `C:/Program Files/R/R-4.6.1/bin/`，目前未在 PATH 中，PowerShell 的 `R` 會解析為別名。啟動時出現 `C.UTF-8` locale 警告，本次指令均成功。 |
| 教材 | 課程首頁「進階應用統計學」回傳 HTTP 200。各週教材留待對應階段逐週核對。[課程首頁](https://drjackchang.github.io/advstat/) |
| 網站 | 單檔 HTML 內嵌 CSS、JavaScript 與週別內容 JSON，設有首頁、資料譯碼簿、W01～W10 導覽、程式碼折疊、瀏覽器儲存與匯出功能。W01 已標記完成，內容包括環境與匯入說明、資料結構、Kaggle 與 UCI 比對紀錄、欄位定義及 Factor 轉換。W02～W10 已有主題與研究問題，多數區塊待填。 |
| Git | 目前目錄及其上層未偵測到 Git 儲存庫，無法查看分支或遠端。 |

**CSV 欄位**

`time`, `trt`, `age`, `wtkg`, `hemo`, `homo`, `drugs`, `karnof`, `oprior`, `z30`, `zprior`, `preanti`, `race`, `gender`, `str2`, `strat`, `symptom`, `treat`, `offtrt`, `cd40`, `cd420`, `cd80`, `cd820`, `label`

本階段僅新增 `AGENTS.md` 與 `PROGRESS.md`。原始 CSV 與網站未修改，未執行 W02～W10 分析或 Git push。

## Phase 2｜W02 描述統計已完成

- 已核對 [W02 完整教材](https://drjackchang.github.io/advstat/week02.html)。依 R 實作順序呈現連續變項描述統計、治療組別的基線 CD4 統計、先前治療經驗次數分布，再依序繪製直方圖、盒鬚圖及長條圖，最後用 2×2 次數表計算停止指定治療比例及相對危險性（RR）。使用 `tidyverse`、`gt`、`psych`，另以 `ragg` 輸出 PNG。
- `analysis/00_preprocessing.R` 確認轉換後為 2,139 筆、24 欄、15 個 Factor、9 個數值型變項，缺失值維持為 0。W01 的 Factor 程式保留數值代碼層級，未指定 `labels`。W02 起使用指定中文標籤，例如治療代碼 2 採 `ZDV+Zal`（W01 譯碼簿為 `ZDV + ddC`），`label` 採「未觀察到事件／發生研究終點事件」（W01 譯碼簿為「設限／事件發生」）。原始層級及終點定義一致。
- R 結果顯示基線 CD4 中位數為 340.00 cells/mm³（Q1–Q3 為 263.50–423.00）。全體 776/2,139 人停止指定治療（36.3%），有治療史與無治療史組的比例分別為 35.2% 和 37.8%，未調整 RR 為 0.93。整體以試驗期間停止指定治療的事件比例呈現。樣本無法估計一般族群 HIV 盛行率，OR 保留為教材理論範圍。
- 從根目錄執行 `& 'C:/Program Files/R/R-4.6.1/bin/Rscript.exe' --vanilla analysis/w02.R`。本機分析套件缺少的 `stringi` 已安裝，並以 Windows UTF-8 locale 讀取中文程式碼及生成成果。
- `results/W02/` 保留兩支 R 原始腳本、四組 HTML／CSV 表格、三張 300 dpi PNG 和 `w02-output.txt`。W02 的研究問題、折疊程式碼、圖表與繁體中文解釋已整合到 `work1.htm`。網站使用相對路徑引用 R 圖表，已於瀏覽器檢查顯示、展開／收合及 CSV 存取。
- 已核對 W01 及 W03～W10 內建內容均與修改前一致，`hiv.csv` 的 SHA-256 雜湊值一致。未執行 W03～W10 或 Git push。

## GitHub 首次同步與部署

- 本機 `main` 追蹤 `origin/main`。首次同步以遠端既有提交 `3f37cd3` 為基礎，保留完整歷史。Git Credential Manager 已確認 `williamchiu88` 對 [儲存庫](https://github.com/williamchiu88/work1) 有推送權限。
- 遠端的 `index.html` 與 W02 更新前的本機網站逐位元組一致。新入口保留 W01 與 W03～W10 的既有週別內容，加入已完成的 W02 及其圖表顯示功能。沿用先前產出的 R 成果。
- Pages 沿用既有 `main` 根目錄設定。從 `index.html` 使用 `results/W02/` 的相對路徑載入 PNG、HTML 表格和統計 CSV。原始 `hiv.csv` 與部署前的 `work1.htm` 副本留在本機，由 `.gitignore` 排除。
- 部署流程依序為 fetch、核對遠端與本機差異、驗證相對路徑並檢查暫存清單、commit、正常推送 `main`，最後核對 Pages 工作流程與 [正式網站](https://williamchiu88.github.io/work1/)。

## Phase 2.1｜依教材程式碼重新製作 W02

- 重新閱讀 [W02 教材](https://drjackchang.github.io/advstat/week02.html)，按「三、R 實作」逐段完成載入套件與資料、表1主要連續變項、表2分組描述統計、表3次數與累積百分比、圖1直方圖、圖2盒鬚圖、圖3長條圖及表4事件比例與 RR。
- `analysis/w02.R` 逐段保留教材的 `tidyverse`、`gt`、`psych` 寫法與 `|>` 管線。表1回復教材欄位，表2於分組統計段四捨五入，表3先四捨五入百分比再累加。直方圖維持 20 組並恢復兩段文字標註，盒鬚圖使用教材原本的抖動參數，長條圖縱軸維持 0–65%。
- 依資料差異，連續變項改用年齡、體重與 CD4，分組變項改用治療組與先前治療經驗。直方圖的標註座標配合 CD4 與樣本數，圖形使用中文字型，盒鬚圖為第四治療組新增色碼。表4用 `str2` 和 `offtrt` 取代班別與職業傷害，報告試驗期間事件比例及未調整 RR。OR 屬於教材的理論段落。
- 用本機 R 4.6.1 從原始 CSV 重跑。轉換後 2,139 筆、24 欄、15 個 Factor、9 個數值型變項，缺失值 0。基線 CD4 平均數 350.50、中位數 340 cells/mm³。776 人停止指定治療（36.3%），有、無治療史組分別為 35.2% 和 37.8%，RR = 0.93。
- 重新產出的四組 HTML／CSV、三張 300 dpi PNG、R 腳本及原始文字輸出保存在 `results/W02/`。正式入口只更新 W02 的內容與舊瀏覽器暫存相容處理。首次 W02 版本仍可從 Git 提交 `7e71595` 取得。原始 CSV 保留在本機。

## W03｜資料視覺化已完成

- 依 [W03 教材](https://drjackchang.github.io/advstat/week03.html) 順序完成直方圖、分組密度圖、分組盒鬚圖、百分比長條圖、帶全體線性趨勢的散點圖及分組描述統計表。使用教材的 `tidyverse`、`gt`、`ggplot2` 寫法，以 `trt`、`cd40` 和 `cd420` 聚焦 ACTG 175 的治療組別與免疫狀態。[原始研究](https://pubmed.ncbi.nlm.nih.gov/8813038/)
- 在 R 4.6.1 只執行 `analysis/w03.R`，重新讀入原始 CSV 並套用共用 Factor 轉換。確認 2,139 筆、24 欄、15 個 Factor、9 個數值型變項，缺失值為 0。五張 7 × 4.5 吋、300 dpi PNG、一組 HTML／CSV 表格、文字輸出與 R 原始程式存於 `results/W03/`。
- 第20 ± 5週 CD4 的平均數為 371.3、中位數為 353 cells/mm³。ZDV、ZDV+ddI、ZDV+Zal、ddI 組的中位數依序為 330.5、387、353、356 cells/mm³。各組分布重疊，基線與追蹤 CD4 的全體線性趨勢向上。
- W03 依教材格式調整直方圖的文字座標與邊距，為四組治療補第四個色碼，並使用中文字型。網站列出各圖表選變項的理由，並說明樣本分布與關聯。W01、W02、W04～W10、原始 CSV 與先前週別成果保留。

## Phase 3｜W04 機率分布與信賴區間

- 依 [W04 教材](https://drjackchang.github.io/advstat/week04.html) 完成理論常態分布、t 分布比較、中央極限定理模擬，以及整體與各治療組的 t 信賴區間。理論示意和指數分布模擬用於說明抽樣概念，不作為 CD4 實測分布。
- R 4.6.1 實測 `cd420`（第 20 ± 5 週 CD4 細胞數）平均 371.31 cells/mm³，SD = 144.63、SE = 3.127，95% CI [365.17, 377.44]。`trt`（治療組別）的各組樣本均逾 500，以大樣本近似估計組內平均。無新增缺失值。
- 已驗證網站 W04 的四張 300 dpi PNG、一組 HTML／CSV 表格及完整 Factor 折疊程式。腳本與原始輸出保存於 `results/W04/`。

## Phase 3｜W05 相關分析

- 依 [W05 教材](https://drjackchang.github.io/advstat/week05.html) 完成散點圖、Shapiro–Wilk 常態性檢定、Spearman 主分析、相關矩陣與熱圖。兩次 CD4 量測皆拒絕常態假設，依教材跳過 Pearson 相關檢定，相關矩陣也改用 Spearman。重複值採教材的 `exact = FALSE`。
- R 4.6.1 實測 `cd40`（基線 CD4 細胞數）與 `cd420`（第 20 ± 5 週 CD4 細胞數）的 Spearman ρ = .620，p < .001。矩陣另列兩次 CD8 細胞數、基線年齡與體重，供探索性比較。
- 已驗證網站 W05 的兩張 300 dpi PNG、三組 HTML／CSV 表格及完整 Factor 折疊程式。腳本與原始輸出保存於 `results/W05/`。

## Phase 3｜W06 獨立樣本與成對 t 檢定

- 依 [W06 教材](https://drjackchang.github.io/advstat/week06.html) 以 `treat`（治療類型）比較僅用 ZDV 與其他療法合併組的 `cd420`（第 20 ± 5 週 CD4 細胞數），採 Welch t 檢定。另以同一列的 `cd40`（基線 CD4 細胞數）和 `cd420` 做成對 t 檢定，臨時列號只供個人連線作圖。
- 兩個獨立組及成對差值皆拒絕常態假設。依教材以各組至少 532 人及 2,139 組完整配對的大樣本近似推論平均差。Welch 平均差（僅用 ZDV 減其他療法）約 −46.81 cells/mm³，95% CI [−60.08, −33.54]，|d| = .327。成對差（追蹤減基線）為 20.81 cells/mm³，95% CI [15.62, 25.99]，d = .170，低於 .20 的小效果門檻。
- 已驗證網站 W06 的兩張 300 dpi PNG、五組 HTML／CSV 表格及完整 Factor 折疊程式。R 腳本及原始輸出保存於 `results/W06/`。Phase 3 的三週均以 R 4.6.1 執行，保留 W01～W03 及原始 CSV。

## Phase 4｜W07 單因子變異數分析

- 四個 `trt`（治療組別）比較第 20 ± 5 週 CD4 減基線 CD4 的個人變化量。各組逾 500 人，SD 約 104.70 至 144.28，Levene p < .001。依 [W07 教材](https://drjackchang.github.io/advstat/week07.html) 的異方差路徑採 Welch ANOVA 與 Games–Howell，省略等方差路徑的 Tukey 與標準 ANOVA η²。
- Welch F(3, 1176.6) = 31.834，p < .001。ZDV+ddI 與 ZDV 的平均差為 71.51 cells/mm³，95% CI [51.50, 91.53]。已驗證網站兩張 PNG、五組表格及 Factor 程式。成果與原始 R 輸出在 `results/W07/`。

## Phase 4｜W08 無母數檢定

- 依 [W08 教材](https://drjackchang.github.io/advstat/week08.html) 完成 Mann–Whitney U、Wilcoxon 符號秩、Kruskal–Wallis 及 Dunn–Bonferroni。獨立組按分布秩次解讀，配對差中央近似對稱但正側尾端較長，因此符號秩作敏感性參考。兩時點分布用實測資料及共用分箱。
- 兩類追蹤 CD4 的 W = 353,110，配對 V = 1,325,097，四組變化量 H(3) = 94.240，三者 p < .001。已驗證網站三張 PNG、六組表格與 Factor 程式；R 原始成果保存於 `results/W08/`。

## Phase 4｜W09 線性與階層回歸

- 依 [W09 教材](https://drjackchang.github.io/advstat/week09.html)，以追蹤 CD4 為反應，依序完成簡單及多元線性回歸、VIF、四格診斷與階層回歸。基線 CD4、年齡、體重及治療類型是預測變項。多元 R² = .363，階層模型加入基線 CD4 的 ΔR² = .338，加入治療類型後再增 .022。
- VIF 約 1.00–1.02。殘差圖有右尾偏離與尺度增加，常規標準誤與 F 檢定作探索性解讀。未更換模型或新增修正方法。已驗證網站兩張 PNG、六組表格與 Factor 程式；R 原始成果保存於 `results/W09/`。

## Phase 4｜W10 二元羅吉斯回歸

- 依 [W10 教材](https://drjackchang.github.io/advstat/week10.html)，以 `label`（研究終點事件指標）明確轉為 0／1。預測變項為基線 CD4、年齡、體重、治療類型。521 人觀察到複合研究終點。其他療法相對僅 ZDV 的調整 OR = .496，95% CI [.397, .620]。
- Hosmer–Lemeshow p = .193，Nagelkerke R² = .086。樣本內 AUC = .662，95% CI [.635, .689]，未達教材 .70 的尚可判別門檻。模型未處理追蹤長度或設限時間，沒有外部驗證，也未另驗證各連續項的 logit 線性。
- 已驗證網站兩張 300 dpi PNG、四組 HTML／CSV 表格與 Factor 程式。R 腳本、原始輸出及圖表保存於 `results/W10/`。W07～W10 已完成，W01～W06 與原始 CSV 保留。

## Phase 5｜期末最終稽核

- 逐週核對課程的 R 實作段落、套件、方法、參數與圖表順序。W04 的常態曲線為理論示範，中央極限定理段沿用教材模擬。W05 綜合變項型態、散點圖和常態性選 Spearman，略過 Pearson 推論。W07 依教材的異方差支線採 Welch 與 Games–Howell，未套用 Tukey 或標準 ANOVA 的 η²。
- 前處理驗證為 2,139 筆、24 欄、15 個正式標籤 Factor、9 個數值欄位、0 個遺漏值。W01 的舊版展示統一為正式標籤，譯碼簿同步更新。W01 以 RStudio 匯入為前提，網站程式區塊均省略讀檔指令。原始資料雜湊與驗證前一致。
- W06 依不同受試者或同人差值選擇 Welch 或成對 t 檢定，說明大樣本近似及極端值。W08 補列差值分位數和正側長尾，限制符號秩對中位數的解讀。W09 保留 VIF、殘差右尾與異方差的診斷，將常規推論視為探索性結果。W10 說明複合終點、勝算比、樣本內 AUC 及追蹤時間與設限的限制。
- 核對已保存的 R 原始輸出與表格。修正 W05 的 Spearman S 和 W08 的符號秩 V 在 HTML 表格中被顯示為整數的精度問題，與既有 CSV 的小數位一致。分析數值、原始文字輸出及圖檔均保留，未重跑各週分析。
- 以 1280 px 與 390 px 瀏覽器檢查十週導覽、96 個可收合程式區塊、25 張 PNG、35 組 HTML／CSV 表格及 CSV 下載，並驗證資料譯碼簿與教材連結。既存未編輯週次可載入更新，保留使用者自行編輯的瀏覽器暫存。正式繳交入口在 [GitHub Pages](https://williamchiu88.github.io/work1/)。

## W01｜整理資料來源與比對說明

- 正文簡要說明 Kaggle 與 UCI 的用途、研究終點事件指標、設限和比對結論。詳細步驟、R 程式碼及原有結果表集中在可收合的補充資料。
- 保留 Factor 轉換程式、資料譯碼表及原有統計結果。W02～W10 與既有分析成果沿用原版本，無須重新執行 R。

## W01｜資料來源與處理流程圖

- 正文改用四步流程圖，從 Kaggle 的 2,139 筆、24 個變項，經 UCI 核對與 R 資料整理，接到 W01～W10 統計分析。流程圖沿用網站配色，窄螢幕採直向排列。
- 研究終點定義、詳細比對、R 程式碼及結果表保留在可收合的補充資料。資料譯碼表、Factor 程式碼及既有統計結果沿用原版本，未重新執行 R。

## W04 補圖與網站說明格式

- 以同步後的 `main` 為基準，保留 W01 資料處理流程及 W02、W03 手動文字。W02、W03 保留原句並補齊小標，W04～W10 統一圖表前的「為什麼要做？」及圖表後的「看到什麼結果？」與「結果代表什麼？」。
- W04 保留原圖1的 68–95–99.7 法則。在其後新增圖1-1，以藍色密度直方圖呈現 `cd420`（第 20 ± 5 週 CD4 細胞數），疊加由樣本平均 371.31 與標準差 144.63 cells/mm³ 繪出的橘紅常態曲線。兩者用於視覺比較。
- 僅以 R 4.6.1 執行新增的 `analysis/w04_distribution.R`。300 dpi PNG、R 腳本副本與數值輸出保存於 `results/W04/`。既有分析、圖表與原始 CSV 保留。

## 尚存限制

- 原始 CSV 授權待核對，本站提供分析程式與彙整成果。CD8 的顯示單位仍為推定。
- W08 的配對差右尾較長。W09 常規推論受殘差形狀與異方差限制。W10 的樣本內判別力有限，尚無外部驗證，也未分析事件時間。

## 最小改動結構

- 保留根目錄的本機副本 `work1.htm` 與原始 `hiv.csv`。
- 分析腳本置於 `analysis/`，從專案根目錄執行並保存成果到 `results/WXX/`。
- 正式入口為根目錄的 `index.html`，直接引用同一目錄下的 `results/WXX/`。
