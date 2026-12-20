# 專案開發規範

本專案使用 ACTG 175 的 `hiv.csv`，依 [老師的 W01～W10 教材](https://drjackchang.github.io/advstat/) 以 R 完成統計分析，最後整合至 GitHub Pages。

1. R 分析的主要資料物件一律命名為 `hiv`。
2. 每週以老師當週的 R 實作程式碼為直接範本。逐段依原順序仿照統計方法、套件、函數、管線運算子、程式結構、參數設定及表格與圖表格式。依資料差異替換必要的資料名、欄位、標籤、單位或參數，並記錄原因。保留教材的逐段寫法，避免自行簡化、最佳化、封裝或重構。匯出與驗證程式放在分析段落之外。
3. 不加入老師未教過的統計方法。
4. 所有統計數值與圖表都須由 R 實際執行產生，不得虛構。
5. 保留既有網站 `work1.htm` 與已完成內容。
6. 網站上的 R 程式碼須可展開及收合，沿用既有的 `<details>` 和 `<summary>`。
7. 統計結果以白話繁體中文說明，保留必要的統計專業名詞。
8. 每週完整呈現 `analysis/00_preprocessing.R` 的 Factor 轉換程式碼。各欄位逐一呼叫 `factor()`，明列 `levels` 與 `labels`。轉換後須確認 2,139 筆、24 欄、15 個 Factor、9 個數值型變項，且未新增缺失值。`label` 沿用 ACTG 175 與 UCI `cid` 的核對定義，表示是否觀察到複合研究終點。
9. 保留原始 `hiv.csv`，不修改其內容。
10. 網站展示的 R 程式碼省略 `read.csv()`。自動化分析腳本可讀取原始 CSV。

## 研究方向與變項選擇

- 期末作業以探討 HIV 治療方式、受試者免疫狀態及臨床結果之間的關係為主。選變項時先參考 [ACTG 175 原始研究](https://pubmed.ncbi.nlm.nih.gov/8813038/) 的目的及 [資料欄位定義](https://archive.ics.uci.edu/dataset/890/aids+clinical+trials+group+study+175)，並確認與研究問題和當週方法相符。
- 優先考慮 `trt`、`treat`、`cd40`、`cd420`、`age`、`wtkg` 與 `label`。依老師範例的規模選取相近數量的代表性變項，避免額外擴充分析、複製整項臨床研究或加入複雜模型。
- 每個分析項目簡短說明變項的選擇理由。避免任意搭配變項或為取得顯著結果而反覆更換變項。以描述性結果說明樣本的分布與關聯，避免因果推論。

## W01～W10 統計成果保存

- 所有統計分析使用本機 R 4.6.1 的 `Rscript.exe` 執行。
- 每週獨立建立 `results/WXX/`，永久保留該週各支原始 R 腳本（含使用的共用前處理）、所有 PNG 圖表、統計表的 HTML 與可取得的 CSV 原始數值，以及分析與統計檢定的原始文字輸出。PNG 建議採 300 dpi。
- 網站使用可部署至 GitHub Pages 的相對路徑，引用 R 實際產出的圖表與表格。發布時保留 `results/WXX/` 相對於站點入口的目錄結構。
- 圖表須實際保存於成果目錄。整合或發布後仍須保留各週的程式碼和統計成果，避免覆蓋其他週別，並保留既有 W01 網站內容及圖表。

目前階段以 `PROGRESS.md` 及使用者當次指令為準。

## GitHub Pages 部署

- 遠端 `origin` 指向 [williamchiu88/work1](https://github.com/williamchiu88/work1)，Pages 使用 `main` 的根目錄。正式入口為 `index.html`，以 `results/WXX/` 相對路徑引用已產出的成果。`work1.htm` 保留於本機作為首次部署前的網站副本。
- 更新前先執行 `git fetch origin`，比對 `origin/main` 與本機內容，保留既有版本與遠端修改。如遇登入阻礙或 Git 衝突，停下並回報。
- 暫存後先檢查 `git diff --cached --name-status`，確認僅收錄預期的網站、程式、統計成果及專案文件。原始 `hiv.csv` 待授權確認後才可公開，並排除暫存檔、憑證與個人設定。
- 提交後用 `git push origin main` 正常推送，禁止 force push。確認對應提交的 Pages 工作流程成功，再開啟 [正式網站](https://williamchiu88.github.io/work1/) 核對內容與圖表。
