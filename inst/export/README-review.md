# {{project}}

打包日期：{{date}}　報告版本：{{version}}

這是一個論文專案的完整檔案，給作者自己驗收，也給指導教授或共同作者看。不用安裝任何軟體，用文字編輯器就能讀。

## 從哪裡開始讀

1. `CHECKLIST.md`（驗收清單）：信任這份稿子之前要查的事，數字、引用、時間順序已經自動對過一次。
2. `plan.md`：要回答的問題、假設樹、每片葉子的淘汰門檻（在跑分析之前就定好）。
3. `report/`：凍結的報告。`report/VERSION` 記錄版本、種子和怎麼重跑，`report/CHECKS.md` 記錄每項檢查。
4. `paper/`：稿子。`coldread-report.md` 是冷讀結果，`gates-report.md` 是關卡結果。
5. `log.md`：每個決定的日期和理由，一行一件事。

## 其他檔案

- `tests.md`：關卡的測試項目。
- `reviewer-notes.md`：預想的審稿意見和回應。
- `status.yaml`：目前在哪一期、下一步。
- `figures/`：圖檔。
- `MANIFEST.tsv`：包裡每個檔案的大小和 md5，可以確認檔案在傳送後沒有變。
