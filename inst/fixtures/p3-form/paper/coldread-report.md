# 冷讀報告：Parallel Analysis With Four-Point Items and Small Samples (paper/main.qmd)  2026-12-03
投稿對象：Fictional Methods Letters, research letter（method property, comparison）
Fixture: fictional project for treehouse tests. No real data, papers or people.

## 一句話
審稿人不會因此退稿；主張和證據對得上，要補的是一個方法細節和幾處用詞。

## 從摘要重建的主張（pass 1）
主張：四點偏態題目、樣本約 100 時，polychoric 平行分析比 Pearson 平行分析更常保留正確因素數。
限定條件：四個偏態類別；n = 100（n = 300 時兩者一樣）。
子主張：1 Pearson 版在 n = 100 保留太少因素；2 polychoric 版較準；3 n = 300 時兩者一致。
決定成敗的證據：n = 100 的正確率 69.5% 對 84.5%。
和正文是否一致：一致

## 發現
| # | 嚴重度 | Pass | 位置（節） | 原文（照引） | 問題 | 建議 | 需要作者回答 |
|---|---|---|---|---|---|---|---|
| 1 | 重要 | 6 方法邏輯 | Method | "compared the eigenvalues of the observed correlation matrix" | 沒說是主成分還是共同因素的特徵值；讀者無法重做。 | 在同一句補上是哪一種。 | 是 |
| 2 | 小 | 4 短鏈 | Results | "As noted in the Method section, cell R served as the replication" | 指向前文位置；讀者要往回翻。 | 刪去 "As noted in the Method section,"，直接講 cell R。 | 否 |
| 3 | 小 | 5 用詞 | Figure 2 | "Pearson PA", "Polychoric PA" | 圖例用縮寫 PA，正文沒有定義。 | 圖說加一句 PA = parallel analysis。 | 否 |
| 4 | 小 | 3 數字 | Results | "kept two factors in 69.5% of data sets" | 只有 polychoric 的差異給了區間，Pearson 正確率沒有區間（Figure 2 有）。 | 可加 Figure 2 的區間，或不動。 | 否 |

## 需要作者回答的問題
1. 特徵值是主成分（PCA）還是共同因素分析的？

## 沒有檢查到的
- Pass 7 引文：參考文獻只有一筆，未查 Crossref（fixture，虛構文獻）。
- Pass 8 報告標準：未套用模擬研究報告清單（research letter，期刊未要求）。
- Figure 1 只有 Mermaid 原始檔，沒有圖檔可看；依原始檔內容讀。
