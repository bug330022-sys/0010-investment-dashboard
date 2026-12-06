# 0010-investment-dashboard
 
## 更新與部署

GitHub Actions 的 **Update 0010 Stock Data** 會更新行情、產生預算檔，再更新部署清單並提交。從 GitHub 部署時，請選擇包含該次更新的提交。

手動發佈請從包含 `app.R` 的專案資料夾出發，讓 `data/` 一併上傳。附錄需要
`data/c55_rolling_precomputed.rds`，模型驗證需要 `data/c55_analysis_precomputed.rds`
與 `data/c55_backtest_precomputed.rds`。可在發佈前執行 `Rscript refresh_manifest.R`
確認三份檔案都有收錄。公開網站上的資料日期和當地專案可不同，請以部署的提交為準。
