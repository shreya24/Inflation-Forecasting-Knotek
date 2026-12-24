# Codebase Overview

This repository reproduces the nowcasting framework from Knotek & Zaman for U.S. inflation in R.

## High-level flow

1. `Main.r` is the driver script.
2. It sources `Load_Data_Series.R` to ingest real-time CPI/PCE vintages plus high-frequency oil/gasoline data.
3. It sources `PreProcessing_Series.r` to remove non-informative vintages and align columns across series.
4. It computes monthly/yoy "truth" metrics via `fn_compute_metric_monthly.r`.
5. It iterates over dates and six data-availability cases, builds available inputs, and calls `fn_nowcasting.r`.
6. `fn_nowcasting.r` performs the core baseline nowcast logic:
   - aggregate high-frequency oil/gas to monthly (`Oil_Gas_MonthlySeriesConv.r`),
   - forecast gasoline with an oil-gas error-correction model,
   - nowcast core inflation with moving-average logic (`fn_make_forecast_ma.r`),
   - nowcast headline inflation by combining core, gasoline, and food (`fn_make_forecast_headline.r`),
   - map CPI to PCE when needed.
7. `Main.r` also computes random-walk alternatives and RMSE comparison tables.

## Most important files

- `Main.r`: orchestration, case logic, storage arrays, evaluation and table outputs.
- `Load_Data_Series.R`: data ingestion and date-format normalization.
- `fn_nowcasting.r`: core model equations and forecast path generation.
- `fn_make_forecast_headline.r` and `fn_make_forecast_ma.r`: key forecast-building helpers.
- `fn_compute_metric_monthly.r`: defines the real-time evaluation target used as "truth".
- `PreProcessing_Series.r`: vintage cleanup/alignment utilities.

## Notes

- Data paths in `Load_Data_Series.R` are hard-coded to a local machine path under `/Users/shreya/...`, so the project is not plug-and-play without editing paths.
- The repo currently appears focused on monthly exercises from the paper, with several optional tests/statistics commented out in `Main.r`.
