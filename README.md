# Microsoft (MSFT) Time Series Analysis (R)

This repository contains an end-to-end **time series analysis and forecasting** workflow for Microsoft (MSFT) daily prices using **R**.

> Educational project. Not financial advice.

---

## Objective
- Analyze MSFT **daily closing prices** as a time series  
- Inspect **trend, stationarity, and seasonality**  
- Produce a short-horizon forecast (e.g., **~20–21 trading days**) using **Holt’s exponential smoothing** and validate residuals

---

## Dataset
- File: `MSFT Geçmiş Verileri.xlsx`
- The script expects these columns (renamed inside `analysis.R`):
  - `tarih` (date), `close`, `acilis`, `yuksek`, `dusuk`, `hacim`, `fark_yuzde`

> If your Excel column order differs, update the `names(data) <- c(...)` line in `analysis.R`.

---

## Run

Run from the repository root in R after installing the packages listed at the top of `analysis.R`. The script reads `MSFT Geçmiş Verileri.xlsx` from the current directory by default. It also accepts the included `MSFT_Gecmis_Verileri.csv`; set `MSFT_DATA_PATH` to select an input file.

## Workflow
1. **Load data** from Excel (`readxl`)
2. **Preprocess**
   - parse dates (`tarih`), convert `close` to numeric, remove invalid rows and duplicate dates; parse either Excel dates or `dd.mm.yyyy` CSV dates
   - sort by date and convert to `xts`
3. **Exploratory analysis**
   - time series plot
   - monthly summary stats + boxplots
   - outlier check (IQR-based)
4. **Statistical tests**
   - normality checks (Histogram, QQ plot, Jarque–Bera, Shapiro sample)
   - stationarity (ADF)
   - trend (Mann–Kendall)
   - calendar-month seasonality check (Kruskal–Wallis) + ACF/PACF
5. **Decomposition** (additive)
6. **Forecasting**
   - linear, quadratic and exponential trend models evaluated on a chronological 80/20 holdout
   - Holt’s method (20-step forecast) + residual diagnostics (`checkresiduals`)
   - 252 observations represent an approximate trading year; 20–21 step forecasts are trading sessions, not calendar days

---

