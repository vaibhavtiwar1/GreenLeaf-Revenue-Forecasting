# GreenLeaf: forecasting a plant shop's 2026 revenue

**Live page:** https://vaibhavtiwar1.github.io/GreenLeaf-Revenue-Forecasting/

A time-series forecasting case study in R. GreenLeaf is a French online shop for plants, pots and gardening supplies. The goal: forecast 2026 revenue month by month to plan stock, staff and the spring sale, then check the results for traps that look right in the numbers but lead to wrong decisions.

The project page is built as an interactive field notebook: a cover with the summary, page turns, taped-in R charts, a spring-sale planner and sticky notes.

## Results

- **2026 forecast:** €10.24M, +9.2% on 2025 (80% interval €9.86M to €10.67M)
- **Peak:** April 2026 at €1.43M, above any month so far
- **Model:** regression with ARIMA errors on log revenue, with spring-sale and lockdown indicators; 3.90% MAPE on the unseen 2025 test year
- **Spring sale:** adds about 20% in March but only about 10% in April or May; an April sale pays only if the average discount stays below 8.5%

## Method

1. **Describe:** trend, seasonal plot, STL decomposition of log revenue, ACF, ADF test (trend-stationary, p = 0.035)
2. **Compare:** seasonal naive, ETS, regression (`tslm`, `lambda = 0`) and regression with ARIMA errors, trained on 2019 to 2024 and scored on 2025 (MAE, RMSE, MAPE, residual tests, Diebold-Mariano test)
3. **Forecast:** refit on all 84 months, 2026 forecast with 80% and 95% intervals, annual interval from 5,000 simulated paths
4. **Stress-test:** sale timing, pre- and post-sale effects, lockdown hangover, like-for-like growth, break-even discount

## Files

| File | What it is |
|---|---|
| `index.html` | The project page (GitHub Pages) |
| `figures/` | The 8 charts produced by the R script |
| `GreenLeaf_PartA_forecasting.R` | The full analysis, runs top to bottom |

## Running the script

R with `forecast`, `tseries` and `ggplot2` (installed automatically if missing). The script expects `GreenLeaf_monthly_revenue.csv` (monthly revenue with `spring_sale` and `lockdown_boom` flags) in the script folder or a `Data` subfolder. The dataset comes from the course and is not included in this repository.

Marketing Analytics 201, emlyon business school.
