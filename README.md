# Hospital Demand Forecasting - Pune Community Clinics (R version)

Forecast the next **13 weeks** (30 Nov 2026 - 28 Feb 2027) of OPD, lab and admission demand for 4 hospitals, with prediction intervals and a beds / staff / follow-up-call plan. Everything is written in **R**.

## Quick start
```r
# 1. once: install packages (R >= 4.1)
Rscript install_packages.R
# 2. every time: run the whole pipeline from the project root
Rscript run_all.R          # cleaning -> notebook -> memo (~3 minutes)
```
Step by step instead: `source("R/01_clean_data.R")` -> open `notebooks/hospital_demand_forecasting.Rmd` in RStudio and press **Knit** (or run chunk by chunk) -> `source("R/make_memo.R")`.

## Folder structure
```
data/raw/         hospital_raw.csv, holidays.csv                 (input, untouched)
data/processed/   clean_records.csv, weekly_series.csv, diagnosis_mapping.csv, cleaning_log.txt ...   (made by R/01_clean_data.R)
R/                01_clean_data.R, make_memo.R
notebooks/        hospital_demand_forecasting.Rmd (the analysis) + .html (rendered copy)
outputs/          forecasts_13_weeks.csv, model_comparison.csv, planning_table.csv (+ backtest, scenario, holiday, reconciliation, planning summary)
charts/           trend_analysis, seasonal_decomposition, actual_vs_predicted, model_comparison, forecast_intervals (+ backtest_all_folds, scenario_impact, reliability_analysis)
reports/          hospital_planning_memo.pdf                     (2 pages)
```

## What the pipeline does
1. **Clean** (`data.table`) - removes 3,273 exact duplicates and 423 rows dated 1900/2099; converts date-of-birth (yyyy-mm-dd and dd/mm/yyyy) to age and blanks impossible ages (999, negative); maps 95 free-text diagnoses (typos like "gastroentritis", "dengu", "fvr") to 8 clinical groups; blanks negative bills and caps extreme ones; handles missing discharge dates; fills gaps; treats outliers **but protects festival weeks** (the Diwali dip is real demand).
2. **Weekly series** - 17 series: 12 hospital x service segments, 4 hospital totals, 1 network total (Mon-Sun weeks, partial first/last weeks dropped).
3. **EDA** - trend, STL decomposition (`stl`), holiday effects (Diwali, Holi, Ganeshotsav).
4. **Models** - seasonal naive (baseline); ETS (`forecast::stlf` = STL + damped ETS); SARIMAX (`forecast::Arima` with Fourier seasonality + holiday dummies); `prophet` with the holiday file; gradient boosting with lag features (`gbm`); and an ensemble.
5. **Rolling-origin backtest** - 5 origins x 13 weeks; MAPE and bias. Best model per segment is chosen on folds 1-4; fold 5 (Sep-Nov 2026 surge) is the untouched hold-out.
6. **Intervals** - 80% / 95%, stretched by calibration factors learned from backtest errors.
7. **Reconciliation (stretch)** - OLS, WLS and bottom-up compared; method chosen on validation folds; segments add up exactly to totals.
8. **Planning table** - beds, OPD doctors, lab technicians, follow-up calls, planned to the upper 80% bound.
9. **Scenario (stretch)** - OPD price +8%, lab promotion -15%, with assumed elasticities (low / mid / high).

## Results (as run on the supplied data)
| Success criterion | Result |
|---|---|
| Chosen model beats seasonal naive on >= 70% of segments | **100%** of 12 on the hold-out |
| Overall MAPE < 15% on the hold-out | **9.9%** (12-segment average); network total 10.6% vs 16.7% for seasonal naive |
| Interval coverage on hold-out | 80% band -> 66%, 95% band -> 90% (bands are too narrow during the surge) |

## Where the forecast is least reliable
* **Surge periods**: the hold-out network forecast was ~11% too low and bands under-covered. Outbreak size is not predictable from calendars.
* **Small / lab / admission segments** (e.g. Kothrud admissions, ~45 per week) carry irreducible random noise.
* **Longer horizons** (weeks 10-13) are less accurate than weeks 1-4.
* **Holiday effects** rest on only 3-4 occurrences each; no festival falls in this horizon.
* No price, promotion, weather or outbreak data - scenario elasticities are assumptions.

## Things you should change before presenting
* Planning norms in notebook section 8 (`ASSUME`) are placeholders - use your network's real standards.
* Scenario elasticities in section 9 (`SCENARIOS`) are assumed - use your own.
* Check `data/processed/diagnosis_mapping.csv`; adjust the `RULES` in `R/01_clean_data.R` if a diagnosis is in the wrong group.
* `R/make_memo.R` writes the memo text automatically; edit the wording to make it yours.

## Notes
* Exact numbers can differ slightly between machines/package versions (Prophet is stochastic; a fixed seed is set).
* `ETS`: R's `ets()` cannot model a 52-week season, so `stlf()` removes the seasonality with STL first and fits a damped-trend ETS to the rest.
