# hierCP

**Find when your numbers suddenly changed, then make forecasts that add up.**

hierCP is an R package for data collected in parts and as a total: shops and a
company, clinics and a country, districts and a region.

## The problem

Say a company has shops in Accra, Kumasi and Tamale, and forecasts the sales of
each shop and of the whole company. Two things go wrong:

1. **Things change suddenly.** A competitor opens in Kumasi and sales drop.
   Forecasts that still rely on the old sales can be too high.
2. **The forecasts do not add up.** The shops are forecast to sell 100, 80 and 50
   (230 in all), but the company forecast says 260. Which one do you plan with?

hierCP works in three steps:

1. **Find the changes** in each series.
2. **Forecast** from the data after the last change.
3. **Adjust the forecasts** so that the parts equal the total.

## What it can show you

In 1983 Great Britain made front seat belts compulsory. Given only the monthly
casualty numbers, hierCP found a drop starting in the first full month of the
law for front seats, and none then for rear seats, which the law did not cover.

![Monthly casualties in front and rear seats, with the changes that hierCP found. Only front seats have a change when the law began.](man/figures/seatbelts.png)

The full analysis is in `vignette("seatbelts")`.

## Installation

```r
# install.packages("remotes")
remotes::install_github("benedictdebrah/hierCP")
```

## Example

Copy and run this. It makes up 5 years of sales, with a drop in Kumasi after
month 40.

```r
library(hierCP)

# 1. The data: one row per month, one column per shop
set.seed(1)
sales <- data.frame(
  Accra  = round(rnorm(60, mean = 100, sd = 5)),
  Kumasi = round(rnorm(60, mean = rep(c(80, 55), c(40, 20)), sd = 5)),
  Tamale = round(rnorm(60, mean = 50, sd = 5))
)

# 2. How the shops add up: one row per shop, then a row of 1s for the total
S <- rbind(diag(3), 1)
hier <- new_hierarchy(S, levels = c(1, 1, 1, 0),
                      series_names = c(names(sales), "Total"))
Y <- as.matrix(sales) %*% t(S)   # adds the total to the data
colnames(Y) <- hier$names

# 3. Find the changes and forecast the next 3 months
fit <- fit_forecast(Y, hier, h = 3)
```

**When did things change?** Each number is the last month before a change.

```r
fit$taus
#> $Accra
#> integer(0)
#>
#> $Kumasi
#> [1] 40
#>
#> $Tamale
#> [1] 39
#>
#> $Total
#> [1] 40
```

The drop in Kumasi is found, and shows in the total. The change in Tamale is a
**false alarm**: none was put there. In data this short, that happens in about 1
series in 10. Always compare a change with what you know happened.

**What comes next?** One row per future month. The shops add up to the total,
apart from rounding.

```r
round(fit$ytilde)
#>      Accra Kumasi Tamale Total
#> [1,]   100     56     53   208
#> [2,]   101     56     53   209
#> [3,]   101     56     53   209
```

## Using your own data

1. Prepare a table with one row per period, oldest first, and one column of
   numbers per unit. No dates, no total and no missing values.
2. Read it, for example with `sales <- read.csv("my_sales.csv")`.
3. Run steps 2 and 3 above. For a different number of units, change both 3s in
   step 2: with 5 units, `diag(5)` and `levels = c(1, 1, 1, 1, 1, 0)`.

**Real monthly data usually have seasons and trends.** Without these settings,
hierCP mistakes them for sudden changes:

```r
fit <- fit_forecast(Y, hier, h = 3,
  period = 12,        # a yearly pattern in monthly data
  cost = "trend",     # steady growth or decline is not a sudden change
  betas = function(x) cp_penalty(x, "trend", autocorrelation = TRUE)
)                     # allows for months that resemble the month before
```

**To check whether the forecasts are any good,** test them on past data. A `MASE`
below 1 means smaller errors than a simple benchmark's in the training data.

```r
rolling_origin(Y, hier, h = 3, initial = 45)$accuracy
```

## What to keep in mind

- hierCP tells you **when** something changed, not **why**.
- It cannot predict a future shock.
- Seasonal data need about 10 years of months. The seasonal pattern must stay the
  same size over time.
- Finding changes does not always improve forecasts. In the seat belt example it
  made little difference.
- It gives single forecasts, without prediction intervals.

## Words used in the help pages

| Word | Meaning |
|---|---|
| Changepoint | The last observation before a sudden change |
| Hierarchy | Series that add up, such as shops and their total |
| Bottom series | The smallest parts, such as single shops |
| Coherent | The parts add up to the total |
| Reconciliation | Adjusting forecasts to make them coherent |
| Penalty | How strong the evidence for a change must be: higher means fewer changes |
| MinT | A reconciliation method that trusts the more accurate forecasts more |
| ARIMA, GM(1,1), XGBoost | Forecasting models; ARIMA is the default |

## Main functions

| Function | Purpose |
|---|---|
| `new_hierarchy()` | Define the hierarchy |
| `fit_forecast()` | Detect, forecast and reconcile |
| `rolling_origin()` | Out-of-sample evaluation |
| `detect_cp_window()`, `detect_cp_independent()` | Changepoints in one series, or in every series separately |
| `detect_cp_topdown()`, `detect_cp_bottomup()`, `detect_cp_coupled()` | Changepoints shared across the hierarchy |
| `deseasonalise()` | Remove additive seasonality |
| `cp_penalty()`, `noise_variance()`, `noise_ar1()` | Penalties, with allowance for autocorrelation |
| `base_forecast_last_segment()` | Forecast one segment |
| `gm11_fit()`, `gm11_forecast()`, `arima_lastseg_forecast()`, `xgboost_forecast()` | Base models |
| `reconcile()`, `reconcile_ols()`, `reconcile_forecasts()`, `coherence_ok()` | Reconciliation and coherence check |
| `structured_fit()` | Autoregressions fitted jointly with structured regularization |
| `MASE()`, `RMSSE()`, `AMSE()`, `cp_accuracy()` | Forecast and detection accuracy |
| `sim_hier_data()` | Simulated data |
| `plot_hierarchy()`, `plot_series_cps()` | Plots |

## Technical details

Changes in mean, in mean and variance, or in level and slope are found by exact
penalised optimal partitioning with PELT pruning. Forecasts are reconciled by
bottom-up summation, OLS, WLS or MinT, or by structured regularization. By
default the detector assumes independent noise around a constant level. **Do the
hierarchical methods help?** Only in some situations; see the
[simulation results](https://github.com/benedictdebrah/hierCP/blob/main/SIMULATION_RESULTS.md). In
one simulated design:

- Accounting for a large change reduced squared forecast error by 60 to 78%
  compared with ignoring it. How it was detected mattered much less.
- With equal false-positive rates, top-down detection found more weak changes
  shared by all series than independent detection, and fewer changes in single
  series. Independent detection is therefore the default.
- MinT reduced errors when autocorrelated noise made levels disagree about the
  last change. Structured regularization did not help once changes were detected.
- `inheritance = "strict"` misses changes that cancel in the total.

About 10% of series of length 50 without changes give a false changepoint, falling
to 3% at length 200 (independent noise). Allowing for autocorrelation reduces the
power to find real changes.

Version 0.1.0 contained errors that invalidate its results; see `NEWS.md` and the
[audit](https://github.com/benedictdebrah/hierCP/blob/main/AUDIT.md).

## Author

Benedict Debrah (author and maintainer).

## Reference

The methodology is based on:

> Akuffo, B. (2025). *An enhanced technique for forecasting hierarchical processes in the presence of changepoints through structured regularization.* PhD Mathematical Statistics proposal presentation, Kwame Nkrumah University of Science and Technology, Kumasi, Ghana.
