<!-- README.md is generated from README.Rmd. Edit README.Rmd, install the package,
     then run: Rscript data-raw/build_readme.R -->

# hierCP

**Find when your numbers suddenly changed, then make forecasts that add up.**

hierCP is an R package for data collected in parts and as a total: shops and a
company, clinics and a country, districts and a region.

**On this page:** [The problem](#the-problem) |
[Installation](#installation) |
[Example](#example) |
[Your own data](#using-your-own-data) |
[Which function do I need?](#which-function-do-i-need) |
[Guide to every function](#guide-to-every-function) |
[Words explained](#words-used-in-the-help-pages)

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
#>   series      MASE     RMSSE      AMSE
#> 1  Accra 0.7863147 0.7508853 0.0565565
#> 2 Kumasi 0.7268691 0.6615935 0.1779830
#> 3 Tamale 0.7839574 0.8508586 0.6198127
#> 4  Total 0.7523126 0.6753626 0.5148462
```

## What to keep in mind

- hierCP tells you **when** something changed, not **why**.
- It cannot predict a future shock.
- Seasonal data need about 10 years of months. The seasonal pattern must stay the
  same size over time.
- Finding changes does not always improve forecasts. In the seat belt example it
  made little difference.
- It gives single forecasts, without prediction intervals.

## Which function do I need?

**Most people need only three:** `new_hierarchy()`, `fit_forecast()` and
`rolling_origin()`. The others do one step at a time, when you want more control.

| I want to... | Use |
|---|---|
| Say how my series add up | `new_hierarchy()` |
| Do everything: find changes, forecast, make it add up | `fit_forecast()` |
| Test how good the forecasts are | `rolling_origin()` |
| Only find the changes | `detect_cp_window()` for one series, `detect_cp_independent()` for all |
| Use the total to help find changes in the parts | `detect_cp_topdown()` |
| Remove a seasonal pattern | `deseasonalise()` |
| Get fewer or more changes | `cp_penalty()` |
| Make forecasts from elsewhere add up | `reconcile_forecasts()` |
| Draw a series with its changes | `plot_series_cps()` |

## Guide to every function

The examples continue from the shops [example](#example) above, so run that first.
For all options of a function, open its help page, for example `?fit_forecast`.

### 1. Describe your data

**`new_hierarchy()`** records which series add up to which. You need it once, at
the start. `S` has one row per series and one column per bottom series, with a 1
where the bottom series is part of the row. `levels` is 0 for the top and higher
further down. With a middle level, for example two regions:

```r
S2 <- rbind(diag(3),      # Accra, Kumasi, Tamale
            c(1, 0, 0),   # South = Accra
            c(0, 1, 1),   # North = Kumasi + Tamale
            1)            # Total
regions <- new_hierarchy(S2, levels = c(2, 2, 2, 1, 1, 0),
                         series_names = c(names(sales), "South", "North", "Total"))
```

**`plot_hierarchy()`** draws which bottom series belong to which row, to check
that you described it correctly: `plot_hierarchy(regions)`.

### 2. Do everything at once

**`fit_forecast()`** finds the changes, forecasts each series and makes the
forecasts add up. Its result is a list:

| Part | What it is |
|---|---|
| `fit$taus` | The changes found in each series |
| `fit$ytilde` | **The final forecasts,** one row per future period |
| `fit$base` | The forecasts before they were made to add up |
| `fit$models` | The forecasting model used for each series |

These are the options you are most likely to change:

| Option | Choices |
|---|---|
| `h` | How many periods ahead to forecast |
| `period` | Length of the seasonal cycle: 12 for monthly data, 4 for quarterly |
| `cost` | The kind of change to look for: `"mean"` (level), `"gaussian"` (level or spread) or `"trend"` (level or slope) |
| `strategy` | How to look: `"independent"` (each series alone, the default), `"topdown"`, `"bottomup"`, `"coupled"`, or `"none"` to ignore changes |
| `base_model` | How to forecast: `"arima"` (default), `"mean"` (average since the last change) or `"xgboost"` |
| `reconciliation` | How to make it add up: `"sum"` (add the parts, the default), `"ols"`, `"wls_struct"`, `"wls_var"`, `"mint"`, `"structured"`, or `"none"` |
| `betas` | How strong the evidence for a change must be; see `cp_penalty()` |

```r
fit2 <- fit_forecast(Y, hier, h = 3, base_model = "mean", reconciliation = "mint")
round(fit2$ytilde)
#>      Accra Kumasi Tamale Total
#> [1,]   101     56     53   209
#> [2,]   101     56     53   209
#> [3,]   101     56     53   209
```

### 3. Find changes

**`detect_cp_window()`** finds the changes in one series. Each number is the last
observation before a change.

```r
kumasi <- Y[, "Kumasi"]
detect_cp_window(kumasi)
#> [1] 40
```

**`plot_series_cps()`** draws them.

```r
plot_series_cps(kumasi, detect_cp_window(kumasi), title = "Sales in Kumasi")
```

![Sales in Kumasi with a dashed line at the drop after month 40](man/figures/README-kumasi-1.png)

Four functions search all series. They differ in what the series may learn from
each other:

| Function | How it works | When to use it |
|---|---|---|
| `detect_cp_independent()` | Each series on its own | **Start here** |
| `detect_cp_topdown()` | Prefers changes near those in the total | You expect the same event to affect most parts |
| `detect_cp_bottomup()` | Prefers changes near those in the parts | Rarely: in our tests it differed little from the first |
| `detect_cp_coupled()` | All series together | As for top-down |

```r
found <- detect_cp_topdown(Y, hier)
names(found) <- hier$names
str(found)
#> List of 4
#>  $ Accra : int(0) 
#>  $ Kumasi: int 40
#>  $ Tamale: int(0) 
#>  $ Total : int 40
```

Here the false alarm in Tamale is gone: a change in a part that is not at the same
time as one in the total needs stronger evidence. The price is that a real change
in only one part is missed more often.

**`deseasonalise()`** removes a repeating pattern, so that it is not mistaken for
changes. `fit_forecast()` does this for you if you give `period`.

```r
set.seed(1)
monthly <- 100 + 10 * sin(2 * pi * (1:120) / 12) + rnorm(120, sd = 2) # no change
length(detect_cp_window(monthly))                              # false alarms
#> [1] 19
length(detect_cp_window(deseasonalise(monthly, 12)$adjusted))  # after removing it
#> [1] 0
```

**`cp_penalty()`** sets how strong the evidence for a change must be. A higher
`multiplier` (2.5 by default, 3 for the other costs) gives fewer changes. Set
`autocorrelation = TRUE` if each period resembles the one before.

```r
detect_cp_window(kumasi, beta = cp_penalty(kumasi, multiplier = 5))
#> [1] 40
```

It uses **`noise_variance()`**, the size of the random ups and downs, and
**`noise_ar1()`**, how much each period resembles the one before (0 is not at all).

### 4. Forecast one series

**`last_segment()`** gives the data after the last change, and
**`base_forecast_last_segment()`** forecasts from it.

```r
recent <- last_segment(kumasi, detect_cp_window(kumasi))
as.numeric(round(base_forecast_last_segment(recent, h = 3, model = "mean"), 1))
#> [1] 55.6 55.6 55.6
```

It chooses between these models, which you can also call yourself:

| Function | Model | Good to know |
|---|---|---|
| `arima_lastseg_forecast()` | ARIMA | The default; adapts to trends and slow changes |
| `gm11_fit()`, then `gm11_forecast()` | GM(1,1) grey model | For very short, positive series that grow or shrink steadily |
| `xgboost_forecast()` | XGBoost | Needs the xgboost package and more data; cannot follow a trend beyond past values |

### 5. Make forecasts add up

**`reconcile()`** adds the forecasts of the parts to give the total.
**`coherence_ok()`** checks that forecasts add up.

```r
reconcile(rbind(c(100, 80, 50)), S)
#>      [,1] [,2] [,3] [,4]
#> [1,]  100   80   50  230
coherence_ok(rbind(c(100, 80, 50, 260)), S)   # 230 is not 260
#> [1] FALSE
```

**`reconcile_forecasts()`** is for when you also have a forecast of the total. It
adjusts all of them to agree. This is the problem from the start of this page:

```r
reconcile_forecasts(rbind(c(100, 80, 50, 260)), S, method = "ols")
#>       [,1] [,2] [,3]  [,4]
#> [1,] 107.5 87.5 57.5 252.5
```

Now the parts and the total agree: 107.5 + 87.5 + 57.5 = 252.5. Methods `"wls_var"`
and `"mint_shrink"` trust the more accurate forecasts more, and need past errors
(`residuals`). `reconcile_ols()` is a shortcut for `method = "ols"`.

**`structured_fit()`** fits simple forecasting models to all parts together, so
that the total is also predicted well. It did not improve forecasts in our tests;
it is there for research.

### 6. Check the results

**`rolling_origin()`** goes back in time, forecasts, and compares with what
happened, several times. Compare settings with it, for example with and without
changes:

```r
with_changes <- rolling_origin(Y, hier, h = 3, initial = 45)$accuracy
without <- rolling_origin(Y, hier, h = 3, initial = 45, strategy = "none")$accuracy
data.frame(series = with_changes$series, with_changes = round(with_changes$MASE, 2),
           without = round(without$MASE, 2))
#>   series with_changes without
#> 1  Accra         0.79    0.79
#> 2 Kumasi         0.73    0.77
#> 3 Tamale         0.78    0.78
#> 4  Total         0.75    0.80
```

Lower is better. The error measures can also be used alone:

| Function | Tells you |
|---|---|
| `MASE()` | The typical size of the errors |
| `RMSSE()` | The same, but large errors count more |
| `AMSE()` | Whether forecasts are too high or too low on average (0 is best) |
| `cp_accuracy()` | How well the changes found match the true ones, if you know them |

**`sim_hier_data()`** makes up data with changes you choose, to try things out:

```r
sim <- sim_hier_data(Tn = 100, nb = 2, cps_bottom = list(60, integer(0)), seed = 1)
detect_cp_window(sim$Y[, 1])   # the true change is at 60
#> [1] 60
```

### 7. Building blocks

You will probably not need these. They are for people who extend the package.

| Function | Purpose |
|---|---|
| `segment_cost_mean()`, `segment_cost_gaussian()`, `segment_cost_trend()` | How badly a level, a level and spread, or a line fits part of a series |
| `segment_cost_mean_fast()`, `segment_cost_gaussian_fast()` | The same from cumulative sums |
| `misalignment_R()` | How far apart two sets of changes are |
| `get_parent_child_map()` | Which series are directly above and below each other |
| `H_from_S()` | The rows of `S` for the totals only |
| `ensure_colnames()` | Gives a table column names |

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
