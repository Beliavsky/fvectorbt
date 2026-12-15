# fvectorbt

**Backtesting and analysis of trading strategies on arrays, in modern Fortran.** This is a
translation of [vectorbt](https://github.com/polakowo/vectorbt) by Oleg Polakow, packaged for
the [Fortran Package Manager](https://fpm.fortran-lang.org). It has no graphics: results are
written as CSV files.

As in vectorbt:

- Data are (rows, columns) arrays. Rows are time steps; columns are assets, or copies of
  assets for other parameter values, so a parameter sweep is one simulation.
- A portfolio is simulated from orders, from entry and exit signals (with stop loss,
  trailing stop and take profit), from holding, or from an order function written by the
  user.
- Its orders give trades, positions, drawdowns, value, returns and vectorbt's statistics.

```
fpm build
fpm test
fpm run --example xvbt
fpm run --example xbench --profile release
```

fvectorbt depends on fffn (the Fortran translation of ffn), found at `../fffn` by
`fpm.toml`, for kinds, dates and CSV reading. Once fffn is on GitHub, replace that path with
its git URL.

## License

vectorbt is licensed under the **Apache License 2.0 with the Commons Clause**. A
translation is a derivative work, so fvectorbt carries the same license (see
[LICENSE](LICENSE) and [NOTICE](NOTICE)).

- **What is allowed:** using, modifying and redistributing it, under the Apache terms.
- **What is not:** selling it. The Commons Clause withholds the right to sell a product or
  service whose value derives substantially from the software. This includes hosting or
  consulting for a fee.

This differs from the MIT-licensed packages it builds on.

## Example

```fortran
use vectorbt
real(kind=dp), allocatable :: close(:, :)     ! (rows, assets)
logical, allocatable :: entries(:, :), exits(:, :)
type(portfolio_t) :: pf

entries = crossed_above(ma(close, 10), ma(close, 50))
exits = crossed_below(ma(close, 10), ma(close, 50))
pf = from_signals(close, flexb(entries), flexb(exits), sl_stop=flex(0.1_dp), &
   sl_trail=flexb(.true.), fees=flex(0.001_dp), init_cash=[10000.0_dp])
call write_stats_csv('stats.csv', pf%stats(), portfolio_stat_names, names)
call pf%write_trades('trades.csv', names, dates)
```

This is the vectorbt code it translates:

```python
fast, slow = vbt.MA.run(close, 10), vbt.MA.run(close, 50)
pf = vbt.Portfolio.from_signals(close, fast.ma_crossed_above(slow), fast.ma_crossed_below(slow),
                                sl_stop=0.1, sl_trail=True, fees=0.001, init_cash=10000, freq="1D")
pf.stats()
```

### Parameters

Parameters that vectorbt broadcasts are flexible arrays: `flex(x)` (real), `flexi(x)`
(integer, such as `size_type` and `direction`) and `flexb(x)` (logical). They take a scalar,
or an array of shape (1,1), (nrow,1), (1,ncol) or (nrow,ncol) that is broadcast to the data.

Enumerations are integer constants named after vectorbt's:

- `size_target_percent` (`SizeType.TargetPercent`)
- `dir_both`
- `opposite_close`
- `stop_exit_stop_market`

Defaults are vectorbt's portfolio settings. For example:

- Initial cash 100.
- `size` infinite: all cash.
- `min_size` 1e-8.
- Direction long only for signals and both for orders.

### Writing an order function

`from_order_func` replaces vectorbt's Numba callbacks with an abstract type. Extend
`order_func_t` and implement `order(c)`, which returns an order for column `c%col` at row
`c%i`. `c` is a `sim_context_t` holding the latest cash, positions, values and returns.
Optional overrides:

- `pre_segment`
- `post_segment`
- `post_order`
- `segment_active`

## Contents

| Module | Contents |
|---|---|
| `vbt_base` | Enumerations, flexible parameters, vectorbt's tolerant comparisons (`is_close`, `add_tol`), percentiles. |
| `vbt_generic` | Shifts and fills, NaN-aware reductions, `describe`, rolling, expanding and exponentially weighted means, standard deviations and extremes, `rolling_apply` with a user function, crossings, range records and drawdown records. |
| `vbt_indicators` | `ma`, `mstd`, `bbands`, `rsi`, `stoch`, `macd`, `true_range`, `atr`, `obv`. |
| `vbt_signals` | `clean_enex`; stop exits on a price (`generate_stop_ex`) or on OHLC bars (`generate_ohlc_stop_ex`); generators driven by a choice function; random signals; ranges between signals; signal ranks; `nth_index`. |
| `vbt_returns` | Returns from values, cumulative and annualized returns, volatility, drawdown, and ratios. The ratios are Sharpe, Sortino, Calmar, omega, information, tail, common sense, Martin and pain, plus capture ratios, alpha and beta, value at risk, conditional VaR and the deflated Sharpe ratio. Also rolling versions of the metrics and vectorbt's returns stats. |
| `vbt_orders` | Orders and their execution. Execution covers fees, fixed fees, slippage, size types, minimum and maximum size, size granularity, partial fills, cash locking, short selling with debt and random rejection. Also order records. |
| `vbt_simulation` | Simulation from orders, from signals and from an order function. Columns can share cash in groups, with default, reversed, random or automatic call sequences (sells first). Signal handling covers accumulation, conflicts between signals, opposite entries, and stops. |
| `vbt_portfolio` | `portfolio_t`, made by `from_orders`, `from_signals`, `from_holding` and `from_order_func`. See the list below. |
| `vectorbt` | Everything above. |

`portfolio_t` provides:

- **Positions and cash:** asset flow, assets, position mask and coverage, cash flow, initial
  cash (also vectorbt's automatic modes), cash, asset value.
- **Value and exposure:** gross and net exposure, value, total profit, final value, total
  return.
- **Returns:** returns, asset returns, and benchmark value and returns.
- **Records:** entry trades, exit trades, positions, drawdowns.
- **Statistics:** `stats` (vectorbt's 26 portfolio statistics) and `returns_stats`.
- **Output:** CSV writers for orders, trades, statistics and matrices.

All of these work per column or per group.

### Not translated

- Plotting, data download (Yahoo, Binance and others) and Telegram messaging.
- The indicator factory, which generates indicator classes from functions, and pandas
  accessors and indexing. Indicators here are plain functions; a parameter sweep is made by
  putting columns side by side, as in `example/xbench.f90`.
- Log records, labels for machine learning, and the row-wise and flexible variants of the
  order-function simulation.
- Numba's random number stream. Random signals, random call sequences and rejection use
  Fortran's `random_number`, so they are not identical to vectorbt's.

Durations in the statistics are in days: rows times `freq`, which defaults to 1. The year
is 365 days, as in vectorbt (`year_freq`).

## Tests

`tools/make_reference.py` runs vectorbt on 10 years of daily prices of AAPL, MSFT and C, and
on derived open, high, low and volume data. It writes the results to `test/reference.txt`:

```
python tools/make_reference.py PATH_TO_vectorbt
```

`fpm test` makes 612 comparisons:

- **Generic functions:** rolling, expanding and exponentially weighted statistics on data
  with gaps, crossings, ranges, drawdowns.
- **Indicators:** the nine indicators.
- **Signals:** cleaning, stop and OHLC stop exits, ranges, ranks.
- **Returns:** 23 return metrics and the returns stats.
- **Portfolios:** 13 portfolios, comparing every order, the value, cash, assets, returns and
  gross exposure, the entry trades, exit trades and positions, and all statistics.

The portfolios cover:

- crossover signals in long-only and both directions
- stop loss with take profit, and trailing stops
- accumulation with size granularity
- long/short signals with percent sizes
- monthly rebalancing to target percentages with shared cash and an automatic call sequence
- random orders with fees, fixed fees and slippage
- cash locking with size limits
- short value orders
- holding
- automatic initial cash
- an order function

All agree within 1e-9 (relative) with vectorbt.

## Speed

`example/xbench.f90` backtests 174 pairs of moving-average windows on 3 stocks: 522 columns
of 2517 days, with fees, and the Sharpe ratio of each. Timings in seconds, in the release
profile:

| | fvectorbt | vectorbt (Numba, compiled) | vectorbt (first call) |
|---|---|---|---|
| Signals | 0.02 | 0.06 | 2.7 |
| Simulation and Sharpe ratios | 0.19 | 0.36 | 5.6 |

Both find the same best pair (10 and 40 days on AAPL, Sharpe 1.644).
