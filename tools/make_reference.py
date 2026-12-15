"""Generate the reference results of vectorbt for the tests of fvectorbt.

Usage:  python tools/make_reference.py PATH_TO_vectorbt

Writes test/reference.txt: lines "name n v1 ... vn" (matrices flattened by column,
NaN as nan) from vectorbt's functions and portfolios on data/test_data.csv (daily
prices of AAPL, MSFT and C, 2004-2014, from ffn's tests) and on the derived data
written to data/ (high, low, volume).
"""
import os
import sys
import warnings

import numpy as np
import pandas as pd

src = sys.argv[1] if len(sys.argv) > 1 else "../vectorbt"
sys.path.insert(0, os.path.abspath(src))
warnings.filterwarnings("ignore")
import vectorbt as vbt  # noqa: E402
from numba import njit  # noqa: E402
from vectorbt.generic import nb as gnb  # noqa: E402
from vectorbt.signals import nb as snb  # noqa: E402
from vectorbt.returns import nb as rnb  # noqa: E402
from vectorbt.portfolio import nb as pnb  # noqa: E402
from vectorbt.portfolio.enums import SizeType, Direction  # noqa: E402

here = os.path.dirname(os.path.abspath(__file__))
root = os.path.join(here, "..")
data_dir = os.path.join(root, "data")
lines = []


def put(name, x):
    a = np.asarray(x, dtype=float)
    a = a.ravel(order="F")
    lines.append(f"{name} {a.size} " + " ".join(repr(float(v)) for v in a))


close_df = pd.read_csv(os.path.join(data_dir, "test_data.csv"), index_col=0, parse_dates=True)
close_df.columns = ["AAPL", "MSFT", "C"]
close = close_df.values
n, m = close.shape
# deterministic high, low and volume
ii = np.arange(n)[:, None]
jj = np.arange(m)[None, :]
high = close * (1 + 0.01 + 0.005 * np.sin(ii * 0.37 + jj))
low = close * (1 - 0.01 - 0.005 * np.cos(ii * 0.29 + jj))
open_ = (high + low) / 2 + (close - (high + low) / 2) * np.sin(ii * 0.11 + jj) * 0.5
volume = 1e6 * (1.5 + np.sin(ii * 0.05 + 2 * jj))
for name, a in (("high", high), ("low", low), ("open", open_), ("volume", volume)):
    pd.DataFrame(a, index=close_df.index, columns=close_df.columns).to_csv(
        os.path.join(data_dir, name + ".csv"), date_format="%Y-%m-%d", float_format="%.17g")
# read back exactly as the Fortran tests do
high = pd.read_csv(os.path.join(data_dir, "high.csv"), index_col=0).values
low = pd.read_csv(os.path.join(data_dir, "low.csv"), index_col=0).values
open_ = pd.read_csv(os.path.join(data_dir, "open.csv"), index_col=0).values
volume = pd.read_csv(os.path.join(data_dir, "volume.csv"), index_col=0).values

# ---------------------------------------------------------------- generic
gaps = close.copy()
gaps[5:9, 0] = np.nan
gaps[100:130, 1] = np.nan
put("g.rolling_mean", gnb.rolling_mean_nb(gaps, 20, minp=15))
put("g.rolling_std", gnb.rolling_std_nb(gaps, 20, minp=15, ddof=1))
put("g.rolling_min", gnb.rolling_min_nb(gaps, 30, minp=10))
put("g.rolling_max", gnb.rolling_max_nb(gaps, 5))
put("g.ewm_mean", gnb.ewm_mean_nb(gaps, 10, minp=5, adjust=False))
put("g.ewm_mean_adj", gnb.ewm_mean_nb(gaps, 10, minp=5, adjust=True))
put("g.ewm_std", gnb.ewm_std_nb(gaps, 10, minp=5, adjust=True, ddof=1))
put("g.expanding_max", gnb.expanding_max_nb(gaps, minp=1))
put("g.expanding_std", gnb.expanding_std_nb(gaps, minp=2, ddof=1))
put("g.diff", gnb.diff_nb(gaps, 2))
put("g.pct_change", gnb.pct_change_nb(gaps, 1))
put("g.ffill", gnb.ffill_nb(gaps))
put("g.bfill", gnb.bfill_nb(gaps))
put("g.nancumsum", gnb.nancumsum_nb(gaps))
put("g.nanstd", gnb.nanstd_nb(gaps, ddof=1))
put("g.nanmedian", gnb.nanmedian_nb(gaps))
fast = gnb.rolling_mean_nb(close, 10, minp=10)
slow = gnb.rolling_mean_nb(close, 50, minp=50)
put("g.crossed_above", gnb.crossed_above_nb(fast, slow))
put("g.crossed_below", gnb.crossed_below_nb(fast, slow, wait=2))
dd = gnb.get_drawdowns_nb(close)
for f in ("col", "peak_idx", "valley_idx", "end_idx", "status"):
    put("g.dd." + f, dd[f])
put("g.dd.valley_val", dd["valley_val"])
rr = gnb.find_ranges_nb(gaps, np.nan)
put("g.ranges.start", rr["start_idx"])
put("g.ranges.end", rr["end_idx"])
put("g.ranges.status", rr["status"])

# ---------------------------------------------------------------- indicators
put("i.ma", vbt.MA.run(close_df, 10).ma.values)
put("i.ema", vbt.MA.run(close_df, 10, ewm=True).ma.values)
put("i.mstd", vbt.MSTD.run(close_df, 20).mstd.values)
bb = vbt.BBANDS.run(close_df, 20, alpha=2)
put("i.bb.upper", bb.upper.values)
put("i.bb.lower", bb.lower.values)
put("i.rsi", vbt.RSI.run(close_df, 14).rsi.values)
put("i.rsi_ewm", vbt.RSI.run(close_df, 14, ewm=True).rsi.values)
st = vbt.STOCH.run(high, low, close, 14, 3)
put("i.stoch.k", st.percent_k.values)
put("i.stoch.d", st.percent_d.values)
mc = vbt.MACD.run(close_df, 12, 26, 9)
put("i.macd", mc.macd.values)
put("i.macd.signal", mc.signal.values)
at = vbt.ATR.run(high, low, close, 14)
put("i.atr.tr", at.tr.values)
put("i.atr", at.atr.values)
put("i.obv", vbt.OBV.run(close, volume).obv.values)

# ---------------------------------------------------------------- signals
entries = gnb.crossed_above_nb(fast, slow)
exits = gnb.crossed_below_nb(fast, slow)
noisy_entries = entries | (np.arange(n)[:, None] % 37 == 0)
ce, cx = snb.clean_enex_nb(noisy_entries, exits, True)
put("s.clean_entries", ce)
put("s.clean_exits", cx)
put("s.stop_ex", snb.generate_stop_ex_nb(entries, close, np.asarray(-0.1), np.asarray(False), 1, True, False, True, True))
put("s.trail_ex", snb.generate_stop_ex_nb(entries, close, np.asarray(-0.1), np.asarray(True), 1, True, False, True, True))
put("s.tp_ex", snb.generate_stop_ex_nb(entries, close, np.asarray(0.15), np.asarray(False), 1, True, False, True, True))
sp = np.full(close.shape, np.nan)
stp = np.full(close.shape, -1)
ox = snb.generate_ohlc_stop_ex_nb(entries, open_, high, low, close, sp, stp, np.asarray(0.08), np.asarray(True),
                                  np.asarray(0.2), np.asarray(False), True, 1, True, False, True, True)
put("s.ohlc_ex", ox)
put("s.ohlc_price", sp)
put("s.ohlc_type", stp)
br = snb.between_two_ranges_nb(entries, exits)
put("s.btr.start", br["start_idx"])
put("s.btr.end", br["end_idx"])
put("s.sig_pos_rank", snb.rank_nb(noisy_entries, None, False, snb.sig_pos_rank_nb, np.full(m, -1), False))
put("s.part_pos_rank", snb.rank_nb(noisy_entries, None, False, snb.part_pos_rank_nb, np.full(m, 0)))
put("s.nth_index", snb.nth_index_nb(entries, 1))
put("s.norm_avg_index", snb.norm_avg_index_nb(entries))

# ---------------------------------------------------------------- returns
rets = gnb.pct_change_nb(close, 1)
bench = rets[:, [1, 1, 1]]
af = 365.0
put("r.cum_returns", rnb.cum_returns_nb(rets, 0.0))
put("r.annualized_return", rnb.annualized_return_nb(rets, af))
put("r.annualized_volatility", rnb.annualized_volatility_nb(rets, af, 2.0, 1))
put("r.max_drawdown", rnb.max_drawdown_nb(rets))
put("r.calmar", rnb.calmar_ratio_nb(rets, af))
put("r.omega", rnb.omega_ratio_nb(rets, af, 0.0, 0.0))
put("r.sharpe", rnb.sharpe_ratio_nb(rets, af, 0.0, 1))
put("r.downside_risk", rnb.downside_risk_nb(rets, af, 0.0))
put("r.sortino", rnb.sortino_ratio_nb(rets, af, 0.0))
put("r.information", rnb.information_ratio_nb(rets, bench, 1))
put("r.beta", rnb.beta_nb(rets, bench))
put("r.alpha", rnb.alpha_nb(rets, bench, af, 0.0))
put("r.tail", rnb.tail_ratio_nb(rets))
put("r.var", rnb.value_at_risk_nb(rets, 0.05))
put("r.cvar", rnb.cond_value_at_risk_nb(rets, 0.05))
put("r.capture", rnb.capture_nb(rets, bench, af))
put("r.up_capture", rnb.up_capture_nb(rets, bench, af))
put("r.down_capture", rnb.down_capture_nb(rets, bench, af))
put("r.ulcer", rnb.ulcer_index_nb(rets))
put("r.martin", rnb.martin_ratio_nb(rets, af, 0.0))
put("r.pain_index", rnb.pain_index_nb(rets))
put("r.pain_ratio", rnb.pain_ratio_nb(rets, af, 0.0))
put("r.rolling_sharpe", rnb.rolling_sharpe_ratio_nb(rets, 60, None, af, 0.0, 1))
rs = pd.DataFrame(rets, index=close_df.index).vbt.returns(freq="1D", benchmark_rets=pd.DataFrame(bench, index=close_df.index)).stats(agg_func=None)
RS = ["Total Return [%]", "Benchmark Return [%]", "Annualized Return [%]", "Annualized Volatility [%]",
      "Max Drawdown [%]", "Max Drawdown Duration", "Sharpe Ratio", "Calmar Ratio", "Omega Ratio",
      "Sortino Ratio", "Skew", "Kurtosis", "Tail Ratio", "Common Sense Ratio", "Value at Risk", "Alpha", "Beta"]


def stat_values(df, names):
    out = []
    for c in range(len(df.index)):
        row = []
        for k in names:
            v = df.iloc[c][k]
            if isinstance(v, pd.Timedelta):
                v = v / pd.Timedelta("1D")
            elif v is pd.NaT or v is None:
                v = np.nan
            row.append(float(v))
        out.append(row)
    return np.array(out).T  # (stats, columns)


put("r.stats", stat_values(rs, RS))

# ---------------------------------------------------------------- portfolios
PS = ["Period", "Start Value", "End Value", "Total Return [%]", "Benchmark Return [%]",
      "Max Gross Exposure [%]", "Total Fees Paid", "Max Drawdown [%]", "Max Drawdown Duration",
      "Total Trades", "Total Closed Trades", "Total Open Trades", "Open Trade PnL", "Win Rate [%]",
      "Best Trade [%]", "Worst Trade [%]", "Avg Winning Trade [%]", "Avg Losing Trade [%]",
      "Avg Winning Trade Duration", "Avg Losing Trade Duration", "Profit Factor", "Expectancy",
      "Sharpe Ratio", "Calmar Ratio", "Omega Ratio", "Sortino Ratio"]


def record(tag, pf, grouped=None):
    o = pf.orders.values
    put(tag + ".o.col", o["col"] + 1)
    put(tag + ".o.idx", o["idx"] + 1)
    put(tag + ".o.size", o["size"])
    put(tag + ".o.price", o["price"])
    put(tag + ".o.fees", o["fees"])
    put(tag + ".o.side", o["side"])
    put(tag + ".value", pf.value().values)
    put(tag + ".cash", pf.cash().values)
    put(tag + ".assets", pf.assets().values)
    put(tag + ".returns", pf.returns().values)
    put(tag + ".gross_exposure", pf.gross_exposure().values)
    put(tag + ".total_profit", np.atleast_1d(pf.total_profit()))
    for kind, tr in (("et", pf.entry_trades), ("xt", pf.exit_trades), ("pos", pf.positions)):
        v = tr.values
        put(f"{tag}.{kind}.col", v["col"] + 1)
        put(f"{tag}.{kind}.size", v["size"])
        put(f"{tag}.{kind}.entry_idx", v["entry_idx"] + 1)
        put(f"{tag}.{kind}.exit_idx", v["exit_idx"] + 1)
        put(f"{tag}.{kind}.entry_price", v["entry_price"])
        put(f"{tag}.{kind}.exit_price", v["exit_price"])
        put(f"{tag}.{kind}.pnl", v["pnl"])
        put(f"{tag}.{kind}.return", v["return"])
        put(f"{tag}.{kind}.status", v["status"])
    s = pf.stats(agg_func=None)
    if isinstance(s, pd.Series):
        s = s.to_frame().T
    put(tag + ".stats", stat_values(s, PS))
    rsx = pf.returns_stats(agg_func=None)
    if isinstance(rsx, pd.Series):
        rsx = rsx.to_frame().T
    put(tag + ".rstats", stat_values(rsx, RS))
    print(tag, len(o), float(np.asarray(pf.final_value()).ravel()[0]))


kw = dict(freq="1D", init_cash=10000.0)
record("p.cross", vbt.Portfolio.from_signals(close_df, entries, exits, fees=0.001, **kw))
record("p.both", vbt.Portfolio.from_signals(close_df, entries, exits, direction="both", fees=0.001,
                                            slippage=0.0005, **kw))
record("p.stops", vbt.Portfolio.from_signals(close_df, entries, exits, open=open_, high=high, low=low,
                                             sl_stop=0.08, tp_stop=0.25, fees=0.001, **kw))
record("p.trail", vbt.Portfolio.from_signals(close_df, entries, exits, open=open_, high=high, low=low,
                                             sl_stop=0.1, sl_trail=True, stop_exit_price="stopmarket",
                                             slippage=0.001, **kw))
size = np.where(np.arange(n)[:, None] % 10 == 0, 10.0, np.nan)
record("p.accum", vbt.Portfolio.from_signals(close_df, noisy_entries, exits, size=size, accumulate=True,
                                             size_granularity=1.0, fixed_fees=1.0, **kw))
record("p.ls", vbt.Portfolio.from_signals(close_df, entries, exits, short_entries=exits, short_exits=entries,
                                          size=0.5, size_type="percent", upon_opposite_entry="close", **kw))
monthly = np.zeros(n, dtype=bool)
monthly[0] = True
monthly[1:] = close_df.index.month[1:] != close_df.index.month[:-1]
tp = np.where(monthly[:, None], 1.0 / 3, np.nan) * np.ones((1, m))
record("p.rebal", vbt.Portfolio.from_orders(close_df, tp, size_type="targetpercent", group_by=True,
                                            cash_sharing=True, call_seq="auto", fees=0.001, **kw))
rng = np.random.RandomState(42)
amounts = np.where(rng.uniform(size=(n, m)) < 0.05, np.round(rng.normal(0, 20, size=(n, m))), np.nan)
pd.DataFrame(amounts, index=close_df.index, columns=close_df.columns).to_csv(
    os.path.join(data_dir, "amounts.csv"), date_format="%Y-%m-%d", float_format="%.17g", na_rep="")
record("p.orders", vbt.Portfolio.from_orders(close_df, amounts, fees=0.002, fixed_fees=0.5, slippage=0.001,
                                             size_granularity=1.0, **kw))
record("p.lock", vbt.Portfolio.from_orders(close_df, amounts * 5, lock_cash=True, min_size=1.0,
                                           max_size=60.0, **kw))
record("p.value", vbt.Portfolio.from_orders(close_df, np.where(monthly[:, None], 1000.0, np.nan) * np.ones((1, m)),
                                            size_type="value", direction="shortonly", **kw))
record("p.hold", vbt.Portfolio.from_holding(close_df, **kw))
record("p.hold_auto", vbt.Portfolio.from_orders(close_df, 10.0, init_cash="auto", freq="1D"))


@njit
def order_func_nb(c, target):
    if c.i % 21 != 0:
        return pnb.order_nothing_nb()
    return pnb.order_nb(size=target, size_type=SizeType.TargetPercent, price=c.close[c.i, c.col], fees=0.001)


record("p.func", vbt.Portfolio.from_order_func(close_df, order_func_nb, 0.3, group_by=True, cash_sharing=True,
                                               **kw))

with open(os.path.join(root, "test", "reference.txt"), "w", newline="\n") as f:
    f.write("\n".join(lines) + "\n")
print(len(lines), "reference lines")
