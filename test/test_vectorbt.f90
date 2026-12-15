!> fvectorbt compared with vectorbt (test/reference.txt, written by
!> tools/make_reference.py)
module test_vbt_mod
use vectorbt
use vbt_test_utils
implicit none
private
public :: flat, flatb, flati, record, target_order_t

!> the order function of the reference: target percent every 21 rows
type, extends(order_func_t) :: target_order_t
   real(kind=dp) :: target = 0.3_dp
contains
   procedure :: order => target_order
end type target_order_t

contains

function target_order(self, c) result(o)
class(target_order_t), intent(inout) :: self
type(sim_context_t), intent(inout) :: c
type(order_t) :: o
if (mod(c%i - 1, 21) /= 0) then
   o = no_order()
else
   o = order_nb(size=self%target, size_type=size_target_percent, price=c%close(c%i, c%col), &
      fees=0.001_dp)
end if
end function target_order

function flat(x) result(v)
real(kind=dp), intent(in) :: x(:, :)
real(kind=dp) :: v(size(x))
v = reshape(x, [size(x)])
end function flat

function flatb(x) result(v)
logical, intent(in) :: x(:, :)
real(kind=dp) :: v(size(x))
v = reshape(merge(1.0_dp, 0.0_dp, x), [size(x)])
end function flatb

function flati(x) result(v)
integer, intent(in) :: x(:)
real(kind=dp) :: v(size(x))
v = real(x, dp)
end function flati

subroutine check_trades(tag, t)
character(len=*), intent(in) :: tag
type(trade_records), intent(in) :: t
call check(tag//'.col', flati(t%col))
call check(tag//'.size', t%size, atol=1.0e-9_dp, rtol=1.0e-9_dp)
call check(tag//'.entry_idx', flati(t%entry_idx))
call check(tag//'.exit_idx', flati(t%exit_idx))
call check(tag//'.entry_price', t%entry_price, atol=1.0e-9_dp, rtol=1.0e-9_dp)
call check(tag//'.exit_price', t%exit_price, atol=1.0e-9_dp, rtol=1.0e-9_dp)
call check(tag//'.pnl', t%pnl, atol=1.0e-7_dp, rtol=1.0e-9_dp)
call check(tag//'.return', t%ret, atol=1.0e-9_dp, rtol=1.0e-9_dp)
call check(tag//'.status', flati(t%status))
end subroutine check_trades

!> compare a portfolio with the reference results tagged tag
subroutine record(tag, pf)
character(len=*), intent(in) :: tag
type(portfolio_t), intent(in) :: pf
call check(tag//'.o.col', flati(pf%orders%col))
call check(tag//'.o.idx', flati(pf%orders%idx))
call check(tag//'.o.size', pf%orders%size, atol=1.0e-9_dp, rtol=1.0e-9_dp)
call check(tag//'.o.price', pf%orders%price, atol=1.0e-9_dp, rtol=1.0e-9_dp)
call check(tag//'.o.fees', pf%orders%fees, atol=1.0e-9_dp, rtol=1.0e-9_dp)
call check(tag//'.o.side', flati(pf%orders%side))
call check(tag//'.value', flat(pf%value()), atol=1.0e-7_dp, rtol=1.0e-9_dp)
call check(tag//'.cash', flat(pf%cash()), atol=1.0e-7_dp, rtol=1.0e-9_dp)
call check(tag//'.assets', flat(pf%assets()), atol=1.0e-9_dp, rtol=1.0e-9_dp)
call check(tag//'.returns', flat(pf%returns()), atol=1.0e-9_dp, rtol=1.0e-8_dp)
call check(tag//'.gross_exposure', flat(pf%gross_exposure()), atol=1.0e-9_dp, rtol=1.0e-8_dp)
call check(tag//'.total_profit', pf%total_profit(), atol=1.0e-7_dp, rtol=1.0e-9_dp)
call check_trades(tag//'.et', pf%entry_trades())
call check_trades(tag//'.xt', pf%exit_trades())
call check_trades(tag//'.pos', pf%positions())
call check(tag//'.stats', flat(pf%stats()), atol=1.0e-8_dp, rtol=1.0e-8_dp)
call check(tag//'.rstats', flat(pf%returns_stats()), atol=1.0e-8_dp, rtol=1.0e-8_dp)
end subroutine record

end module test_vbt_mod

program test_vectorbt
use vectorbt
use ffn, only: read_series_table, tseries, label_len
use vbt_test_utils
use test_vbt_mod
implicit none
real(kind=dp), allocatable :: close(:, :), high(:, :), low(:, :), open(:, :), volume(:, :), &
   gaps(:, :), fast(:, :), slow(:, :), rets(:, :), bench(:, :), m1(:, :), m2(:, :), m3(:, :), &
   tp(:, :), amounts(:, :), sizes(:, :), sp(:, :), v(:)
logical, allocatable :: entries(:, :), exits(:, :), noisy(:, :), ce(:, :), cx(:, :), monthly(:)
integer, allocatable :: dates(:), stp(:, :)
type(drawdown_records) :: dd
type(range_records) :: rr
type(portfolio_t) :: pf
type(target_order_t) :: of
integer :: n, m, i, c
real(kind=dp) :: af

call load_reference()
call read_matrix('data/test_data.csv', close, dates)
call read_matrix('data/high.csv', high)
call read_matrix('data/low.csv', low)
call read_matrix('data/open.csv', open)
call read_matrix('data/volume.csv', volume)
n = size(close, 1)
m = size(close, 2)

! generic
gaps = close
gaps(6:9, 1) = nan()
gaps(101:130, 2) = nan()
call check('g.rolling_mean', flat(rolling_mean(gaps, 20, 15)))
call check('g.rolling_std', flat(rolling_std(gaps, 20, 15, ddof=1)))
call check('g.rolling_min', flat(rolling_min(gaps, 30, 10)))
call check('g.rolling_max', flat(rolling_max(gaps, 5)))
call check('g.ewm_mean', flat(ewm_mean(gaps, 10, 5, .false.)))
call check('g.ewm_mean_adj', flat(ewm_mean(gaps, 10, 5, .true.)))
call check('g.ewm_std', flat(ewm_std(gaps, 10, 5, .true., 1)))
call check('g.expanding_max', flat(expanding_max(gaps, 1)))
call check('g.expanding_std', flat(expanding_std(gaps, 2, 1)))
call check('g.diff', flat(diff(gaps, 2)))
call check('g.pct_change', flat(pct_change(gaps, 1)))
call check('g.ffill', flat(ffill(gaps)))
call check('g.bfill', flat(bfill(gaps)))
call check('g.nancumsum', flat(nancumsum(gaps)))
call check('g.nanstd', nanstd(gaps, 1))
call check('g.nanmedian', nanmedian(gaps))
fast = rolling_mean(close, 10, 10)
slow = rolling_mean(close, 50, 50)
call check('g.crossed_above', flatb(crossed_above(fast, slow)))
call check('g.crossed_below', flatb(crossed_below(fast, slow, wait=2)))
dd = get_drawdowns(close)
call check('g.dd.col', flati(dd%col - 1))
call check('g.dd.peak_idx', flati(dd%peak_idx - 1))
call check('g.dd.valley_idx', flati(dd%valley_idx - 1))
call check('g.dd.end_idx', flati(dd%end_idx - 1))
call check('g.dd.status', flati(dd%status))
call check('g.dd.valley_val', dd%valley_val)
rr = find_ranges(gaps)
call check('g.ranges.start', flati(rr%start_idx - 1))
call check('g.ranges.end', flati(rr%end_idx - 1))
call check('g.ranges.status', flati(rr%status))

! indicators
call check('i.ma', flat(ma(close, 10)))
call check('i.ema', flat(ma(close, 10, ewm=.true.)))
call check('i.mstd', flat(mstd(close, 20)))
call bbands(close, m1, m2, m3, 20, alpha=2.0_dp)
call check('i.bb.upper', flat(m2))
call check('i.bb.lower', flat(m3))
call check('i.rsi', flat(rsi(close, 14)))
call check('i.rsi_ewm', flat(rsi(close, 14, ewm=.true.)))
call stoch(high, low, close, m1, m2, 14, 3)
call check('i.stoch.k', flat(m1))
call check('i.stoch.d', flat(m2))
call macd(close, m1, m2, 12, 26, 9)
call check('i.macd', flat(m1))
call check('i.macd.signal', flat(m2))
call atr(high, low, close, m1, m2, 14)
call check('i.atr.tr', flat(m1))
call check('i.atr', flat(m2))
call check('i.obv', flat(obv(close, volume)), rtol=1.0e-12_dp)

! signals
entries = crossed_above(fast, slow)
exits = crossed_below(fast, slow)
allocate (noisy(n, m))
do i = 1, n
   noisy(i, :) = entries(i, :) .or. mod(i - 1, 37) == 0
end do
call clean_enex(noisy, exits, ce, cx)
call check('s.clean_entries', flatb(ce))
call check('s.clean_exits', flatb(cx))
call check('s.stop_ex', flatb(generate_stop_ex(entries, close, flex(-0.1_dp))))
call check('s.trail_ex', flatb(generate_stop_ex(entries, close, flex(-0.1_dp), flexb(.true.))))
call check('s.tp_ex', flatb(generate_stop_ex(entries, close, flex(0.15_dp))))
call generate_ohlc_stop_ex(entries, open, high, low, close, ce, sp, stp, sl_stop=flex(0.08_dp), &
   sl_trail=flexb(.true.), tp_stop=flex(0.2_dp))
call check('s.ohlc_ex', flatb(ce))
call check('s.ohlc_price', flat(sp))
call check('s.ohlc_type', flat(real(stp, dp)))
rr = between_two_ranges(entries, exits)
call check('s.btr.start', flati(rr%start_idx - 1))
call check('s.btr.end', flati(rr%end_idx - 1))
call check('s.sig_pos_rank', flat(real(sig_pos_rank(noisy), dp)))
call check('s.part_pos_rank', flat(real(part_pos_rank(noisy), dp)))
call check('s.nth_index', flati(nth_index(entries, 1) - 1))
call check('s.norm_avg_index', norm_avg_index(entries))

! returns
rets = pct_change(close)
allocate (bench(n, m))
do c = 1, m
   bench(:, c) = rets(:, 2)
end do
af = 365
call check('r.cum_returns', flat(cum_returns(rets)))
call check('r.annualized_return', [(annualized_return(rets(:, c), af), c=1, m)])
call check('r.annualized_volatility', [(annualized_volatility(rets(:, c), af), c=1, m)])
call check('r.max_drawdown', [(max_drawdown(rets(:, c)), c=1, m)])
call check('r.calmar', [(calmar_ratio(rets(:, c), af), c=1, m)])
call check('r.omega', [(omega_ratio(rets(:, c), af), c=1, m)])
call check('r.sharpe', [(sharpe_ratio(rets(:, c), af), c=1, m)])
call check('r.downside_risk', [(downside_risk(rets(:, c), af), c=1, m)])
call check('r.sortino', [(sortino_ratio(rets(:, c), af), c=1, m)])
call check('r.information', [(information_ratio(rets(:, c), bench(:, c)), c=1, m)])
call check('r.beta', [(beta(rets(:, c), bench(:, c)), c=1, m)])
call check('r.alpha', [(alpha(rets(:, c), bench(:, c), af), c=1, m)])
call check('r.tail', [(tail_ratio(rets(:, c)), c=1, m)])
call check('r.var', [(value_at_risk(rets(:, c)), c=1, m)])
call check('r.cvar', [(cond_value_at_risk(rets(:, c)), c=1, m)])
call check('r.capture', [(capture(rets(:, c), bench(:, c), af), c=1, m)])
call check('r.up_capture', [(up_capture(rets(:, c), bench(:, c), af), c=1, m)])
call check('r.down_capture', [(down_capture(rets(:, c), bench(:, c), af), c=1, m)])
call check('r.ulcer', [(ulcer_index(rets(:, c)), c=1, m)])
call check('r.martin', [(martin_ratio(rets(:, c), af), c=1, m)])
call check('r.pain_index', [(pain_index(rets(:, c)), c=1, m)])
call check('r.pain_ratio', [(pain_ratio(rets(:, c), af), c=1, m)])
call check('r.rolling_sharpe', flat(rolling_metric(rets, 'sharpe_ratio', 60, ann_factor=af)))
call check('r.stats', flat(returns_stats(rets, bench, af)), atol=1.0e-9_dp, rtol=1.0e-9_dp)

! portfolios
pf = from_signals(close, flexb(entries), flexb(exits), fees=flex(0.001_dp), init_cash=[10000.0_dp])
call record('p.cross', pf)
pf = from_signals(close, flexb(entries), flexb(exits), direction=flexi(dir_both), &
   fees=flex(0.001_dp), slippage=flex(0.0005_dp), init_cash=[10000.0_dp])
call record('p.both', pf)
pf = from_signals(close, flexb(entries), flexb(exits), open=flex(open), high=flex(high), &
   low=flex(low), sl_stop=flex(0.08_dp), tp_stop=flex(0.25_dp), fees=flex(0.001_dp), &
   init_cash=[10000.0_dp])
call record('p.stops', pf)
pf = from_signals(close, flexb(entries), flexb(exits), open=flex(open), high=flex(high), &
   low=flex(low), sl_stop=flex(0.1_dp), sl_trail=flexb(.true.), &
   stop_exit_price=flexi(stop_exit_stop_market), slippage=flex(0.001_dp), init_cash=[10000.0_dp])
call record('p.trail', pf)
allocate (sizes(n, 1))
do i = 1, n
   sizes(i, 1) = merge(10.0_dp, nan(), mod(i - 1, 10) == 0)
end do
pf = from_signals(close, flexb(noisy), flexb(exits), size=flex(sizes), &
   accumulate=flexi(accumulate_both), size_granularity=flex(1.0_dp), fixed_fees=flex(1.0_dp), &
   init_cash=[10000.0_dp])
call record('p.accum', pf)
pf = from_signals(close, flexb(entries), flexb(exits), short_entries=flexb(exits), &
   short_exits=flexb(entries), size=flex(0.5_dp), size_type=flexi(size_percent), &
   upon_opposite_entry=flexi(opposite_close), init_cash=[10000.0_dp])
call record('p.ls', pf)
allocate (monthly(n))
monthly(1) = .true.
do i = 2, n
   monthly(i) = month_of(dates(i)) /= month_of(dates(i - 1))
end do
allocate (tp(n, 1))
tp(:, 1) = merge(1.0_dp/3, nan(), monthly)
pf = from_orders(close, size=flex(tp), size_type=flexi(size_target_percent), cash_sharing=.true., &
   call_seq_type=call_seq_auto, fees=flex(0.001_dp), init_cash=[10000.0_dp])
call record('p.rebal', pf)
call read_matrix('data/amounts.csv', amounts)
pf = from_orders(close, size=flex(amounts), fees=flex(0.002_dp), fixed_fees=flex(0.5_dp), &
   slippage=flex(0.001_dp), size_granularity=flex(1.0_dp), init_cash=[10000.0_dp])
call record('p.orders', pf)
pf = from_orders(close, size=flex(5*amounts), lock_cash=flexb(.true.), min_size=flex(1.0_dp), &
   max_size=flex(60.0_dp), init_cash=[10000.0_dp])
call record('p.lock', pf)
tp(:, 1) = merge(1000.0_dp, nan(), monthly)
pf = from_orders(close, size=flex(tp), size_type=flexi(size_value), direction=flexi(dir_short_only), &
   init_cash=[10000.0_dp])
call record('p.value', pf)
pf = from_holding(close, init_cash=[10000.0_dp])
call record('p.hold', pf)
pf = from_orders(close, size=flex(10.0_dp), init_cash_mode=init_cash_auto)
call record('p.hold_auto', pf)
of = target_order_t()
pf = from_order_func(close, of, init_cash=[10000.0_dp], cash_sharing=.true.)
call record('p.func', pf)

call finish_tests()

contains

integer function month_of(d)
use ffn, only: date_to_ymd
integer, intent(in) :: d
integer :: y, dd2
call date_to_ymd(d, y, month_of, dd2)
end function month_of

subroutine read_matrix(path, x, d)
character(len=*), intent(in) :: path
real(kind=dp), allocatable, intent(out) :: x(:, :)
integer, allocatable, intent(out), optional :: d(:)
character(len=label_len), allocatable :: names(:)
type(tseries), allocatable :: s(:)
integer :: k
call read_series_table(path, names, s)
allocate (x(size(s(1)%values), size(s)))
do k = 1, size(s)
   x(:, k) = s(k)%values
end do
if (present(d)) d = s(1)%dates
end subroutine read_matrix

end program test_vectorbt
