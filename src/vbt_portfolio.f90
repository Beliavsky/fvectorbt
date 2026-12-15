!> Portfolios of vectorbt (vectorbt.portfolio.base): simulation from orders, signals,
!> holding or an order function; orders, entry and exit trades and positions;
!> assets, cash, value and returns per column or group; drawdowns and statistics;
!> CSV output.
module vbt_portfolio
use vbt_base
use vbt_orders
use vbt_simulation
use vbt_generic, only: ffill, bfill, drawdown_records, get_drawdowns, range_duration, sum_grouped
use vbt_returns, only: returns_from_value, cum_returns_final, sharpe_ratio, calmar_ratio, &
   omega_ratio, sortino_ratio, get_return, returns_stats, returns_stat_names, n_returns_stats
use ffn, only: date_str
implicit none
private
public :: trade_records, get_entry_trades, get_exit_trades, get_positions, winning_streak, &
   losing_streak, portfolio_t, from_orders, from_signals, from_holding, from_order_func, &
   n_portfolio_stats, portfolio_stat_names, write_matrix_csv, write_stats_csv

!> trade records (vectorbt's trade_dt): entry and exit trades and positions;
!> indices are 1-based; exit_idx is the last row for open trades
type :: trade_records
   integer, allocatable :: id(:), col(:), entry_idx(:), exit_idx(:), direction(:), status(:), &
      parent_id(:)
   real(kind=dp), allocatable :: size(:), entry_price(:), entry_fees(:), exit_price(:), &
      exit_fees(:), pnl(:), ret(:)
contains
   procedure :: n => trades_n
   procedure :: duration => trades_duration
end type trade_records

integer, parameter :: n_portfolio_stats = 26
character(len=28), parameter :: portfolio_stat_names(n_portfolio_stats) = [character(len=28) :: &
   'Period', 'Start Value', 'End Value', 'Total Return [%]', 'Benchmark Return [%]', &
   'Max Gross Exposure [%]', 'Total Fees Paid', 'Max Drawdown [%]', 'Max Drawdown Duration', &
   'Total Trades', 'Total Closed Trades', 'Total Open Trades', 'Open Trade PnL', &
   'Win Rate [%]', 'Best Trade [%]', 'Worst Trade [%]', 'Avg Winning Trade [%]', &
   'Avg Losing Trade [%]', 'Avg Winning Trade Duration', 'Avg Losing Trade Duration', &
   'Profit Factor', 'Expectancy', 'Sharpe Ratio', 'Calmar Ratio', 'Omega Ratio', 'Sortino Ratio']

!> a simulated portfolio
type :: portfolio_t
   real(kind=dp), allocatable :: close(:, :)
   type(order_records) :: orders
   real(kind=dp), allocatable :: init_cash_in(:)  !< per group with cash sharing, else per column
   integer :: init_cash_mode = -1                 !< init_cash_auto, init_cash_auto_align or -1
   logical :: cash_sharing = .false.
   integer, allocatable :: group_lens(:)          !< grouping of the columns
   integer, allocatable :: call_seq(:, :)
   real(kind=dp) :: freq = 1.0_dp                 !< days per row
   real(kind=dp) :: year_freq = 365.0_dp          !< days per year
   integer :: trades_type = trades_exit
   logical :: fillna_close = .true.
contains
   procedure :: nrow => pf_nrow
   procedure :: ncol => pf_ncol
   procedure :: ngroup => pf_ngroup
   procedure :: is_grouped => pf_is_grouped
   procedure :: ann_factor => pf_ann_factor
   procedure :: filled_close => pf_filled_close
   procedure :: asset_flow => pf_asset_flow
   procedure :: assets => pf_assets
   procedure :: position_mask => pf_position_mask
   procedure :: position_coverage => pf_position_coverage
   procedure :: cash_flow => pf_cash_flow
   procedure :: init_cash => pf_init_cash
   procedure :: cash => pf_cash
   procedure :: asset_value => pf_asset_value
   procedure :: gross_exposure => pf_gross_exposure
   procedure :: net_exposure => pf_net_exposure
   procedure :: value => pf_value
   procedure :: total_profit => pf_total_profit
   procedure :: final_value => pf_final_value
   procedure :: total_return => pf_total_return
   procedure :: returns => pf_returns
   procedure :: asset_returns => pf_asset_returns
   procedure :: benchmark_value => pf_benchmark_value
   procedure :: benchmark_returns => pf_benchmark_returns
   procedure :: total_benchmark_return => pf_total_benchmark_return
   procedure :: entry_trades => pf_entry_trades
   procedure :: exit_trades => pf_exit_trades
   procedure :: positions => pf_positions
   procedure :: trades => pf_trades
   procedure :: drawdowns => pf_drawdowns
   procedure :: stats => pf_stats
   procedure :: returns_stats => pf_returns_stats
   procedure :: write_orders => pf_write_orders
   procedure :: write_trades => pf_write_trades
end type portfolio_t

contains

!-----------------------------------------------------------------------------
! trades
!-----------------------------------------------------------------------------

pure integer function trades_n(self)
class(trade_records), intent(in) :: self
trades_n = 0
if (allocated(self%id)) trades_n = size(self%id)
end function trades_n

!> durations in rows: exit - entry, plus one for open trades
function trades_duration(self) result(d)
class(trade_records), intent(in) :: self
integer :: d(self%n())
d = range_duration(self%entry_idx, self%exit_idx, self%status)
end function trades_duration

subroutine alloc_trades(t, n)
type(trade_records), intent(out) :: t
integer, intent(in) :: n
allocate (t%id(n), t%col(n), t%entry_idx(n), t%exit_idx(n), t%direction(n), t%status(n), &
   t%parent_id(n), t%size(n), t%entry_price(n), t%entry_fees(n), t%exit_price(n), t%exit_fees(n), &
   t%pnl(n), t%ret(n))
end subroutine alloc_trades

subroutine trim_trades(t, n)
type(trade_records), intent(inout) :: t
integer, intent(in) :: n
t%id = t%id(1:n); t%col = t%col(1:n); t%entry_idx = t%entry_idx(1:n); t%exit_idx = t%exit_idx(1:n)
t%direction = t%direction(1:n); t%status = t%status(1:n); t%parent_id = t%parent_id(1:n)
t%size = t%size(1:n); t%entry_price = t%entry_price(1:n); t%entry_fees = t%entry_fees(1:n)
t%exit_price = t%exit_price(1:n); t%exit_fees = t%exit_fees(1:n); t%pnl = t%pnl(1:n)
t%ret = t%ret(1:n)
end subroutine trim_trades

subroutine fill_trade(t, k, col, size, entry_idx, entry_price, entry_fees, exit_idx, exit_price, &
   exit_fees, direction, status, parent_id)
type(trade_records), intent(inout) :: t
integer, intent(in) :: k, col, entry_idx, exit_idx, direction, status, parent_id
real(kind=dp), intent(in) :: size, entry_price, entry_fees, exit_price, exit_fees
t%id(k) = k
t%col(k) = col
t%size(k) = size
t%entry_idx(k) = entry_idx
t%entry_price(k) = entry_price
t%entry_fees(k) = entry_fees
t%exit_idx(k) = exit_idx
t%exit_price(k) = exit_price
t%exit_fees(k) = exit_fees
t%direction(k) = direction
t%status(k) = status
t%parent_id(k) = parent_id
call get_trade_stats(size, entry_price, entry_fees, exit_price, exit_fees, direction, t%pnl(k), t%ret(k))
end subroutine fill_trade

!> entry trades: each entry order of a position, with its share of the exits
function get_entry_trades(o, close) result(t)
type(order_records), intent(in) :: o
real(kind=dp), intent(in) :: close(:, :)
type(trade_records) :: t
integer, allocatable :: idx(:), start(:), len(:)
integer :: col, c, k, n, parent_id, first_c, last_c, direction, nrow
real(kind=dp) :: entry_size_sum, entry_gross_sum, entry_fees_sum, exit_size_sum, exit_gross_sum, &
   exit_fees_sum, first_entry_size, first_entry_fees, remaining
logical :: in_position
nrow = size(close, 1)
call alloc_trades(t, 2*o%n + 1)
call col_order_index(o%col, size(close, 2), idx, start, len)
n = 0
parent_id = 0
direction = trade_long
first_c = 1
entry_size_sum = 0; entry_gross_sum = 0; entry_fees_sum = 0
exit_size_sum = 0; exit_gross_sum = 0; exit_fees_sum = 0
first_entry_size = 0; first_entry_fees = 0
do col = 1, size(close, 2)
   if (len(col) == 0) cycle
   in_position = .false.
   do c = 1, len(col)
      k = idx(start(col) + c - 1)
      if (o%size(k) <= 0) call vbt_error('Found order with size 0 or less')
      if (o%price(k) <= 0) call vbt_error('Found order with price 0 or less')
      if (.not. in_position) then
         first_c = c
         in_position = .true.
         parent_id = parent_id + 1
         direction = merge(trade_long, trade_short, o%side(k) == side_buy)
         entry_size_sum = 0; entry_gross_sum = 0; entry_fees_sum = 0
         exit_size_sum = 0; exit_gross_sum = 0; exit_fees_sum = 0
         first_entry_size = o%size(k)
         first_entry_fees = o%fees(k)
      end if
      if (is_entry_side(direction, o%side(k))) then
         entry_size_sum = entry_size_sum + o%size(k)
         entry_gross_sum = entry_gross_sum + o%size(k)*o%price(k)
         entry_fees_sum = entry_fees_sum + o%fees(k)
      else
         if (is_close(exit_size_sum + o%size(k), entry_size_sum)) then
            last_c = c
            in_position = .false.
            exit_size_sum = entry_size_sum
            exit_gross_sum = exit_gross_sum + o%size(k)*o%price(k)
            exit_fees_sum = exit_fees_sum + o%fees(k)
            call fill_entries(o%idx(k), trade_closed)
         else if (is_less(exit_size_sum + o%size(k), entry_size_sum)) then
            exit_size_sum = exit_size_sum + o%size(k)
            exit_gross_sum = exit_gross_sum + o%size(k)*o%price(k)
            exit_fees_sum = exit_fees_sum + o%fees(k)
         else
            last_c = c
            remaining = add_tol(entry_size_sum, -exit_size_sum)
            exit_size_sum = entry_size_sum
            exit_gross_sum = exit_gross_sum + remaining*o%price(k)
            exit_fees_sum = exit_fees_sum + remaining/o%size(k)*o%fees(k)
            call fill_entries(o%idx(k), trade_closed)
            first_c = c
            parent_id = parent_id + 1
            direction = merge(trade_long, trade_short, o%side(k) == side_buy)
            entry_size_sum = add_tol(o%size(k), -remaining)
            entry_gross_sum = entry_size_sum*o%price(k)
            entry_fees_sum = entry_size_sum/o%size(k)*o%fees(k)
            first_entry_size = entry_size_sum
            first_entry_fees = entry_fees_sum
            exit_size_sum = 0; exit_gross_sum = 0; exit_fees_sum = 0
         end if
      end if
   end do
   if (in_position .and. is_less(exit_size_sum, entry_size_sum)) then
      last_c = len(col)
      remaining = add_tol(entry_size_sum, -exit_size_sum)
      exit_size_sum = entry_size_sum
      exit_gross_sum = exit_gross_sum + remaining*close(nrow, col)
      call fill_entries(nrow, trade_open)
   end if
end do
call trim_trades(t, n)
contains
subroutine fill_entries(exit_idx, status)
integer, intent(in) :: exit_idx, status
integer :: cc, kk
real(kind=dp) :: es, ef
do cc = first_c, last_c
   kk = idx(start(col) + cc - 1)
   if (.not. is_entry_side(direction, o%side(kk))) cycle
   if (cc == first_c) then
      es = first_entry_size
      ef = first_entry_fees
   else
      es = o%size(kk)
      ef = o%fees(kk)
   end if
   n = n + 1
   call fill_trade(t, n, col, es, o%idx(kk), o%price(kk), ef, exit_idx, &
      exit_gross_sum/exit_size_sum, es/exit_size_sum*exit_fees_sum, direction, status, parent_id)
end do
end subroutine fill_entries
end function get_entry_trades

logical function is_entry_side(direction, side)
integer, intent(in) :: direction, side
is_entry_side = (direction == trade_long .and. side == side_buy) .or. &
   (direction == trade_short .and. side == side_sell)
end function is_entry_side

!> exit trades: each exit order, with the matching share of the entries
function get_exit_trades(o, close) result(t)
type(order_records), intent(in) :: o
real(kind=dp), intent(in) :: close(:, :)
type(trade_records) :: t
integer, allocatable :: idx(:), start(:), len(:)
integer :: col, c, k, n, parent_id, entry_idx, direction, nrow
real(kind=dp) :: entry_size_sum, entry_gross_sum, entry_fees_sum, exit_size, entry_price, &
   frac, cl_exit_size, cl_exit_fees
logical :: in_position
nrow = size(close, 1)
call alloc_trades(t, 2*o%n + 1)
call col_order_index(o%col, size(close, 2), idx, start, len)
n = 0
parent_id = 0
entry_idx = 0
direction = trade_long
entry_size_sum = 0; entry_gross_sum = 0; entry_fees_sum = 0
do col = 1, size(close, 2)
   if (len(col) == 0) cycle
   in_position = .false.
   do c = 1, len(col)
      k = idx(start(col) + c - 1)
      if (o%size(k) <= 0) call vbt_error('Found order with size 0 or less')
      if (o%price(k) <= 0) call vbt_error('Found order with price 0 or less')
      if (.not. in_position) then
         in_position = .true.
         entry_idx = o%idx(k)
         direction = merge(trade_long, trade_short, o%side(k) == side_buy)
         parent_id = parent_id + 1
         entry_size_sum = 0; entry_gross_sum = 0; entry_fees_sum = 0
      end if
      if (is_entry_side(direction, o%side(k))) then
         entry_size_sum = entry_size_sum + o%size(k)
         entry_gross_sum = entry_gross_sum + o%size(k)*o%price(k)
         entry_fees_sum = entry_fees_sum + o%fees(k)
      else if (is_close_or_less(o%size(k), entry_size_sum)) then
         if (is_close(o%size(k), entry_size_sum)) then
            exit_size = entry_size_sum
         else
            exit_size = o%size(k)
         end if
         entry_price = entry_gross_sum/entry_size_sum
         frac = exit_size/entry_size_sum
         n = n + 1
         call fill_trade(t, n, col, exit_size, entry_idx, entry_price, frac*entry_fees_sum, o%idx(k), &
            o%price(k), o%fees(k), direction, trade_closed, parent_id)
         if (is_close(o%size(k), entry_size_sum)) then
            entry_idx = 0
            direction = -1
            in_position = .false.
         else
            frac = (entry_size_sum - o%size(k))/entry_size_sum
            entry_size_sum = entry_size_sum*frac
            entry_gross_sum = entry_gross_sum*frac
            entry_fees_sum = entry_fees_sum*frac
         end if
      else
         cl_exit_size = entry_size_sum
         cl_exit_fees = cl_exit_size/o%size(k)*o%fees(k)
         entry_price = entry_gross_sum/entry_size_sum
         n = n + 1
         call fill_trade(t, n, col, cl_exit_size, entry_idx, entry_price, entry_fees_sum, o%idx(k), &
            o%price(k), cl_exit_fees, direction, trade_closed, parent_id)
         entry_size_sum = o%size(k) - cl_exit_size
         entry_gross_sum = entry_size_sum*o%price(k)
         entry_fees_sum = o%fees(k) - cl_exit_fees
         entry_idx = o%idx(k)
         if (direction == trade_long) then
            direction = trade_short
         else
            direction = trade_long
         end if
         parent_id = parent_id + 1
      end if
   end do
   if (in_position .and. is_less(-entry_size_sum, 0.0_dp)) then
      n = n + 1
      call fill_trade(t, n, col, entry_size_sum, entry_idx, entry_gross_sum/entry_size_sum, &
         entry_fees_sum, nrow, close(nrow, col), 0.0_dp, direction, trade_open, parent_id)
   end if
end do
call trim_trades(t, n)
end function get_exit_trades

!> positions: the trades of each position (same parent_id) merged
function get_positions(tr) result(p)
type(trade_records), intent(in) :: tr
type(trade_records) :: p
integer :: n, k, from
call alloc_trades(p, tr%n())
n = 0
from = 1
do k = 1, tr%n()
   if (k == tr%n()) then
      call merge_range(from, k)
   else if (tr%parent_id(k + 1) /= tr%parent_id(k) .or. tr%col(k + 1) /= tr%col(k)) then
      call merge_range(from, k)
      from = k + 1
   end if
end do
call trim_trades(p, n)
contains
subroutine merge_range(a, b)
integer, intent(in) :: a, b
real(kind=dp) :: s, ep, xp
n = n + 1
if (a == b) then
   call fill_trade(p, n, tr%col(a), tr%size(a), tr%entry_idx(a), tr%entry_price(a), &
      tr%entry_fees(a), tr%exit_idx(a), tr%exit_price(a), tr%exit_fees(a), tr%direction(a), &
      tr%status(a), n)
   p%pnl(n) = tr%pnl(a)
   p%ret(n) = tr%ret(a)
   return
end if
s = sum(tr%size(a:b))
ep = sum(tr%size(a:b)*tr%entry_price(a:b))/s
xp = sum(tr%size(a:b)*tr%exit_price(a:b))/s
call fill_trade(p, n, tr%col(a), s, tr%entry_idx(a), ep, sum(tr%entry_fees(a:b)), tr%exit_idx(b), &
   xp, sum(tr%exit_fees(a:b)), tr%direction(b), tr%status(b), n)
end subroutine merge_range
end function get_positions

!> the number of consecutive winning trades up to each trade
function winning_streak(t) result(s)
type(trade_records), intent(in) :: t
integer :: s(t%n())
integer :: k, r
r = 0
do k = 1, t%n()
   if (t%pnl(k) > 0) then
      r = r + 1
   else
      r = 0
   end if
   s(k) = r
end do
end function winning_streak

function losing_streak(t) result(s)
type(trade_records), intent(in) :: t
integer :: s(t%n())
integer :: k, r
r = 0
do k = 1, t%n()
   if (t%pnl(k) < 0) then
      r = r + 1
   else
      r = 0
   end if
   s(k) = r
end do
end function losing_streak

!-----------------------------------------------------------------------------
! constructors
!-----------------------------------------------------------------------------

function fr(x, default) result(f)
type(flex_real), intent(in), optional :: x
real(kind=dp), intent(in) :: default
type(flex_real) :: f
if (present(x)) then
   f = x
else
   f = flex(default)
end if
end function fr

function fi(x, default) result(f)
type(flex_int), intent(in), optional :: x
integer, intent(in) :: default
type(flex_int) :: f
if (present(x)) then
   f = x
else
   f = flexi(default)
end if
end function fi

function fb(x, default) result(f)
type(flex_bool), intent(in), optional :: x
logical, intent(in) :: default
type(flex_bool) :: f
if (present(x)) then
   f = x
else
   f = flexb(default)
end if
end function fb

!> the common setup: grouping, initial cash and the call sequence
subroutine setup_pf(pf, close, init_cash, init_cash_mode, cash_sharing, group_lens, call_seq_type, &
   freq, cs_group_lens, sim_cash, auto_call_seq)
type(portfolio_t), intent(inout) :: pf
real(kind=dp), intent(in) :: close(:, :)
real(kind=dp), intent(in), optional :: init_cash(:), freq
integer, intent(in), optional :: init_cash_mode, group_lens(:), call_seq_type
logical, intent(in), optional :: cash_sharing
integer, allocatable, intent(out) :: cs_group_lens(:)
real(kind=dp), allocatable, intent(out) :: sim_cash(:)
logical, intent(out) :: auto_call_seq
integer :: ncol, t
ncol = size(close, 2)
pf%close = close
pf%cash_sharing = .false.
if (present(cash_sharing)) pf%cash_sharing = cash_sharing
if (present(group_lens)) then
   pf%group_lens = group_lens
else if (pf%cash_sharing) then
   pf%group_lens = [ncol]
else
   allocate (pf%group_lens(ncol))
   pf%group_lens = 1
end if
if (sum(pf%group_lens) /= ncol) call vbt_error('group_lens has incorrect total number of columns')
if (pf%cash_sharing) then
   cs_group_lens = pf%group_lens
else
   allocate (cs_group_lens(ncol))
   cs_group_lens = 1
end if
pf%init_cash_mode = -1
if (present(init_cash_mode)) pf%init_cash_mode = init_cash_mode
allocate (sim_cash(size(cs_group_lens)))
if (pf%init_cash_mode >= 0) then
   sim_cash = pos_inf()
else if (present(init_cash)) then
   if (size(init_cash) == 1) then
      sim_cash = init_cash(1)
   else
      sim_cash = init_cash
   end if
else
   sim_cash = 100.0_dp
end if
pf%init_cash_in = sim_cash
if (present(freq)) pf%freq = freq
t = call_seq_default
if (present(call_seq_type)) t = call_seq_type
auto_call_seq = t == call_seq_auto
if (auto_call_seq) t = call_seq_default
pf%call_seq = build_call_seq(size(close, 1), pf%group_lens, t)
end subroutine setup_pf

!> a portfolio from orders given per element, row, column or as scalars
!> (Portfolio.from_orders); defaults as vectorbt: buy with all cash (size inf),
!> direction both, min_size 1e-8, initial cash 100
function from_orders(close, size, size_type, direction, price, fees, fixed_fees, slippage, &
   min_size, max_size, size_granularity, reject_prob, lock_cash, allow_partial, raise_reject, &
   val_price, init_cash, init_cash_mode, cash_sharing, group_lens, call_seq_type, &
   ffill_val_price, update_value, freq) result(pf)
real(kind=dp), intent(in) :: close(:, :)
type(flex_real), intent(in), optional :: size, price, fees, fixed_fees, slippage, min_size, &
   max_size, size_granularity, reject_prob, val_price
type(flex_int), intent(in), optional :: size_type, direction
type(flex_bool), intent(in), optional :: lock_cash, allow_partial, raise_reject
real(kind=dp), intent(in), optional :: init_cash(:), freq
integer, intent(in), optional :: init_cash_mode, group_lens(:), call_seq_type
logical, intent(in), optional :: cash_sharing, ffill_val_price, update_value
type(portfolio_t) :: pf
integer, allocatable :: cs_group_lens(:)
real(kind=dp), allocatable :: sim_cash(:)
logical :: auto
pf = portfolio_t()
call setup_pf(pf, close, init_cash, init_cash_mode, cash_sharing, group_lens, call_seq_type, freq, &
   cs_group_lens, sim_cash, auto)
call simulate_from_orders(pf%nrow(), pf%ncol(), cs_group_lens, sim_cash, pf%call_seq, pf%orders, &
   fr(size, pos_inf()), fr(price, pos_inf()), fi(size_type, size_amount), fi(direction, dir_both), &
   fr(fees, 0.0_dp), fr(fixed_fees, 0.0_dp), fr(slippage, 0.0_dp), fr(min_size, 1.0e-8_dp), &
   fr(max_size, pos_inf()), fr(size_granularity, nan()), fr(reject_prob, 0.0_dp), &
   fb(lock_cash, .false.), fb(allow_partial, .true.), fb(raise_reject, .false.), &
   fr(val_price, pos_inf()), flex(close), auto, opt(ffill_val_price, .true.), &
   opt(update_value, .false.))
end function from_orders

!> a portfolio from entry and exit signals (Portfolio.from_signals): entries and
!> exits in direction (long only by default), or long entries and exits with
!> short_entries and short_exits; with stops (sl_stop, sl_trail, tp_stop: fractions)
!> checked on the open, high, low and close of each bar
function from_signals(close, entries, exits, short_entries, short_exits, direction, size, &
   size_type, price, fees, fixed_fees, slippage, min_size, max_size, size_granularity, &
   reject_prob, lock_cash, allow_partial, raise_reject, accumulate, upon_long_conflict, &
   upon_short_conflict, upon_dir_conflict, upon_opposite_entry, val_price, open, high, low, &
   sl_stop, sl_trail, tp_stop, stop_entry_price, stop_exit_price, upon_stop_exit, &
   upon_stop_update, init_cash, init_cash_mode, cash_sharing, group_lens, call_seq_type, &
   ffill_val_price, update_value, freq) result(pf)
real(kind=dp), intent(in) :: close(:, :)
type(flex_bool), intent(in), optional :: entries, exits, short_entries, short_exits, lock_cash, &
   allow_partial, raise_reject, sl_trail
type(flex_int), intent(in), optional :: direction, size_type, accumulate, upon_long_conflict, &
   upon_short_conflict, upon_dir_conflict, upon_opposite_entry, stop_entry_price, &
   stop_exit_price, upon_stop_exit, upon_stop_update
type(flex_real), intent(in), optional :: size, price, fees, fixed_fees, slippage, min_size, &
   max_size, size_granularity, reject_prob, val_price, open, high, low, sl_stop, tp_stop
real(kind=dp), intent(in), optional :: init_cash(:), freq
integer, intent(in), optional :: init_cash_mode, group_lens(:), call_seq_type
logical, intent(in), optional :: cash_sharing, ffill_val_price, update_value
type(portfolio_t) :: pf
integer, allocatable :: cs_group_lens(:)
real(kind=dp), allocatable :: sim_cash(:)
type(flex_bool) :: en, ex, le, lx, se, sx
logical :: auto, ls_mode, use_stops
pf = portfolio_t()
call setup_pf(pf, close, init_cash, init_cash_mode, cash_sharing, group_lens, call_seq_type, freq, &
   cs_group_lens, sim_cash, auto)
ls_mode = present(short_entries) .or. present(short_exits)
if (.not. present(entries)) then
   en = flexb(.not. (present(exits) .or. ls_mode))
else
   en = entries
end if
ex = fb(exits, .false.)
use_stops = present(sl_stop) .or. present(tp_stop)
if (ls_mode) then
   le = en
   lx = ex
   se = fb(short_entries, .false.)
   sx = fb(short_exits, .false.)
   en = flexb(.false.)
   ex = flexb(.false.)
else
   le = flexb(.false.); lx = flexb(.false.); se = flexb(.false.); sx = flexb(.false.)
end if
call simulate_from_signals(pf%nrow(), pf%ncol(), cs_group_lens, sim_cash, pf%call_seq, pf%orders, &
   en, ex, fi(direction, dir_long_only), le, lx, se, sx, fr(size, pos_inf()), fr(price, pos_inf()), &
   fi(size_type, size_amount), fr(fees, 0.0_dp), fr(fixed_fees, 0.0_dp), fr(slippage, 0.0_dp), &
   fr(min_size, 1.0e-8_dp), fr(max_size, pos_inf()), fr(size_granularity, nan()), &
   fr(reject_prob, 0.0_dp), fb(lock_cash, .false.), fb(allow_partial, .true.), &
   fb(raise_reject, .false.), fi(accumulate, accumulate_disabled), &
   fi(upon_long_conflict, conflict_ignore), fi(upon_short_conflict, conflict_ignore), &
   fi(upon_dir_conflict, dir_conflict_ignore), fi(upon_opposite_entry, opposite_reverse_reduce), &
   fr(val_price, pos_inf()), fr(open, nan()), fr(high, nan()), fr(low, nan()), flex(close), &
   fr(sl_stop, nan()), fb(sl_trail, .false.), fr(tp_stop, nan()), &
   fi(stop_entry_price, stop_entry_close), fi(stop_exit_price, stop_exit_stop_limit), &
   fi(upon_stop_exit, stop_exit_mode_close), fi(upon_stop_update, stop_update_override), &
   use_stops, auto, opt(ffill_val_price, .true.), opt(update_value, .false.))
end function from_signals

!> buy and hold (Portfolio.from_holding)
function from_holding(close, init_cash, fees, fixed_fees, slippage, cash_sharing, group_lens, &
   freq) result(pf)
real(kind=dp), intent(in) :: close(:, :)
real(kind=dp), intent(in), optional :: init_cash(:), freq
type(flex_real), intent(in), optional :: fees, fixed_fees, slippage
logical, intent(in), optional :: cash_sharing
integer, intent(in), optional :: group_lens(:)
type(portfolio_t) :: pf
pf = from_signals(close, entries=flexb(.true.), exits=flexb(.false.), fees=fees, &
   fixed_fees=fixed_fees, slippage=slippage, init_cash=init_cash, cash_sharing=cash_sharing, &
   group_lens=group_lens, freq=freq)
end function from_holding

!> a portfolio from an order function (Portfolio.from_order_func)
function from_order_func(close, f, init_cash, cash_sharing, group_lens, call_seq_type, &
   ffill_val_price, update_value, freq) result(pf)
real(kind=dp), intent(in) :: close(:, :)
class(order_func_t), intent(inout) :: f
real(kind=dp), intent(in), optional :: init_cash(:), freq
logical, intent(in), optional :: cash_sharing, ffill_val_price, update_value
integer, intent(in), optional :: group_lens(:), call_seq_type
type(portfolio_t) :: pf
integer, allocatable :: cs_group_lens(:)
real(kind=dp), allocatable :: sim_cash(:)
logical :: auto
pf = portfolio_t()
call setup_pf(pf, close, init_cash, -1, cash_sharing, group_lens, call_seq_type, freq, &
   cs_group_lens, sim_cash, auto)
call simulate(close, cs_group_lens, sim_cash, pf%cash_sharing, pf%call_seq, f, pf%orders, &
   ffill_val_price, update_value)
end function from_order_func

logical function opt(x, default)
logical, intent(in), optional :: x
logical, intent(in) :: default
opt = default
if (present(x)) opt = x
end function opt

!-----------------------------------------------------------------------------
! derived series
!-----------------------------------------------------------------------------

pure integer function pf_nrow(self)
class(portfolio_t), intent(in) :: self
pf_nrow = size(self%close, 1)
end function pf_nrow

pure integer function pf_ncol(self)
class(portfolio_t), intent(in) :: self
pf_ncol = size(self%close, 2)
end function pf_ncol

pure integer function pf_ngroup(self)
class(portfolio_t), intent(in) :: self
pf_ngroup = size(self%group_lens)
end function pf_ngroup

!> whether results are per group (grouped, if given; else if any group has
!> several columns)
logical function pf_is_grouped(self, grouped)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped
pf_is_grouped = any(self%group_lens > 1)
if (present(grouped)) pf_is_grouped = grouped
end function pf_is_grouped

real(kind=dp) function pf_ann_factor(self)
class(portfolio_t), intent(in) :: self
pf_ann_factor = self%year_freq/self%freq
end function pf_ann_factor

function pf_filled_close(self) result(c)
class(portfolio_t), intent(in) :: self
real(kind=dp) :: c(self%nrow(), self%ncol())
if (self%fillna_close) then
   c = bfill(ffill(self%close))
else
   c = self%close
end if
end function pf_filled_close

pure real(kind=dp) function long_size(before, now)
real(kind=dp), intent(in) :: before, now
if (before <= 0 .and. now <= 0) then
   long_size = 0
else if (before >= 0 .and. now < 0) then
   long_size = -before
else if (before < 0 .and. now >= 0) then
   long_size = now
else
   long_size = add_tol(now, -before)
end if
end function long_size

pure real(kind=dp) function short_size(before, now)
real(kind=dp), intent(in) :: before, now
if (before >= 0 .and. now >= 0) then
   short_size = 0
else if (before >= 0 .and. now < 0) then
   short_size = -now
else if (before < 0 .and. now >= 0) then
   short_size = before
else
   short_size = add_tol(before, -now)
end if
end function short_size

!> the change of each position in each row (dir_long_only or dir_short_only for
!> the long or short part only)
function pf_asset_flow(self, direction) result(out)
class(portfolio_t), intent(in) :: self
integer, intent(in), optional :: direction
real(kind=dp) :: out(self%nrow(), self%ncol())
real(kind=dp) :: pos(self%ncol()), s, new_pos, flow
integer :: k, c, d
d = dir_both
if (present(direction)) d = direction
out = 0
pos = 0
do k = 1, self%orders%n
   c = self%orders%col(k)
   s = self%orders%size(k)
   if (self%orders%side(k) == side_sell) s = -s
   new_pos = add_tol(pos(c), s)
   if (d == dir_long_only) then
      flow = long_size(pos(c), new_pos)
   else if (d == dir_short_only) then
      flow = short_size(pos(c), new_pos)
   else
      flow = s
   end if
   out(self%orders%idx(k), c) = add_tol(out(self%orders%idx(k), c), flow)
   pos(c) = new_pos
end do
end function pf_asset_flow

!> positions held at the end of each row
function pf_assets(self, direction) result(out)
class(portfolio_t), intent(in) :: self
integer, intent(in), optional :: direction
real(kind=dp) :: out(self%nrow(), self%ncol())
real(kind=dp) :: flow(self%nrow(), self%ncol()), p
integer :: i, c, d
d = dir_both
if (present(direction)) d = direction
flow = self%asset_flow()
do c = 1, self%ncol()
   p = 0
   do i = 1, self%nrow()
      p = add_tol(p, flow(i, c))
      out(i, c) = p
   end do
end do
if (d == dir_long_only) out = merge(out, 0.0_dp, out > 0)
if (d == dir_short_only) out = merge(-out, 0.0_dp, out < 0)
end function pf_assets

function pf_position_mask(self, direction, grouped) result(out)
class(portfolio_t), intent(in) :: self
integer, intent(in), optional :: direction
logical, intent(in), optional :: grouped
logical, allocatable :: out(:, :)
real(kind=dp), allocatable :: a(:, :)
integer :: g, from_col
a = self%assets(direction)
if (self%is_grouped(grouped)) then
   allocate (out(self%nrow(), self%ngroup()))
   from_col = 1
   do g = 1, self%ngroup()
      out(:, g) = any(a(:, from_col:from_col + self%group_lens(g) - 1) /= 0, dim=2)
      from_col = from_col + self%group_lens(g)
   end do
else
   out = a /= 0
end if
end function pf_position_mask

function pf_position_coverage(self, direction, grouped) result(out)
class(portfolio_t), intent(in) :: self
integer, intent(in), optional :: direction
logical, intent(in), optional :: grouped
real(kind=dp), allocatable :: out(:)
real(kind=dp), allocatable :: m(:, :)
integer :: g, from_col
m = merge(1.0_dp, 0.0_dp, self%assets(direction) /= 0)
if (self%is_grouped(grouped)) then
   allocate (out(self%ngroup()))
   from_col = 1
   do g = 1, self%ngroup()
      out(g) = sum(m(:, from_col:from_col + self%group_lens(g) - 1))/(self%nrow()*self%group_lens(g))
      from_col = from_col + self%group_lens(g)
   end do
else
   out = sum(m, dim=1)/self%nrow()
end if
end function pf_position_coverage

!> cash spent (negative) or received in each row; free cash flow with free
function pf_cash_flow(self, grouped, free) result(out)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped, free
real(kind=dp), allocatable :: out(:, :)
real(kind=dp) :: pos(self%ncol()), debt(self%ncol()), s, new_pos, flow, final_cash, short_s, &
   avg, debt_diff
integer :: k, c, i
logical :: fr_
fr_ = .false.
if (present(free)) fr_ = free
allocate (out(self%nrow(), self%ncol()))
out = 0
pos = 0
debt = 0
do k = 1, self%orders%n
   c = self%orders%col(k)
   i = self%orders%idx(k)
   s = self%orders%size(k)
   if (self%orders%side(k) == side_sell) s = -s
   new_pos = add_tol(pos(c), s)
   if (fr_) then
      final_cash = -s*self%orders%price(k) - self%orders%fees(k)
      if (is_close(s, 0.0_dp)) then
         flow = 0
      else if (s > 0) then
         if (pos(c) < 0) then
            if (new_pos < 0) then
               short_s = abs(s)
            else
               short_s = abs(pos(c))
            end if
            avg = debt(c)/abs(pos(c))
            debt_diff = short_s*avg
            debt(c) = add_tol(debt(c), -debt_diff)
            flow = add_tol(2*debt_diff, final_cash)
         else
            flow = final_cash
         end if
      else if (new_pos < 0) then
         if (pos(c) < 0) then
            short_s = abs(s)
         else
            short_s = abs(new_pos)
         end if
         debt(c) = debt(c) + short_s*self%orders%price(k)
         flow = add_tol(final_cash, -2*short_s*self%orders%price(k))
      else
         flow = final_cash
      end if
   else
      flow = -s*self%orders%price(k) - self%orders%fees(k)
   end if
   out(i, c) = add_tol(out(i, c), flow)
   pos(c) = new_pos
end do
if (self%is_grouped(grouped)) out = sum_grouped(out, self%group_lens)
end function pf_cash_flow

!> initial cash per column or group
function pf_init_cash(self, grouped) result(out)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped
real(kind=dp), allocatable :: out(:)
real(kind=dp), allocatable :: cf(:, :), cum(:)
integer :: c, g, from_col, i
if (self%init_cash_mode >= 0) then
   cf = self%cash_flow(grouped)
   allocate (out(size(cf, 2)), cum(size(cf, 2)))
   cum = 0
   out = 0
   do i = 1, size(cf, 1)
      cum = cum + cf(i, :)
      out = min(out, cum)
   end do
   out = merge(abs(out), 1.0_dp, out < 0)
   if (self%init_cash_mode == init_cash_auto_align) out = maxval(out)
   return
end if
if (self%is_grouped(grouped)) then
   allocate (out(self%ngroup()))
   if (self%cash_sharing) then
      out = self%init_cash_in
   else
      from_col = 1
      do g = 1, self%ngroup()
         out(g) = sum(self%init_cash_in(from_col:from_col + self%group_lens(g) - 1))
         from_col = from_col + self%group_lens(g)
      end do
   end if
else
   if (.not. self%cash_sharing) then
      out = self%init_cash_in
   else
      allocate (out(self%ncol()))
      from_col = 1
      do g = 1, size(self%group_lens)
         do c = from_col, from_col + self%group_lens(g) - 1
            out(c) = self%init_cash_in(g)
         end do
         from_col = from_col + self%group_lens(g)
      end do
   end if
end if
end function pf_init_cash

!> cash at the end of each row
function pf_cash(self, grouped, free) result(out)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped, free
real(kind=dp), allocatable :: out(:, :)
real(kind=dp), allocatable :: cf(:, :), ic(:)
real(kind=dp) :: c_now
integer :: i, c
cf = self%cash_flow(grouped, free)
ic = self%init_cash(grouped)
allocate (out(size(cf, 1), size(cf, 2)))
do c = 1, size(cf, 2)
   c_now = ic(c)
   do i = 1, size(cf, 1)
      c_now = add_tol(c_now, cf(i, c))
      out(i, c) = c_now
   end do
end do
end function pf_cash

!> the value of the positions (long or short part with direction)
function pf_asset_value(self, direction, grouped) result(out)
class(portfolio_t), intent(in) :: self
integer, intent(in), optional :: direction
logical, intent(in), optional :: grouped
real(kind=dp), allocatable :: out(:, :)
real(kind=dp), allocatable :: cl(:, :), a(:, :)
cl = self%filled_close()
a = self%assets(direction)
where (a == 0) cl = 0
out = cl*a
if (self%is_grouped(grouped)) out = sum_grouped(out, self%group_lens)
end function pf_asset_value

!> |asset value| / value
function pf_gross_exposure(self, direction, grouped) result(out)
class(portfolio_t), intent(in) :: self
integer, intent(in), optional :: direction
logical, intent(in), optional :: grouped
real(kind=dp), allocatable :: out(:, :)
real(kind=dp), allocatable :: av(:, :), v(:, :), den(:, :)
if (self%is_grouped(grouped)) then
   av = sum_grouped(abs(self%asset_value(direction, .false.)), self%group_lens)
else
   av = abs(self%asset_value(direction, .false.))
end if
v = self%value(grouped)
den = add_tol(av, v - av)
out = merge(0.0_dp, av/den, den == 0)
end function pf_gross_exposure

function pf_net_exposure(self, grouped) result(out)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped
real(kind=dp), allocatable :: out(:, :)
out = self%gross_exposure(dir_long_only, grouped) - self%gross_exposure(dir_short_only, grouped)
end function pf_net_exposure

!> cash plus the value of the positions
function pf_value(self, grouped) result(out)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped
real(kind=dp), allocatable :: out(:, :)
out = self%cash(grouped) + self%asset_value(grouped=grouped)
end function pf_value

function pf_total_profit(self, grouped) result(out)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped
real(kind=dp), allocatable :: out(:)
real(kind=dp) :: assets(self%ncol()), cash(self%ncol()), last(self%ncol())
real(kind=dp), allocatable :: cl(:, :)
logical :: has(self%ncol())
integer :: k, c, g, from_col
assets = 0
cash = 0
has = .false.
do k = 1, self%orders%n
   c = self%orders%col(k)
   has(c) = .true.
   if (self%orders%side(k) == side_buy) then
      assets(c) = add_tol(assets(c), self%orders%size(k))
      cash(c) = add_tol(cash(c), -(self%orders%size(k)*self%orders%price(k) + self%orders%fees(k)))
   else
      assets(c) = add_tol(assets(c), -self%orders%size(k))
      cash(c) = add_tol(cash(c), self%orders%size(k)*self%orders%price(k) - self%orders%fees(k))
   end if
end do
if (self%fillna_close) then
   cl = self%filled_close()
else
   cl = self%close
end if
last = cash + assets*cl(self%nrow(), :)
where (.not. has) last = 0
if (self%is_grouped(grouped)) then
   allocate (out(self%ngroup()))
   from_col = 1
   do g = 1, self%ngroup()
      out(g) = sum(last(from_col:from_col + self%group_lens(g) - 1))
      from_col = from_col + self%group_lens(g)
   end do
else
   out = last
end if
end function pf_total_profit

function pf_final_value(self, grouped) result(out)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped
real(kind=dp), allocatable :: out(:)
out = self%total_profit(grouped) + self%init_cash(grouped)
end function pf_final_value

function pf_total_return(self, grouped) result(out)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped
real(kind=dp), allocatable :: out(:)
out = self%total_profit(grouped)/self%init_cash(grouped)
end function pf_total_return

!> returns of the value from the initial cash
function pf_returns(self, grouped) result(out)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped
real(kind=dp), allocatable :: out(:, :)
out = returns_from_value(self%value(grouped), self%init_cash(grouped))
end function pf_returns

!> returns of the positions only
function pf_asset_returns(self, grouped) result(out)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped
real(kind=dp), allocatable :: out(:, :)
real(kind=dp), allocatable :: cf(:, :), av(:, :)
integer :: i, c
real(kind=dp) :: input
cf = self%cash_flow(grouped)
av = self%asset_value(grouped=grouped)
allocate (out(size(cf, 1), size(cf, 2)))
do c = 1, size(cf, 2)
   do i = 1, size(cf, 1)
      input = 0
      if (i > 1) input = av(i - 1, c)
      out(i, c) = get_return(input, av(i, c) + cf(i, c))
   end do
end do
end function pf_asset_returns

!> the value of holding the assets with the initial cash (split equally in a group)
function pf_benchmark_value(self, grouped) result(out)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped
real(kind=dp), allocatable :: out(:, :)
real(kind=dp), allocatable :: cl(:, :), ic(:), norm(:, :)
integer :: g, from_col, c
if (self%fillna_close) then
   cl = self%filled_close()
else
   cl = self%close
end if
ic = self%init_cash(grouped)
allocate (norm(size(cl, 1), size(cl, 2)))
do c = 1, size(cl, 2)
   norm(:, c) = cl(:, c)/cl(1, c)
end do
if (self%is_grouped(grouped)) then
   allocate (out(self%nrow(), self%ngroup()))
   from_col = 1
   do g = 1, self%ngroup()
      out(:, g) = ic(g)/self%group_lens(g)*sum(norm(:, from_col:from_col + self%group_lens(g) - 1), dim=2)
      from_col = from_col + self%group_lens(g)
   end do
else
   out = norm
   do c = 1, size(cl, 2)
      out(:, c) = norm(:, c)*ic(c)
   end do
end if
end function pf_benchmark_value

function pf_benchmark_returns(self, grouped) result(out)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped
real(kind=dp), allocatable :: out(:, :)
out = returns_from_value(self%benchmark_value(grouped), self%init_cash(grouped))
end function pf_benchmark_returns

function pf_total_benchmark_return(self, grouped) result(out)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped
real(kind=dp), allocatable :: out(:)
real(kind=dp), allocatable :: bv(:, :)
bv = self%benchmark_value(grouped)
out = get_return(bv(1, :), bv(size(bv, 1), :))
end function pf_total_benchmark_return

function pf_entry_trades(self) result(t)
class(portfolio_t), intent(in) :: self
type(trade_records) :: t
t = get_entry_trades(self%orders, self%close)
end function pf_entry_trades

function pf_exit_trades(self) result(t)
class(portfolio_t), intent(in) :: self
type(trade_records) :: t
t = get_exit_trades(self%orders, self%close)
end function pf_exit_trades

function pf_positions(self) result(t)
class(portfolio_t), intent(in) :: self
type(trade_records) :: t
t = get_positions(get_exit_trades(self%orders, self%close))
end function pf_positions

!> the trades of the portfolio's trades_type
function pf_trades(self) result(t)
class(portfolio_t), intent(in) :: self
type(trade_records) :: t
select case (self%trades_type)
case (trades_entry); t = self%entry_trades()
case (trades_positions); t = self%positions()
case default; t = self%exit_trades()
end select
end function pf_trades

!> drawdowns of the value
function pf_drawdowns(self, grouped) result(d)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped
type(drawdown_records) :: d
d = get_drawdowns(self%value(grouped))
end function pf_drawdowns

!-----------------------------------------------------------------------------
! statistics
!-----------------------------------------------------------------------------

real(kind=dp) function maxv(x)
real(kind=dp), intent(in) :: x(:)
if (size(x) == 0) then
   maxv = nan()
else
   maxv = maxval(x)
end if
end function maxv

real(kind=dp) function minv(x)
real(kind=dp), intent(in) :: x(:)
if (size(x) == 0) then
   minv = nan()
else
   minv = minval(x)
end if
end function minv

real(kind=dp) function meanv(x)
real(kind=dp), intent(in) :: x(:)
if (size(x) == 0) then
   meanv = nan()
else
   meanv = sum(x)/size(x)
end if
end function meanv

!> vectorbt's portfolio stats (portfolio_stat_names) per column or group;
!> durations are in days (rows times freq); trade statistics use closed trades
function pf_stats(self, grouped) result(out)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped
real(kind=dp), allocatable :: out(:, :)
real(kind=dp), allocatable :: ic, fv(:), tr(:), bv(:, :), ge(:, :), rets(:, :), icv(:), dd(:)
type(trade_records) :: t
type(drawdown_records) :: d
integer, allocatable :: owner(:), dur(:)
logical, allocatable :: in_g(:), closed(:), win(:), lose(:), ddm(:)
integer :: g, ng, c, from_col, n_total, n_closed, n_win, n_lose, n_even
real(kind=dp) :: af, avg_win, avg_loss, win_rate, loss_rate
logical :: grp
grp = self%is_grouped(grouped)
if (grp) then
   ng = self%ngroup()
else
   ng = self%ncol()
end if
allocate (owner(self%ncol()))
if (grp) then
   from_col = 1
   do g = 1, ng
      owner(from_col:from_col + self%group_lens(g) - 1) = g
      from_col = from_col + self%group_lens(g)
   end do
else
   owner = [(c, c=1, self%ncol())]
end if
af = self%ann_factor()
icv = self%init_cash(grp)
fv = self%final_value(grp)
tr = self%total_return(grp)
bv = self%benchmark_value(grp)
ge = self%gross_exposure(grouped=grp)
rets = self%returns(grp)
t = self%trades()
d = self%drawdowns(grp)
dd = (d%valley_val - d%peak_val)/d%peak_val
dur = range_duration(d%start_idx, d%end_idx, merge(range_open, range_closed, d%status == dd_active))
allocate (out(n_portfolio_stats, ng))
do g = 1, ng
   out(1, g) = self%nrow()*self%freq
   out(2, g) = icv(g)
   out(3, g) = fv(g)
   out(4, g) = 100*tr(g)
   out(5, g) = 100*get_return(bv(1, g), bv(size(bv, 1), g))
   out(6, g) = 100*maxv(pack(ge(:, g), .not. is_nan(ge(:, g))))
   out(7, g) = sum(self%orders%fees(1:self%orders%n), mask=owner(self%orders%col(1:self%orders%n)) == g)
   ddm = d%col == g
   out(8, g) = -100*minv(pack(dd, ddm))
   out(9, g) = maxv(real(pack(dur, ddm), dp))*self%freq
   in_g = owner(t%col) == g
   closed = in_g .and. t%status == trade_closed
   n_total = count(in_g)
   n_closed = count(closed)
   out(10, g) = n_total
   out(11, g) = n_closed
   out(12, g) = count(in_g .and. t%status == trade_open)
   out(13, g) = sum(t%pnl, mask=in_g .and. t%status == trade_open)
   win = closed .and. t%pnl > 0
   lose = closed .and. t%pnl < 0
   n_win = count(win)
   n_lose = count(lose)
   n_even = count(closed .and. t%pnl == 0)
   if (n_closed > 0) then
      win_rate = real(n_win, dp)/n_closed
   else
      win_rate = nan()
   end if
   out(14, g) = 100*win_rate
   out(15, g) = 100*maxv(pack(t%ret, closed))
   out(16, g) = 100*minv(pack(t%ret, closed))
   out(17, g) = 100*meanv(pack(t%ret, win))
   out(18, g) = 100*meanv(pack(t%ret, lose))
   out(19, g) = meanv(real(pack(t%duration(), win), dp))*self%freq
   out(20, g) = meanv(real(pack(t%duration(), lose), dp))*self%freq
   if (n_closed > 0) then
      out(21, g) = sum(t%pnl, mask=win)/abs(sum(t%pnl, mask=lose))
      avg_win = meanv(pack(t%pnl, win))
      avg_loss = meanv(pack(t%pnl, lose))
      if (is_nan(avg_win)) avg_win = 0
      if (is_nan(avg_loss)) avg_loss = 0
      loss_rate = real(n_closed - n_win - n_even, dp)/n_closed
      out(22, g) = win_rate*avg_win - loss_rate*abs(avg_loss)
   else
      out(21, g) = nan()
      out(22, g) = nan()
   end if
   out(23, g) = sharpe_ratio(rets(:, g), af)
   out(24, g) = calmar_ratio(rets(:, g), af)
   out(25, g) = omega_ratio(rets(:, g), af)
   out(26, g) = sortino_ratio(rets(:, g), af)
end do
if (.false.) ic = 0
end function pf_stats

!> vectorbt's returns stats of the portfolio's returns, with the benchmark
function pf_returns_stats(self, grouped) result(out)
class(portfolio_t), intent(in) :: self
logical, intent(in), optional :: grouped
real(kind=dp), allocatable :: out(:, :)
out = returns_stats(self%returns(grouped), self%benchmark_returns(grouped), self%ann_factor())
out(6, :) = out(6, :)*self%freq
end function pf_returns_stats

!-----------------------------------------------------------------------------
! CSV output
!-----------------------------------------------------------------------------

!> a number as Python writes it (shortest round trip), empty for NaN
function num(x) result(s)
real(kind=dp), intent(in) :: x
character(len=:), allocatable :: s
character(len=40) :: buf
character(len=12) :: fmt
real(kind=dp) :: y
integer :: p, e, dec, k
if (is_nan(x)) then
   s = ''
   return
end if
if (is_inf(x)) then
   s = merge('inf ', '-inf', x > 0)
   s = trim(s)
   return
end if
if (x == 0) then
   s = '0.0'
   return
end if
do p = 1, 17
   write (fmt, '(a,i0,a)') '(es30.', p - 1, 'e3)'
   write (buf, fmt) x
   read (buf, *) y
   if (y == x) exit
end do
k = index(buf, 'E')
read (buf(k + 1:), *) e
if (e >= -5 .and. e < 16) then
   dec = max(p - 1 - e, 1)
   write (fmt, '(a,i0,a)') '(f0.', dec, ')'
   write (buf, fmt) x
   s = trim(adjustl(buf))
   if (s(1:1) == '.') s = '0'//s
   if (s(1:2) == '-.') s = '-0'//s(2:)
   do while (s(len(s):len(s)) == '0' .and. s(len(s) - 1:len(s) - 1) /= '.')
      s = s(:len(s) - 1)
   end do
else
   s = trim(adjustl(buf(:k - 1)))
   if (index(s, '.') > 0) then
      do while (s(len(s):len(s)) == '0')
         s = s(:len(s) - 1)
      end do
      if (s(len(s):len(s)) == '.') s = s(:len(s) - 1)
   end if
   write (buf, '(i0)') abs(e)
   s = s//merge('e-', 'e+', e < 0)//repeat('0', max(0, 2 - len_trim(buf)))//trim(buf)
end if
end function num

!> a matrix with a row label per row (dates if given, else row numbers)
subroutine write_matrix_csv(path, x, columns, dates)
character(len=*), intent(in) :: path
real(kind=dp), intent(in) :: x(:, :)
character(len=*), intent(in) :: columns(:)
integer, intent(in), optional :: dates(:)
integer :: u, i, c
open (newunit=u, file=path, status='replace', action='write')
write (u, '(a)', advance='no') 'Date'
do c = 1, size(columns)
   write (u, '(a)', advance='no') ','//trim(columns(c))
end do
write (u, '(a)') ''
do i = 1, size(x, 1)
   if (present(dates)) then
      write (u, '(a)', advance='no') date_str(dates(i))
   else
      write (u, '(i0)', advance='no') i
   end if
   do c = 1, size(x, 2)
      write (u, '(a)', advance='no') ','//num(x(i, c))
   end do
   write (u, '(a)') ''
end do
close (u)
end subroutine write_matrix_csv

!> statistics (rows named by names) of columns or groups
subroutine write_stats_csv(path, x, names, columns)
character(len=*), intent(in) :: path
real(kind=dp), intent(in) :: x(:, :)
character(len=*), intent(in) :: names(:), columns(:)
integer :: u, i, c
open (newunit=u, file=path, status='replace', action='write')
write (u, '(a)', advance='no') 'Stat'
do c = 1, size(columns)
   write (u, '(a)', advance='no') ','//trim(columns(c))
end do
write (u, '(a)') ''
do i = 1, size(x, 1)
   write (u, '(a)', advance='no') trim(names(i))
   do c = 1, size(x, 2)
      write (u, '(a)', advance='no') ','//num(x(i, c))
   end do
   write (u, '(a)') ''
end do
close (u)
end subroutine write_stats_csv

!> the order records: Order Id, Column, Date (or row), Size, Price, Fees, Side
subroutine pf_write_orders(self, path, columns, dates)
class(portfolio_t), intent(in) :: self
character(len=*), intent(in) :: path
character(len=*), intent(in), optional :: columns(:)
integer, intent(in), optional :: dates(:)
integer :: u, k
open (newunit=u, file=path, status='replace', action='write')
write (u, '(a)') 'Order Id,Column,Date,Size,Price,Fees,Side'
do k = 1, self%orders%n
   write (u, '(i0,a)', advance='no') k, ','//col_label(self%orders%col(k), columns)//','// &
      row_label(self%orders%idx(k), dates)
   write (u, '(a)') ','//num(self%orders%size(k))//','//num(self%orders%price(k))//','// &
      num(self%orders%fees(k))//','//trim(merge('Buy ', 'Sell', self%orders%side(k) == side_buy))
end do
close (u)
end subroutine pf_write_orders

!> trade records (the portfolio's trades by default)
subroutine pf_write_trades(self, path, columns, dates, trades)
class(portfolio_t), intent(in) :: self
character(len=*), intent(in) :: path
character(len=*), intent(in), optional :: columns(:)
integer, intent(in), optional :: dates(:)
type(trade_records), intent(in), optional :: trades
type(trade_records) :: t
integer :: u, k
if (present(trades)) then
   t = trades
else
   t = self%trades()
end if
open (newunit=u, file=path, status='replace', action='write')
write (u, '(a)') 'Trade Id,Column,Size,Entry Date,Avg Entry Price,Entry Fees,Exit Date,'// &
   'Avg Exit Price,Exit Fees,PnL,Return,Direction,Status,Position Id'
do k = 1, t%n()
   write (u, '(i0,a)', advance='no') k, ','//col_label(t%col(k), columns)//','//num(t%size(k))//','// &
      row_label(t%entry_idx(k), dates)//','//num(t%entry_price(k))//','//num(t%entry_fees(k))//','
   write (u, '(a)', advance='no') row_label(t%exit_idx(k), dates)//','//num(t%exit_price(k))//','// &
      num(t%exit_fees(k))//','//num(t%pnl(k))//','//num(t%ret(k))//','
   write (u, '(a,i0)') trim(merge('Long ', 'Short', t%direction(k) == trade_long))//','// &
      trim(merge('Open  ', 'Closed', t%status(k) == trade_open))//',', t%parent_id(k)
end do
close (u)
end subroutine pf_write_trades

function col_label(c, columns) result(s)
integer, intent(in) :: c
character(len=*), intent(in), optional :: columns(:)
character(len=:), allocatable :: s
character(len=12) :: buf
if (present(columns)) then
   s = trim(columns(c))
else
   write (buf, '(i0)') c
   s = trim(buf)
end if
end function col_label

function row_label(i, dates) result(s)
integer, intent(in) :: i
integer, intent(in), optional :: dates(:)
character(len=:), allocatable :: s
character(len=12) :: buf
if (present(dates)) then
   s = date_str(dates(i))
else
   write (buf, '(i0)') i
   s = trim(buf)
end if
end function row_label

end module vbt_portfolio
