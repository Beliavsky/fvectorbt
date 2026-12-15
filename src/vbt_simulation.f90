!> Simulations of vectorbt (vectorbt.portfolio.nb): from orders, from signals (with
!> stop loss, trailing stop and take profit) and from an order function, for
!> columns that are independent or grouped with shared cash.
module vbt_simulation
use vbt_base
use vbt_orders
implicit none
private
public :: build_call_seq, approx_order_value, simulate_from_orders, simulate_from_signals, &
   sim_context_t, order_func_t, simulate, pos_record_t, get_trade_stats, &
   generate_stop_signal, resolve_signal_conflict, resolve_dir_conflict, &
   resolve_opposite_entry, signals_to_size, get_stop_price

!> the latest position record of a column, kept during an order-function simulation
type :: pos_record_t
   integer :: id = -1, col = 0, entry_idx = 0, exit_idx = 0, direction = -1, status = -1
   real(kind=dp) :: size = 0, entry_price = 0, entry_fees = 0, exit_price = 0, exit_fees = 0, &
      pnl = 0, ret = 0
end type pos_record_t

!> the state of an order-function simulation, passed to its callbacks: the current
!> row, group and column, and the latest state of every column and group
type :: sim_context_t
   integer :: nrow = 0, ncol = 0, i = 0, group = 0, from_col = 0, to_col = 0, col = 0, &
      call_idx = 0, group_len = 0
   logical :: cash_sharing = .false.
   real(kind=dp), allocatable :: close(:, :)
   integer, allocatable :: group_lens(:), call_seq_now(:)
   real(kind=dp), allocatable :: init_cash(:), last_cash(:), last_free_cash(:), last_value(:), &
      second_last_value(:), last_return(:)            !< per column, or per group
   real(kind=dp), allocatable :: last_position(:), last_debt(:), last_val_price(:)  !< per column
   type(pos_record_t), allocatable :: last_pos_record(:)
   type(order_records) :: orders
   ! the state of the current column (in order and post_order)
   real(kind=dp) :: cash_now = 0, position_now = 0, debt_now = 0, free_cash_now = 0, &
      val_price_now = 0, value_now = 0, return_now = 0
   type(order_result_t) :: order_result
end type sim_context_t

!> user logic for simulate (vectorbt's order_func_nb and its pre and post
!> functions): order is called for each column of each active segment (a row of a
!> group); pre_segment may reorder c%call_seq_now or change c%last_val_price
type, abstract :: order_func_t
contains
   procedure(order_iface), deferred :: order
   procedure :: pre_segment => no_segment_func
   procedure :: post_segment => no_segment_func
   procedure :: post_order => no_segment_func
   procedure :: segment_active => all_segments
end type order_func_t

abstract interface
   function order_iface(self, c) result(o)
      import :: order_func_t, sim_context_t, order_t
      class(order_func_t), intent(inout) :: self
      type(sim_context_t), intent(inout) :: c
      type(order_t) :: o
   end function order_iface
end interface

contains

subroutine no_segment_func(self, c)
class(order_func_t), intent(inout) :: self
type(sim_context_t), intent(inout) :: c
end subroutine no_segment_func

logical function all_segments(self, i, group)
class(order_func_t), intent(inout) :: self
integer, intent(in) :: i, group
all_segments = .true.
end function all_segments

!> the default call sequence: column positions 0, 1, ... within each group, in
!> each row (or reversed)
function build_call_seq(nrow, group_lens, call_seq_type) result(cs)
integer, intent(in) :: nrow, group_lens(:)
integer, intent(in), optional :: call_seq_type
integer :: cs(nrow, sum(group_lens))
integer :: g, k, from_col, t, i, j, tmp
real(kind=dp) :: u
t = call_seq_default
if (present(call_seq_type)) t = call_seq_type
from_col = 1
do g = 1, size(group_lens)
   do k = 0, group_lens(g) - 1
      if (t == call_seq_reversed) then
         cs(:, from_col + k) = group_lens(g) - 1 - k
      else
         cs(:, from_col + k) = k
      end if
   end do
   if (t == call_seq_random) then
      do i = 1, nrow
         do k = group_lens(g), 2, -1
            call random_number(u)
            j = 1 + int(u*k)
            tmp = cs(i, from_col + k - 1)
            cs(i, from_col + k - 1) = cs(i, from_col + j - 1)
            cs(i, from_col + j - 1) = tmp
         end do
      end do
   end if
   from_col = from_col + group_lens(g)
end do
end function build_call_seq

!> the approximate value of an order, used to sort orders (sells first) with an
!> automatic call sequence
real(kind=dp) function approx_order_value(size_in, size_type, direction, cash_now, position_now, &
   free_cash_now, val_price_now, value_now) result(v)
real(kind=dp), intent(in) :: size_in, cash_now, position_now, free_cash_now, val_price_now, value_now
integer, intent(in) :: size_type, direction
real(kind=dp) :: size, asset_value_now
size = size_in
if (direction == dir_short_only) size = -size
asset_value_now = position_now*val_price_now
select case (size_type)
case (size_amount); v = size*val_price_now
case (size_value); v = size
case (size_percent)
   if (size >= 0) then
      v = size*cash_now
   else if (direction == dir_long_only) then
      v = size*asset_value_now
   else
      v = size*(2*max(asset_value_now, 0.0_dp) + max(free_cash_now, 0.0_dp))
   end if
case (size_target_amount); v = size*val_price_now - asset_value_now
case (size_target_value); v = size - asset_value_now
case (size_target_percent); v = size*value_now - asset_value_now
case default; v = nan()
end select
end function approx_order_value

subroutine check_groups(group_lens, ncol, init_cash, cash_sharing)
integer, intent(in) :: group_lens(:), ncol
real(kind=dp), intent(in) :: init_cash(:)
logical, intent(in) :: cash_sharing
if (sum(group_lens) /= ncol) call vbt_error('group_lens has incorrect total number of columns')
if (cash_sharing) then
   if (size(init_cash) /= size(group_lens)) &
      call vbt_error('If cash sharing is enabled, init_cash must match the number of groups')
else if (size(init_cash) /= ncol) then
   call vbt_error('If cash sharing is disabled, init_cash must match the number of columns')
end if
end subroutine check_groups

!> the price of an order: +inf is the close, -inf the open (if given) or the
!> previous close
real(kind=dp) function resolve_price(p, i, col, close, open) result(price)
real(kind=dp), intent(in) :: p
integer, intent(in) :: i, col
type(flex_real), intent(in) :: close
type(flex_real), intent(in), optional :: open
real(kind=dp) :: o
price = p
if (.not. is_inf(price)) return
if (price > 0) then
   price = close%at(i, col)
   return
end if
if (present(open)) then
   o = open%at(i, col)
   if (.not. is_nan(o)) then
      price = o
      return
   end if
end if
if (i > 1) then
   price = close%at(i - 1, col)
else
   price = nan()
end if
end function resolve_price

!> simulate orders given per element (simulate_from_orders_nb): group_lens are the
!> groups of columns sharing cash (all ones without cash sharing); init_cash is per
!> group with cash sharing, per column otherwise
subroutine simulate_from_orders(nrow, ncol, group_lens, init_cash, call_seq, records, sizes, price, &
   size_type, direction, fees, fixed_fees, slippage, min_size, max_size, size_granularity, &
   reject_prob, lock_cash, allow_partial, raise_reject, val_price, close, auto_call_seq, &
   ffill_val_price, update_value)
integer, intent(in) :: nrow, ncol, group_lens(:)
real(kind=dp), intent(in) :: init_cash(:)
integer, intent(inout) :: call_seq(:, :)
type(order_records), intent(out) :: records
type(flex_real), intent(in) :: sizes, price, fees, fixed_fees, slippage, min_size, max_size, &
   size_granularity, reject_prob, val_price, close
type(flex_int), intent(in) :: size_type, direction
type(flex_bool), intent(in) :: lock_cash, allow_partial, raise_reject
logical, intent(in) :: auto_call_seq, ffill_val_price, update_value
logical :: cash_sharing
real(kind=dp) :: last_position(ncol), last_debt(ncol), last_val_price(ncol), order_price(ncol), &
   temp_order_value(ncol), cash_now, free_cash_now, value_now, vp, val_price_now
integer :: g, from_col, to_col, group_len, i, k, col, col_i
type(exec_state_t) :: st
type(order_t) :: o
type(order_result_t) :: res
cash_sharing = any(group_lens > 1)
call check_groups(group_lens, ncol, init_cash, cash_sharing)
call records%init(max(nrow*ncol, 1))
last_position = 0
last_debt = 0
last_val_price = nan()
from_col = 1
do g = 1, size(group_lens)
   to_col = from_col + group_lens(g)
   group_len = group_lens(g)
   cash_now = init_cash(g)
   free_cash_now = init_cash(g)
   do i = 1, nrow
      do k = 0, group_len - 1
         col = from_col + k
         order_price(col) = resolve_price(price%at(i, col), i, col, close)
         vp = val_price%at(i, col)
         if (is_inf(vp)) then
            if (vp > 0) then
               vp = order_price(col)
            else if (i > 1) then
               vp = close%at(i - 1, col)
            else
               vp = nan()
            end if
         end if
         if (.not. is_nan(vp) .or. .not. ffill_val_price) last_val_price(col) = vp
      end do
      if (cash_sharing) then
         value_now = cash_now
         do k = 0, group_len - 1
            col = from_col + k
            if (last_position(col) /= 0) value_now = value_now + last_position(col)*last_val_price(col)
         end do
         if (auto_call_seq) then
            do k = 0, group_len - 1
               col = from_col + k
               temp_order_value(k + 1) = approx_order_value(sizes%at(i, col), size_type%at(i, col), &
                  direction%at(i, col), cash_now, last_position(col), free_cash_now, &
                  last_val_price(col), value_now)
            end do
            call insert_argsort(temp_order_value(1:group_len), call_seq(i, from_col:to_col - 1))
         end if
      end if
      do k = 0, group_len - 1
         col = from_col + k
         if (cash_sharing) then
            col_i = call_seq(i, col)
            if (col_i >= group_len) call vbt_error('Call index exceeds bounds of the group')
            col = from_col + col_i
         end if
         st = exec_state_t(cash_now, last_position(col), last_debt(col), free_cash_now)
         val_price_now = last_val_price(col)
         if (.not. cash_sharing) then
            value_now = cash_now
            if (st%position /= 0) value_now = value_now + st%position*val_price_now
         end if
         o = order_nb(size=sizes%at(i, col), price=order_price(col), size_type=size_type%at(i, col), &
            direction=direction%at(i, col), fees=fees%at(i, col), fixed_fees=fixed_fees%at(i, col), &
            slippage=slippage%at(i, col), min_size=min_size%at(i, col), max_size=max_size%at(i, col), &
            size_granularity=size_granularity%at(i, col), reject_prob=reject_prob%at(i, col), &
            lock_cash=lock_cash%at(i, col), allow_partial=allow_partial%at(i, col), &
            raise_reject=raise_reject%at(i, col))
         call process_order(i, col, st, val_price_now, value_now, update_value, o, records, res)
         cash_now = st%cash
         free_cash_now = st%free_cash
         last_position(col) = st%position
         last_debt(col) = st%debt
         if (.not. is_nan(val_price_now) .or. .not. ffill_val_price) last_val_price(col) = val_price_now
      end do
   end do
   from_col = to_col
end do
call records%trim()
end subroutine simulate_from_orders

!-----------------------------------------------------------------------------
! signals
!-----------------------------------------------------------------------------

!> the signals of a stop: exit (or reverse) the current position
subroutine generate_stop_signal(position_now, upon_stop_exit, accumulate, is_long_entry, &
   is_long_exit, is_short_entry, is_short_exit)
real(kind=dp), intent(in) :: position_now
integer, intent(in) :: upon_stop_exit
integer, intent(inout) :: accumulate
logical, intent(out) :: is_long_entry, is_long_exit, is_short_entry, is_short_exit
is_long_entry = .false.; is_long_exit = .false.; is_short_entry = .false.; is_short_exit = .false.
if (position_now > 0) then
   select case (upon_stop_exit)
   case (stop_exit_mode_close)
      is_long_exit = .true.
      accumulate = accumulate_disabled
   case (stop_exit_mode_close_reduce)
      is_long_exit = .true.
   case (stop_exit_mode_reverse)
      is_short_entry = .true.
      accumulate = accumulate_disabled
   case default
      is_short_entry = .true.
   end select
else if (position_now < 0) then
   select case (upon_stop_exit)
   case (stop_exit_mode_close)
      is_short_exit = .true.
      accumulate = accumulate_disabled
   case (stop_exit_mode_close_reduce)
      is_short_exit = .true.
   case (stop_exit_mode_reverse)
      is_long_entry = .true.
      accumulate = accumulate_disabled
   case default
      is_long_entry = .true.
   end select
end if
end subroutine generate_stop_signal

!> an entry and an exit at once: keep one, both or none (conflict_*)
subroutine resolve_signal_conflict(position_now, is_entry, is_exit, direction, mode)
real(kind=dp), intent(in) :: position_now
logical, intent(inout) :: is_entry, is_exit
integer, intent(in) :: direction, mode
if (.not. (is_entry .and. is_exit)) return
select case (mode)
case (conflict_entry)
   is_exit = .false.
case (conflict_exit)
   is_entry = .false.
case (conflict_adjacent)
   if (position_now == 0) then
      is_entry = .false.
      is_exit = .false.
   else if (direction == dir_both) then
      if (position_now > 0) then
         is_exit = .false.
      else if (position_now < 0) then
         is_entry = .false.
      end if
   else
      is_exit = .false.
   end if
case (conflict_opposite)
   if (position_now == 0) then
      is_entry = .false.
      is_exit = .false.
   else if (direction == dir_both) then
      if (position_now > 0) then
         is_entry = .false.
      else if (position_now < 0) then
         is_exit = .false.
      end if
   else
      is_entry = .false.
   end if
case default
   is_entry = .false.
   is_exit = .false.
end select
end subroutine resolve_signal_conflict

!> a long and a short entry at once (dir_conflict_*)
subroutine resolve_dir_conflict(position_now, is_long_entry, is_short_entry, mode)
real(kind=dp), intent(in) :: position_now
logical, intent(inout) :: is_long_entry, is_short_entry
integer, intent(in) :: mode
if (.not. (is_long_entry .and. is_short_entry)) return
select case (mode)
case (dir_conflict_long)
   is_short_entry = .false.
case (dir_conflict_short)
   is_long_entry = .false.
case (dir_conflict_adjacent)
   if (position_now > 0) then
      is_short_entry = .false.
   else if (position_now < 0) then
      is_long_entry = .false.
   else
      is_long_entry = .false.
      is_short_entry = .false.
   end if
case (dir_conflict_opposite)
   if (position_now > 0) then
      is_long_entry = .false.
   else if (position_now < 0) then
      is_short_entry = .false.
   else
      is_long_entry = .false.
      is_short_entry = .false.
   end if
case default
   is_long_entry = .false.
   is_short_entry = .false.
end select
end subroutine resolve_dir_conflict

!> an entry against the current position (opposite_*)
subroutine resolve_opposite_entry(position_now, is_long_entry, is_long_exit, is_short_entry, &
   is_short_exit, mode, accumulate)
real(kind=dp), intent(in) :: position_now
logical, intent(inout) :: is_long_entry, is_long_exit, is_short_entry, is_short_exit
integer, intent(in) :: mode
integer, intent(inout) :: accumulate
if (position_now > 0 .and. is_short_entry) then
   select case (mode)
   case (opposite_ignore)
      is_short_entry = .false.
   case (opposite_close)
      is_short_entry = .false.
      is_long_exit = .true.
      accumulate = accumulate_disabled
   case (opposite_close_reduce)
      is_short_entry = .false.
      is_long_exit = .true.
   case (opposite_reverse)
      accumulate = accumulate_disabled
   end select
end if
if (position_now < 0 .and. is_long_entry) then
   select case (mode)
   case (opposite_ignore)
      is_long_entry = .false.
   case (opposite_close)
      is_long_entry = .false.
      is_short_exit = .true.
      accumulate = accumulate_disabled
   case (opposite_close_reduce)
      is_long_entry = .false.
      is_short_exit = .true.
   case (opposite_reverse)
      accumulate = accumulate_disabled
   end select
end if
end subroutine resolve_opposite_entry

!> the order size, size type and direction of the signals
subroutine signals_to_size(position_now, is_long_entry, is_long_exit, is_short_entry, &
   is_short_exit, size, size_type, accumulate, val_price_now, order_size, order_size_type, &
   order_direction)
real(kind=dp), intent(in) :: position_now, size, val_price_now
logical, intent(in) :: is_long_entry, is_long_exit, is_short_entry, is_short_exit
integer, intent(in) :: size_type, accumulate
real(kind=dp), intent(out) :: order_size
integer, intent(out) :: order_size_type, order_direction
real(kind=dp) :: abs_pos
if (size_type /= size_amount .and. size_type /= size_value .and. size_type /= size_percent) &
   call vbt_error('Only SizeType.Amount, SizeType.Value, and SizeType.Percent are supported')
order_size = 0
order_size_type = size_type
order_direction = dir_both
abs_pos = abs(position_now)
if (is_less(size, 0.0_dp)) call vbt_error('Negative size is not allowed. You must express direction using signals.')
if (position_now > 0) then
   if (is_short_entry) then
      if (accumulate == accumulate_both .or. accumulate == accumulate_remove_only) then
         order_size = -size
      else
         order_size = -abs_pos
         if (.not. is_nan(size)) then
            if (size_type == size_percent) &
               call vbt_error('SizeType.Percent does not support position reversal using signals')
            if (size_type == size_value) then
               order_size = order_size - size/val_price_now
            else
               order_size = order_size - size
            end if
         end if
         order_size_type = size_amount
      end if
   else if (is_long_exit) then
      order_direction = dir_long_only
      if (accumulate == accumulate_both .or. accumulate == accumulate_remove_only) then
         order_size = -size
      else
         order_size = -abs_pos
         order_size_type = size_amount
      end if
   else if (is_long_entry) then
      order_direction = dir_long_only
      if (accumulate == accumulate_both .or. accumulate == accumulate_add_only) order_size = size
   end if
else if (position_now < 0) then
   if (is_long_entry) then
      if (accumulate == accumulate_both .or. accumulate == accumulate_remove_only) then
         order_size = size
      else
         order_size = abs_pos
         if (.not. is_nan(size)) then
            if (size_type == size_percent) &
               call vbt_error('SizeType.Percent does not support position reversal using signals')
            if (size_type == size_value) then
               order_size = order_size + size/val_price_now
            else
               order_size = order_size + size
            end if
         end if
         order_size_type = size_amount
      end if
   else if (is_short_exit) then
      order_direction = dir_short_only
      if (accumulate == accumulate_both .or. accumulate == accumulate_remove_only) then
         order_size = size
      else
         order_size = abs_pos
         order_size_type = size_amount
      end if
   else if (is_short_entry) then
      order_direction = dir_short_only
      if (accumulate == accumulate_both .or. accumulate == accumulate_add_only) order_size = -size
   end if
else if (is_long_entry) then
   order_size = size
else if (is_short_entry) then
   order_size = -size
end if
end subroutine signals_to_size

!> the price at which a stop is hit in a bar (NaN if it is not): below the stop
!> price for a stop loss of a long position (hit_below), above it otherwise
real(kind=dp) function get_stop_price(position_now, stop_price_in, stop, open, low, high, &
   hit_below) result(p)
real(kind=dp), intent(in) :: position_now, stop_price_in, stop, open, low, high
logical, intent(in) :: hit_below
real(kind=dp) :: stop_price
if (stop < 0) call vbt_error('Stop value must be 0 or greater')
p = nan()
if ((position_now > 0 .and. hit_below) .or. (position_now < 0 .and. .not. hit_below)) then
   stop_price = stop_price_in*(1 - stop)
   if (open <= stop_price) then
      p = open
   else if (low <= stop_price .and. stop_price <= high) then
      p = stop_price
   end if
else if ((position_now < 0 .and. hit_below) .or. (position_now > 0 .and. .not. hit_below)) then
   stop_price = stop_price_in*(1 + stop)
   if (stop_price <= open) then
      p = open
   else if (low <= stop_price .and. stop_price <= high) then
      p = stop_price
   end if
end if
end function get_stop_price

logical function should_update_stop(stop, mode)
real(kind=dp), intent(in) :: stop
integer, intent(in) :: mode
should_update_stop = .false.
if (mode == stop_update_override .or. mode == stop_update_override_nan) then
   if (.not. is_nan(stop) .or. mode == stop_update_override_nan) should_update_stop = .true.
end if
end function should_update_stop

!> simulate from entry and exit signals (simulate_from_signals_nb): entries and
!> exits with a direction, or long and short entries and exits (ls_mode)
subroutine simulate_from_signals(nrow, ncol, group_lens, init_cash, call_seq, records, entries, &
   exits, direction, long_entries, long_exits, short_entries, short_exits, sizes, price, &
   size_type, fees, fixed_fees, slippage, min_size, max_size, size_granularity, reject_prob, &
   lock_cash, allow_partial, raise_reject, accumulate, upon_long_conflict, upon_short_conflict, &
   upon_dir_conflict, upon_opposite_entry, val_price, open, high, low, close, sl_stop, sl_trail, &
   tp_stop, stop_entry_price_mode, stop_exit_price_mode, upon_stop_exit, upon_stop_update, &
   use_stops, auto_call_seq, ffill_val_price, update_value)
integer, intent(in) :: nrow, ncol, group_lens(:)
real(kind=dp), intent(in) :: init_cash(:)
integer, intent(inout) :: call_seq(:, :)
type(order_records), intent(out) :: records
type(flex_bool), intent(in) :: entries, exits, long_entries, long_exits, short_entries, &
   short_exits, lock_cash, allow_partial, raise_reject, sl_trail
type(flex_int), intent(in) :: direction, size_type, accumulate, upon_long_conflict, &
   upon_short_conflict, upon_dir_conflict, upon_opposite_entry, stop_entry_price_mode, &
   stop_exit_price_mode, upon_stop_exit, upon_stop_update
type(flex_real), intent(in) :: sizes, price, fees, fixed_fees, slippage, min_size, max_size, &
   size_granularity, reject_prob, val_price, open, high, low, close, sl_stop, tp_stop
logical, intent(in) :: use_stops, auto_call_seq, ffill_val_price, update_value
logical :: cash_sharing, is_long_entry, is_long_exit, is_short_entry, is_short_exit, e, x, le, &
   lx, se, sx
real(kind=dp) :: last_position(ncol), last_debt(ncol), last_val_price(ncol), price_arr(ncol), &
   size_arr(ncol), slippage_arr(ncol), temp_order_value(ncol), sl_init_price(ncol), &
   sl_curr_price(ncol), sl_curr_stop(ncol), tp_init_price(ncol), tp_curr_stop(ncol)
integer :: size_type_arr(ncol), direction_arr(ncol), sl_init_i(ncol), sl_curr_i(ncol), tp_init_i(ncol)
logical :: sl_curr_trail(ncol)
real(kind=dp) :: cash_now, free_cash_now, value_now, p, vp, o_, h_, l_, c_, stop_price, slip, &
   sz, asset_value_now, val_price_now, new_init_price, position_before, sl_s, tp_s
integer :: g, from_col, to_col, group_len, i, k, col, col_i, acc, st_type, dirn, d
type(exec_state_t) :: st
type(order_t) :: o
type(order_result_t) :: res
cash_sharing = any(group_lens > 1)
call check_groups(group_lens, ncol, init_cash, cash_sharing)
call records%init(max(nrow*ncol, 1))
last_position = 0
last_debt = 0
last_val_price = nan()
sl_init_i = 0; sl_init_price = nan(); sl_curr_i = 0; sl_curr_price = nan(); sl_curr_stop = nan()
sl_curr_trail = .false.; tp_init_i = 0; tp_init_price = nan(); tp_curr_stop = nan()
price_arr = nan()
from_col = 1
do g = 1, size(group_lens)
   to_col = from_col + group_lens(g)
   group_len = group_lens(g)
   cash_now = init_cash(g)
   free_cash_now = init_cash(g)
   do i = 1, nrow
      do k = 0, group_len - 1
         col = from_col + k
         p = resolve_price(price%at(i, col), i, col, close, open)
         vp = val_price%at(i, col)
         if (is_inf(vp)) then
            if (vp > 0) then
               vp = p
            else if (i > 1) then
               vp = close%at(i - 1, col)
            else
               vp = nan()
            end if
         end if
         if (.not. is_nan(vp) .or. .not. ffill_val_price) last_val_price(col) = vp
         price_arr(col) = p
      end do
      do k = 0, group_len - 1
         col = from_col + k
         p = price_arr(col)
         slip = slippage%at(i, col)
         stop_price = nan()
         if (use_stops) then
            if (.not. is_nan(sl_curr_stop(col)) .or. .not. is_nan(tp_curr_stop(col))) then
               o_ = open%at(i, col)
               h_ = high%at(i, col)
               l_ = low%at(i, col)
               c_ = close%at(i, col)
               if (is_nan(o_)) o_ = c_
               if (is_nan(l_)) l_ = min(o_, c_)
               if (is_nan(h_)) h_ = max(o_, c_)
               if (.not. is_nan(sl_curr_stop(col))) stop_price = get_stop_price(last_position(col), &
                  sl_curr_price(col), sl_curr_stop(col), o_, l_, h_, .true.)
               if (is_nan(stop_price) .and. .not. is_nan(tp_curr_stop(col))) &
                  stop_price = get_stop_price(last_position(col), tp_init_price(col), tp_curr_stop(col), &
                  o_, l_, h_, .false.)
               if (.not. is_nan(sl_curr_stop(col)) .and. sl_curr_trail(col)) then
                  if (last_position(col) > 0) then
                     if (h_ > sl_curr_price(col)) then
                        sl_curr_i(col) = i
                        sl_curr_price(col) = h_
                     end if
                  else if (last_position(col) < 0) then
                     if (l_ < sl_curr_price(col)) then
                        sl_curr_i(col) = i
                        sl_curr_price(col) = l_
                     end if
                  end if
               end if
            end if
         end if
         acc = accumulate%at(i, col)
         if (use_stops .and. .not. is_nan(stop_price)) then
            call generate_stop_signal(last_position(col), upon_stop_exit%at(i, col), acc, &
               is_long_entry, is_long_exit, is_short_entry, is_short_exit)
            select case (stop_exit_price_mode%at(i, col))
            case (stop_exit_stop_market)
               p = stop_price
            case (stop_exit_stop_limit)
               p = stop_price
               slip = 0
            case (stop_exit_close)
               p = close%at(i, col)
            end select
         else
            e = entries%at(i, col)
            x = exits%at(i, col)
            le = long_entries%at(i, col)
            lx = long_exits%at(i, col)
            se = short_entries%at(i, col)
            sx = short_exits%at(i, col)
            if (e .or. x) then
               d = direction%at(i, col)
               if (d == dir_long_only) then
                  is_long_entry = e .or. le
                  is_long_exit = x .or. lx
                  is_short_entry = se
                  is_short_exit = sx
               else if (d == dir_short_only) then
                  is_long_entry = le
                  is_long_exit = lx
                  is_short_entry = e .or. se
                  is_short_exit = x .or. sx
               else
                  is_long_entry = e .or. le
                  is_long_exit = lx
                  is_short_entry = x .or. se
                  is_short_exit = sx
               end if
            else
               is_long_entry = le
               is_long_exit = lx
               is_short_entry = se
               is_short_exit = sx
            end if
            if (is_long_entry .or. is_short_entry) then
               call resolve_signal_conflict(last_position(col), is_long_entry, is_long_exit, &
                  dir_long_only, upon_long_conflict%at(i, col))
               call resolve_signal_conflict(last_position(col), is_short_entry, is_short_exit, &
                  dir_short_only, upon_short_conflict%at(i, col))
               call resolve_dir_conflict(last_position(col), is_long_entry, is_short_entry, &
                  upon_dir_conflict%at(i, col))
               call resolve_opposite_entry(last_position(col), is_long_entry, is_long_exit, &
                  is_short_entry, is_short_exit, upon_opposite_entry%at(i, col), acc)
            end if
         end if
         call signals_to_size(last_position(col), is_long_entry, is_long_exit, is_short_entry, &
            is_short_exit, sizes%at(i, col), size_type%at(i, col), acc, last_val_price(col), sz, &
            st_type, dirn)
         price_arr(col) = p
         slippage_arr(col) = slip
         size_arr(col) = sz
         size_type_arr(col) = st_type
         direction_arr(col) = dirn
         if (cash_sharing) then
            if (sz == 0) then
               temp_order_value(k + 1) = 0
            else if (st_type == size_amount) then
               temp_order_value(k + 1) = sz*last_val_price(col)
            else if (st_type == size_value) then
               temp_order_value(k + 1) = sz
            else if (sz >= 0) then
               temp_order_value(k + 1) = sz*cash_now
            else
               asset_value_now = last_position(col)*last_val_price(col)
               if (dirn == dir_long_only) then
                  temp_order_value(k + 1) = sz*asset_value_now
               else
                  temp_order_value(k + 1) = sz*(2*max(asset_value_now, 0.0_dp) + max(free_cash_now, 0.0_dp))
               end if
            end if
         end if
      end do
      if (cash_sharing) then
         if (auto_call_seq) call insert_argsort(temp_order_value(1:group_len), &
            call_seq(i, from_col:to_col - 1))
         value_now = cash_now
         do k = 0, group_len - 1
            col = from_col + k
            if (last_position(col) /= 0) value_now = value_now + last_position(col)*last_val_price(col)
         end do
      end if
      do k = 0, group_len - 1
         col = from_col + k
         if (cash_sharing) then
            col_i = call_seq(i, col)
            if (col_i >= group_len) call vbt_error('Call index exceeds bounds of the group')
            col = from_col + col_i
         end if
         st = exec_state_t(cash_now, last_position(col), last_debt(col), free_cash_now)
         val_price_now = last_val_price(col)
         if (.not. cash_sharing) then
            value_now = cash_now
            if (st%position /= 0) value_now = value_now + st%position*val_price_now
         end if
         sz = size_arr(col)
         if (sz /= 0) then
            if (direction_arr(col) == dir_short_only) sz = -sz
            o = order_nb(size=sz, price=price_arr(col), size_type=size_type_arr(col), &
               direction=direction_arr(col), fees=fees%at(i, col), fixed_fees=fixed_fees%at(i, col), &
               slippage=slippage_arr(col), min_size=min_size%at(i, col), max_size=max_size%at(i, col), &
               size_granularity=size_granularity%at(i, col), reject_prob=reject_prob%at(i, col), &
               lock_cash=lock_cash%at(i, col), allow_partial=allow_partial%at(i, col), &
               raise_reject=raise_reject%at(i, col))
            position_before = st%position
            call process_order(i, col, st, val_price_now, value_now, update_value, o, records, res)
            cash_now = st%cash
            free_cash_now = st%free_cash
            if (use_stops .and. res%status == status_filled) then
               if (st%position == 0) then
                  sl_curr_i(col) = 0; sl_init_i(col) = 0
                  sl_curr_price(col) = nan(); sl_init_price(col) = nan()
                  sl_curr_stop(col) = nan()
                  sl_curr_trail(col) = .false.
                  tp_init_i(col) = 0
                  tp_init_price(col) = nan()
                  tp_curr_stop(col) = nan()
               else
                  select case (stop_entry_price_mode%at(i, col))
                  case (stop_entry_val_price); new_init_price = val_price_now
                  case (stop_entry_price); new_init_price = o%price
                  case (stop_entry_fill_price); new_init_price = res%price
                  case default; new_init_price = close%at(i, col)
                  end select
                  sl_s = sl_stop%at(i, col)
                  tp_s = tp_stop%at(i, col)
                  if (position_before == 0 .or. sign_of(st%position) /= sign_of(position_before)) then
                     sl_curr_i(col) = i; sl_init_i(col) = i
                     sl_curr_price(col) = new_init_price; sl_init_price(col) = new_init_price
                     sl_curr_stop(col) = sl_s
                     sl_curr_trail(col) = sl_trail%at(i, col)
                     tp_init_i(col) = i
                     tp_init_price(col) = new_init_price
                     tp_curr_stop(col) = tp_s
                  else if (abs(st%position) > abs(position_before)) then
                     if (should_update_stop(sl_s, upon_stop_update%at(i, col))) then
                        sl_curr_i(col) = i; sl_init_i(col) = i
                        sl_curr_price(col) = new_init_price; sl_init_price(col) = new_init_price
                        sl_curr_stop(col) = sl_s
                        sl_curr_trail(col) = sl_trail%at(i, col)
                     end if
                     if (should_update_stop(tp_s, upon_stop_update%at(i, col))) then
                        tp_init_i(col) = i
                        tp_init_price(col) = new_init_price
                        tp_curr_stop(col) = tp_s
                     end if
                  end if
               end if
            end if
         end if
         last_position(col) = st%position
         last_debt(col) = st%debt
         if (.not. is_nan(val_price_now) .or. .not. ffill_val_price) last_val_price(col) = val_price_now
      end do
   end do
   from_col = to_col
end do
call records%trim()
end subroutine simulate_from_signals

!-----------------------------------------------------------------------------
! order function
!-----------------------------------------------------------------------------

!> the PnL and return of a trade
subroutine get_trade_stats(size, entry_price, entry_fees, exit_price, exit_fees, direction, pnl, ret)
real(kind=dp), intent(in) :: size, entry_price, entry_fees, exit_price, exit_fees
integer, intent(in) :: direction
real(kind=dp), intent(out) :: pnl, ret
real(kind=dp) :: entry_val, val_diff
entry_val = size*entry_price
val_diff = add_tol(size*exit_price, -entry_val)
if (val_diff /= 0 .and. direction == trade_short) val_diff = -val_diff
pnl = val_diff - entry_fees - exit_fees
ret = pnl/entry_val
end subroutine get_trade_stats

subroutine update_open_pos_stats(r, position_now, price)
type(pos_record_t), intent(inout) :: r
real(kind=dp), intent(in) :: position_now, price
real(kind=dp) :: exit_price
if (r%id >= 0 .and. r%status == trade_open) then
   if (is_nan(r%exit_price)) then
      exit_price = price
   else
      exit_price = ((r%size - abs(position_now))*r%exit_price + abs(position_now)*price)/r%size
   end if
   call get_trade_stats(r%size, r%entry_price, r%entry_fees, exit_price, r%exit_fees, r%direction, &
      r%pnl, r%ret)
end if
end subroutine update_open_pos_stats

subroutine update_pos_record(r, i, col, position_before, position_now, res)
type(pos_record_t), intent(inout) :: r
integer, intent(in) :: i, col
real(kind=dp), intent(in) :: position_before, position_now
type(order_result_t), intent(in) :: res
real(kind=dp) :: exit_size_sum
if (res%status /= status_filled) return
if (position_before == 0 .and. position_now /= 0) then
   r%id = r%id + 1
   r%col = col
   r%size = res%size
   r%entry_idx = i
   r%entry_price = res%price
   r%entry_fees = res%fees
   r%exit_idx = 0
   r%exit_price = nan()
   r%exit_fees = 0
   r%direction = merge(trade_long, trade_short, res%side == side_buy)
   r%status = trade_open
else if (position_before /= 0 .and. position_now == 0) then
   r%exit_idx = i
   if (is_nan(r%exit_price)) then
      r%exit_price = res%price
   else
      exit_size_sum = r%size - abs(position_before)
      r%exit_price = (exit_size_sum*r%exit_price + abs(position_before)*res%price)/r%size
   end if
   r%exit_fees = r%exit_fees + res%fees
   call get_trade_stats(r%size, r%entry_price, r%entry_fees, r%exit_price, r%exit_fees, &
      r%direction, r%pnl, r%ret)
   r%status = trade_closed
else if (sign_of(position_before) /= sign_of(position_now)) then
   r%id = r%id + 1
   r%size = abs(position_now)
   r%entry_idx = i
   r%entry_price = res%price
   r%entry_fees = abs(position_now)/abs(position_now - position_before)*res%fees
   r%exit_idx = 0
   r%exit_price = nan()
   r%exit_fees = 0
   r%direction = merge(trade_long, trade_short, res%side == side_buy)
   r%status = trade_open
else if (abs(position_before) <= abs(position_now)) then
   r%entry_price = (r%size*r%entry_price + res%size*res%price)/(r%size + res%size)
   r%entry_fees = r%entry_fees + res%fees
   r%size = r%size + res%size
else
   if (is_nan(r%exit_price)) then
      r%exit_price = res%price
   else
      exit_size_sum = r%size - abs(position_before)
      r%exit_price = (exit_size_sum*r%exit_price + res%size*res%price)/(exit_size_sum + res%size)
   end if
   r%exit_fees = r%exit_fees + res%fees
end if
call update_open_pos_stats(r, position_now, res%price)
end subroutine update_pos_record

real(kind=dp) function group_value(c, g, from_col, to_col)
type(sim_context_t), intent(in) :: c
integer, intent(in) :: g, from_col, to_col
integer :: col
group_value = c%last_cash(g)
do col = from_col, to_col - 1
   if (c%last_position(col) /= 0) group_value = group_value + c%last_position(col)*c%last_val_price(col)
end do
end function group_value

!> simulate with an order function (simulate_nb): for each group, row and column of
!> an active segment, f%order(c) gives the order
subroutine simulate(close, group_lens, init_cash, cash_sharing, call_seq, f, records, &
   ffill_val_price, update_value)
real(kind=dp), intent(in) :: close(:, :)
integer, intent(in) :: group_lens(:)
real(kind=dp), intent(in) :: init_cash(:)
logical, intent(in) :: cash_sharing
integer, intent(in) :: call_seq(:, :)
class(order_func_t), intent(inout) :: f
type(order_records), intent(out) :: records
logical, intent(in), optional :: ffill_val_price, update_value
type(sim_context_t) :: c
real(kind=dp), allocatable :: temp_value(:)
integer :: g, i, k, col, col_i, cs_idx, nrow, ncol
logical :: ffill, updv, active
type(exec_state_t) :: st
type(order_t) :: o
type(order_result_t) :: res
real(kind=dp) :: position_before, vp, v
ffill = .true.
if (present(ffill_val_price)) ffill = ffill_val_price
updv = .false.
if (present(update_value)) updv = update_value
nrow = size(close, 1)
ncol = size(close, 2)
call check_groups(group_lens, ncol, init_cash, cash_sharing)
c%nrow = nrow
c%ncol = ncol
c%cash_sharing = cash_sharing
c%close = close
c%group_lens = group_lens
c%init_cash = init_cash
c%last_cash = init_cash
c%last_free_cash = init_cash
c%last_value = init_cash
c%second_last_value = init_cash
temp_value = init_cash
allocate (c%last_return(size(init_cash)))
c%last_return = nan()
allocate (c%last_position(ncol), c%last_debt(ncol), c%last_val_price(ncol), c%last_pos_record(ncol))
c%last_position = 0
c%last_debt = 0
c%last_val_price = nan()
call c%orders%init(max(nrow*ncol, 1))
c%from_col = 1
do g = 1, size(group_lens)
   c%group = g
   c%group_len = group_lens(g)
   c%to_col = c%from_col + group_lens(g)
   do i = 1, nrow
      c%i = i
      c%call_seq_now = call_seq(i, c%from_col:c%to_col - 1)
      active = f%segment_active(i, g)
      if (active) call f%pre_segment(c)
      do col = c%from_col, c%to_col - 1
         call update_open_pos_stats(c%last_pos_record(col), c%last_position(col), c%last_val_price(col))
      end do
      if (cash_sharing) then
         c%last_value(g) = group_value(c, g, c%from_col, c%to_col)
         c%last_return(g) = get_return_v(c%second_last_value(g), c%last_value(g))
      else
         do col = c%from_col, c%to_col - 1
            if (c%last_position(col) == 0) then
               c%last_value(col) = c%last_cash(col)
            else
               c%last_value(col) = c%last_cash(col) + c%last_position(col)*c%last_val_price(col)
            end if
            c%last_return(col) = get_return_v(c%second_last_value(col), c%last_value(col))
         end do
      end if
      if (active) then
         do k = 1, c%group_len
            col_i = c%call_seq_now(k)
            if (col_i >= c%group_len) call vbt_error('Call index exceeds bounds of the group')
            col = c%from_col + col_i
            c%col = col
            c%call_idx = k
            cs_idx = merge(g, col, cash_sharing)
            c%position_now = c%last_position(col)
            c%debt_now = c%last_debt(col)
            c%val_price_now = c%last_val_price(col)
            c%cash_now = c%last_cash(cs_idx)
            c%free_cash_now = c%last_free_cash(cs_idx)
            c%value_now = c%last_value(cs_idx)
            c%return_now = c%last_return(cs_idx)
            o = f%order(c)
            if (is_inf(o%price)) then
               if (o%price > 0) then
                  o%price = close(i, col)
               else if (i > 1) then
                  o%price = close(i - 1, col)
               else
                  o%price = nan()
               end if
            end if
            st = exec_state_t(c%cash_now, c%position_now, c%debt_now, c%free_cash_now)
            vp = c%val_price_now
            v = c%value_now
            position_before = st%position
            call process_order(i, col, st, vp, v, updv, o, c%orders, res)
            c%cash_now = st%cash
            c%position_now = st%position
            c%debt_now = st%debt
            c%free_cash_now = st%free_cash
            c%val_price_now = vp
            c%value_now = v
            c%return_now = get_return_v(c%second_last_value(cs_idx), v)
            c%last_position(col) = st%position
            c%last_debt(col) = st%debt
            if (.not. is_nan(vp) .or. .not. ffill) c%last_val_price(col) = vp
            c%last_cash(cs_idx) = st%cash
            c%last_free_cash(cs_idx) = st%free_cash
            c%last_value(cs_idx) = v
            c%last_return(cs_idx) = c%return_now
            call update_pos_record(c%last_pos_record(col), i, col, position_before, st%position, res)
            c%order_result = res
            call f%post_order(c)
         end do
      end if
      do col = c%from_col, c%to_col - 1
         if (.not. is_nan(close(i, col)) .or. .not. ffill) c%last_val_price(col) = close(i, col)
      end do
      if (cash_sharing) then
         c%last_value(g) = group_value(c, g, c%from_col, c%to_col)
         c%second_last_value(g) = temp_value(g)
         temp_value(g) = c%last_value(g)
         c%last_return(g) = get_return_v(c%second_last_value(g), c%last_value(g))
      else
         do col = c%from_col, c%to_col - 1
            if (c%last_position(col) == 0) then
               c%last_value(col) = c%last_cash(col)
            else
               c%last_value(col) = c%last_cash(col) + c%last_position(col)*c%last_val_price(col)
            end if
            c%second_last_value(col) = temp_value(col)
            temp_value(col) = c%last_value(col)
            c%last_return(col) = get_return_v(c%second_last_value(col), c%last_value(col))
         end do
      end if
      do col = c%from_col, c%to_col - 1
         call update_open_pos_stats(c%last_pos_record(col), c%last_position(col), c%last_val_price(col))
      end do
      if (active) call f%post_segment(c)
   end do
   c%from_col = c%to_col
end do
records = c%orders
call records%trim()
end subroutine simulate

end module vbt_simulation
