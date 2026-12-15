!> Order execution of vectorbt (vectorbt.portfolio.nb): orders, their results, buying
!> and selling with fees, slippage, size limits and granularity, cash locking and
!> short selling with debt, and order records.
module vbt_orders
use vbt_base
implicit none
private
public :: order_t, order_result_t, exec_state_t, order_records, order_nb, close_position_order, &
   no_order, buy, sell, execute_order, process_order, update_value, floor_to_granularity, &
   size_granularity_rel_tol, n_orders, col_order_index, get_return_v

real(kind=dp), parameter :: size_granularity_rel_tol = 4*epsilon(1.0_dp)

!> an order (vectorbt's Order): size, price (+inf: the close; -inf: the open or the
!> previous close), size_type (size_*), direction (dir_*), fees (a fraction of the
!> value), fixed fees, slippage (a fraction of the price), size limits and options
type :: order_t
   real(kind=dp) :: size = 0, price = 0, fees = 0, fixed_fees = 0, slippage = 0, min_size = 0, &
      max_size = 0, size_granularity = 0, reject_prob = 0
   integer :: size_type = size_amount, direction = dir_both
   logical :: lock_cash = .false., allow_partial = .true., raise_reject = .false., log = .false.
end type order_t

!> the result of an order: filled size, price with slippage, fees, side (side_*),
!> status (status_*) and status information (info_*, or -1)
type :: order_result_t
   real(kind=dp) :: size = 0, price = 0, fees = 0
   integer :: side = -1, status = status_ignored, status_info = -1
end type order_result_t

!> the state of a column (or a group with cash sharing) before and after an order
type :: exec_state_t
   real(kind=dp) :: cash = 0, position = 0, debt = 0, free_cash = 0
end type exec_state_t

!> filled orders (vectorbt's order_dt); idx (row) and col are 1-based
type :: order_records
   integer :: n = 0
   integer, allocatable :: id(:), col(:), idx(:), side(:)
   real(kind=dp), allocatable :: size(:), price(:), fees(:)
contains
   procedure :: init => records_init
   procedure :: add => records_add
   procedure :: trim => records_trim
end type order_records

contains

subroutine records_init(self, cap)
class(order_records), intent(inout) :: self
integer, intent(in) :: cap
self%n = 0
if (allocated(self%id)) deallocate (self%id, self%col, self%idx, self%side, self%size, &
   self%price, self%fees)
allocate (self%id(cap), self%col(cap), self%idx(cap), self%side(cap), self%size(cap), &
   self%price(cap), self%fees(cap))
end subroutine records_init

subroutine records_add(self, i, col, res)
class(order_records), intent(inout) :: self
integer, intent(in) :: i, col
type(order_result_t), intent(in) :: res
integer, allocatable :: ti(:)
real(kind=dp), allocatable :: tr(:)
integer :: cap
if (.not. allocated(self%id)) call self%init(64)
if (self%n == size(self%id)) then
   cap = 2*size(self%id) + 1
   ti = self%id; deallocate (self%id); allocate (self%id(cap)); self%id(:self%n) = ti(:self%n)
   ti = self%col; deallocate (self%col); allocate (self%col(cap)); self%col(:self%n) = ti(:self%n)
   ti = self%idx; deallocate (self%idx); allocate (self%idx(cap)); self%idx(:self%n) = ti(:self%n)
   ti = self%side; deallocate (self%side); allocate (self%side(cap)); self%side(:self%n) = ti(:self%n)
   tr = self%size; deallocate (self%size); allocate (self%size(cap)); self%size(:self%n) = tr(:self%n)
   tr = self%price; deallocate (self%price); allocate (self%price(cap)); self%price(:self%n) = tr(:self%n)
   tr = self%fees; deallocate (self%fees); allocate (self%fees(cap)); self%fees(:self%n) = tr(:self%n)
end if
self%n = self%n + 1
self%id(self%n) = self%n
self%col(self%n) = col
self%idx(self%n) = i
self%size(self%n) = res%size
self%price(self%n) = res%price
self%fees(self%n) = res%fees
self%side(self%n) = res%side
end subroutine records_add

subroutine records_trim(self)
class(order_records), intent(inout) :: self
integer :: n
n = self%n
if (.not. allocated(self%id)) call self%init(0)
self%id = self%id(1:n); self%col = self%col(1:n); self%idx = self%idx(1:n)
self%side = self%side(1:n); self%size = self%size(1:n); self%price = self%price(1:n)
self%fees = self%fees(1:n)
end subroutine records_trim

integer function n_orders(r)
type(order_records), intent(in) :: r
n_orders = r%n
end function n_orders

!> the indices of the orders of each column, in order: column c has
!> idx(start(c):start(c)+len(c)-1)
subroutine col_order_index(col, ncol, idx, start, len)
integer, intent(in) :: col(:), ncol
integer, allocatable, intent(out) :: idx(:), start(:), len(:)
integer :: k, c
integer, allocatable :: pos(:)
allocate (len(ncol), start(ncol), idx(size(col)), pos(ncol))
len = 0
do k = 1, size(col)
   len(col(k)) = len(col(k)) + 1
end do
start(1) = 1
do c = 2, ncol
   start(c) = start(c - 1) + len(c - 1)
end do
pos = start
do k = 1, size(col)
   idx(pos(col(k))) = k
   pos(col(k)) = pos(col(k)) + 1
end do
end subroutine col_order_index

!> an order with vectorbt's defaults (order_nb): size NaN (nothing), price +inf
function order_nb(size, price, size_type, direction, fees, fixed_fees, slippage, min_size, &
   max_size, size_granularity, reject_prob, lock_cash, allow_partial, raise_reject) result(o)
real(kind=dp), intent(in), optional :: size, price, fees, fixed_fees, slippage, min_size, max_size, &
   size_granularity, reject_prob
integer, intent(in), optional :: size_type, direction
logical, intent(in), optional :: lock_cash, allow_partial, raise_reject
type(order_t) :: o
o = order_t()
o%size = nan()
if (present(size)) o%size = size
o%price = pos_inf()
if (present(price)) o%price = price
if (present(size_type)) o%size_type = size_type
if (present(direction)) o%direction = direction
if (present(fees)) o%fees = fees
if (present(fixed_fees)) o%fixed_fees = fixed_fees
if (present(slippage)) o%slippage = slippage
if (present(min_size)) o%min_size = min_size
o%max_size = pos_inf()
if (present(max_size)) o%max_size = max_size
o%size_granularity = nan()
if (present(size_granularity)) o%size_granularity = size_granularity
if (present(reject_prob)) o%reject_prob = reject_prob
if (present(lock_cash)) o%lock_cash = lock_cash
if (present(allow_partial)) o%allow_partial = allow_partial
if (present(raise_reject)) o%raise_reject = raise_reject
end function order_nb

!> an order closing the position (target amount 0)
function close_position_order(price, fees, fixed_fees, slippage) result(o)
real(kind=dp), intent(in), optional :: price, fees, fixed_fees, slippage
type(order_t) :: o
o = order_nb(size=0.0_dp, price=price, size_type=size_target_amount, fees=fees, &
   fixed_fees=fixed_fees, slippage=slippage)
end function close_position_order

!> an order that is not processed (vectorbt's NoOrder)
function no_order() result(o)
type(order_t) :: o
o = order_nb()
end function no_order

!> size floored to a multiple of the granularity (a multiple up to rounding counts)
elemental real(kind=dp) function floor_to_granularity(size, granularity) result(out)
real(kind=dp), intent(in) :: size, granularity
real(kind=dp) :: lots, nearest
lots = size/granularity
nearest = floor(lots + 0.5_dp)
if (abs(lots - nearest) <= size_granularity_rel_tol*abs(nearest)) then
   lots = nearest
else
   lots = floor(lots)
end if
out = min(lots*granularity, size)
end function floor_to_granularity

function not_filled(status, info) result(r)
integer, intent(in) :: status, info
type(order_result_t) :: r
r = order_result_t()
r%size = nan(); r%price = nan(); r%fees = nan()
r%side = -1
r%status = status
r%status_info = info
end function not_filled

!> buy size units at price (vectorbt's buy_nb)
subroutine buy(st, size, price, direction, fees, fixed_fees, slippage, min_size, max_size, &
   size_granularity, lock_cash, allow_partial, percent, new_st, res)
type(exec_state_t), intent(in) :: st
real(kind=dp), intent(in) :: size, price, fees, fixed_fees, slippage, min_size, max_size, &
   size_granularity, percent
integer, intent(in) :: direction
logical, intent(in) :: lock_cash, allow_partial
type(exec_state_t), intent(out) :: new_st
type(order_result_t), intent(out) :: res
real(kind=dp) :: adj_price, cash_limit, cover_req_cash, cover_free_cash, avg_entry_price, &
   max_short_size, adj_size, req_cash, req_fees, total_req_cash, final_size, fees_paid, &
   final_req_cash, max_req_cash, max_acq_size, new_req_cash, short_size, debt_diff
new_st = st
adj_price = price*(1 + slippage)
if (lock_cash) then
   if (st%position >= 0) then
      cash_limit = st%free_cash
   else
      cover_req_cash = abs(st%position)*adj_price*(1 + fees) + fixed_fees
      cover_free_cash = add_tol(st%free_cash + 2*st%debt, -cover_req_cash)
      if (cover_free_cash > 0) then
         cash_limit = st%free_cash + 2*st%debt
      else if (cover_free_cash < 0) then
         avg_entry_price = st%debt/abs(st%position)
         max_short_size = (st%free_cash - fixed_fees)/(adj_price*(1 + fees) - 2*avg_entry_price)
         cash_limit = max_short_size*adj_price*(1 + fees) + fixed_fees
      else
         cash_limit = st%cash
      end if
   end if
else
   cash_limit = st%cash
end if
cash_limit = min(cash_limit, st%cash)
if (.not. is_nan(percent)) cash_limit = min(cash_limit, percent*cash_limit)
if (direction == dir_long_only .or. direction == dir_both) then
   if (cash_limit == 0) then
      res = not_filled(status_rejected, info_no_cash_long)
      return
   end if
   if (is_inf(size) .and. is_inf(cash_limit)) call vbt_error('Attempt to go in long direction infinitely')
else if (st%position == 0) then
   res = not_filled(status_rejected, info_no_open_position)
   return
end if
if (direction == dir_short_only) then
   adj_size = min(-st%position, size)
else
   adj_size = size
end if
if (adj_size == 0) then
   res = not_filled(status_ignored, info_size_zero)
   return
end if
if (adj_size > max_size) then
   if (.not. allow_partial) then
      res = not_filled(status_rejected, info_max_size_exceeded)
      return
   end if
   adj_size = max_size
end if
if (.not. is_nan(size_granularity)) adj_size = floor_to_granularity(adj_size, size_granularity)
req_cash = adj_size*adj_price
req_fees = req_cash*fees + fixed_fees
total_req_cash = req_cash + req_fees
if (is_close_or_less(total_req_cash, cash_limit)) then
   final_size = adj_size
   fees_paid = req_fees
   final_req_cash = total_req_cash
else
   max_req_cash = add_tol(cash_limit, -fixed_fees)/(1 + fees)
   if (max_req_cash <= 0) then
      res = not_filled(status_rejected, info_cant_cover_fees)
      return
   end if
   max_acq_size = max_req_cash/adj_price
   if (.not. is_nan(size_granularity)) then
      final_size = floor_to_granularity(max_acq_size, size_granularity)
      new_req_cash = final_size*adj_price
      fees_paid = new_req_cash*fees + fixed_fees
      final_req_cash = new_req_cash + fees_paid
   else
      final_size = max_acq_size
      fees_paid = cash_limit - max_req_cash
      final_req_cash = cash_limit
   end if
end if
if (is_close(adj_size, 0.0_dp)) then
   res = not_filled(status_ignored, info_size_zero)
   return
end if
if (is_less(final_size, min_size)) then
   res = not_filled(status_rejected, info_min_size_not_reached)
   return
end if
if (is_finite(size) .and. is_less(final_size, size) .and. .not. allow_partial) then
   res = not_filled(status_rejected, info_partial_fill)
   return
end if
new_st%cash = add_tol(st%cash, -final_req_cash)
new_st%position = add_tol(st%position, final_size)
if (st%position < 0) then
   if (new_st%position < 0) then
      short_size = final_size
   else
      short_size = abs(st%position)
   end if
   avg_entry_price = st%debt/abs(st%position)
   debt_diff = short_size*avg_entry_price
   new_st%debt = add_tol(st%debt, -debt_diff)
   new_st%free_cash = add_tol(st%free_cash + 2*debt_diff, -final_req_cash)
else
   new_st%debt = st%debt
   new_st%free_cash = add_tol(st%free_cash, -final_req_cash)
end if
res = order_result_t()
res%size = final_size
res%price = adj_price
res%fees = fees_paid
res%side = side_buy
res%status = status_filled
res%status_info = -1
end subroutine buy

!> sell size units at price (vectorbt's sell_nb)
subroutine sell(st, size, price, direction, fees, fixed_fees, slippage, min_size, max_size, &
   size_granularity, lock_cash, allow_partial, percent_in, new_st, res)
type(exec_state_t), intent(in) :: st
real(kind=dp), intent(in) :: size, price, fees, fixed_fees, slippage, min_size, max_size, &
   size_granularity, percent_in
integer, intent(in) :: direction
logical, intent(in) :: lock_cash, allow_partial
type(exec_state_t), intent(out) :: new_st
type(order_result_t), intent(out) :: res
real(kind=dp) :: adj_price, size_limit, long_size, long_cash, total_free_cash, max_size_limit, &
   max_short_size, acq_cash, fees_paid, final_acq_cash, short_size, short_value, free_cash_diff, &
   percent
new_st = st
percent = percent_in
adj_price = price*(1 - slippage)
if (direction == dir_long_only) then
   size_limit = min(st%position, size)
else if (lock_cash .or. (is_inf(size) .and. .not. is_nan(percent))) then
   long_size = max(st%position, 0.0_dp)
   long_cash = long_size*adj_price*(1 - fees)
   total_free_cash = add_tol(st%free_cash, long_cash)
   if (total_free_cash <= 0) then
      if (st%position <= 0) then
         res = not_filled(status_rejected, info_no_cash_short)
         return
      end if
      max_size_limit = long_size
   else
      max_short_size = add_tol(total_free_cash, -fixed_fees)/(adj_price*(1 + fees))
      max_size_limit = add_tol(long_size, max_short_size)
      if (max_size_limit <= 0) then
         res = not_filled(status_rejected, info_cant_cover_fees)
         return
      end if
   end if
   if (lock_cash) then
      if (is_inf(size) .and. .not. is_nan(percent)) then
         size_limit = min(percent*max_size_limit, max_size_limit)
         percent = nan()
      else if (.not. is_nan(percent)) then
         size_limit = min(percent*size, max_size_limit)
         percent = nan()
      else
         size_limit = min(size, max_size_limit)
      end if
   else
      size_limit = max_size_limit
   end if
else
   size_limit = size
end if
if (.not. is_nan(percent)) size_limit = percent*size_limit
if (size_limit > max_size) then
   if (.not. allow_partial) then
      res = not_filled(status_rejected, info_max_size_exceeded)
      return
   end if
   size_limit = max_size
end if
if (direction == dir_short_only .or. direction == dir_both) then
   if (is_inf(size_limit)) call vbt_error('Attempt to go in short direction infinitely')
else if (st%position == 0) then
   res = not_filled(status_rejected, info_no_open_position)
   return
end if
if (.not. is_nan(size_granularity)) size_limit = floor_to_granularity(size_limit, size_granularity)
if (is_close(size_limit, 0.0_dp)) then
   res = not_filled(status_ignored, info_size_zero)
   return
end if
if (is_less(size_limit, min_size)) then
   res = not_filled(status_rejected, info_min_size_not_reached)
   return
end if
if (is_finite(size) .and. is_less(size_limit, size) .and. .not. allow_partial) then
   res = not_filled(status_rejected, info_partial_fill)
   return
end if
acq_cash = size_limit*adj_price
fees_paid = acq_cash*fees + fixed_fees
final_acq_cash = add_tol(acq_cash, -fees_paid)
if (final_acq_cash < 0) then
   res = not_filled(status_rejected, info_cant_cover_fees)
   return
end if
new_st%cash = st%cash + final_acq_cash
new_st%position = add_tol(st%position, -size_limit)
if (new_st%position < 0) then
   if (st%position < 0) then
      short_size = size_limit
   else
      short_size = abs(new_st%position)
   end if
   short_value = short_size*adj_price
   new_st%debt = st%debt + short_value
   free_cash_diff = add_tol(final_acq_cash, -2*short_value)
   new_st%free_cash = add_tol(st%free_cash, free_cash_diff)
else
   new_st%debt = st%debt
   new_st%free_cash = st%free_cash + final_acq_cash
end if
res = order_result_t()
res%size = size_limit
res%price = adj_price
res%fees = fees_paid
res%side = side_sell
res%status = status_filled
res%status_info = -1
end subroutine sell

!> execute an order on a state, given the valuation price and value of the
!> column (or group): sizes of any type are converted to amounts (execute_order_nb)
subroutine execute_order(st_in, val_price_in, value_in, o, new_st, res)
type(exec_state_t), intent(in) :: st_in
real(kind=dp), intent(in) :: val_price_in, value_in
type(order_t), intent(in) :: o
type(exec_state_t), intent(out) :: new_st
type(order_result_t), intent(out) :: res
type(exec_state_t) :: st
real(kind=dp) :: val_price, value, order_size, percent, u
integer :: order_size_type
st = st_in
if (is_close(st%cash, 0.0_dp)) st%cash = 0
if (is_close(st%position, 0.0_dp)) st%position = 0
if (is_close(st%debt, 0.0_dp)) st%debt = 0
if (is_close(st%free_cash, 0.0_dp)) st%free_cash = 0
val_price = val_price_in
if (is_close(val_price, 0.0_dp)) val_price = 0
value = value_in
if (is_close(value, 0.0_dp)) value = 0
new_st = st
if (is_nan(o%size)) then
   res = not_filled(status_ignored, info_size_nan)
   return
end if
if (is_nan(o%price)) then
   res = not_filled(status_ignored, info_price_nan)
   return
end if
if (is_nan(st%cash) .or. st%cash < 0) call vbt_error('cash cannot be NaN and must be greater than 0')
if (.not. is_finite(st%position)) call vbt_error('position must be finite')
if (.not. is_finite(st%debt) .or. st%debt < 0) call vbt_error('debt must be finite and 0 or greater')
if (is_nan(st%free_cash)) call vbt_error('free_cash cannot be NaN')
if (.not. is_finite(o%price) .or. o%price <= 0) call vbt_error('order.price must be finite and greater than 0')
if (o%size_type < 0 .or. o%size_type > 5) call vbt_error('order.size_type is invalid')
if (o%direction < 0 .or. o%direction > 2) call vbt_error('order.direction is invalid')
if (o%direction == dir_long_only .and. st%position < 0) &
   call vbt_error('position is negative but order.direction is Direction.LongOnly')
if (o%direction == dir_short_only .and. st%position > 0) &
   call vbt_error('position is positive but order.direction is Direction.ShortOnly')
if (.not. is_finite(o%fees)) call vbt_error('order.fees must be finite')
if (.not. is_finite(o%fixed_fees)) call vbt_error('order.fixed_fees must be finite')
if (.not. is_finite(o%slippage) .or. o%slippage < 0) call vbt_error('order.slippage must be finite and 0 or greater')
if (.not. is_finite(o%min_size) .or. o%min_size < 0) call vbt_error('order.min_size must be finite and 0 or greater')
if (is_nan(o%max_size) .or. o%max_size <= 0) call vbt_error('order.max_size must be greater than 0')
if (is_inf(o%size_granularity) .or. o%size_granularity <= 0) &
   call vbt_error('order.size_granularity must be either NaN or finite and greater than 0')
if (.not. is_finite(o%reject_prob) .or. o%reject_prob < 0 .or. o%reject_prob > 1) &
   call vbt_error('order.reject_prob must be between 0 and 1')
order_size = o%size
order_size_type = o%size_type
if (o%direction == dir_short_only) order_size = -order_size
if (order_size_type == size_target_percent) then
   if (is_nan(value)) then
      res = not_filled(status_ignored, info_value_nan)
      return
   end if
   if (value <= 0) then
      res = not_filled(status_rejected, info_value_zero_neg)
      return
   end if
   order_size = order_size*value
   order_size_type = size_target_value
end if
if (order_size_type == size_value .or. order_size_type == size_target_value) then
   if (is_inf(val_price) .or. val_price <= 0) call vbt_error('val_price_now must be finite and greater than 0')
   if (is_nan(val_price)) then
      res = not_filled(status_ignored, info_val_price_nan)
      return
   end if
   order_size = order_size/val_price
   if (order_size_type == size_value) then
      order_size_type = size_amount
   else
      order_size_type = size_target_amount
   end if
end if
if (order_size_type == size_target_amount) then
   order_size = order_size - st%position
   order_size_type = size_amount
end if
if (order_size_type == size_amount) then
   if (o%direction == dir_short_only .or. o%direction == dir_both) then
      if (order_size < 0 .and. is_inf(order_size)) then
         order_size = -1
         order_size_type = size_percent
      end if
   end if
end if
percent = nan()
if (order_size_type == size_percent) then
   percent = abs(order_size)
   order_size = sign_of(order_size)*pos_inf()
   order_size_type = size_amount
end if
if (order_size > 0) then
   call buy(st, order_size, o%price, o%direction, o%fees, o%fixed_fees, o%slippage, o%min_size, &
      o%max_size, o%size_granularity, o%lock_cash, o%allow_partial, percent, new_st, res)
else
   call sell(st, -order_size, o%price, o%direction, o%fees, o%fixed_fees, o%slippage, o%min_size, &
      o%max_size, o%size_granularity, o%lock_cash, o%allow_partial, percent, new_st, res)
end if
if (o%reject_prob > 0) then
   call random_number(u)
   if (u < o%reject_prob) then
      new_st = st
      res = not_filled(status_rejected, info_random_event)
   end if
end if
end subroutine execute_order

!> the valuation price and value after a filled order at price
subroutine update_value(cash_before, cash_now, position_before, position_now, val_price_before, &
   price, value_before, val_price_now, value_now)
real(kind=dp), intent(in) :: cash_before, cash_now, position_before, position_now, &
   val_price_before, price, value_before
real(kind=dp), intent(out) :: val_price_now, value_now
real(kind=dp) :: before, now
val_price_now = price
before = 0
if (position_before /= 0) before = position_before*val_price_before
now = 0
if (position_now /= 0) now = position_now*val_price_now
value_now = value_before + (cash_now - cash_before) + (now - before)
end subroutine update_value

!> execute an order at row i of column col, record it if filled and update the
!> valuation price and value (with update_value)
subroutine process_order(i, col, st, val_price, value, do_update_value, o, records, res)
integer, intent(in) :: i, col
type(exec_state_t), intent(inout) :: st
real(kind=dp), intent(inout) :: val_price, value
logical, intent(in) :: do_update_value
type(order_t), intent(in) :: o
type(order_records), intent(inout) :: records
type(order_result_t), intent(out) :: res
type(exec_state_t) :: new_st
real(kind=dp) :: vp, v
call execute_order(st, val_price, value, o, new_st, res)
if (res%status == status_rejected .and. o%raise_reject) &
   call vbt_error('Rejected order: '//trim(status_info_desc(res%status_info)))
if (res%status == status_filled) then
   if (do_update_value) then
      call update_value(st%cash, new_st%cash, st%position, new_st%position, val_price, res%price, &
         value, vp, v)
      val_price = vp
      value = v
   end if
   call records%add(i, col, res)
end if
st = new_st
end subroutine process_order

elemental real(kind=dp) function get_return_v(input_value, output_value) result(r)
real(kind=dp), intent(in) :: input_value, output_value
if (input_value == 0) then
   if (output_value == 0) then
      r = 0
   else
      r = pos_inf()*sign_of(output_value)
   end if
   return
end if
r = (output_value - input_value)/input_value
if (input_value < 0) r = -r
end function get_return_v

end module vbt_orders
