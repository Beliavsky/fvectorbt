!> Basics of fvectorbt, a translation of vectorbt (Copyright (c) 2017-2026 Oleg Polakow,
!> Apache 2.0 with Commons Clause): enumerations, flexible (broadcast) parameters,
!> tolerant float comparisons and small array utilities.
!>
!> Arrays are (rows, columns): rows are time steps and columns are assets or
!> parameter combinations, as in vectorbt. Indices are 1-based.
module vbt_base
use ffn, only: dp, nan, is_nan, is_finite, ffn_error
implicit none
private
public :: dp, nan, is_nan, is_finite, vbt_error, pos_inf, neg_inf, is_inf, &
   flex_real, flex_int, flex_bool, flex, flexi, flexb, &
   is_close, is_close_or_less, is_less, is_addition_zero, add_tol, insert_argsort, &
   sign_of, percentile, nanmean1, nanstd1, nanvar1, sorted_copy, &
   ! enumerations (vectorbt's values)
   size_amount, size_value, size_percent, size_target_amount, size_target_value, &
   size_target_percent, dir_long_only, dir_short_only, dir_both, &
   status_filled, status_ignored, status_rejected, side_buy, side_sell, &
   info_size_nan, info_price_nan, info_val_price_nan, info_value_nan, info_value_zero_neg, &
   info_size_zero, info_no_cash_short, info_no_cash_long, info_no_open_position, &
   info_max_size_exceeded, info_random_event, info_cant_cover_fees, &
   info_min_size_not_reached, info_partial_fill, status_info_desc, &
   trade_long, trade_short, trade_open, trade_closed, &
   accumulate_disabled, accumulate_both, accumulate_add_only, accumulate_remove_only, &
   conflict_ignore, conflict_entry, conflict_exit, conflict_adjacent, conflict_opposite, &
   dir_conflict_ignore, dir_conflict_long, dir_conflict_short, dir_conflict_adjacent, &
   dir_conflict_opposite, opposite_ignore, opposite_close, opposite_close_reduce, &
   opposite_reverse, opposite_reverse_reduce, stop_entry_val_price, stop_entry_price, &
   stop_entry_fill_price, stop_entry_close, stop_exit_stop_limit, stop_exit_stop_market, &
   stop_exit_price, stop_exit_close, stop_exit_mode_close, stop_exit_mode_close_reduce, &
   stop_exit_mode_reverse, stop_exit_mode_reverse_reduce, stop_update_keep, &
   stop_update_override, stop_update_override_nan, call_seq_default, call_seq_reversed, &
   call_seq_random, call_seq_auto, init_cash_auto, init_cash_auto_align, &
   trades_entry, trades_exit, trades_positions, range_open, range_closed, &
   dd_active, dd_recovered, stop_type_stop_loss, stop_type_trail_stop, stop_type_take_profit

! SizeType
integer, parameter :: size_amount = 0, size_value = 1, size_percent = 2, size_target_amount = 3, &
   size_target_value = 4, size_target_percent = 5
! Direction
integer, parameter :: dir_long_only = 0, dir_short_only = 1, dir_both = 2
! OrderStatus and OrderSide
integer, parameter :: status_filled = 0, status_ignored = 1, status_rejected = 2
integer, parameter :: side_buy = 0, side_sell = 1
! OrderStatusInfo
integer, parameter :: info_size_nan = 0, info_price_nan = 1, info_val_price_nan = 2, &
   info_value_nan = 3, info_value_zero_neg = 4, info_size_zero = 5, info_no_cash_short = 6, &
   info_no_cash_long = 7, info_no_open_position = 8, info_max_size_exceeded = 9, &
   info_random_event = 10, info_cant_cover_fees = 11, info_min_size_not_reached = 12, &
   info_partial_fill = 13
character(len=40), parameter :: status_info_desc(0:13) = [character(len=40) :: &
   'Size is NaN', 'Price is NaN', 'Asset valuation price is NaN', 'Asset/group value is NaN', &
   'Asset/group value is zero or negative', 'Size is zero', 'Not enough cash to short', &
   'Not enough cash to long', 'No open position to reduce/close', &
   'Size is greater than maximum allowed', 'Random event happened', &
   'Not enough cash to cover fees', 'Final size is less than minimum allowed', &
   'Final size is less than requested']
! TradeDirection and TradeStatus
integer, parameter :: trade_long = 0, trade_short = 1, trade_open = 0, trade_closed = 1
! AccumulationMode
integer, parameter :: accumulate_disabled = 0, accumulate_both = 1, accumulate_add_only = 2, &
   accumulate_remove_only = 3
! ConflictMode
integer, parameter :: conflict_ignore = 0, conflict_entry = 1, conflict_exit = 2, &
   conflict_adjacent = 3, conflict_opposite = 4
! DirectionConflictMode
integer, parameter :: dir_conflict_ignore = 0, dir_conflict_long = 1, dir_conflict_short = 2, &
   dir_conflict_adjacent = 3, dir_conflict_opposite = 4
! OppositeEntryMode
integer, parameter :: opposite_ignore = 0, opposite_close = 1, opposite_close_reduce = 2, &
   opposite_reverse = 3, opposite_reverse_reduce = 4
! StopEntryPrice, StopExitPrice, StopExitMode, StopUpdateMode
integer, parameter :: stop_entry_val_price = 0, stop_entry_price = 1, stop_entry_fill_price = 2, &
   stop_entry_close = 3
integer, parameter :: stop_exit_stop_limit = 0, stop_exit_stop_market = 1, stop_exit_price = 2, &
   stop_exit_close = 3
integer, parameter :: stop_exit_mode_close = 0, stop_exit_mode_close_reduce = 1, &
   stop_exit_mode_reverse = 2, stop_exit_mode_reverse_reduce = 3
integer, parameter :: stop_update_keep = 0, stop_update_override = 1, stop_update_override_nan = 2
! CallSeqType and InitCashMode
integer, parameter :: call_seq_default = 0, call_seq_reversed = 1, call_seq_random = 2, &
   call_seq_auto = 3
integer, parameter :: init_cash_auto = 0, init_cash_auto_align = 1
! TradesType
integer, parameter :: trades_entry = 0, trades_exit = 1, trades_positions = 2
! RangeStatus, DrawdownStatus, StopType
integer, parameter :: range_open = 0, range_closed = 1
integer, parameter :: dd_active = 0, dd_recovered = 1
integer, parameter :: stop_type_stop_loss = 0, stop_type_trail_stop = 1, stop_type_take_profit = 2

real(kind=dp), parameter :: rel_tol = 1.0e-9_dp, abs_tol = 1.0e-12_dp

!> a parameter given per element, per row, per column or as a scalar: its values
!> have shape (1,1), (nrow,1), (1,ncol) or (nrow,ncol) and broadcast to (nrow,ncol),
!> as vectorbt's flexible indexing (flex_select_auto_nb)
type :: flex_real
   real(kind=dp), allocatable :: v(:, :)
contains
   procedure :: at => flex_real_at
end type flex_real

type :: flex_int
   integer, allocatable :: v(:, :)
contains
   procedure :: at => flex_int_at
end type flex_int

type :: flex_bool
   logical, allocatable :: v(:, :)
contains
   procedure :: at => flex_bool_at
end type flex_bool

!> make flexible parameters from scalars, vectors (per column) or matrices
interface flex
   module procedure flex_scalar, flex_matrix
end interface flex
interface flexi
   module procedure flexi_scalar, flexi_matrix
end interface flexi
interface flexb
   module procedure flexb_scalar, flexb_matrix
end interface flexb

contains

subroutine vbt_error(msg)
character(len=*), intent(in) :: msg
call ffn_error(msg)
end subroutine vbt_error

elemental real(kind=dp) function pos_inf()
pos_inf = huge(1.0_dp)
pos_inf = pos_inf*2
end function pos_inf

elemental real(kind=dp) function neg_inf()
neg_inf = -pos_inf()
end function neg_inf

elemental logical function is_inf(x)
real(kind=dp), intent(in) :: x
is_inf = .not. is_nan(x) .and. .not. is_finite(x)
end function is_inf

!> np.sign
elemental real(kind=dp) function sign_of(x)
real(kind=dp), intent(in) :: x
if (is_nan(x)) then
   sign_of = x
else if (x > 0) then
   sign_of = 1.0_dp
else if (x < 0) then
   sign_of = -1.0_dp
else
   sign_of = 0.0_dp
end if
end function sign_of

function flex_scalar(x) result(f)
real(kind=dp), intent(in) :: x
type(flex_real) :: f
allocate (f%v(1, 1))
f%v = x
end function flex_scalar

function flex_matrix(x) result(f)
real(kind=dp), intent(in) :: x(:, :)
type(flex_real) :: f
f%v = x
end function flex_matrix

function flexi_scalar(x) result(f)
integer, intent(in) :: x
type(flex_int) :: f
allocate (f%v(1, 1))
f%v = x
end function flexi_scalar

function flexi_matrix(x) result(f)
integer, intent(in) :: x(:, :)
type(flex_int) :: f
f%v = x
end function flexi_matrix

function flexb_scalar(x) result(f)
logical, intent(in) :: x
type(flex_bool) :: f
allocate (f%v(1, 1))
f%v = x
end function flexb_scalar

function flexb_matrix(x) result(f)
logical, intent(in) :: x(:, :)
type(flex_bool) :: f
f%v = x
end function flexb_matrix

pure real(kind=dp) function flex_real_at(self, i, col) result(x)
class(flex_real), intent(in) :: self
integer, intent(in) :: i, col
x = self%v(min(i, size(self%v, 1)), min(col, size(self%v, 2)))
end function flex_real_at

pure integer function flex_int_at(self, i, col) result(x)
class(flex_int), intent(in) :: self
integer, intent(in) :: i, col
x = self%v(min(i, size(self%v, 1)), min(col, size(self%v, 2)))
end function flex_int_at

pure logical function flex_bool_at(self, i, col) result(x)
class(flex_bool), intent(in) :: self
integer, intent(in) :: i, col
x = self%v(min(i, size(self%v, 1)), min(col, size(self%v, 2)))
end function flex_bool_at

!> approximately equal (relative 1e-9, absolute 1e-12), never for NaN or inf
elemental logical function is_close(a, b)
real(kind=dp), intent(in) :: a, b
is_close = .false.
if (is_nan(a) .or. is_nan(b)) return
if (is_inf(a) .or. is_inf(b)) return
if (a == b) then
   is_close = .true.
   return
end if
is_close = abs(a - b) <= max(rel_tol*max(abs(a), abs(b)), abs_tol)
end function is_close

elemental logical function is_close_or_less(a, b)
real(kind=dp), intent(in) :: a, b
is_close_or_less = is_close(a, b) .or. a < b
end function is_close_or_less

elemental logical function is_less(a, b)
real(kind=dp), intent(in) :: a, b
is_less = .not. is_close(a, b) .and. a < b
end function is_less

elemental logical function is_addition_zero(a, b)
real(kind=dp), intent(in) :: a, b
if (sign_of(a) /= sign_of(b)) then
   is_addition_zero = is_close(abs(a), abs(b))
else
   is_addition_zero = is_close(a + b, 0.0_dp)
end if
end function is_addition_zero

!> a + b, or exactly 0 if the sum is zero up to rounding
elemental real(kind=dp) function add_tol(a, b)
real(kind=dp), intent(in) :: a, b
if (is_addition_zero(a, b)) then
   add_tol = 0.0_dp
else
   add_tol = a + b
end if
end function add_tol

!> sort a in place by insertion, applying the same moves to idx (NaN last)
subroutine insert_argsort(a, idx)
real(kind=dp), intent(inout) :: a(:)
integer, intent(inout) :: idx(:)
integer :: i, j, ij
real(kind=dp) :: aj
do j = 2, size(a)
   aj = a(j)
   ij = idx(j)
   i = j - 1
   do while (i >= 1)
      if (.not. (a(i) > aj .or. is_nan(a(i)))) exit
      a(i + 1) = a(i)
      idx(i + 1) = idx(i)
      i = i - 1
   end do
   a(i + 1) = aj
   idx(i + 1) = ij
end do
end subroutine insert_argsort

!> the values sorted ascending (NaN dropped)
function sorted_copy(x) result(y)
real(kind=dp), intent(in) :: x(:)
real(kind=dp), allocatable :: y(:)
integer :: i, j
real(kind=dp) :: t
y = pack(x, .not. is_nan(x))
call heap_sort(y)
contains
subroutine heap_sort(a)
real(kind=dp), intent(inout) :: a(:)
integer :: n, k
n = size(a)
do k = n/2, 1, -1
   call sift(a, k, n)
end do
do k = n, 2, -1
   t = a(1); a(1) = a(k); a(k) = t
   call sift(a, 1, k - 1)
end do
end subroutine heap_sort
subroutine sift(a, start, last)
real(kind=dp), intent(inout) :: a(:)
integer, intent(in) :: start, last
i = start
do
   j = 2*i
   if (j > last) exit
   if (j < last) then
      if (a(j + 1) > a(j)) j = j + 1
   end if
   if (a(i) >= a(j)) exit
   t = a(i); a(i) = a(j); a(j) = t
   i = j
end do
end subroutine sift
end function sorted_copy

!> np.percentile with linear interpolation (q in [0, 100]) of the non-NaN values
real(kind=dp) function percentile(x, q) result(p)
real(kind=dp), intent(in) :: x(:), q
real(kind=dp), allocatable :: s(:)
real(kind=dp) :: h
integer :: lo
s = sorted_copy(x)
if (size(s) == 0) then
   p = nan()
   return
end if
h = (size(s) - 1)*q/100.0_dp
lo = floor(h)
if (lo >= size(s) - 1) then
   p = s(size(s))
else
   p = s(lo + 1) + (h - lo)*(s(lo + 2) - s(lo + 1))
end if
end function percentile

!> np.nanmean
real(kind=dp) function nanmean1(x) result(m)
real(kind=dp), intent(in) :: x(:)
integer :: n
n = count(.not. is_nan(x))
if (n == 0) then
   m = nan()
else
   m = sum(x, mask=.not. is_nan(x))/n
end if
end function nanmean1

!> np.nanvar (divided by the count)
real(kind=dp) function nanvar1(x) result(v)
real(kind=dp), intent(in) :: x(:)
integer :: n
real(kind=dp) :: m
n = count(.not. is_nan(x))
if (n == 0) then
   v = nan()
   return
end if
m = sum(x, mask=.not. is_nan(x))/n
v = sum((x - m)**2, mask=.not. is_nan(x))/n
end function nanvar1

!> vectorbt's nanstd_1d_nb: standard deviation of the non-NaN values with ddof
real(kind=dp) function nanstd1(x, ddof) result(s)
real(kind=dp), intent(in) :: x(:)
integer, intent(in) :: ddof
integer :: cnt, rcount
cnt = count(.not. is_nan(x))
rcount = max(cnt - ddof, 0)
if (rcount == 0) then
   s = nan()
else
   s = sqrt(nanvar1(x)*cnt/rcount)
end if
end function nanstd1

end module vbt_base
