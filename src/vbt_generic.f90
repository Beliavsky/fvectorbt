!> Generic array functions of vectorbt (vectorbt.generic.nb): shifts, fills, NaN-aware
!> reductions, rolling, expanding and exponentially weighted windows, crossings,
!> ranges and drawdowns. Functions work column by column on (rows, columns) arrays.
module vbt_generic
use vbt_base
implicit none
private
public :: fillna, fshift, bshift, diff, pct_change, ffill, bfill, nanprod, nancumsum, &
   nancumprod, nansum, nancnt, nanmin, nanmax, nanmean, nanmedian, nanstd, &
   rolling_min, rolling_max, rolling_mean, rolling_std, ewm_mean, ewm_std, &
   expanding_min, expanding_max, expanding_mean, expanding_std, &
   rolling_min_1d, rolling_max_1d, rolling_mean_1d, rolling_std_1d, ewm_mean_1d, &
   ewm_std_1d, expanding_max_1d, expanding_min_1d, roll_func_t, rolling_apply, &
   crossed_above, crossed_below, crossed_above_1d, range_records, find_ranges, &
   range_duration, range_coverage, ranges_to_mask, drawdown_records, get_drawdowns, &
   dd_drawdown, dd_decline_duration, dd_recovery_duration, dd_recovery_duration_ratio, &
   dd_recovery_return, sum_grouped, describe, value_counts

real(kind=dp), parameter :: inv_cond_tol = epsilon(1.0_dp)*1000.0_dp
integer, parameter :: rolling_extremum_scan_window = 10

!> a function applied to rolling windows: f(i, col, window values)
type, abstract :: roll_func_t
contains
   procedure(roll_apply), deferred :: apply
end type roll_func_t

abstract interface
   real(kind=dp) function roll_apply(self, i, col, a)
      import :: roll_func_t, dp
      class(roll_func_t), intent(inout) :: self
      integer, intent(in) :: i, col
      real(kind=dp), intent(in) :: a(:)
   end function roll_apply
end interface

!> range records (vectorbt's range_dt): one per range, indices 1-based
type :: range_records
   integer, allocatable :: id(:), col(:), start_idx(:), end_idx(:), status(:)
end type range_records

!> drawdown records (vectorbt's drawdown_dt)
type :: drawdown_records
   integer, allocatable :: id(:), col(:), peak_idx(:), start_idx(:), valley_idx(:), &
      end_idx(:), status(:)
   real(kind=dp), allocatable :: peak_val(:), valley_val(:), end_val(:)
end type drawdown_records

contains

!-----------------------------------------------------------------------------
! element-wise
!-----------------------------------------------------------------------------

!> NaN replaced by value
function fillna(a, value) result(out)
real(kind=dp), intent(in) :: a(:, :), value
real(kind=dp) :: out(size(a, 1), size(a, 2))
out = a
where (is_nan(a)) out = value
end function fillna

!> rows shifted forward by n (the first n are fill_value, NaN by default)
function fshift(a, n, fill_value) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in), optional :: n
real(kind=dp), intent(in), optional :: fill_value
real(kind=dp) :: out(size(a, 1), size(a, 2))
integer :: k, i
k = 1
if (present(n)) k = n
out = nan()
if (present(fill_value)) out = fill_value
do i = 1, size(a, 1)
   if (i - k >= 1 .and. i - k <= size(a, 1)) out(i, :) = a(i - k, :)
end do
end function fshift

!> rows shifted backward by n (the last n are fill_value, NaN by default)
function bshift(a, n, fill_value) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in), optional :: n
real(kind=dp), intent(in), optional :: fill_value
real(kind=dp) :: out(size(a, 1), size(a, 2))
integer :: k
k = 1
if (present(n)) k = n
if (present(fill_value)) then
   out = fshift(a, -k, fill_value)
else
   out = fshift(a, -k)
end if
end function bshift

!> a(i) - a(i-n)
function diff(a, n) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in), optional :: n
real(kind=dp) :: out(size(a, 1), size(a, 2))
integer :: k, i
k = 1
if (present(n)) k = n
out = nan()
do i = 1, size(a, 1)
   if (i - k >= 1 .and. i - k <= size(a, 1)) out(i, :) = a(i, :) - a(i - k, :)
end do
end function diff

!> a(i)/a(i-n) - 1
function pct_change(a, n) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in), optional :: n
real(kind=dp) :: out(size(a, 1), size(a, 2))
integer :: k, i
k = 1
if (present(n)) k = n
out = nan()
do i = 1, size(a, 1)
   if (i - k >= 1 .and. i - k <= size(a, 1)) out(i, :) = a(i, :)/a(i - k, :) - 1.0_dp
end do
end function pct_change

!> NaN replaced by the last value before it
function ffill(a) result(out)
real(kind=dp), intent(in) :: a(:, :)
real(kind=dp) :: out(size(a, 1), size(a, 2))
real(kind=dp) :: last
integer :: i, c
do c = 1, size(a, 2)
   if (size(a, 1) == 0) cycle
   last = a(1, c)
   do i = 1, size(a, 1)
      if (is_nan(a(i, c))) then
         out(i, c) = last
      else
         last = a(i, c)
         out(i, c) = last
      end if
   end do
end do
end function ffill

!> NaN replaced by the next value after it
function bfill(a) result(out)
real(kind=dp), intent(in) :: a(:, :)
real(kind=dp) :: out(size(a, 1), size(a, 2))
real(kind=dp) :: last
integer :: i, c
do c = 1, size(a, 2)
   if (size(a, 1) == 0) cycle
   last = a(size(a, 1), c)
   do i = size(a, 1), 1, -1
      if (is_nan(a(i, c))) then
         out(i, c) = last
      else
         last = a(i, c)
         out(i, c) = last
      end if
   end do
end do
end function bfill

!> cumulative sums ignoring NaN (as zero)
function nancumsum(a) result(out)
real(kind=dp), intent(in) :: a(:, :)
real(kind=dp) :: out(size(a, 1), size(a, 2))
real(kind=dp) :: s
integer :: i, c
do c = 1, size(a, 2)
   s = 0
   do i = 1, size(a, 1)
      if (.not. is_nan(a(i, c))) s = s + a(i, c)
      out(i, c) = s
   end do
end do
end function nancumsum

!> cumulative products ignoring NaN (as one)
function nancumprod(a) result(out)
real(kind=dp), intent(in) :: a(:, :)
real(kind=dp) :: out(size(a, 1), size(a, 2))
real(kind=dp) :: s
integer :: i, c
do c = 1, size(a, 2)
   s = 1
   do i = 1, size(a, 1)
      if (.not. is_nan(a(i, c))) s = s*a(i, c)
      out(i, c) = s
   end do
end do
end function nancumprod

!-----------------------------------------------------------------------------
! reductions per column
!-----------------------------------------------------------------------------

function nanprod(a) result(out)
real(kind=dp), intent(in) :: a(:, :)
real(kind=dp) :: out(size(a, 2))
integer :: c, i
do c = 1, size(a, 2)
   out(c) = 1
   do i = 1, size(a, 1)
      if (.not. is_nan(a(i, c))) out(c) = out(c)*a(i, c)
   end do
end do
end function nanprod

function nansum(a) result(out)
real(kind=dp), intent(in) :: a(:, :)
real(kind=dp) :: out(size(a, 2))
integer :: c
do c = 1, size(a, 2)
   out(c) = sum(a(:, c), mask=.not. is_nan(a(:, c)))
end do
end function nansum

function nancnt(a) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer :: out(size(a, 2))
integer :: c
do c = 1, size(a, 2)
   out(c) = count(.not. is_nan(a(:, c)))
end do
end function nancnt

function nanmin(a) result(out)
real(kind=dp), intent(in) :: a(:, :)
real(kind=dp) :: out(size(a, 2))
integer :: c
do c = 1, size(a, 2)
   if (any(.not. is_nan(a(:, c)))) then
      out(c) = minval(a(:, c), mask=.not. is_nan(a(:, c)))
   else
      out(c) = nan()
   end if
end do
end function nanmin

function nanmax(a) result(out)
real(kind=dp), intent(in) :: a(:, :)
real(kind=dp) :: out(size(a, 2))
integer :: c
do c = 1, size(a, 2)
   if (any(.not. is_nan(a(:, c)))) then
      out(c) = maxval(a(:, c), mask=.not. is_nan(a(:, c)))
   else
      out(c) = nan()
   end if
end do
end function nanmax

function nanmean(a) result(out)
real(kind=dp), intent(in) :: a(:, :)
real(kind=dp) :: out(size(a, 2))
integer :: c
do c = 1, size(a, 2)
   out(c) = nanmean1(a(:, c))
end do
end function nanmean

function nanmedian(a) result(out)
real(kind=dp), intent(in) :: a(:, :)
real(kind=dp) :: out(size(a, 2))
integer :: c
do c = 1, size(a, 2)
   out(c) = percentile(a(:, c), 50.0_dp)
end do
end function nanmedian

function nanstd(a, ddof) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in), optional :: ddof
real(kind=dp) :: out(size(a, 2))
integer :: c, d
d = 0
if (present(ddof)) d = ddof
do c = 1, size(a, 2)
   out(c) = nanstd1(a(:, c), d)
end do
end function nanstd

!> count, mean, std, min, percentiles (perc in [0,1]) and max of each column,
!> as rows of the result
function describe(a, perc, ddof) result(out)
real(kind=dp), intent(in) :: a(:, :), perc(:)
integer, intent(in), optional :: ddof
real(kind=dp) :: out(5 + size(perc), size(a, 2))
real(kind=dp), allocatable :: x(:)
integer :: c, k, d
d = 1
if (present(ddof)) d = ddof
do c = 1, size(a, 2)
   x = pack(a(:, c), .not. is_nan(a(:, c)))
   out(1, c) = size(x)
   if (size(x) > 0) then
      out(2, c) = sum(x)/size(x)
      out(3, c) = nanstd1(x, d)
      out(4, c) = minval(x)
      do k = 1, size(perc)
         out(4 + k, c) = percentile(x, perc(k)*100)
      end do
      out(5 + size(perc), c) = maxval(x)
   else
      out(2:, c) = nan()
   end if
end do
end function describe

!> the counts of the values 0..n_uniques-1 of codes, per group of columns
function value_counts(codes, n_uniques, group_lens) result(out)
integer, intent(in) :: codes(:, :), n_uniques, group_lens(:)
integer :: out(n_uniques, size(group_lens))
integer :: g, c, i, from_col
out = 0
from_col = 1
do g = 1, size(group_lens)
   do c = from_col, from_col + group_lens(g) - 1
      do i = 1, size(codes, 1)
         out(codes(i, c) + 1, g) = out(codes(i, c) + 1, g) + 1
      end do
   end do
   from_col = from_col + group_lens(g)
end do
end function value_counts

!> the columns of a summed by group
function sum_grouped(a, group_lens) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in) :: group_lens(:)
real(kind=dp) :: out(size(a, 1), size(group_lens))
integer :: g, from_col
if (sum(group_lens) /= size(a, 2)) call vbt_error('group_lens has incorrect total number of columns')
from_col = 1
do g = 1, size(group_lens)
   out(:, g) = sum(a(:, from_col:from_col + group_lens(g) - 1), dim=2)
   from_col = from_col + group_lens(g)
end do
end function sum_grouped

!-----------------------------------------------------------------------------
! rolling windows
!-----------------------------------------------------------------------------

function rolling_extremum_1d(a, window, minp, is_max) result(out)
real(kind=dp), intent(in) :: a(:)
integer, intent(in) :: window, minp
logical, intent(in) :: is_max
real(kind=dp) :: out(size(a))
integer, allocatable :: dq(:)
integer :: n, i, j, cnt, head, tail
real(kind=dp) :: best
n = size(a)
if (window <= rolling_extremum_scan_window) then
   do i = 1, n
      best = a(i)
      cnt = 0
      do j = max(i - window + 1, 1), i
         if (is_nan(a(j))) cycle
         if (is_nan(best)) then
            best = a(j)
         else if (is_max) then
            if (a(j) > best) best = a(j)
         else
            if (a(j) < best) best = a(j)
         end if
         cnt = cnt + 1
      end do
      if (cnt < minp) then
         out(i) = nan()
      else
         out(i) = best
      end if
   end do
   return
end if
allocate (dq(n))
head = 1
tail = 1
cnt = 0
do i = 1, n
   if (i > window) then
      if (.not. is_nan(a(i - window))) cnt = cnt - 1
      if (head < tail) then
         if (dq(head) == i - window) head = head + 1
      end if
   end if
   if (.not. is_nan(a(i))) then
      cnt = cnt + 1
      if (is_max) then
         do while (head < tail)
            if (.not. a(dq(tail - 1)) < a(i)) exit
            tail = tail - 1
         end do
      else
         do while (head < tail)
            if (.not. a(dq(tail - 1)) > a(i)) exit
            tail = tail - 1
         end do
      end if
      dq(tail) = i
      tail = tail + 1
   end if
   if (cnt < minp .or. head == tail) then
      out(i) = nan()
   else if (a(i) == a(dq(head))) then
      out(i) = a(i)
   else
      out(i) = a(dq(head))
   end if
end do
end function rolling_extremum_1d

integer function resolve_minp(window, minp) result(m)
integer, intent(in) :: window
integer, intent(in), optional :: minp
m = window
if (present(minp)) m = minp
if (m > window) call vbt_error('minp must be <= window')
end function resolve_minp

function rolling_min_1d(a, window, minp) result(out)
real(kind=dp), intent(in) :: a(:)
integer, intent(in) :: window
integer, intent(in), optional :: minp
real(kind=dp) :: out(size(a))
out = rolling_extremum_1d(a, window, resolve_minp(window, minp), .false.)
end function rolling_min_1d

function rolling_max_1d(a, window, minp) result(out)
real(kind=dp), intent(in) :: a(:)
integer, intent(in) :: window
integer, intent(in), optional :: minp
real(kind=dp) :: out(size(a))
out = rolling_extremum_1d(a, window, resolve_minp(window, minp), .true.)
end function rolling_max_1d

!> rolling minimum over window rows, NaN if fewer than minp (default window) values
function rolling_min(a, window, minp) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in) :: window
integer, intent(in), optional :: minp
real(kind=dp) :: out(size(a, 1), size(a, 2))
integer :: c
do c = 1, size(a, 2)
   out(:, c) = rolling_min_1d(a(:, c), window, minp)
end do
end function rolling_min

function rolling_max(a, window, minp) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in) :: window
integer, intent(in), optional :: minp
real(kind=dp) :: out(size(a, 1), size(a, 2))
integer :: c
do c = 1, size(a, 2)
   out(:, c) = rolling_max_1d(a(:, c), window, minp)
end do
end function rolling_max

function rolling_mean_1d(a, window, minp) result(out)
real(kind=dp), intent(in) :: a(:)
integer, intent(in) :: window
integer, intent(in), optional :: minp
real(kind=dp) :: out(size(a))
real(kind=dp) :: cumsum_arr(size(a)), cumsum, window_cumsum
integer :: nancnt_arr(size(a)), nancnt, i, m, window_len
m = resolve_minp(window, minp)
cumsum = 0
nancnt = 0
do i = 1, size(a)
   if (is_nan(a(i))) then
      nancnt = nancnt + 1
   else
      cumsum = cumsum + a(i)
   end if
   nancnt_arr(i) = nancnt
   cumsum_arr(i) = cumsum
   if (i <= window) then
      window_len = i - nancnt
      window_cumsum = cumsum
   else
      window_len = window - (nancnt - nancnt_arr(i - window))
      window_cumsum = cumsum - cumsum_arr(i - window)
   end if
   if (window_len < m) then
      out(i) = nan()
   else
      out(i) = window_cumsum/window_len
   end if
end do
end function rolling_mean_1d

function rolling_mean(a, window, minp) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in) :: window
integer, intent(in), optional :: minp
real(kind=dp) :: out(size(a, 1), size(a, 2))
integer :: c
do c = 1, size(a, 2)
   out(:, c) = rolling_mean_1d(a(:, c), window, minp)
end do
end function rolling_mean

subroutine add_var(val, nobs, mean, m2, comp, unstable)
real(kind=dp), intent(in) :: val
real(kind=dp), intent(inout) :: nobs, mean, m2, comp
logical, intent(inout) :: unstable
real(kind=dp) :: prev_m2, prev_mean, y, delta
if (is_nan(val)) return
prev_m2 = m2
nobs = nobs + 1
prev_mean = mean - comp
y = val - comp
delta = y - mean
comp = delta + mean - y
mean = mean + delta/nobs
m2 = m2 + (val - prev_mean)*(val - mean)
if (prev_m2*inv_cond_tol > m2) unstable = .true.
end subroutine add_var

subroutine remove_var(val, nobs, mean, m2, comp, unstable)
real(kind=dp), intent(in) :: val
real(kind=dp), intent(inout) :: nobs, mean, m2, comp
logical, intent(inout) :: unstable
real(kind=dp) :: prev_m2, prev_mean, y, delta
if (is_nan(val)) return
prev_m2 = m2
nobs = nobs - 1
if (nobs /= 0) then
   prev_mean = mean - comp
   y = val - comp
   delta = y - mean
   comp = delta + mean - y
   mean = mean - delta/nobs
   m2 = m2 - (val - prev_mean)*(val - mean)
   if (prev_m2*inv_cond_tol > m2) unstable = .true.
else
   mean = 0
   m2 = 0
   unstable = .false.
end if
end subroutine remove_var

!> rolling standard deviation with ddof (default 0), as pandas' algorithm
function rolling_std_1d(a, window, minp, ddof) result(out)
real(kind=dp), intent(in) :: a(:)
integer, intent(in) :: window
integer, intent(in), optional :: minp, ddof
real(kind=dp) :: out(size(a))
real(kind=dp) :: mean, m2, nobs, comp_add, comp_remove
logical :: unstable, recompute
integer :: i, j, m, d
m = max(resolve_minp(window, minp), 1)
d = 0
if (present(ddof)) d = ddof
mean = 0; m2 = 0; nobs = 0; comp_add = 0; comp_remove = 0
unstable = .false.
do i = 1, size(a)
   recompute = i == 1 .or. window == 0
   if (.not. recompute) then
      if (i > window) call remove_var(a(i - window), nobs, mean, m2, comp_remove, unstable)
      call add_var(a(i), nobs, mean, m2, comp_add, unstable)
   end if
   if (recompute .or. unstable) then
      mean = 0; m2 = 0; nobs = 0; comp_add = 0; comp_remove = 0
      do j = max(1, i - window + 1), i
         call add_var(a(j), nobs, mean, m2, comp_add, unstable)
      end do
      unstable = .false.
   end if
   if (nobs >= m .and. nobs > d) then
      out(i) = sqrt(m2/(nobs - d))
   else
      out(i) = nan()
   end if
end do
end function rolling_std_1d

function rolling_std(a, window, minp, ddof) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in) :: window
integer, intent(in), optional :: minp, ddof
real(kind=dp) :: out(size(a, 1), size(a, 2))
integer :: c
do c = 1, size(a, 2)
   out(:, c) = rolling_std_1d(a(:, c), window, minp, ddof)
end do
end function rolling_std

!> exponentially weighted mean with span (alpha = 2/(span+1)), as pandas ewm
function ewm_mean_1d(a, span, minp, adjust) result(out)
real(kind=dp), intent(in) :: a(:)
integer, intent(in) :: span
integer, intent(in), optional :: minp
logical, intent(in), optional :: adjust
real(kind=dp) :: out(size(a))
real(kind=dp) :: com, alpha, old_wt_factor, new_wt, weighted_avg, old_wt, cur
integer :: m, nobs, i
logical :: adj, is_obs
m = 0
if (present(minp)) m = minp
if (m > span) call vbt_error('minp must be <= span')
adj = .false.
if (present(adjust)) adj = adjust
if (size(a) == 0) return
com = (span - 1)/2.0_dp
alpha = 1.0_dp/(1.0_dp + com)
old_wt_factor = 1.0_dp - alpha
new_wt = merge(1.0_dp, alpha, adj)
weighted_avg = a(1)
is_obs = .not. is_nan(weighted_avg)
nobs = merge(1, 0, is_obs)
out(1) = merge(weighted_avg, nan(), nobs >= m)
old_wt = 1.0_dp
do i = 2, size(a)
   cur = a(i)
   is_obs = .not. is_nan(cur)
   if (is_obs) nobs = nobs + 1
   if (.not. is_nan(weighted_avg)) then
      old_wt = old_wt*old_wt_factor
      if (is_obs) then
         if (weighted_avg /= cur) weighted_avg = (old_wt*weighted_avg + new_wt*cur)/(old_wt + new_wt)
         if (adj) then
            old_wt = old_wt + new_wt
         else
            old_wt = 1.0_dp
         end if
      end if
   else if (is_obs) then
      weighted_avg = cur
   end if
   out(i) = merge(weighted_avg, nan(), nobs >= m)
end do
end function ewm_mean_1d

function ewm_mean(a, span, minp, adjust) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in) :: span
integer, intent(in), optional :: minp
logical, intent(in), optional :: adjust
real(kind=dp) :: out(size(a, 1), size(a, 2))
integer :: c
do c = 1, size(a, 2)
   out(:, c) = ewm_mean_1d(a(:, c), span, minp, adjust)
end do
end function ewm_mean

!> exponentially weighted standard deviation with span and ddof (default 0)
function ewm_std_1d(a, span, minp, adjust, ddof) result(out)
real(kind=dp), intent(in) :: a(:)
integer, intent(in) :: span
integer, intent(in), optional :: minp, ddof
logical, intent(in), optional :: adjust
real(kind=dp) :: out(size(a))
real(kind=dp) :: com, alpha, old_wt_factor, new_wt, mean_x, old_mean_x, cov, sum_wt, sum_wt2, &
   old_wt, cur, numerator, denominator
integer :: m, d, nobs, i
logical :: adj, is_obs
m = 0
if (present(minp)) m = minp
if (m > span) call vbt_error('minp must be <= span')
d = 0
if (present(ddof)) d = ddof
adj = .false.
if (present(adjust)) adj = adjust
if (size(a) == 0) return
com = (span - 1)/2.0_dp
alpha = 1.0_dp/(1.0_dp + com)
old_wt_factor = 1.0_dp - alpha
new_wt = merge(1.0_dp, alpha, adj)
mean_x = a(1)
is_obs = .not. is_nan(mean_x)
nobs = merge(1, 0, is_obs)
if (.not. is_obs) mean_x = nan()
if (is_finite(a(1)) .and. nobs >= m .and. d < 1) then
   out(1) = 0.0_dp
else
   out(1) = nan()
end if
cov = 0; sum_wt = 1; sum_wt2 = 1; old_wt = 1
do i = 2, size(a)
   cur = a(i)
   is_obs = .not. is_nan(cur)
   if (is_obs) nobs = nobs + 1
   if (.not. is_nan(mean_x)) then
      sum_wt = sum_wt*old_wt_factor
      sum_wt2 = sum_wt2*old_wt_factor*old_wt_factor
      old_wt = old_wt*old_wt_factor
      if (is_obs) then
         old_mean_x = mean_x
         if (mean_x /= cur) mean_x = (old_wt*old_mean_x + new_wt*cur)/(old_wt + new_wt)
         cov = (old_wt*(cov + (old_mean_x - mean_x)*(old_mean_x - mean_x)) + &
            new_wt*((cur - mean_x)*(cur - mean_x)))/(old_wt + new_wt)
         sum_wt = sum_wt + new_wt
         sum_wt2 = sum_wt2 + new_wt*new_wt
         old_wt = old_wt + new_wt
         if (.not. adj) then
            sum_wt = sum_wt/old_wt
            sum_wt2 = sum_wt2/(old_wt*old_wt)
            old_wt = 1.0_dp
         end if
      end if
   else if (is_obs) then
      mean_x = cur
   end if
   if (nobs > 0 .and. nobs >= m .and. is_finite(mean_x)) then
      if (d == 0) then
         out(i) = cov
      else
         numerator = sum_wt*sum_wt
         denominator = numerator - d*sum_wt2
         if (denominator > 0) then
            out(i) = numerator/denominator*cov
         else
            out(i) = nan()
         end if
      end if
   else
      out(i) = nan()
   end if
end do
out = sqrt(out)
end function ewm_std_1d

function ewm_std(a, span, minp, adjust, ddof) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in) :: span
integer, intent(in), optional :: minp, ddof
logical, intent(in), optional :: adjust
real(kind=dp) :: out(size(a, 1), size(a, 2))
integer :: c
do c = 1, size(a, 2)
   out(:, c) = ewm_std_1d(a(:, c), span, minp, adjust, ddof)
end do
end function ewm_std

function expanding_min_1d(a, minp) result(out)
real(kind=dp), intent(in) :: a(:)
integer, intent(in), optional :: minp
real(kind=dp) :: out(size(a))
real(kind=dp) :: v
integer :: i, cnt, m
m = 1
if (present(minp)) m = minp
v = nan()
cnt = 0
do i = 1, size(a)
   if (is_nan(v) .or. a(i) < v) v = a(i)
   if (.not. is_nan(a(i))) cnt = cnt + 1
   out(i) = merge(nan(), v, cnt < m)
end do
end function expanding_min_1d

function expanding_max_1d(a, minp) result(out)
real(kind=dp), intent(in) :: a(:)
integer, intent(in), optional :: minp
real(kind=dp) :: out(size(a))
real(kind=dp) :: v
integer :: i, cnt, m
m = 1
if (present(minp)) m = minp
v = nan()
cnt = 0
do i = 1, size(a)
   if (is_nan(v) .or. a(i) > v) v = a(i)
   if (.not. is_nan(a(i))) cnt = cnt + 1
   out(i) = merge(nan(), v, cnt < m)
end do
end function expanding_max_1d

function expanding_min(a, minp) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in), optional :: minp
real(kind=dp) :: out(size(a, 1), size(a, 2))
integer :: c
do c = 1, size(a, 2)
   out(:, c) = expanding_min_1d(a(:, c), minp)
end do
end function expanding_min

function expanding_max(a, minp) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in), optional :: minp
real(kind=dp) :: out(size(a, 1), size(a, 2))
integer :: c
do c = 1, size(a, 2)
   out(:, c) = expanding_max_1d(a(:, c), minp)
end do
end function expanding_max

function expanding_mean(a, minp) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in), optional :: minp
real(kind=dp) :: out(size(a, 1), size(a, 2))
integer :: m
m = 1
if (present(minp)) m = minp
out = rolling_mean(a, max(size(a, 1), m), m)
end function expanding_mean

function expanding_std(a, minp, ddof) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in), optional :: minp, ddof
real(kind=dp) :: out(size(a, 1), size(a, 2))
integer :: m
m = 1
if (present(minp)) m = minp
out = rolling_std(a, max(size(a, 1), m), m, ddof)
end function expanding_std

!> f applied to each rolling window with at least minp (default window) values
function rolling_apply(a, window, f, minp) result(out)
real(kind=dp), intent(in) :: a(:, :)
integer, intent(in) :: window
class(roll_func_t), intent(inout) :: f
integer, intent(in), optional :: minp
real(kind=dp) :: out(size(a, 1), size(a, 2))
integer :: nancnt_arr(size(a, 1)), nancnt, i, c, m, valid
m = window
if (present(minp)) m = minp
do c = 1, size(a, 2)
   nancnt = 0
   do i = 1, size(a, 1)
      if (is_nan(a(i, c))) nancnt = nancnt + 1
      nancnt_arr(i) = nancnt
      if (i <= window) then
         valid = i - nancnt
      else
         valid = window - (nancnt - nancnt_arr(i - window))
      end if
      if (valid < m) then
         out(i, c) = nan()
      else
         out(i, c) = f%apply(i, c, a(max(1, i + 1 - window):i, c))
      end if
   end do
end do
end function rolling_apply

!-----------------------------------------------------------------------------
! crossings
!-----------------------------------------------------------------------------

!> true where arr1 crosses above arr2, wait rows after the crossing
function crossed_above_1d(arr1, arr2, wait) result(out)
real(kind=dp), intent(in) :: arr1(:), arr2(:)
integer, intent(in), optional :: wait
logical :: out(size(arr1))
logical :: was_below
integer :: crossed_ago, i, w
w = 0
if (present(wait)) w = wait
was_below = .false.
crossed_ago = -1
do i = 1, size(arr1)
   out(i) = .false.
   if (is_nan(arr1(i)) .or. is_nan(arr2(i))) then
      crossed_ago = -1
      was_below = .false.
   else if (arr1(i) > arr2(i)) then
      if (was_below) then
         crossed_ago = crossed_ago + 1
         out(i) = crossed_ago == w
      end if
   else if (arr1(i) == arr2(i)) then
      crossed_ago = -1
   else
      crossed_ago = -1
      was_below = .true.
   end if
end do
end function crossed_above_1d

function crossed_above(arr1, arr2, wait) result(out)
real(kind=dp), intent(in) :: arr1(:, :), arr2(:, :)
integer, intent(in), optional :: wait
logical :: out(size(arr1, 1), size(arr1, 2))
integer :: c
do c = 1, size(arr1, 2)
   out(:, c) = crossed_above_1d(arr1(:, c), arr2(:, c), wait)
end do
end function crossed_above

function crossed_below(arr1, arr2, wait) result(out)
real(kind=dp), intent(in) :: arr1(:, :), arr2(:, :)
integer, intent(in), optional :: wait
logical :: out(size(arr1, 1), size(arr1, 2))
integer :: c
do c = 1, size(arr1, 2)
   out(:, c) = crossed_above_1d(arr2(:, c), arr1(:, c), wait)
end do
end function crossed_below

!-----------------------------------------------------------------------------
! ranges and drawdowns
!-----------------------------------------------------------------------------

subroutine push_range(r, n, col, start_idx, end_idx, status)
type(range_records), intent(inout) :: r
integer, intent(inout) :: n
integer, intent(in) :: col, start_idx, end_idx, status
n = n + 1
r%id(n) = n
r%col(n) = col
r%start_idx(n) = start_idx
r%end_idx(n) = end_idx
r%status(n) = status
end subroutine push_range

subroutine alloc_ranges(r, n)
type(range_records), intent(out) :: r
integer, intent(in) :: n
allocate (r%id(n), r%col(n), r%start_idx(n), r%end_idx(n), r%status(n))
end subroutine alloc_ranges

subroutine trim_ranges(r, n)
type(range_records), intent(inout) :: r
integer, intent(in) :: n
r%id = r%id(1:n); r%col = r%col(1:n); r%start_idx = r%start_idx(1:n)
r%end_idx = r%end_idx(1:n); r%status = r%status(1:n)
end subroutine trim_ranges

!> ranges of values different from gap_value (NaN by default) in each column
function find_ranges(ts, gap_value) result(r)
real(kind=dp), intent(in) :: ts(:, :)
real(kind=dp), intent(in), optional :: gap_value
type(range_records) :: r
real(kind=dp) :: gap, cur
integer :: n, c, i, start_idx, end_idx, status
logical :: started, store, is_gap
gap = nan()
if (present(gap_value)) gap = gap_value
call alloc_ranges(r, size(ts))
n = 0
do c = 1, size(ts, 2)
   started = .false.
   store = .false.
   start_idx = 0; end_idx = 0; status = -1
   do i = 1, size(ts, 1)
      cur = ts(i, c)
      is_gap = cur == gap .or. (is_nan(cur) .and. is_nan(gap))
      if (is_gap) then
         if (started) then
            end_idx = i
            started = .false.
            store = .true.
            status = range_closed
         end if
      else if (.not. started) then
         start_idx = i
         started = .true.
      end if
      if (i == size(ts, 1) .and. started) then
         end_idx = size(ts, 1)
         started = .false.
         store = .true.
         status = range_open
      end if
      if (store) then
         call push_range(r, n, c, start_idx, end_idx, status)
         store = .false.
      end if
   end do
end do
call trim_ranges(r, n)
end function find_ranges

!> durations of ranges: end - start, plus one for open ranges
elemental integer function range_duration(start_idx, end_idx, status) result(d)
integer, intent(in) :: start_idx, end_idx, status
if (status == range_open) then
   d = end_idx - start_idx + 1
else
   d = end_idx - start_idx
end if
end function range_duration

!> rows of each column covered by ranges (or by more than one, with overlapping),
!> as a count or (normalize) a fraction
function range_coverage(r, ncol, nrow, overlapping, normalize) result(out)
type(range_records), intent(in) :: r
integer, intent(in) :: ncol, nrow
logical, intent(in), optional :: overlapping, normalize
real(kind=dp) :: out(ncol)
integer :: temp(nrow), c, k, last
logical :: ov, nm
ov = .false.
if (present(overlapping)) ov = overlapping
nm = .false.
if (present(normalize)) nm = normalize
out = nan()
do c = 1, ncol
   if (.not. any(r%col == c)) cycle
   temp = 0
   do k = 1, size(r%col)
      if (r%col(k) /= c) cycle
      last = r%end_idx(k) - 1
      if (r%status(k) == range_open) last = r%end_idx(k)
      temp(r%start_idx(k):last) = temp(r%start_idx(k):last) + 1
   end do
   if (ov) then
      if (nm) then
         out(c) = real(count(temp > 1), dp)/count(temp > 0)
      else
         out(c) = count(temp > 1)
      end if
   else if (nm) then
      out(c) = real(count(temp > 0), dp)/nrow
   else
      out(c) = count(temp > 0)
   end if
end do
end function range_coverage

!> a mask of the rows covered by ranges
function ranges_to_mask(r, nrow, ncol) result(out)
type(range_records), intent(in) :: r
integer, intent(in) :: nrow, ncol
logical :: out(nrow, ncol)
integer :: k, last
out = .false.
do k = 1, size(r%col)
   last = r%end_idx(k) - 1
   if (r%status(k) == range_open) last = r%end_idx(k)
   out(r%start_idx(k):last, r%col(k)) = .true.
end do
end function ranges_to_mask

!> drawdown records of each column of ts (peak, valley and recovery)
function get_drawdowns(ts) result(d)
real(kind=dp), intent(in) :: ts(:, :)
type(drawdown_records) :: d
integer :: n, c, i, last_i, peak_idx, valley_idx, status, cap
real(kind=dp) :: peak_val, valley_val, cur
logical :: started, store
cap = size(ts)
allocate (d%id(cap), d%col(cap), d%peak_idx(cap), d%start_idx(cap), d%valley_idx(cap), &
   d%end_idx(cap), d%status(cap), d%peak_val(cap), d%valley_val(cap), d%end_val(cap))
n = 0
do c = 1, size(ts, 2)
   started = .false.
   peak_idx = 0; valley_idx = 0
   peak_val = nan(); valley_val = nan()
   store = .false.
   status = -1
   last_i = size(ts, 1)
   do while (last_i >= 1)
      if (.not. is_nan(ts(last_i, c))) exit
      last_i = last_i - 1
   end do
   do i = 1, size(ts, 1)
      cur = ts(i, c)
      if (is_nan(cur)) cycle
      if (is_nan(peak_val) .or. cur >= peak_val) then
         if (.not. started) then
            peak_val = cur
            peak_idx = i
         else if (cur >= peak_val) then
            started = .false.
            store = .true.
            status = dd_recovered
         end if
      else if (.not. started) then
         started = .true.
         valley_val = cur
         valley_idx = i
      else if (cur < valley_val) then
         valley_val = cur
         valley_idx = i
      end if
      if (i == last_i .and. started) then
         started = .false.
         store = .true.
         status = dd_active
      end if
      if (store) then
         n = n + 1
         d%id(n) = n
         d%col(n) = c
         d%peak_idx(n) = peak_idx
         d%start_idx(n) = peak_idx + 1
         d%valley_idx(n) = valley_idx
         d%end_idx(n) = i
         d%peak_val(n) = peak_val
         d%valley_val(n) = valley_val
         d%end_val(n) = cur
         d%status(n) = status
         peak_idx = i
         valley_idx = i
         peak_val = cur
         valley_val = cur
         store = .false.
         status = -1
      end if
   end do
end do
d%id = d%id(1:n); d%col = d%col(1:n); d%peak_idx = d%peak_idx(1:n)
d%start_idx = d%start_idx(1:n); d%valley_idx = d%valley_idx(1:n); d%end_idx = d%end_idx(1:n)
d%status = d%status(1:n); d%peak_val = d%peak_val(1:n); d%valley_val = d%valley_val(1:n)
d%end_val = d%end_val(1:n)
end function get_drawdowns

!> the drawdown of each record: (valley - peak)/peak
function dd_drawdown(d) result(out)
type(drawdown_records), intent(in) :: d
real(kind=dp) :: out(size(d%id))
out = (d%valley_val - d%peak_val)/d%peak_val
end function dd_drawdown

function dd_decline_duration(d) result(out)
type(drawdown_records), intent(in) :: d
integer :: out(size(d%id))
out = d%valley_idx - d%start_idx + 1
end function dd_decline_duration

function dd_recovery_duration(d) result(out)
type(drawdown_records), intent(in) :: d
integer :: out(size(d%id))
out = d%end_idx - d%valley_idx
end function dd_recovery_duration

function dd_recovery_duration_ratio(d) result(out)
type(drawdown_records), intent(in) :: d
real(kind=dp) :: out(size(d%id))
out = real(dd_recovery_duration(d), dp)/dd_decline_duration(d)
end function dd_recovery_duration_ratio

function dd_recovery_return(d) result(out)
type(drawdown_records), intent(in) :: d
real(kind=dp) :: out(size(d%id))
out = (d%end_val - d%valley_val)/d%valley_val
end function dd_recovery_return

end module vbt_generic
