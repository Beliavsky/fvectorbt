!> Technical indicators of vectorbt (vectorbt.indicators.nb and basic.py): moving
!> average, moving standard deviation, Bollinger bands, RSI, stochastic oscillator,
!> MACD, true range, ATR and on-balance volume. Each column is an asset (or a copy
!> of one for another parameter value).
module vbt_indicators
use vbt_base
use vbt_generic, only: rolling_mean, ewm_mean, rolling_std, ewm_std, diff, rolling_min, &
   rolling_max, nancumsum
implicit none
private
public :: ma, mstd, bbands, rsi, stoch, macd, true_range, atr, obv

contains

!> moving average over window (exponential with ewm)
function ma(close, window, ewm, adjust) result(out)
real(kind=dp), intent(in) :: close(:, :)
integer, intent(in) :: window
logical, intent(in), optional :: ewm, adjust
real(kind=dp) :: out(size(close, 1), size(close, 2))
logical :: e
e = .false.
if (present(ewm)) e = ewm
if (e) then
   out = ewm_mean(close, window, window, adjust)
else
   out = rolling_mean(close, window, window)
end if
end function ma

!> moving standard deviation (ddof 0 by default)
function mstd(close, window, ewm, adjust, ddof) result(out)
real(kind=dp), intent(in) :: close(:, :)
integer, intent(in) :: window
logical, intent(in), optional :: ewm, adjust
integer, intent(in), optional :: ddof
real(kind=dp) :: out(size(close, 1), size(close, 2))
logical :: e
e = .false.
if (present(ewm)) e = ewm
if (e) then
   out = ewm_std(close, window, window, adjust, ddof)
else
   out = rolling_std(close, window, window, ddof)
end if
end function mstd

!> Bollinger bands: middle (the moving average), upper and lower (alpha standard
!> deviations away); window 20 and alpha 2 by default
subroutine bbands(close, middle, upper, lower, window, ewm, alpha, adjust, ddof)
real(kind=dp), intent(in) :: close(:, :)
real(kind=dp), allocatable, intent(out) :: middle(:, :), upper(:, :), lower(:, :)
integer, intent(in), optional :: window, ddof
logical, intent(in), optional :: ewm, adjust
real(kind=dp), intent(in), optional :: alpha
real(kind=dp), allocatable :: s(:, :)
integer :: w
real(kind=dp) :: a
w = 20
if (present(window)) w = window
a = 2.0_dp
if (present(alpha)) a = alpha
middle = ma(close, w, ewm, adjust)
s = mstd(close, w, ewm, adjust, ddof)
upper = middle + a*s
lower = middle - a*s
end subroutine bbands

!> relative strength index over window (14 by default)
function rsi(close, window, ewm, adjust) result(out)
real(kind=dp), intent(in) :: close(:, :)
integer, intent(in), optional :: window
logical, intent(in), optional :: ewm, adjust
real(kind=dp) :: out(size(close, 1), size(close, 2))
real(kind=dp), allocatable :: delta(:, :), up(:, :), down(:, :), roll_up(:, :), roll_down(:, :)
integer :: w
w = 14
if (present(window)) w = window
delta = diff(close)
up = delta
where (up < 0) up = 0
down = delta
where (down > 0) down = 0
down = abs(down)
roll_up = ma(up, w, ewm, adjust)
roll_down = ma(down, w, ewm, adjust)
out = 100 - 100/(1 + roll_up/roll_down)
end function rsi

!> stochastic oscillator: %K over k_window (14) and %D, its moving average over
!> d_window (3)
subroutine stoch(high, low, close, percent_k, percent_d, k_window, d_window, d_ewm, adjust)
real(kind=dp), intent(in) :: high(:, :), low(:, :), close(:, :)
real(kind=dp), allocatable, intent(out) :: percent_k(:, :), percent_d(:, :)
integer, intent(in), optional :: k_window, d_window
logical, intent(in), optional :: d_ewm, adjust
real(kind=dp), allocatable :: roll_min(:, :), roll_max(:, :)
integer :: kw, dw
kw = 14
if (present(k_window)) kw = k_window
dw = 3
if (present(d_window)) dw = d_window
roll_min = rolling_min(low, kw)
roll_max = rolling_max(high, kw)
percent_k = 100*(close - roll_min)/(roll_max - roll_min)
percent_d = ma(percent_k, dw, d_ewm, adjust)
end subroutine stoch

!> MACD: fast (12) minus slow (26) moving average, and its signal line (9)
subroutine macd(close, macd_line, signal, fast_window, slow_window, signal_window, macd_ewm, &
   signal_ewm, adjust)
real(kind=dp), intent(in) :: close(:, :)
real(kind=dp), allocatable, intent(out) :: macd_line(:, :), signal(:, :)
integer, intent(in), optional :: fast_window, slow_window, signal_window
logical, intent(in), optional :: macd_ewm, signal_ewm, adjust
integer :: fw, sw, gw
fw = 12
if (present(fast_window)) fw = fast_window
sw = 26
if (present(slow_window)) sw = slow_window
gw = 9
if (present(signal_window)) gw = signal_window
macd_line = ma(close, fw, macd_ewm, adjust) - ma(close, sw, macd_ewm, adjust)
signal = ma(macd_line, gw, signal_ewm, adjust)
end subroutine macd

!> true range: max(high - low, |high - previous close|, |low - previous close|)
function true_range(high, low, close) result(tr)
real(kind=dp), intent(in) :: high(:, :), low(:, :), close(:, :)
real(kind=dp) :: tr(size(high, 1), size(high, 2))
integer :: i
if (size(high, 1) == 0) return
tr(1, :) = high(1, :) - low(1, :)
do i = 2, size(high, 1)
   tr(i, :) = max(high(i, :) - low(i, :), abs(high(i, :) - close(i - 1, :)), &
      abs(low(i, :) - close(i - 1, :)))
end do
end function true_range

!> average true range over window (14; exponential unless ewm is false, as
!> vectorbt), with the true range
subroutine atr(high, low, close, tr, avg, window, ewm, adjust)
real(kind=dp), intent(in) :: high(:, :), low(:, :), close(:, :)
real(kind=dp), allocatable, intent(out) :: tr(:, :), avg(:, :)
integer, intent(in), optional :: window
logical, intent(in), optional :: ewm, adjust
integer :: w
logical :: e
w = 14
if (present(window)) w = window
e = .true.
if (present(ewm)) e = ewm
tr = true_range(high, low, close)
avg = ma(tr, w, e, adjust)
end subroutine atr

!> on-balance volume
function obv(close, volume) result(out)
real(kind=dp), intent(in) :: close(:, :), volume(:, :)
real(kind=dp) :: out(size(close, 1), size(close, 2))
integer :: i, c
out = volume
do c = 1, size(close, 2)
   do i = 2, size(close, 1)
      if (close(i, c) < close(i - 1, c)) then
         out(i, c) = -out(i, c)
      else if (is_finite(close(i, c)) .and. close(i, c) == close(i - 1, c)) then
         out(i, c) = 0
      end if
   end do
end do
out = nancumsum(out)
end function obv

end module vbt_indicators
