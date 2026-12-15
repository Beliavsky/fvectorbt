!> Return statistics of vectorbt (vectorbt.returns.nb): returns from values,
!> cumulative and annualized returns, volatility, drawdowns, and the Sharpe, Sortino,
!> Calmar, omega, information, tail, capture and other ratios.
!>
!> ann_factor is the number of periods in a year: year_freq/freq, 365 for daily
!> data with vectorbt's default year of 365 days.
module vbt_returns
use vbt_base
use vbt_generic, only: expanding_max_1d, roll_func_t, rolling_apply
implicit none
private
public :: get_return, returns_from_value, cum_returns, cum_returns_final, total_return, &
   annualized_return, annualized_volatility, drawdown, max_drawdown, calmar_ratio, &
   ulcer_index, martin_ratio, pain_index, pain_ratio, omega_ratio, sharpe_ratio, &
   downside_risk, sortino_ratio, information_ratio, beta, alpha, tail_ratio, &
   common_sense_ratio, value_at_risk, cond_value_at_risk, capture, up_capture, &
   down_capture, deflated_sharpe_ratio, rolling_metric, returns_stats, returns_stat_names, &
   n_returns_stats, skew_1d, kurtosis_1d

integer, parameter :: n_returns_stats = 17
character(len=26), parameter :: returns_stat_names(n_returns_stats) = [character(len=26) :: &
   'Total Return [%]', 'Benchmark Return [%]', 'Annualized Return [%]', &
   'Annualized Volatility [%]', 'Max Drawdown [%]', 'Max Drawdown Duration', 'Sharpe Ratio', &
   'Calmar Ratio', 'Omega Ratio', 'Sortino Ratio', 'Skew', 'Kurtosis', 'Tail Ratio', &
   'Common Sense Ratio', 'Value at Risk', 'Alpha', 'Beta']

!> a rolling metric: the name of a statistic and its parameters
type, extends(roll_func_t) :: metric_func_t
   character(len=32) :: name = ''
   real(kind=dp) :: ann_factor = 365, risk_free = 0, required_return = 0, cutoff = 0.05_dp
   integer :: ddof = 1
contains
   procedure :: apply => metric_apply
end type metric_func_t

contains

!> the return from input_value to output_value (sign-adjusted for negative input)
elemental real(kind=dp) function get_return(input_value, output_value) result(r)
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
end function get_return

!> returns of the values of each column, from init_value
function returns_from_value(value, init_value) result(out)
real(kind=dp), intent(in) :: value(:, :), init_value(:)
real(kind=dp) :: out(size(value, 1), size(value, 2))
real(kind=dp) :: v
integer :: i, c
do c = 1, size(value, 2)
   v = init_value(c)
   do i = 1, size(value, 1)
      out(i, c) = get_return(v, value(i, c))
      v = value(i, c)
   end do
end do
end function returns_from_value

!> cumulative returns (start_value 0) or values from start_value
function cum_returns(returns, start_value) result(out)
real(kind=dp), intent(in) :: returns(:, :)
real(kind=dp), intent(in), optional :: start_value
real(kind=dp) :: out(size(returns, 1), size(returns, 2))
real(kind=dp) :: p, s
integer :: i, c
s = 0
if (present(start_value)) s = start_value
do c = 1, size(returns, 2)
   p = 1
   do i = 1, size(returns, 1)
      if (.not. is_nan(returns(i, c))) p = p*(returns(i, c) + 1)
      out(i, c) = p
   end do
end do
if (s == 0) then
   out = out - 1
else
   out = out*s
end if
end function cum_returns

real(kind=dp) function cum_returns_final(r, start_value) result(out)
real(kind=dp), intent(in) :: r(:)
real(kind=dp), intent(in), optional :: start_value
real(kind=dp) :: s
integer :: i
s = 0
if (present(start_value)) s = start_value
out = 1
do i = 1, size(r)
   if (.not. is_nan(r(i) + 1)) out = out*(r(i) + 1)
end do
if (s == 0) then
   out = out - 1
else
   out = out*s
end if
end function cum_returns_final

!> total return: the product of (1 + r) - 1, ignoring NaN
real(kind=dp) function total_return(r)
real(kind=dp), intent(in) :: r(:)
total_return = cum_returns_final(r)
end function total_return

real(kind=dp) function annualized_return(r, ann_factor) result(out)
real(kind=dp), intent(in) :: r(:), ann_factor
if (size(r) == 0) then
   out = nan()
   return
end if
out = cum_returns_final(r, 1.0_dp)**(ann_factor/size(r)) - 1
end function annualized_return

real(kind=dp) function annualized_volatility(r, ann_factor, levy_alpha, ddof) result(out)
real(kind=dp), intent(in) :: r(:), ann_factor
real(kind=dp), intent(in), optional :: levy_alpha
integer, intent(in), optional :: ddof
real(kind=dp) :: la
integer :: d
la = 2
if (present(levy_alpha)) la = levy_alpha
d = 1
if (present(ddof)) d = ddof
if (size(r) < 2) then
   out = nan()
   return
end if
out = nanstd1(r, d)*ann_factor**(1/la)
end function annualized_volatility

!> drawdown from the running maximum of the cumulative returns
function drawdown(r) result(out)
real(kind=dp), intent(in) :: r(:)
real(kind=dp) :: out(size(r))
real(kind=dp) :: cr(size(r), 1)
cr = cum_returns(reshape(r, [size(r), 1]), 100.0_dp)
out = cr(:, 1)/expanding_max_1d(cr(:, 1), 1) - 1
end function drawdown

real(kind=dp) function max_drawdown(r)
real(kind=dp), intent(in) :: r(:)
real(kind=dp), allocatable :: d(:)
d = drawdown(r)
if (size(d) == 0) then
   max_drawdown = nan()
else if (any(is_nan(d))) then
   max_drawdown = nan()
else
   max_drawdown = minval(d)
end if
end function max_drawdown

real(kind=dp) function calmar_ratio(r, ann_factor) result(out)
real(kind=dp), intent(in) :: r(:), ann_factor
real(kind=dp) :: mdd
mdd = max_drawdown(r)
if (mdd == 0) then
   out = nan()
   return
end if
out = annualized_return(r, ann_factor)/abs(mdd)
end function calmar_ratio

real(kind=dp) function ulcer_index(r)
real(kind=dp), intent(in) :: r(:)
if (size(r) == 0) then
   ulcer_index = nan()
else
   ulcer_index = sqrt(sum(drawdown(r)**2)/size(r))
end if
end function ulcer_index

real(kind=dp) function martin_ratio(r, ann_factor, risk_free) result(out)
real(kind=dp), intent(in) :: r(:), ann_factor
real(kind=dp), intent(in), optional :: risk_free
real(kind=dp) :: ui, rf
rf = 0
if (present(risk_free)) rf = risk_free
ui = ulcer_index(r)
if (is_nan(ui) .or. ui == 0) then
   out = nan()
   return
end if
out = (annualized_return(r, ann_factor) - ((1 + rf)**ann_factor - 1))/ui
end function martin_ratio

real(kind=dp) function pain_index(r)
real(kind=dp), intent(in) :: r(:)
if (size(r) == 0) then
   pain_index = nan()
else
   pain_index = -sum(drawdown(r))/size(r)
end if
end function pain_index

real(kind=dp) function pain_ratio(r, ann_factor, risk_free) result(out)
real(kind=dp), intent(in) :: r(:), ann_factor
real(kind=dp), intent(in), optional :: risk_free
real(kind=dp) :: pi, rf
rf = 0
if (present(risk_free)) rf = risk_free
pi = pain_index(r)
if (is_nan(pi) .or. pi == 0) then
   out = nan()
   return
end if
out = (annualized_return(r, ann_factor) - ((1 + rf)**ann_factor - 1))/pi
end function pain_ratio

real(kind=dp) function omega_ratio(r, ann_factor, risk_free, required_return) result(out)
real(kind=dp), intent(in) :: r(:), ann_factor
real(kind=dp), intent(in), optional :: risk_free, required_return
real(kind=dp) :: rf, rr, threshold, numer, denom
real(kind=dp), allocatable :: x(:)
rf = 0
if (present(risk_free)) rf = risk_free
rr = 0
if (present(required_return)) rr = required_return
if (ann_factor == 1) then
   threshold = rr
else if (ann_factor <= -1) then
   out = nan()
   return
else
   threshold = (1 + rr)**(1/ann_factor) - 1
end if
x = r - rf - threshold
numer = sum(x, mask=x > 0)
denom = -sum(x, mask=x < 0)
if (denom == 0) then
   out = pos_inf()
else
   out = numer/denom
end if
end function omega_ratio

logical function is_constant(a)
real(kind=dp), intent(in) :: a(:)
real(kind=dp) :: first
integer :: i
first = nan()
is_constant = .true.
do i = 1, size(a)
   if (is_nan(a(i))) cycle
   if (is_nan(first)) then
      first = a(i)
   else if (a(i) /= first) then
      is_constant = .false.
      return
   end if
end do
end function is_constant

real(kind=dp) function sharpe_ratio(r, ann_factor, risk_free, ddof) result(out)
real(kind=dp), intent(in) :: r(:), ann_factor
real(kind=dp), intent(in), optional :: risk_free
integer, intent(in), optional :: ddof
real(kind=dp) :: rf, m, s
real(kind=dp), allocatable :: x(:)
integer :: d
rf = 0
if (present(risk_free)) rf = risk_free
d = 1
if (present(ddof)) d = ddof
if (size(r) < 2) then
   out = nan()
   return
end if
x = r - rf
m = nanmean1(x)
s = nanstd1(x, d)
if (s == 0 .or. (.not. is_nan(s) .and. is_constant(x))) then
   if (m == 0) then
      out = nan()
   else
      out = pos_inf()*sign_of(m)
   end if
   return
end if
out = m/s*sqrt(ann_factor)
end function sharpe_ratio

real(kind=dp) function downside_risk(r, ann_factor, required_return) result(out)
real(kind=dp), intent(in) :: r(:), ann_factor
real(kind=dp), intent(in), optional :: required_return
real(kind=dp), allocatable :: x(:)
real(kind=dp) :: rr
rr = 0
if (present(required_return)) rr = required_return
x = r - rr
where (x > 0) x = 0
out = sqrt(nanmean1(x**2))*sqrt(ann_factor)
end function downside_risk

real(kind=dp) function sortino_ratio(r, ann_factor, required_return) result(out)
real(kind=dp), intent(in) :: r(:), ann_factor
real(kind=dp), intent(in), optional :: required_return
real(kind=dp) :: rr, avg, dr
rr = 0
if (present(required_return)) rr = required_return
if (size(r) < 2) then
   out = nan()
   return
end if
avg = nanmean1(r - rr)*ann_factor
dr = downside_risk(r, ann_factor, rr)
if (dr == 0) then
   if (avg == 0) then
      out = nan()
   else
      out = pos_inf()
   end if
   return
end if
out = avg/dr
end function sortino_ratio

real(kind=dp) function information_ratio(r, benchmark, ddof) result(out)
real(kind=dp), intent(in) :: r(:), benchmark(:)
integer, intent(in), optional :: ddof
real(kind=dp), allocatable :: x(:)
real(kind=dp) :: s
integer :: d
d = 1
if (present(ddof)) d = ddof
if (size(r) < 2) then
   out = nan()
   return
end if
x = r - benchmark
s = nanstd1(x, d)
if (s == 0) then
   out = pos_inf()
else
   out = nanmean1(x)/s
end if
end function information_ratio

real(kind=dp) function beta(r, benchmark) result(out)
real(kind=dp), intent(in) :: r(:), benchmark(:)
real(kind=dp), allocatable :: ind(:), res(:)
real(kind=dp) :: covariance, variance
if (size(benchmark) < 2) then
   out = nan()
   return
end if
ind = merge(nan(), benchmark, is_nan(r))
res = ind - nanmean1(ind)
covariance = nanmean1(res*r)
variance = nanmean1(res**2)
if (variance < 1.0e-30_dp) variance = nan()
if (variance == 0) then
   out = pos_inf()
else
   out = covariance/variance
end if
end function beta

real(kind=dp) function alpha(r, benchmark, ann_factor, risk_free) result(out)
real(kind=dp), intent(in) :: r(:), benchmark(:), ann_factor
real(kind=dp), intent(in), optional :: risk_free
real(kind=dp) :: rf, b
rf = 0
if (present(risk_free)) rf = risk_free
if (size(r) < 2) then
   out = nan()
   return
end if
b = beta(r, benchmark)
out = (nanmean1((r - rf) - b*(benchmark - rf)) + 1)**ann_factor - 1
end function alpha

real(kind=dp) function tail_ratio(r) result(out)
real(kind=dp), intent(in) :: r(:)
real(kind=dp) :: p95, p5
if (count(.not. is_nan(r)) < 1) then
   out = nan()
   return
end if
p95 = abs(percentile(r, 95.0_dp))
p5 = abs(percentile(r, 5.0_dp))
if (p5 == 0) then
   out = pos_inf()
else
   out = p95/p5
end if
end function tail_ratio

real(kind=dp) function common_sense_ratio(r, ann_factor) result(out)
real(kind=dp), intent(in) :: r(:), ann_factor
out = tail_ratio(r)*(1 + annualized_return(r, ann_factor))
end function common_sense_ratio

real(kind=dp) function value_at_risk(r, cutoff) result(out)
real(kind=dp), intent(in) :: r(:)
real(kind=dp), intent(in), optional :: cutoff
real(kind=dp) :: c
c = 0.05_dp
if (present(cutoff)) c = cutoff
if (count(.not. is_nan(r)) < 1) then
   out = nan()
else
   out = percentile(r, 100*c)
end if
end function value_at_risk

real(kind=dp) function cond_value_at_risk(r, cutoff) result(out)
real(kind=dp), intent(in) :: r(:)
real(kind=dp), intent(in), optional :: cutoff
real(kind=dp), allocatable :: s(:)
real(kind=dp) :: c
integer :: k
c = 0.05_dp
if (present(cutoff)) c = cutoff
s = sorted_copy(r)
if (size(s) == 0) then
   out = nan()
   return
end if
k = int((size(s) - 1)*c)
out = sum(s(1:k + 1))/(k + 1)
end function cond_value_at_risk

real(kind=dp) function capture(r, benchmark, ann_factor) result(out)
real(kind=dp), intent(in) :: r(:), benchmark(:), ann_factor
real(kind=dp) :: b
b = annualized_return(benchmark, ann_factor)
if (b == 0) then
   out = pos_inf()
else
   out = annualized_return(r, ann_factor)/b
end if
end function capture

real(kind=dp) function up_capture(r, benchmark, ann_factor) result(out)
real(kind=dp), intent(in) :: r(:), benchmark(:), ann_factor
logical :: m(size(r))
m = benchmark > 0
if (count(m) < 1) then
   out = nan()
   return
end if
out = capture(pack(r, m), pack(benchmark, m), ann_factor)
end function up_capture

real(kind=dp) function down_capture(r, benchmark, ann_factor) result(out)
real(kind=dp), intent(in) :: r(:), benchmark(:), ann_factor
logical :: m(size(r))
m = benchmark < 0
if (count(m) < 1) then
   out = nan()
   return
end if
out = capture(pack(r, m), pack(benchmark, m), ann_factor)
end function down_capture

!> skewness of the non-NaN values (pandas: bias-corrected)
real(kind=dp) function skew_1d(r) result(s)
real(kind=dp), intent(in) :: r(:)
real(kind=dp), allocatable :: x(:)
real(kind=dp) :: m, m2, m3
integer :: n
x = pack(r, .not. is_nan(r))
n = size(x)
if (n < 3) then
   s = nan()
   return
end if
m = sum(x)/n
m2 = sum((x - m)**2)
m3 = sum((x - m)**3)
if (m2 == 0) then
   s = 0
   return
end if
s = n*sqrt(n - 1.0_dp)/(n - 2.0_dp)*m3/m2**1.5_dp
end function skew_1d

!> excess kurtosis of the non-NaN values (pandas: bias-corrected)
real(kind=dp) function kurtosis_1d(r) result(k)
real(kind=dp), intent(in) :: r(:)
real(kind=dp), allocatable :: x(:)
real(kind=dp) :: m, m2, m4, adj, numer, denom
integer :: n
x = pack(r, .not. is_nan(r))
n = size(x)
if (n < 4) then
   k = nan()
   return
end if
m = sum(x)/n
m2 = sum((x - m)**2)
m4 = sum((x - m)**4)
if (m2 == 0) then
   k = 0
   return
end if
adj = 3*(n - 1.0_dp)**2/((n - 2.0_dp)*(n - 3.0_dp))
numer = n*(n + 1.0_dp)*(n - 1.0_dp)*m4
denom = (n - 2.0_dp)*(n - 3.0_dp)*m2**2
k = numer/denom - adj
end function kurtosis_1d

!> the deflated Sharpe ratio (Bailey and Lopez de Prado): the probability that the
!> true Sharpe ratio exceeds the expected maximum of nb_trials estimates with
!> variance var_sharpe; sharpe is not annualized
real(kind=dp) function deflated_sharpe_ratio(est_sharpe, var_sharpe, nb_trials, &
   backtest_horizon, skew, kurtosis) result(p)
real(kind=dp), intent(in) :: est_sharpe, var_sharpe, skew, kurtosis
integer, intent(in) :: nb_trials, backtest_horizon
real(kind=dp), parameter :: emc = 0.5772156649015329_dp
real(kind=dp) :: sr0
sr0 = sqrt(var_sharpe)*((1 - emc)*norm_ppf(1 - 1.0_dp/nb_trials) + &
   emc*norm_ppf(1 - 1.0_dp/(nb_trials*exp(1.0_dp))))
p = norm_cdf(((est_sharpe - sr0)*sqrt(backtest_horizon - 1.0_dp))/ &
   sqrt(1 - skew*est_sharpe + ((kurtosis - 1)/4)*est_sharpe**2))
end function deflated_sharpe_ratio

real(kind=dp) function norm_cdf(x)
real(kind=dp), intent(in) :: x
norm_cdf = 0.5_dp*erfc(-x/sqrt(2.0_dp))
end function norm_cdf

!> inverse of the standard normal distribution (Acklam's algorithm refined by a
!> Newton step)
real(kind=dp) function norm_ppf(p) result(x)
real(kind=dp), intent(in) :: p
real(kind=dp), parameter :: a(6) = [-3.969683028665376e+01_dp, 2.209460984245205e+02_dp, &
   -2.759285104469687e+02_dp, 1.383577518672690e+02_dp, -3.066479806614716e+01_dp, &
   2.506628277459239e+00_dp]
real(kind=dp), parameter :: b(5) = [-5.447609879822406e+01_dp, 1.615858368580409e+02_dp, &
   -1.556989798598866e+02_dp, 6.680131188771972e+01_dp, -1.328068155288572e+01_dp]
real(kind=dp), parameter :: c(6) = [-7.784894002430293e-03_dp, -3.223964580411365e-01_dp, &
   -2.400758277161838e+00_dp, -2.549732539343734e+00_dp, 4.374664141464968e+00_dp, &
   2.938163982698783e+00_dp]
real(kind=dp), parameter :: d(4) = [7.784695709041462e-03_dp, 3.224671290700398e-01_dp, &
   2.445134137142996e+00_dp, 3.754408661907416e+00_dp]
real(kind=dp) :: q, r, e, u
integer :: k
if (p <= 0) then
   x = neg_inf()
   return
else if (p >= 1) then
   x = pos_inf()
   return
end if
if (p < 0.02425_dp) then
   q = sqrt(-2*log(p))
   x = (((((c(1)*q + c(2))*q + c(3))*q + c(4))*q + c(5))*q + c(6))/ &
      ((((d(1)*q + d(2))*q + d(3))*q + d(4))*q + 1)
else if (p <= 1 - 0.02425_dp) then
   q = p - 0.5_dp
   r = q*q
   x = (((((a(1)*r + a(2))*r + a(3))*r + a(4))*r + a(5))*r + a(6))*q/ &
      (((((b(1)*r + b(2))*r + b(3))*r + b(4))*r + b(5))*r + 1)
else
   q = sqrt(-2*log(1 - p))
   x = -(((((c(1)*q + c(2))*q + c(3))*q + c(4))*q + c(5))*q + c(6))/ &
      ((((d(1)*q + d(2))*q + d(3))*q + d(4))*q + 1)
end if
do k = 1, 2
   e = norm_cdf(x) - p
   u = e*sqrt(2*acos(-1.0_dp))*exp(x*x/2)
   x = x - u/(1 + x*u/2)
end do
end function norm_ppf

real(kind=dp) function metric_apply(self, i, col, a) result(v)
class(metric_func_t), intent(inout) :: self
integer, intent(in) :: i, col
real(kind=dp), intent(in) :: a(:)
select case (trim(self%name))
case ('total'); v = cum_returns_final(a)
case ('annualized'); v = annualized_return(a, self%ann_factor)
case ('annualized_volatility'); v = annualized_volatility(a, self%ann_factor, ddof=self%ddof)
case ('max_drawdown'); v = max_drawdown(a)
case ('calmar_ratio'); v = calmar_ratio(a, self%ann_factor)
case ('ulcer_index'); v = ulcer_index(a)
case ('martin_ratio'); v = martin_ratio(a, self%ann_factor, self%risk_free)
case ('pain_index'); v = pain_index(a)
case ('pain_ratio'); v = pain_ratio(a, self%ann_factor, self%risk_free)
case ('omega_ratio'); v = omega_ratio(a, self%ann_factor, self%risk_free, self%required_return)
case ('sharpe_ratio'); v = sharpe_ratio(a, self%ann_factor, self%risk_free, self%ddof)
case ('downside_risk'); v = downside_risk(a, self%ann_factor, self%required_return)
case ('sortino_ratio'); v = sortino_ratio(a, self%ann_factor, self%required_return)
case ('tail_ratio'); v = tail_ratio(a)
case ('common_sense_ratio'); v = common_sense_ratio(a, self%ann_factor)
case ('value_at_risk'); v = value_at_risk(a, self%cutoff)
case ('cond_value_at_risk'); v = cond_value_at_risk(a, self%cutoff)
case default
   call vbt_error('unknown rolling metric '//trim(self%name))
   v = nan()
end select
end function metric_apply

!> a statistic over rolling windows of window rows (minp: as in rolling_apply);
!> name is one of total, annualized, annualized_volatility, max_drawdown,
!> calmar_ratio, ulcer_index, martin_ratio, pain_index, pain_ratio, omega_ratio,
!> sharpe_ratio, downside_risk, sortino_ratio, tail_ratio, common_sense_ratio,
!> value_at_risk, cond_value_at_risk
function rolling_metric(returns, name, window, minp, ann_factor, risk_free, required_return, &
   cutoff, ddof) result(out)
real(kind=dp), intent(in) :: returns(:, :)
character(len=*), intent(in) :: name
integer, intent(in) :: window
integer, intent(in), optional :: minp, ddof
real(kind=dp), intent(in), optional :: ann_factor, risk_free, required_return, cutoff
real(kind=dp) :: out(size(returns, 1), size(returns, 2))
type(metric_func_t) :: f
f = metric_func_t()
f%name = name
if (present(ann_factor)) f%ann_factor = ann_factor
if (present(risk_free)) f%risk_free = risk_free
if (present(required_return)) f%required_return = required_return
if (present(cutoff)) f%cutoff = cutoff
if (present(ddof)) f%ddof = ddof
out = rolling_apply(returns, window, f, minp)
end function rolling_metric

!> vectorbt's returns stats (returns_stat_names) of each column of returns, with
!> benchmark returns; durations in periods. Rows of the result are the statistics.
function returns_stats(returns, benchmark, ann_factor) result(out)
use vbt_generic, only: get_drawdowns, drawdown_records, range_duration
real(kind=dp), intent(in) :: returns(:, :), benchmark(:, :), ann_factor
real(kind=dp) :: out(n_returns_stats, size(returns, 2))
real(kind=dp), allocatable :: cum(:, :)
type(drawdown_records) :: dd
integer :: c, k, dmax
cum = cum_returns(returns, 1.0_dp)
dd = get_drawdowns(cum)
do c = 1, size(returns, 2)
   associate (r => returns(:, c), b => benchmark(:, c))
      out(1, c) = 100*total_return(r)
      out(2, c) = 100*total_return(b)
      out(3, c) = 100*annualized_return(r, ann_factor)
      out(4, c) = 100*annualized_volatility(r, ann_factor)
      out(5, c) = nan()
      out(6, c) = nan()
      dmax = -1
      do k = 1, size(dd%col)
         if (dd%col(k) /= c) cycle
         if (is_nan(out(5, c))) then
            out(5, c) = -100*(dd%valley_val(k) - dd%peak_val(k))/dd%peak_val(k)
         else
            out(5, c) = max(out(5, c), -100*(dd%valley_val(k) - dd%peak_val(k))/dd%peak_val(k))
         end if
         dmax = max(dmax, range_duration(dd%start_idx(k), dd%end_idx(k), &
            merge(range_open, range_closed, dd%status(k) == dd_active)))
      end do
      if (dmax >= 0) out(6, c) = dmax
      out(7, c) = sharpe_ratio(r, ann_factor)
      out(8, c) = calmar_ratio(r, ann_factor)
      out(9, c) = omega_ratio(r, ann_factor)
      out(10, c) = sortino_ratio(r, ann_factor)
      out(11, c) = skew_1d(r)
      out(12, c) = kurtosis_1d(r)
      out(13, c) = tail_ratio(r)
      out(14, c) = common_sense_ratio(r, ann_factor)
      out(15, c) = value_at_risk(r)
      out(16, c) = alpha(r, b, ann_factor)
      out(17, c) = beta(r, b)
   end associate
end do
end function returns_stats

end module vbt_returns
