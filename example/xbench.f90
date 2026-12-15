!> Time a grid of moving-average crossovers: every pair of fast and slow windows
!> (fast < slow) applied to 3 stocks over 10 years of daily prices, all simulated
!> as the columns of one portfolio
program xbench
use vectorbt
use ffn, only: read_series_table, tseries, label_len
implicit none
character(len=label_len), allocatable :: names(:)
type(tseries), allocatable :: s(:)
real(kind=dp), allocatable :: close(:, :), cl(:, :), f(:, :), sl(:, :), sharpe(:)
logical, allocatable :: entries(:, :), exits(:, :)
integer, allocatable :: fw(:), sw(:)
type(portfolio_t) :: pf
integer :: a, b, k, n, j, ncomb
integer(kind=8) :: t0, t1, t2, rate
real(kind=dp), allocatable :: rets(:, :)

call read_series_table('data/test_data.csv', names, s)
n = size(s(1)%values)
allocate (close(n, size(s)))
do k = 1, size(s)
   close(:, k) = s(k)%values
end do
allocate (fw(0), sw(0))
do a = 5, 50, 5
   do b = 20, 200, 10
      if (a < b) then
         fw = [fw, a]
         sw = [sw, b]
      end if
   end do
end do
ncomb = size(fw)
allocate (cl(n, 3*ncomb), entries(n, 3*ncomb), exits(n, 3*ncomb))
call system_clock(t0, rate)
do j = 1, ncomb
   f = ma(close, fw(j))
   sl = ma(close, sw(j))
   cl(:, 3*j - 2:3*j) = close
   entries(:, 3*j - 2:3*j) = crossed_above(f, sl)
   exits(:, 3*j - 2:3*j) = crossed_below(f, sl)
end do
call system_clock(t1)
pf = from_signals(cl, flexb(entries), flexb(exits), fees=flex(0.001_dp), init_cash=[10000.0_dp])
rets = pf%returns()
allocate (sharpe(size(rets, 2)))
do k = 1, size(rets, 2)
   sharpe(k) = sharpe_ratio(rets(:, k), pf%ann_factor())
end do
call system_clock(t2)
write (*, '(i0,a,i0,a)') 3*ncomb, ' columns (', ncomb, ' window pairs x 3 stocks)'
write (*, '(a,f8.3,a)') 'signals:                ', real(t1 - t0, dp)/rate, ' s'
write (*, '(a,f8.3,a)') 'simulation and Sharpe:  ', real(t2 - t1, dp)/rate, ' s'
k = maxloc(sharpe, dim=1)
write (*, '(a,i0,a,i0,a,a,a,f6.3)') 'best: fast ', fw((k + 2)/3), ', slow ', sw((k + 2)/3), &
   ' on ', trim(names(mod(k - 1, 3) + 1)), ', Sharpe ', sharpe(k)
end program xbench
