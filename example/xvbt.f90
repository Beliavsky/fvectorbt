!> A moving-average crossover on AAPL, MSFT and C (2004-2014), with a trailing stop,
!> its statistics, and its orders, trades and value written as CSV files
program xvbt
use vectorbt
use ffn, only: read_series_table, tseries, label_len
implicit none
character(len=label_len), allocatable :: names(:)
type(tseries), allocatable :: s(:)
real(kind=dp), allocatable :: close(:, :), stats(:, :), fast(:, :), slow(:, :)
logical, allocatable :: entries(:, :), exits(:, :)
integer, allocatable :: dates(:)
type(portfolio_t) :: pf
integer :: k

call read_series_table('data/test_data.csv', names, s)
names = [character(len=label_len) :: 'AAPL', 'MSFT', 'C']
allocate (close(size(s(1)%values), size(s)))
do k = 1, size(s)
   close(:, k) = s(k)%values
end do
dates = s(1)%dates

fast = ma(close, 10)
slow = ma(close, 50)
entries = crossed_above(fast, slow)
exits = crossed_below(fast, slow)
pf = from_signals(close, flexb(entries), flexb(exits), sl_stop=flex(0.1_dp), sl_trail=flexb(.true.), &
   fees=flex(0.001_dp), init_cash=[10000.0_dp])

stats = pf%stats()
write (*, '(a28,3a14)') '', (trim(names(k)), k=1, 3)
do k = 1, n_portfolio_stats
   write (*, '(a28,3f14.4)') portfolio_stat_names(k), stats(k, :)
end do
call write_stats_csv('stats.csv', stats, portfolio_stat_names, names)
call pf%write_orders('orders.csv', names, dates)
call pf%write_trades('trades.csv', names, dates)
call write_matrix_csv('value.csv', pf%value(), names, dates)
write (*, '(/,a)') 'wrote stats.csv, orders.csv, trades.csv and value.csv'
end program xvbt
