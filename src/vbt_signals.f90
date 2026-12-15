!> Signal functions of vectorbt (vectorbt.signals.nb): cleaning entries and exits,
!> stop-loss, trailing-stop and take-profit exits on a price or on OHLC bars,
!> ranges between signals, signal ranks, and random signals. Signals are logical
!> (rows, columns) arrays.
module vbt_signals
use vbt_base
use vbt_generic, only: range_records
implicit none
private
public :: clean_enex, choice_func_t, generate, generate_ex, generate_enex, &
   generate_stop_ex, generate_stop_enex, generate_ohlc_stop_ex, generate_ohlc_stop_enex, &
   generate_rand, generate_rand_by_prob, generate_rand_ex, generate_rand_ex_by_prob, &
   generate_rand_enex_by_prob, between_ranges, between_two_ranges, partition_ranges, &
   between_partition_ranges, sig_pos_rank, part_pos_rank, nth_index, norm_avg_index, &
   first_signal, signal_count

!> chooses signal rows in [from_i, to_i) of column col (vectorbt's choice_func_nb)
type, abstract :: choice_func_t
contains
   procedure(choice_apply), deferred :: choose
end type choice_func_t

abstract interface
   function choice_apply(self, from_i, to_i, col) result(idxs)
      import :: choice_func_t
      class(choice_func_t), intent(inout) :: self
      integer, intent(in) :: from_i, to_i, col
      integer, allocatable :: idxs(:)
   end function choice_apply
end interface

!> the first true row of a mask
type, extends(choice_func_t) :: first_choice_t
   logical, allocatable :: a(:, :)
contains
   procedure :: choose => first_choose
end type first_choice_t

!> exits where ts crosses a stop relative to the entry value (trailing optional)
type, extends(choice_func_t) :: stop_choice_t
   real(kind=dp), allocatable :: ts(:, :)
   type(flex_real) :: stop
   type(flex_bool) :: trailing
   integer :: wait = 1
   logical :: pick_first = .true.
contains
   procedure :: choose => stop_choose
end type stop_choice_t

!> exits where OHLC bars hit a stop loss, trailing stop or take profit
type, extends(choice_func_t) :: ohlc_stop_choice_t
   real(kind=dp), allocatable :: open(:, :), high(:, :), low(:, :), close(:, :)
   real(kind=dp), allocatable :: stop_price(:, :)
   integer, allocatable :: stop_type(:, :)
   type(flex_real) :: sl_stop, tp_stop
   type(flex_bool) :: sl_trail, reverse
   logical :: is_open_safe = .true., pick_first = .true.
   integer :: wait = 1
contains
   procedure :: choose => ohlc_stop_choose
end type ohlc_stop_choice_t

!> random rows: n per column, or each row with probability prob
type, extends(choice_func_t) :: rand_choice_t
   integer :: n = -1
   type(flex_real) :: prob
   logical :: pick_first = .false.
contains
   procedure :: choose => rand_choose
end type rand_choice_t

contains

!> entries and exits made alternating (from an entry, if entry_first), dropping
!> rows with both
subroutine clean_enex(entries, exits, entries_out, exits_out, entry_first)
logical, intent(in) :: entries(:, :), exits(:, :)
logical, allocatable, intent(out) :: entries_out(:, :), exits_out(:, :)
logical, intent(in), optional :: entry_first
integer :: c, i, phase
logical :: ef
ef = .true.
if (present(entry_first)) ef = entry_first
allocate (entries_out(size(entries, 1), size(entries, 2)), exits_out(size(entries, 1), size(entries, 2)))
entries_out = .false.
exits_out = .false.
do c = 1, size(entries, 2)
   phase = -1
   do i = 1, size(entries, 1)
      if (entries(i, c) .and. exits(i, c)) cycle
      if (entries(i, c)) then
         if (phase == -1 .or. phase == 0) then
            phase = 1
            entries_out(i, c) = .true.
         end if
      end if
      if (exits(i, c)) then
         if ((.not. ef .and. phase == -1) .or. phase == 1) then
            phase = 0
            exits_out(i, c) = .true.
         end if
      end if
   end do
end do
end subroutine clean_enex

!> signals at the rows chosen in each column (only the first, with pick_first)
function generate(nrow, ncol, f, pick_first) result(out)
integer, intent(in) :: nrow, ncol
class(choice_func_t), intent(inout) :: f
logical, intent(in) :: pick_first
logical :: out(nrow, ncol)
integer, allocatable :: idxs(:)
integer :: c
out = .false.
do c = 1, ncol
   idxs = f%choose(1, nrow + 1, c)
   if (size(idxs) == 0) cycle
   if (pick_first) then
      if (idxs(1) < 1 .or. idxs(1) > nrow) call vbt_error('First returned index is out of bounds')
      out(idxs(1), c) = .true.
   else
      if (any(idxs < 1) .or. any(idxs > nrow)) call vbt_error('Returned indices are out of bounds')
      out(idxs, c) = .true.
   end if
end do
end function generate

!> exits chosen after each entry (from wait rows after it, until the next entry
!> with until_next), skipping entries before the last exit with skip_until_exit
function generate_ex(entries, wait, until_next, skip_until_exit, pick_first, f) result(exits)
logical, intent(in) :: entries(:, :)
integer, intent(in) :: wait
logical, intent(in) :: until_next, skip_until_exit, pick_first
class(choice_func_t), intent(inout) :: f
logical :: exits(size(entries, 1), size(entries, 2))
integer, allocatable :: entry_idxs(:), idxs(:)
integer :: c, k, last_exit_i, from_i, to_i, nrow
nrow = size(entries, 1)
exits = .false.
do c = 1, size(entries, 2)
   entry_idxs = pack([(k, k=1, nrow)], entries(:, c))
   last_exit_i = 0
   do k = 1, size(entry_idxs)
      if (skip_until_exit .and. entry_idxs(k) <= last_exit_i) cycle
      from_i = entry_idxs(k) + wait
      if (k < size(entry_idxs) .and. until_next) then
         to_i = entry_idxs(k + 1)
      else
         to_i = nrow + 1
      end if
      if (to_i > from_i) then
         idxs = f%choose(from_i, to_i, c)
         if (size(idxs) == 0) cycle
         if (pick_first) then
            if (idxs(1) < from_i .or. idxs(1) >= to_i) call vbt_error('First returned index is out of bounds')
            exits(idxs(1), c) = .true.
            last_exit_i = idxs(1)
         else
            if (any(idxs < from_i) .or. any(idxs >= to_i)) call vbt_error('Returned indices are out of bounds')
            exits(idxs, c) = .true.
            last_exit_i = idxs(size(idxs))
         end if
      end if
   end do
end do
end function generate_ex

!> entries and exits chosen one after the other
subroutine generate_enex(nrow, ncol, entry_wait, exit_wait, entry_pick_first, exit_pick_first, &
   entry_f, exit_f, entries, exits)
integer, intent(in) :: nrow, ncol, entry_wait, exit_wait
logical, intent(in) :: entry_pick_first, exit_pick_first
class(choice_func_t), intent(inout) :: entry_f, exit_f
logical, allocatable, intent(out) :: entries(:, :), exits(:, :)
integer, allocatable :: idxs(:)
integer :: c, k, prev_prev_i, prev_i, from_i, to_i, first_i, last_i
logical :: pick_first, is_entry
if (entry_wait == 0 .and. exit_wait == 0) call vbt_error('entry_wait and exit_wait cannot be both 0')
allocate (entries(nrow, ncol), exits(nrow, ncol))
entries = .false.
exits = .false.
do c = 1, ncol
   prev_prev_i = -1
   prev_i = 0
   k = 0
   do
      to_i = nrow + 1
      is_entry = mod(k, 2) == 0
      if (is_entry) then
         if (k == 0) then
            from_i = 1
         else
            from_i = prev_i + entry_wait
         end if
         if (from_i >= to_i) exit
         idxs = entry_f%choose(from_i, to_i, c)
         pick_first = entry_pick_first
      else
         from_i = prev_i + exit_wait
         if (from_i >= to_i) exit
         idxs = exit_f%choose(from_i, to_i, c)
         pick_first = exit_pick_first
      end if
      if (size(idxs) == 0) exit
      first_i = idxs(1)
      if (first_i == prev_i .and. prev_i == prev_prev_i) call vbt_error('Infinite loop detected')
      if (first_i < from_i) call vbt_error('First index is out of bounds')
      if (pick_first) then
         if (first_i >= to_i) call vbt_error('First index is out of bounds')
         if (is_entry) then
            entries(first_i, c) = .true.
         else
            exits(first_i, c) = .true.
         end if
         prev_prev_i = prev_i
         prev_i = first_i
      else
         last_i = idxs(size(idxs))
         if (last_i >= to_i) call vbt_error('Last index is out of bounds')
         if (is_entry) then
            entries(idxs, c) = .true.
         else
            exits(idxs, c) = .true.
         end if
         prev_prev_i = prev_i
         prev_i = last_i
      end if
      k = k + 1
   end do
end do
end subroutine generate_enex

function first_choose(self, from_i, to_i, col) result(idxs)
class(first_choice_t), intent(inout) :: self
integer, intent(in) :: from_i, to_i, col
integer, allocatable :: idxs(:)
integer :: i
do i = from_i, to_i - 1
   if (self%a(i, col)) then
      idxs = [i]
      return
   end if
end do
allocate (idxs(0))
end function first_choose

function stop_choose(self, from_i, to_i, col) result(idxs)
class(stop_choice_t), intent(inout) :: self
integer, intent(in) :: from_i, to_i, col
integer, allocatable :: idxs(:)
integer :: init_i, i, j
real(kind=dp) :: init_ts, init_stop, max_high, min_low, curr_stop_price, curr_ts
logical :: init_trailing, exit_signal
allocate (idxs(max(to_i - from_i, 0)))
j = 0
init_i = from_i - self%wait
init_ts = self%ts(init_i, col)
init_stop = self%stop%at(init_i, col)
init_trailing = self%trailing%at(init_i, col)
max_high = init_ts
min_low = init_ts
curr_stop_price = nan()
do i = from_i, to_i - 1
   if (.not. is_nan(init_stop)) then
      if (init_trailing) then
         if (init_stop >= 0) then
            curr_stop_price = min_low*(1 + abs(init_stop))
         else
            curr_stop_price = max_high*(1 - abs(init_stop))
         end if
      else
         curr_stop_price = init_ts*(1 + init_stop)
      end if
   end if
   curr_ts = self%ts(i, col)
   if (.not. is_nan(init_stop)) then
      if (init_stop >= 0) then
         exit_signal = curr_ts >= curr_stop_price
      else
         exit_signal = curr_ts <= curr_stop_price
      end if
      if (exit_signal) then
         j = j + 1
         idxs(j) = i
         if (self%pick_first) then
            idxs = idxs(1:1)
            return
         end if
      end if
   end if
   if (init_trailing) then
      if (curr_ts < min_low) then
         min_low = curr_ts
      else if (curr_ts > max_high) then
         max_high = curr_ts
      end if
   end if
end do
idxs = idxs(1:j)
end function stop_choose

!> exits where ts hits stop relative to its value at each entry: stop > 0 above
!> (take profit), stop < 0 below (stop loss); trailing stops follow the extreme
function generate_stop_ex(entries, ts, stop, trailing, wait, until_next, skip_until_exit, &
   pick_first) result(exits)
logical, intent(in) :: entries(:, :)
real(kind=dp), intent(in) :: ts(:, :)
type(flex_real), intent(in) :: stop
type(flex_bool), intent(in), optional :: trailing
integer, intent(in), optional :: wait
logical, intent(in), optional :: until_next, skip_until_exit, pick_first
logical :: exits(size(entries, 1), size(entries, 2))
type(stop_choice_t) :: f
f = stop_choice_t()
f%ts = ts
f%stop = stop
f%trailing = flexb(.false.)
if (present(trailing)) f%trailing = trailing
if (present(wait)) f%wait = wait
if (present(pick_first)) f%pick_first = pick_first
exits = generate_ex(entries, f%wait, opt(until_next, .true.), opt(skip_until_exit, .false.), &
   f%pick_first, f)
end function generate_stop_ex

!> entries (the first after each exit) and their stop exits, alternating
subroutine generate_stop_enex(entries_in, ts, stop, entries, exits, trailing, entry_wait, &
   exit_wait, pick_first)
logical, intent(in) :: entries_in(:, :)
real(kind=dp), intent(in) :: ts(:, :)
type(flex_real), intent(in) :: stop
logical, allocatable, intent(out) :: entries(:, :), exits(:, :)
type(flex_bool), intent(in), optional :: trailing
integer, intent(in), optional :: entry_wait, exit_wait
logical, intent(in), optional :: pick_first
type(stop_choice_t) :: f
type(first_choice_t) :: g
g = first_choice_t()
g%a = entries_in
f = stop_choice_t()
f%ts = ts
f%stop = stop
f%trailing = flexb(.false.)
if (present(trailing)) f%trailing = trailing
if (present(exit_wait)) f%wait = exit_wait
if (present(pick_first)) f%pick_first = pick_first
call generate_enex(size(entries_in, 1), size(entries_in, 2), opti(entry_wait, 1), f%wait, .true., &
   f%pick_first, g, f, entries, exits)
end subroutine generate_stop_enex

function ohlc_stop_choose(self, from_i, to_i, col) result(idxs)
class(ohlc_stop_choice_t), intent(inout) :: self
integer, intent(in) :: from_i, to_i, col
integer, allocatable :: idxs(:)
integer :: init_i, i, j
real(kind=dp) :: init_open, init_sl, init_tp, max_p, min_p, o, h, l, cl, sl_price, tp_price, &
   curr_high, curr_low
logical :: init_trail, init_reverse, exit_signal
allocate (idxs(max(to_i - from_i, 0)))
init_i = from_i - self%wait
init_open = self%open(init_i, col)
init_sl = self%sl_stop%at(init_i, col)
if (init_sl < 0) call vbt_error('Stop value must be 0 or greater')
init_trail = self%sl_trail%at(init_i, col)
init_tp = self%tp_stop%at(init_i, col)
if (init_tp < 0) call vbt_error('Stop value must be 0 or greater')
init_reverse = self%reverse%at(init_i, col)
max_p = init_open
min_p = init_open
sl_price = nan()
tp_price = nan()
j = 0
do i = from_i, to_i - 1
   o = self%open(i, col)
   h = self%high(i, col)
   l = self%low(i, col)
   cl = self%close(i, col)
   if (is_nan(o)) o = cl
   if (is_nan(l)) l = min(o, cl)
   if (is_nan(h)) h = max(o, cl)
   if (.not. is_nan(init_sl)) then
      if (init_trail) then
         if (init_reverse) then
            sl_price = min_p*(1 + init_sl)
         else
            sl_price = max_p*(1 - init_sl)
         end if
      else if (init_reverse) then
         sl_price = init_open*(1 + init_sl)
      else
         sl_price = init_open*(1 - init_sl)
      end if
   end if
   if (.not. is_nan(init_tp)) then
      if (init_reverse) then
         tp_price = init_open*(1 - init_tp)
      else
         tp_price = init_open*(1 + init_tp)
      end if
   end if
   if (i > init_i .or. self%is_open_safe) then
      curr_high = h
      curr_low = l
   else
      curr_high = cl
      curr_low = cl
   end if
   exit_signal = .false.
   if (.not. is_nan(init_sl)) then
      if ((.not. init_reverse .and. curr_low <= sl_price) .or. (init_reverse .and. curr_high >= sl_price)) then
         exit_signal = .true.
         self%stop_price(i, col) = sl_price
         if (init_trail) then
            self%stop_type(i, col) = stop_type_trail_stop
         else
            self%stop_type(i, col) = stop_type_stop_loss
         end if
      end if
   end if
   if (.not. exit_signal .and. .not. is_nan(init_tp)) then
      if ((.not. init_reverse .and. curr_high >= tp_price) .or. (init_reverse .and. curr_low <= tp_price)) then
         exit_signal = .true.
         self%stop_price(i, col) = tp_price
         self%stop_type(i, col) = stop_type_take_profit
      end if
   end if
   if (exit_signal) then
      j = j + 1
      idxs(j) = i
      if (self%pick_first) then
         idxs = idxs(1:1)
         return
      end if
   end if
   if (init_trail) then
      if (curr_low < min_p) min_p = curr_low
      if (curr_high > max_p) max_p = curr_high
   end if
end do
idxs = idxs(1:j)
end function ohlc_stop_choose

subroutine setup_ohlc(f, open, high, low, close, sl_stop, sl_trail, tp_stop, reverse, is_open_safe, &
   pick_first)
type(ohlc_stop_choice_t), intent(inout) :: f
real(kind=dp), intent(in) :: open(:, :), high(:, :), low(:, :), close(:, :)
type(flex_real), intent(in), optional :: sl_stop, tp_stop
type(flex_bool), intent(in), optional :: sl_trail, reverse
logical, intent(in), optional :: is_open_safe, pick_first
f%open = open
f%high = high
f%low = low
f%close = close
allocate (f%stop_price(size(close, 1), size(close, 2)), f%stop_type(size(close, 1), size(close, 2)))
f%stop_price = nan()
f%stop_type = -1
f%sl_stop = flex(nan())
if (present(sl_stop)) f%sl_stop = sl_stop
f%tp_stop = flex(nan())
if (present(tp_stop)) f%tp_stop = tp_stop
f%sl_trail = flexb(.false.)
if (present(sl_trail)) f%sl_trail = sl_trail
f%reverse = flexb(.false.)
if (present(reverse)) f%reverse = reverse
if (present(is_open_safe)) f%is_open_safe = is_open_safe
if (present(pick_first)) f%pick_first = pick_first
end subroutine setup_ohlc

!> exits where OHLC bars hit a stop loss (sl_stop, a fraction; trailing with
!> sl_trail) or take profit (tp_stop) relative to the open at entry (short
!> positions with reverse); the stop prices and types (stop_type_*) of the exits
subroutine generate_ohlc_stop_ex(entries, open, high, low, close, exits, stop_price, stop_type, &
   sl_stop, sl_trail, tp_stop, reverse, is_open_safe, wait, until_next, skip_until_exit, pick_first)
logical, intent(in) :: entries(:, :)
real(kind=dp), intent(in) :: open(:, :), high(:, :), low(:, :), close(:, :)
logical, allocatable, intent(out) :: exits(:, :)
real(kind=dp), allocatable, intent(out) :: stop_price(:, :)
integer, allocatable, intent(out) :: stop_type(:, :)
type(flex_real), intent(in), optional :: sl_stop, tp_stop
type(flex_bool), intent(in), optional :: sl_trail, reverse
logical, intent(in), optional :: is_open_safe, until_next, skip_until_exit, pick_first
integer, intent(in), optional :: wait
type(ohlc_stop_choice_t) :: f
f = ohlc_stop_choice_t()
call setup_ohlc(f, open, high, low, close, sl_stop, sl_trail, tp_stop, reverse, is_open_safe, &
   pick_first)
if (present(wait)) f%wait = wait
allocate (exits(size(entries, 1), size(entries, 2)))
exits = generate_ex(entries, f%wait, opt(until_next, .true.), opt(skip_until_exit, .false.), &
   f%pick_first, f)
stop_price = f%stop_price
stop_type = f%stop_type
end subroutine generate_ohlc_stop_ex

!> entries and their OHLC stop exits, alternating
subroutine generate_ohlc_stop_enex(entries_in, open, high, low, close, entries, exits, stop_price, &
   stop_type, sl_stop, sl_trail, tp_stop, reverse, is_open_safe, entry_wait, exit_wait, pick_first)
logical, intent(in) :: entries_in(:, :)
real(kind=dp), intent(in) :: open(:, :), high(:, :), low(:, :), close(:, :)
logical, allocatable, intent(out) :: entries(:, :), exits(:, :)
real(kind=dp), allocatable, intent(out) :: stop_price(:, :)
integer, allocatable, intent(out) :: stop_type(:, :)
type(flex_real), intent(in), optional :: sl_stop, tp_stop
type(flex_bool), intent(in), optional :: sl_trail, reverse
logical, intent(in), optional :: is_open_safe, pick_first
integer, intent(in), optional :: entry_wait, exit_wait
type(ohlc_stop_choice_t) :: f
type(first_choice_t) :: g
g = first_choice_t()
g%a = entries_in
f = ohlc_stop_choice_t()
call setup_ohlc(f, open, high, low, close, sl_stop, sl_trail, tp_stop, reverse, is_open_safe, &
   pick_first)
if (present(exit_wait)) f%wait = exit_wait
call generate_enex(size(entries_in, 1), size(entries_in, 2), opti(entry_wait, 1), f%wait, .true., &
   f%pick_first, g, f, entries, exits)
stop_price = f%stop_price
stop_type = f%stop_type
end subroutine generate_ohlc_stop_enex

!-----------------------------------------------------------------------------
! random signals (with the compiler's random numbers: seed with random_seed)
!-----------------------------------------------------------------------------

function rand_choose(self, from_i, to_i, col) result(idxs)
class(rand_choice_t), intent(inout) :: self
integer, intent(in) :: from_i, to_i, col
integer, allocatable :: idxs(:)
integer, allocatable :: perm(:)
integer :: i, j, k, m, t
real(kind=dp) :: u
if (self%n >= 0) then
   m = min(to_i - from_i, self%n)
   perm = [(i, i=from_i, to_i - 1)]
   do k = 1, m ! partial Fisher-Yates shuffle
      call random_number(u)
      j = k + int(u*(size(perm) - k + 1))
      t = perm(k); perm(k) = perm(j); perm(j) = t
   end do
   idxs = perm(1:m)
   call isort(idxs)
else
   allocate (idxs(max(to_i - from_i, 0)))
   j = 0
   do i = from_i, to_i - 1
      call random_number(u)
      if (u < self%prob%at(i, col)) then
         j = j + 1
         idxs(j) = i
         if (self%pick_first) exit
      end if
   end do
   idxs = idxs(1:j)
end if
end function rand_choose

subroutine isort(a)
integer, intent(inout) :: a(:)
integer :: i, j, t
do i = 2, size(a)
   t = a(i)
   j = i - 1
   do while (j >= 1)
      if (a(j) <= t) exit
      a(j + 1) = a(j)
      j = j - 1
   end do
   a(j + 1) = t
end do
end subroutine isort

!> n random signals in each column
function generate_rand(nrow, ncol, n) result(out)
integer, intent(in) :: nrow, ncol, n
logical :: out(nrow, ncol)
type(rand_choice_t) :: f
f = rand_choice_t()
f%n = n
out = generate(nrow, ncol, f, .false.)
end function generate_rand

!> signals with probability prob in each row
function generate_rand_by_prob(nrow, ncol, prob) result(out)
integer, intent(in) :: nrow, ncol
type(flex_real), intent(in) :: prob
logical :: out(nrow, ncol)
type(rand_choice_t) :: f
f = rand_choice_t()
f%prob = prob
out = generate(nrow, ncol, f, .false.)
end function generate_rand_by_prob

!> one random exit after each entry
function generate_rand_ex(entries, wait, until_next, skip_until_exit) result(exits)
logical, intent(in) :: entries(:, :)
integer, intent(in), optional :: wait
logical, intent(in), optional :: until_next, skip_until_exit
logical :: exits(size(entries, 1), size(entries, 2))
type(rand_choice_t) :: f
f = rand_choice_t()
f%n = 1
exits = generate_ex(entries, opti(wait, 1), opt(until_next, .true.), opt(skip_until_exit, .false.), &
   .true., f)
end function generate_rand_ex

!> an exit after each entry, in each row with probability prob
function generate_rand_ex_by_prob(entries, prob, wait, until_next, skip_until_exit) result(exits)
logical, intent(in) :: entries(:, :)
type(flex_real), intent(in) :: prob
integer, intent(in), optional :: wait
logical, intent(in), optional :: until_next, skip_until_exit
logical :: exits(size(entries, 1), size(entries, 2))
type(rand_choice_t) :: f
f = rand_choice_t()
f%prob = prob
f%pick_first = .true.
exits = generate_ex(entries, opti(wait, 1), opt(until_next, .true.), opt(skip_until_exit, .false.), &
   .true., f)
end function generate_rand_ex_by_prob

!> alternating entries and exits, each row an entry (exit) with probability
!> entry_prob (exit_prob)
subroutine generate_rand_enex_by_prob(nrow, ncol, entry_prob, exit_prob, entries, exits, &
   entry_wait, exit_wait)
integer, intent(in) :: nrow, ncol
type(flex_real), intent(in) :: entry_prob, exit_prob
logical, allocatable, intent(out) :: entries(:, :), exits(:, :)
integer, intent(in), optional :: entry_wait, exit_wait
type(rand_choice_t) :: fe, fx
fe = rand_choice_t()
fe%prob = entry_prob
fe%pick_first = .true.
fx = rand_choice_t()
fx%prob = exit_prob
fx%pick_first = .true.
call generate_enex(nrow, ncol, opti(entry_wait, 1), opti(exit_wait, 1), .true., .true., fe, fx, &
   entries, exits)
end subroutine generate_rand_enex_by_prob

!-----------------------------------------------------------------------------
! ranges and ranks
!-----------------------------------------------------------------------------

subroutine add_range(r, n, col, from_i, to_i, status)
type(range_records), intent(inout) :: r
integer, intent(inout) :: n
integer, intent(in) :: col, from_i, to_i, status
if (.not. allocated(r%id)) allocate (r%id(0), r%col(0), r%start_idx(0), r%end_idx(0), r%status(0))
n = n + 1
r%id = [r%id, n]
r%col = [r%col, col]
r%start_idx = [r%start_idx, from_i]
r%end_idx = [r%end_idx, to_i]
r%status = [r%status, status]
end subroutine add_range

subroutine empty_ranges(r)
type(range_records), intent(out) :: r
allocate (r%id(0), r%col(0), r%start_idx(0), r%end_idx(0), r%status(0))
end subroutine empty_ranges

!> ranges between consecutive signals
function between_ranges(a) result(r)
logical, intent(in) :: a(:, :)
type(range_records) :: r
integer, allocatable :: idx(:)
integer :: c, k, n
call empty_ranges(r)
n = 0
do c = 1, size(a, 2)
   idx = pack([(k, k=1, size(a, 1))], a(:, c))
   do k = 2, size(idx)
      call add_range(r, n, c, idx(k - 1), idx(k), range_closed)
   end do
end do
end function between_ranges

!> ranges from each signal of a to the next signal of b (or, with from_other,
!> from the last signal of a to each signal of b)
function between_two_ranges(a, b, from_other) result(r)
logical, intent(in) :: a(:, :), b(:, :)
logical, intent(in), optional :: from_other
type(range_records) :: r
integer, allocatable :: ai(:), bi(:)
integer :: c, k, n, pos
logical :: fo
fo = .false.
if (present(from_other)) fo = from_other
call empty_ranges(r)
n = 0
do c = 1, size(a, 2)
   ai = pack([(k, k=1, size(a, 1))], a(:, c))
   if (size(ai) == 0) cycle
   bi = pack([(k, k=1, size(a, 1))], b(:, c))
   if (size(bi) == 0) cycle
   if (fo) then
      pos = 1
      do k = 1, size(bi)
         do while (pos + 1 <= size(ai))
            if (ai(pos + 1) > bi(k)) exit
            pos = pos + 1
         end do
         if (ai(pos) <= bi(k)) call add_range(r, n, c, ai(pos), bi(k), range_closed)
      end do
   else
      pos = 1
      do k = 1, size(ai)
         do while (pos <= size(bi))
            if (bi(pos) >= ai(k)) exit
            pos = pos + 1
         end do
         if (pos <= size(bi)) call add_range(r, n, c, ai(k), bi(pos), range_closed)
      end do
   end if
end do
end function between_two_ranges

!> ranges of consecutive signals (partitions)
function partition_ranges(a) result(r)
logical, intent(in) :: a(:, :)
type(range_records) :: r
integer :: c, i, n, from_i
logical :: in_part
call empty_ranges(r)
n = 0
do c = 1, size(a, 2)
   in_part = .false.
   from_i = 0
   do i = 1, size(a, 1)
      if (a(i, c)) then
         if (.not. in_part) from_i = i
         in_part = .true.
      else if (in_part) then
         call add_range(r, n, c, from_i, i, range_closed)
         in_part = .false.
      end if
      if (i == size(a, 1) .and. in_part) call add_range(r, n, c, from_i, size(a, 1), range_open)
   end do
end do
end function partition_ranges

!> ranges between the last signal of a partition and the first of the next
function between_partition_ranges(a) result(r)
logical, intent(in) :: a(:, :)
type(range_records) :: r
integer :: c, i, n, from_i
logical :: in_part
call empty_ranges(r)
n = 0
do c = 1, size(a, 2)
   in_part = .false.
   from_i = 0
   do i = 1, size(a, 1)
      if (a(i, c)) then
         if (.not. in_part .and. from_i /= 0) call add_range(r, n, c, from_i, i, range_closed)
         in_part = .true.
         from_i = i
      else
         in_part = .false.
      end if
   end do
end do
end function between_partition_ranges

!> the position of each signal (0, 1, ...) counted from the last reset (or the
!> start of its partition, without allow_gaps); -1 where there is no signal
function sig_pos_rank(a, reset_by, after_false, allow_gaps) result(out)
logical, intent(in) :: a(:, :)
logical, intent(in), optional :: reset_by(:, :)
logical, intent(in), optional :: after_false, allow_gaps
integer :: out(size(a, 1), size(a, 2))
out = rank_signals(a, reset_by, opt(after_false, .false.), 1, opt(allow_gaps, .false.))
end function sig_pos_rank

!> the number of each partition of signals (0, 1, ...) since the last reset
function part_pos_rank(a, reset_by, after_false) result(out)
logical, intent(in) :: a(:, :)
logical, intent(in), optional :: reset_by(:, :)
logical, intent(in), optional :: after_false
integer :: out(size(a, 1), size(a, 2))
out = rank_signals(a, reset_by, opt(after_false, .false.), 2, .false.)
end function part_pos_rank

function rank_signals(a, reset_by, after_false, kind, allow_gaps) result(out)
logical, intent(in) :: a(:, :)
logical, intent(in), optional :: reset_by(:, :)
logical, intent(in) :: after_false, allow_gaps
integer, intent(in) :: kind
integer :: out(size(a, 1), size(a, 2))
integer :: c, i, reset_i, prev_part_end_i, part_start_i, temp
logical :: in_part, false_seen
out = -1
do c = 1, size(a, 2)
   reset_i = 0
   prev_part_end_i = -1
   part_start_i = -1
   in_part = .false.
   false_seen = .not. after_false
   temp = -1
   if (kind == 2) temp = 0
   do i = 1, size(a, 1)
      if (present(reset_by)) then
         if (reset_by(i, c)) reset_i = i
      end if
      if (a(i, c) .and. .not. (after_false .and. .not. false_seen)) then
         if (.not. in_part) part_start_i = i
         in_part = .true.
         if (kind == 1) then
            if (reset_i > prev_part_end_i .and. max(reset_i, part_start_i) == i) then
               temp = -1
            else if (.not. allow_gaps .and. part_start_i == i) then
               temp = -1
            end if
            temp = temp + 1
         else
            if (reset_i > prev_part_end_i .and. max(reset_i, part_start_i) == i) then
               temp = 0
            else if (part_start_i == i) then
               temp = temp + 1
            end if
         end if
         out(i, c) = temp
      else if (.not. a(i, c)) then
         if (in_part) prev_part_end_i = i - 1
         in_part = .false.
         false_seen = .true.
      end if
   end do
end do
end function rank_signals

!> the row of the n-th signal of each column (n >= 0 from the start, counted from
!> 0; n < 0 from the end); 0 if there is none
function nth_index(a, n) result(out)
logical, intent(in) :: a(:, :)
integer, intent(in) :: n
integer :: out(size(a, 2))
integer :: c, i, found
do c = 1, size(a, 2)
   out(c) = 0
   if (n >= 0) then
      found = -1
      do i = 1, size(a, 1)
         if (a(i, c)) then
            found = found + 1
            if (found == n) then
               out(c) = i
               exit
            end if
         end if
      end do
   else
      found = 0
      do i = size(a, 1), 1, -1
         if (a(i, c)) then
            found = found - 1
            if (found == n) then
               out(c) = i
               exit
            end if
         end if
      end do
   end if
end do
end function nth_index

!> the average position of the signals, rescaled to [-1, 1]
function norm_avg_index(a) result(out)
logical, intent(in) :: a(:, :)
real(kind=dp) :: out(size(a, 2))
integer :: c, i, n
real(kind=dp) :: m
n = size(a, 1)
do c = 1, size(a, 2)
   if (n <= 1 .or. .not. any(a(:, c))) then
      out(c) = nan()
   else
      m = sum([(real(i - 1, dp), i=1, n)], mask=a(:, c))/count(a(:, c))
      out(c) = m/(n - 1)*2 - 1
   end if
end do
end function norm_avg_index

!> the first signal of each run of signals
function first_signal(a) result(out)
logical, intent(in) :: a(:, :)
logical :: out(size(a, 1), size(a, 2))
out = sig_pos_rank(a) == 0
end function first_signal

!> the number of signals of each column
function signal_count(a) result(out)
logical, intent(in) :: a(:, :)
integer :: out(size(a, 2))
out = count(a, dim=1)
end function signal_count

logical function opt(x, default)
logical, intent(in), optional :: x
logical, intent(in) :: default
opt = default
if (present(x)) opt = x
end function opt

integer function opti(x, default)
integer, intent(in), optional :: x
integer, intent(in) :: default
opti = default
if (present(x)) opti = x
end function opti

end module vbt_signals
