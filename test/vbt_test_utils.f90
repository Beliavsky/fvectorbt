!> Helpers for the tests: the reference results of vectorbt written by
!> tools/make_reference.py and comparisons against them.
module vbt_test_utils
use ffn
implicit none
private
public :: load_reference, ref, has_ref, check, check_series, check_true, check_text_file, &
   finish_tests

type :: ref_entry
   character(len=:), allocatable :: name
   real(kind=dp), allocatable :: values(:)
end type ref_entry

type(ref_entry), allocatable, save :: entries(:)
integer, save :: nfail = 0, npass = 0

contains

subroutine read_line(unit, line, ios)
integer, intent(in) :: unit
character(len=:), allocatable, intent(out) :: line
integer, intent(out) :: ios
character(len=4096) :: buf
integer :: nread
line = ''
do
   read (unit, '(a)', advance='no', iostat=ios, size=nread) buf
   line = line//buf(1:nread)
   if (ios /= 0) exit
end do
if (is_iostat_eor(ios)) ios = 0
if (len(line) > 0) then
   if (line(len(line):len(line)) == achar(13)) line = line(1:len(line) - 1)
end if
end subroutine read_line

subroutine load_reference()
character(len=:), allocatable :: line
character(len=200) :: name
integer :: unit, ios, n, nlines, k
open (newunit=unit, file='test/reference.txt', status='old', action='read')
nlines = 0
do
   call read_line(unit, line, ios)
   if (ios /= 0) exit
   nlines = nlines + 1
end do
rewind (unit)
allocate (entries(nlines))
do k = 1, nlines
   call read_line(unit, line, ios)
   read (line, *) name, n
   entries(k)%name = trim(name)
   allocate (entries(k)%values(n))
   if (n > 0) read (line, *) name, n, entries(k)%values
end do
close (unit)
end subroutine load_reference

logical function has_ref(name)
character(len=*), intent(in) :: name
integer :: k
has_ref = .false.
do k = 1, size(entries)
   if (entries(k)%name == name) has_ref = .true.
end do
end function has_ref

function ref(name) result(v)
character(len=*), intent(in) :: name
real(kind=dp), allocatable :: v(:)
integer :: k
do k = 1, size(entries)
   if (entries(k)%name == name) then
      v = entries(k)%values
      return
   end if
end do
write (*, '(a)') 'reference value not found: '//name
error stop 2
end function ref

logical function close_enough(a, b, atol, rtol)
real(kind=dp), intent(in) :: a, b, atol, rtol
if (is_nan(a) .or. is_nan(b)) then
   close_enough = is_nan(a) .and. is_nan(b)
else if (.not. is_finite(a) .or. .not. is_finite(b)) then
   close_enough = a == b
else
   close_enough = abs(a - b) <= atol + rtol*abs(b)
end if
end function close_enough

subroutine check(name, actual, atol, rtol, expected)
character(len=*), intent(in) :: name
real(kind=dp), intent(in) :: actual(:)
real(kind=dp), intent(in), optional :: atol, rtol, expected(:)
real(kind=dp), allocatable :: e(:)
real(kind=dp) :: at, rt, err
logical :: ok
integer :: i
at = 1.0e-10_dp
if (present(atol)) at = atol
rt = 1.0e-10_dp
if (present(rtol)) rt = rtol
if (present(expected)) then
   e = expected
else
   e = ref(name)
end if
if (size(e) /= size(actual)) then
   write (*, '(a,i0,a,i0)') 'FAIL '//name//': size ', size(actual), ', expected ', size(e)
   nfail = nfail + 1
   return
end if
ok = .true.
err = 0.0_dp
do i = 1, size(e)
   if (.not. close_enough(actual(i), e(i), at, rt)) then
      if (ok) write (*, '(a,i0,a,g0.14,a,g0.14)') 'FAIL '//name//': element ', i, ': ', &
         actual(i), ', expected ', e(i)
      ok = .false.
   else if (is_finite(e(i))) then
      err = max(err, abs(actual(i) - e(i)))
   end if
end do
if (ok) then
   npass = npass + 1
   write (*, '(a,es9.2)') 'pass '//name//'  max abs diff ', err
else
   nfail = nfail + 1
end if
end subroutine check

subroutine check_series(name, y, atol, rtol)
character(len=*), intent(in) :: name
type(tseries), intent(in) :: y
real(kind=dp), intent(in), optional :: atol, rtol
real(kind=dp), allocatable :: d(:)
d = ref(name//'.d')
if (size(d) /= n_obs(y)) then
   write (*, '(a,i0,a,i0)') 'FAIL '//name//': ', n_obs(y), ' observations, expected ', size(d)
   nfail = nfail + 1
   return
end if
if (any(nint(d) /= y%dates)) then
   write (*, '(a)') 'FAIL '//name//': dates differ'
   nfail = nfail + 1
   return
end if
call check(name, y%values, atol, rtol, ref(name//'.v'))
end subroutine check_series

subroutine check_true(name, cond)
character(len=*), intent(in) :: name
logical, intent(in) :: cond
if (cond) then
   npass = npass + 1
   write (*, '(a)') 'pass '//name
else
   nfail = nfail + 1
   write (*, '(a)') 'FAIL '//name
end if
end subroutine check_true

!> compare two text files line by line
subroutine check_text_file(name, actual_file, expected_file)
character(len=*), intent(in) :: name, actual_file, expected_file
character(len=:), allocatable :: a, e
integer :: ua, ue, ia, ie, line
logical :: ok
open (newunit=ua, file=actual_file, status='old', action='read')
open (newunit=ue, file=expected_file, status='old', action='read')
ok = .true.
line = 0
do
   call read_line(ua, a, ia)
   call read_line(ue, e, ie)
   if (ie /= 0 .and. ia /= 0) exit
   line = line + 1
   if (ia /= 0 .or. ie /= 0) then
      if (ie /= 0 .and. len_trim(a) == 0) cycle
      write (*, '(a,i0,a)') 'FAIL '//name//': line count differs at line ', line
      ok = .false.
      exit
   end if
   if (a /= e) then
      write (*, '(a,i0,a)') 'FAIL '//name//': line ', line, ': "'//a//'" expected "'//e//'"'
      ok = .false.
   end if
end do
close (ua)
close (ue)
call check_true(name, ok)
end subroutine check_text_file

subroutine finish_tests()
write (*, '(/,i0,a,i0,a)') npass, ' passed, ', nfail, ' failed'
if (nfail > 0) error stop 1
end subroutine finish_tests


end module vbt_test_utils
