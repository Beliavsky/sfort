! -Wmaybe-uninitialized follows repeated conditions: a variable set under a
! condition and used under the same one (or behind a branch on its
! opposite, as in IF (MU <= 0) GO TO twice) is set there. Not reported:
! a in same_test, f in opposite_goto, x in block_if (n /= 1 is the
! opposite of n == 1), lg's result (set when x > 0, returned when x > 0).
! Reported: b, whose condition's variable changes between; c, behind a
! call that may change n; d, under another condition; y, used under n == 3
! but set under n == 2.
program warn_maybe_uninitialized_same_test
  implicit none
  integer :: n
  n = 2
  call same_test(n)
  call opposite_goto(n)
  call block_if(n)
  print *, lg(2.0), lg(-2.0)
  call changed_between(n)
  call call_between(n)
  call other_test(n, n)
contains
  subroutine same_test(n)
    integer, intent(in) :: n
    real :: a
    if (n > 0) a = 1
    if (n > 0) print *, a
  end subroutine same_test
  subroutine opposite_goto(mu)
    integer, intent(in) :: mu
    real :: f
    integer :: k
    if (mu <= 0) go to 60
    f = 2
60  k = mu
    if (mu .le. 0) go to 90
    print *, k / f
90  continue
  end subroutine opposite_goto
  subroutine block_if(n)
    integer, intent(in) :: n
    real :: x, y
    if (n == 1) then
      x = 1
    else if (n == 2) then
      y = 2
    end if
    if (n /= 1) then
      print *, 'not 1'
    else
      print *, x
    end if
    if (n == 2) print *, y
    if (n == 3) print *, y
  end subroutine block_if
  real function lg(x)
    real, intent(in) :: x
    if (x > 10) go to 20
    lg = 1
    return
20  if (x > 0) lg = 2
    if (x > 0) return
    lg = 3
  end function lg
  subroutine changed_between(n)
    integer, intent(inout) :: n
    real :: b
    if (n > 5) b = 1
    n = n - 10
    if (n > 5) print *, b
  end subroutine changed_between
  subroutine call_between(n)
    integer, intent(inout) :: n
    real :: c
    if (n > 5) c = 1
    call bump(n)
    if (n > 5) print *, c
  end subroutine call_between
  subroutine bump(n)
    integer, intent(inout) :: n
    n = n - 10
  end subroutine bump
  subroutine other_test(n, m)
    integer, intent(in) :: n, m
    real :: d
    if (n > 5) d = 1
    if (m > 5) print *, d
  end subroutine other_test
end program warn_maybe_uninitialized_same_test
! SFORT-OPTIONS: -Wmaybe-uninitialized
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_maybe_uninitialized_same_test.f90:52:26: warning: "y" may be used uninitialized [-Wmaybe-uninitialized]
! (Then:)
! warn_maybe_uninitialized_same_test.f90:68:25: warning: "b" may be used uninitialized [-Wmaybe-uninitialized]
! warn_maybe_uninitialized_same_test.f90:75:25: warning: "c" may be used uninitialized [-Wmaybe-uninitialized]
! warn_maybe_uninitialized_same_test.f90:85:25: warning: "d" may be used uninitialized [-Wmaybe-uninitialized]
