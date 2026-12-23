! -Wunnamed-optional: an argument given by position to an OPTIONAL dummy of
! a procedure with an explicit interface (a module procedure, the specific
! of a generic, an internal function). Not reported: arguments with their
! keywords, required ones before the optional, intrinsics, and external
! procedures without an interface.
module wuo_m
  implicit none
  interface scale
    module procedure scale_r
  end interface scale
contains
  subroutine show(a, b, c)
    integer, intent(in) :: a
    integer, intent(in), optional :: b
    integer, intent(in) :: c
    optional :: c
    print *, a, present(b), present(c)
  end subroutine show
  real function scale_r(x, by)
    real, intent(in) :: x
    real, intent(in), optional :: by
    scale_r = x
    if (present(by)) scale_r = x*by
  end function scale_r
end module wuo_m

program warn_unnamed_optional
  use wuo_m
  implicit none
  call show(1)
  call show(1, b=2)
  call show(1, 2, 3)
  print *, scale(2.0), scale(2.0, 3.0), sum([1, 2], 1), twice(4, 1)
contains
  integer function twice(n, extra)
    integer, intent(in) :: n
    integer, intent(in), optional :: extra
    twice = 2*n
    if (present(extra)) twice = twice + extra
  end function twice
end program warn_unnamed_optional
! SFORT-OPTIONS: -Wunnamed-optional
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_unnamed_optional.f90:32:16: warning: argument of OPTIONAL dummy "b" of "show" given by position: name it, as b= [-Wunnamed-optional]
! EXPECT-STDERR: warn_unnamed_optional.f90:33:35: warning: argument of OPTIONAL dummy "by" of "scale_r" given by position: name it, as by= [-Wunnamed-optional]
! EXPECT-STDERR: warn_unnamed_optional.f90:33:76: warning: argument of OPTIONAL dummy "extra" of "twice" given by position: name it, as extra= [-Wunnamed-optional]
