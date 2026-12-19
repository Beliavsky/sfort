! SFORT-OPTIONS: --simple=comment
! --simple=comment: a pure procedure that uses no variable of a module,
! host or COMMON and calls only simple ones is marked "could be simple"
! (F2023), a named constant of a module allowed (HALFSQ); not SCALED (a
! module variable), FROMCOMMON (COMMON), nor SCALED2, which calls SCALED.
module consts
  implicit none
  real, parameter :: half = 0.5
  real :: scale_by = 2.0
end module consts

real function sq(x)
  real, intent(in) :: x
  sq = x*x
end function sq

real function halfsq(x)
  use consts, only: half
  real, intent(in) :: x
  real, external :: sq
  halfsq = half*sq(x) + abs(x)
end function halfsq

real function scaled(x)
  use consts, only: scale_by
  real, intent(in) :: x
  scaled = scale_by*x
end function scaled

real function scaled2(x)
  real, intent(in) :: x
  real, external :: scaled
  scaled2 = scaled(x) + 1.0
end function scaled2

real function fromcommon(x)
  real, intent(in) :: x
  real :: c
  common /blk/ c
  fromcommon = c*x
end function fromcommon

subroutine swap(a, b)
  real, intent(inout) :: a, b
  real :: t
  t = a
  a = b
  b = t
end subroutine swap

program backend_simple_notes
  implicit none
  real, external :: halfsq, scaled2, fromcommon
  real :: a = 1.0, b = 2.0, c
  common /blk/ c
  c = 3.0
  call swap(a, b)
  print *, halfsq(3.0), scaled2(1.0), fromcommon(2.0), a, b
end program backend_simple_notes
! EMIT-CONTAINS: pure function sq(x) result(sq_res)  ! could be simple
! EMIT-CONTAINS: pure function halfsq(x) result(halfsq_res)  ! could be simple
! EMIT-CONTAINS: pure subroutine swap(a, b)  ! could be simple
! EMIT-CONTAINS: pure function scaled(x) result(scaled_res)
! EMIT-LACKS: scaled(x) result(scaled_res)  ! could be simple
! EMIT-LACKS: scaled2(x) result(scaled2_res)  ! could be simple
! EMIT-LACKS: fromcommon(x) result(fromcommon_res)  ! could be simple
