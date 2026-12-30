! Kinds in what the Fortran backend declares (temporaries of conditional
! expressions inside expressions): a kind the source names for that type (wp
! for REAL, ik for INTEGER, though both are 8) is written with that name, a
! default kind as the type alone; that of DOUBLE PRECISION as dp of the module
! sfort_kinds; another as an ISO_FORTRAN_ENV constant (with a USE of it), or
! as a number where the program uses that name for something else.
module kinds_m
   implicit none
   integer, parameter :: wp = kind(1.0d0)
end module kinds_m

module plain_m
   implicit none
contains
   subroutine no_names()
      real(8) :: a = -0.5d0, a2
      integer(8) :: b = 3, b2
      a2 = 1 * (a < 0 ? -a : a)
      b2 = 1 * (b > 2 ? b : -b)
      print *, a2, b2
   end subroutine no_names
   subroutine name_taken()
      integer :: int64 = 3
      integer(8) :: c = 9, c2
      c2 = 1 * (int64 > 2 ? c : -c)
      print *, c2
   end subroutine name_taken
end module plain_m

program backend_kinds
   use kinds_m, only: wp
   use plain_m
   implicit none
   integer, parameter :: ik = selected_int_kind(15)
   real(wp) :: x = -2.5_wp, y
   integer(ik) :: n = -7_ik, m
   real :: s = 1.5, t
   y = 1 * (x > 0 ? x : -x)
   m = 1 * (n > 0 ? n : -n)
   t = 1 * (s > 0 ? s : -s)
   print *, y, m, t, kind(y), kind(m)
   call other()
   call no_names()
   call name_taken()
contains
   subroutine other()
      complex(kind(1.0d0)) :: z = (1.0d0, -2.0d0), w
      integer(selected_int_kind(15)) :: k = 5, k2
      w = 1 * (k > 2 ? z : conjg(z))
      k2 = 1 * (k > 4 ? k : -k)
      print *, w, k2
   end subroutine other
end program backend_kinds
! EMIT-CONTAINS: real(kind=wp) :: sfort_c
! EMIT-CONTAINS: integer(kind=ik) :: sfort_c
! EMIT-CONTAINS: complex(kind=wp) :: sfort_c
! EMIT-CONTAINS: real :: t, sfort_c
! EMIT-CONTAINS: real, parameter :: s = 1.5
! EMIT-CONTAINS: use sfort_kinds, only: dp
! EMIT-CONTAINS: use, intrinsic :: iso_fortran_env, only: int64
! EMIT-CONTAINS: a2, sfort_c
! EMIT-CONTAINS: integer(kind=8) :: sfort_c
! EMIT-LACKS: real(4)
! EMIT-LACKS: integer(kind=wp)
