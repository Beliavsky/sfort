! rfortran: a dummy argument declared CLASSOF(x) (F2023), with x of derived
! type, is polymorphic, but rfortran rejects SELECT TYPE on it ("SELECT TYPE
! selector `p` must be polymorphic"). Expected: point 1.00000000
module m
implicit none
type :: point
   real :: x = 1
end type point
type(point), save :: proto
contains
subroutine show(p)
   classof(proto), intent(in) :: p
   select type (p)
   type is (point)
      print *, 'point', p%x
   end select
end subroutine show
end module m
program rfortran_classof_select_type
use m
implicit none
type(point) :: q
call show(q)
end program rfortran_classof_select_type
