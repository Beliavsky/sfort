! Pointers in DATA statements (F2008 5.4.7): NULL() or a target, a component
! or an array (Fujitsu 0049, 0051). gfortran 17 associates an array pointer
! given a target in DATA with one element and crashes on an array component;
! data_pointer.out is the output of ifx 2025, in gfortran's list format.
program data_pointer
  implicit none
  type :: ty
    character :: c = 'q'
    integer :: v(3) = [4, 5, 6]
  end type
  integer, pointer :: p1, p2, pa(:)
  character, pointer :: pc
  integer, pointer :: pv(:)
  integer :: k, l
  integer, target, save :: t = 7, ta(4) = [1, 2, 3, 4]
  type(ty), target, save :: obj
  data k, p1, p2, l / 10, null(), t, 20 /
  data pa / ta /, pc / obj%c /, pv / obj%v /
  print *, k, l, associated(p1), associated(p2, t), p2
  print *, size(pa), pa, pc, pv
  pa = 0
  print *, ta
  call sub()
  call sub()
contains
  subroutine sub()
    real, target, save :: x = 1.5
    real, pointer :: q
    data q / x /
    q = q*2
    print *, x, associated(q, x)
  end subroutine sub
end program data_pointer
! BACKEND-SKIP: gfortran initializes an array pointer in DATA wrongly (see the first comment)
