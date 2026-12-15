! ALLOCATE(x%c, MOLD=y) for a scalar CLASS ALLOCATABLE component of an object
! reached through a pointer (PolyCon's stack): of the mold's dynamic type,
! default-initialized.
module m
  implicit none
  type, abstract :: base
  end type
  type, extends(base) :: a_t
    integer :: v = 1
  end type
  type, extends(base) :: b_t
    real :: r = 2.5
  end type
  type :: node
    class(base), allocatable :: contents
    type(node), pointer :: next => null()
  end type
  type :: holder
    class(base), allocatable :: cont
  end type
contains
  subroutine show(x)
    class(base), intent(in) :: x
    select type (x)
    type is (a_t)
      print *, 'a_t', x%v
    type is (b_t)
      print *, 'b_t', x%r
    end select
  end subroutine
end module
program alloc_mold_class_component
  use m
  implicit none
  type(holder) :: h
  type(node), pointer :: p
  allocate(h%cont, source=b_t(7.5))
  allocate(p)
  allocate(p%contents, mold=h%cont)
  call show(p%contents)
  deallocate(h%cont)
  allocate(a_t :: h%cont)
  allocate(p%next)
  allocate(p%next%contents, mold=h%cont)
  call show(p%next%contents)
end program
