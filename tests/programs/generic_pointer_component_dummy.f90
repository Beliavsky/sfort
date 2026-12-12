! A generic interface whose specific's dummy is a derived type whose first
! component is a POINTER to another derived type: the generic is resolved by
! the dummy's own type, not by the type the pointer component points to.
module generic_pointer_component_dummy_a
  implicit none
  private
  public :: node
  type node
    integer :: value
    type(node), pointer :: next => null()
  end type
end module

module generic_pointer_component_dummy_b
  use generic_pointer_component_dummy_a, only: node
  implicit none
  private
  public :: list_t, push, total
  type :: list_t
    type(node), pointer :: head => null()
    integer :: n = 0
  end type
  interface push
    module procedure push_list
  end interface
  interface total
    module procedure total_list
  end interface
contains
  subroutine push_list(list, num)
    type(list_t) :: list
    integer, intent(in) :: num
    type(node), pointer :: p
    allocate (p)
    p%value = num
    p%next => list%head
    list%head => p
    list%n = list%n + 1
  end subroutine
  integer function total_list(list) result(s)
    type(list_t), intent(in) :: list
    type(node), pointer :: p
    s = 0
    p => list%head
    do while (associated(p))
      s = s + p%value
      p => p%next
    end do
  end function
end module

program generic_pointer_component_dummy
  use generic_pointer_component_dummy_a
  use generic_pointer_component_dummy_b
  implicit none
  type(list_t) :: l
  call push(l, 4)
  call push(l, 6)
  call push(l, 5)
  print *, l%n, total(l), l%head%value
end program
