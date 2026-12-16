! A function result of a type with an array component whose elements have
! ALLOCATABLE components: a CLASS(*) component allocated in the function
! (Fortran-Linked-List's initialise_node), an ALLOCATABLE array component
! of an element, and a deferred-length CHARACTER component left
! unallocated in some elements, which the result keeps unallocated.
module result_leaves_m
  implicit none
  type :: array_item
    class(*), allocatable :: item
  end type
  type :: node
    type(array_item) :: array(3)
    integer :: size = 0
  end type
  type :: item
    real, allocatable :: v(:)
    character(:), allocatable :: s
  end type
  type :: bag
    type(item) :: a(3)
    integer :: n = 0
  end type
contains
  function initialise_node(x) result(new_node)
    class(*), intent(in) :: x
    type(node) :: new_node
    allocate (new_node%array(1)%item, source=x)
    new_node%size = 1
  end function
  function make(k) result(b)
    integer, intent(in) :: k
    type(bag) :: b
    allocate (b%a(2)%v(k))
    b%a(2)%v = 1.5
    b%a(3)%s = 'three'
    b%n = k
  end function
end module

program result_array_component_leaves
  use result_leaves_m
  implicit none
  type(node) :: n
  type(bag) :: x
  integer :: j
  n = initialise_node(42)
  select type (q => n%array(1)%item)
  type is (integer)
    print *, 'integer', q, n%size
  end select
  print *, allocated(n%array(1)%item), allocated(n%array(2)%item)
  n = initialise_node('text')
  select type (q => n%array(1)%item)
  type is (character(*))
    print *, 'character ', q
  end select
  x = make(4)
  print *, x%n, size(x%a(2)%v), x%a(2)%v
  do j = 1, 3
    print *, j, allocated(x%a(j)%v), allocated(x%a(j)%s)
  end do
  print *, x%a(3)%s
end program
