! TARGET structure dummies with CLASS(*) and POINTER components given
! elements of arrays of structures, components, elements of ALLOCATABLE
! array components and objects reached through pointers.
module m3
  implicit none
  type :: node_t
    integer :: n = 0
    type(node_t), pointer :: next => null()
  end type
  type :: box_t
    integer :: id = 0
    class(*), allocatable :: value
    type(node_t), pointer :: head => null()
  end type
  type :: outer_t
    type(box_t) :: inner
    type(box_t), allocatable :: many(:)
  end type
  type :: link_t
    type(box_t) :: b
    type(link_t), pointer :: next => null()
  end type
contains
  subroutine fill(b, k)
    type(box_t), intent(inout), target :: b
    integer, intent(in) :: k
    if (allocated(b%value)) deallocate (b%value)
    allocate (b%value, source=k)
    allocate (b%head)
    b%head%n = 10*k
    b%id = k
  end subroutine
  subroutine show(b)
    type(box_t), intent(in), target :: b
    write (*, '(i0,1x)', advance='no') b%id
    if (allocated(b%value)) then
      select type (v => b%value)
      type is (integer)
        write (*, '(i0,1x)', advance='no') v
      end select
    end if
    if (associated(b%head)) write (*, '(i0)', advance='no') b%head%n
    print *
  end subroutine
end module
program p
  use m3
  implicit none
  type(box_t) :: arr(3)
  type(outer_t) :: o
  type(link_t), pointer :: l
  integer :: i
  call fill(arr(2), 2)
  do i = 1, 3
    call show(arr(i))
  end do
  call fill(o%inner, 5)
  call show(o%inner)
  allocate (o%many(2))
  call fill(o%many(2), 7)
  call show(o%many(1))
  call show(o%many(2))
  allocate (l)
  call fill(l%b, 9)
  call show(l%b)
  allocate (l%next)
  call fill(l%next%b, 11)
  call show(l%next%b)
end program
