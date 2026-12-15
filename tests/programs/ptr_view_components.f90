! Pointers to structures that are not objects of a heap (views): to a
! component of a TARGET dummy, returned through a recursive POINTER dummy
! (fhash's sll_find_in), to an element of an array and to a variable;
! reading and changing through them, and passing them to a CLASS dummy.
module vm1
  implicit none
  type :: data_t
    integer :: n = 0
    real :: x = 1.5
    class(*), allocatable :: val
  end type
  type :: node_t
    integer :: key = 0
    type(data_t) :: value
    type(node_t), pointer :: next => null()
  end type
contains
  recursive subroutine find(node, key, data)
    type(node_t), intent(in), target :: node
    integer, intent(in) :: key
    type(data_t), pointer, intent(out) :: data
    data => null()
    if (node%key == key) then
      data => node%value
    else if (associated(node%next)) then
      call find(node%next, key, data)
    end if
  end subroutine
  subroutine show(d)
    class(data_t), intent(in) :: d
    write (*, '(i0,1x,f4.1)', advance='no') d%n, d%x
    if (allocated(d%val)) then
      select type (v => d%val)
      type is (integer)
        write (*, '(1x,i0)', advance='no') v
      type is (character(*))
        write (*, '(1x,a)', advance='no') v
      end select
    end if
    print *
  end subroutine
end module
program p
  use vm1
  implicit none
  type(node_t), target :: head
  type(node_t), pointer :: q
  type(data_t), pointer :: d
  type(data_t), target :: arr(3), one
  integer :: k
  head%key = 1
  head%value%n = 10
  allocate (head%next)
  head%next%key = 2
  head%next%value%n = 20
  head%next%value%val = 'two'
  allocate (q)
  q%key = 3
  q%value%n = 30
  q%value%val = 33
  head%next%next => q
  do k = 1, 4
    call find(head, k, d)
    if (associated(d)) then
      call show(d)
      d%n = d%n + 1
      d%x = d%x * 2
    else
      print *, 'none'
    end if
  end do
  call show(head%value)
  call show(head%next%value)
  call show(q%value)
  d => arr(2)
  d%n = 5
  d%val = 7
  call show(arr(2))
  d => one
  d%x = 9.0
  call show(one)
  call show(d)
end program
