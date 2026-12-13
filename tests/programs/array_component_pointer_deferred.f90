! Array components of a type with a deferred-length CHARACTER component and a
! POINTER to its own type: linked lists in the buckets of a table.
module m
  implicit none
  type node
    character(len=:), allocatable :: name
    integer :: v = 0
    type(node), pointer :: next => null()
  end type
  type tbl
    type(node) :: fixed(3)
    type(node), allocatable :: buckets(:)
  end type
contains
  subroutine push(n, name, v)
    type(node), intent(inout) :: n
    character(*), intent(in) :: name
    integer, intent(in) :: v
    type(node), pointer :: p
    if (.not. allocated(n%name)) then
      n%name = name
      n%v = v
      return
    end if
    allocate(p)
    p%name = name
    p%v = v
    p%next => n%next
    n%next => p
  end subroutine
  subroutine show(n)
    type(node), intent(in), target :: n
    type(node), pointer :: p
    if (.not. allocated(n%name)) then
      print *, '(empty)'
      return
    end if
    write(*, '(a,":",i0)', advance='no') n%name, n%v
    p => n%next
    do while (associated(p))
      write(*, '(1x,a,":",i0)', advance='no') p%name, p%v
      p => p%next
    end do
    print *
  end subroutine
end module
program p
  use m
  implicit none
  type(tbl) :: t
  integer :: i
  allocate(t%buckets(4))
  call push(t%buckets(2), 'a', 1)
  call push(t%buckets(2), 'b', 2)
  call push(t%buckets(4), 'c', 3)
  call push(t%fixed(1), 'f', 9)
  t%fixed(3)%name = 'g'
  do i = 1, 4
    call show(t%buckets(i))
  end do
  do i = 1, 3
    call show(t%fixed(i))
  end do
  print *, size(t%buckets), t%buckets%v
end program
