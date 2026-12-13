! Procedure pointer components of structure dummies, pointed to a procedure
! or to null(); a procedure pointer component (of a scalar and of an element
! of an array of structures) passed as a procedure argument.
module m
  implicit none
  abstract interface
    subroutine iface(n)
      integer, intent(in) :: n
    end subroutine
  end interface
  type t
    procedure(iface), pointer, nopass :: f => null()
  end type
contains
  subroutine hello(n)
    integer, intent(in) :: n
    print *, 'hello', n
  end subroutine
  subroutine bye(n)
    integer, intent(in) :: n
    print *, 'bye', n
  end subroutine
  subroutine set(x)
    type(t), intent(inout) :: x
    x%f => hello
  end subroutine
  subroutine clear(x)
    type(t), intent(inout) :: x
    x%f => null()
  end subroutine
  subroutine run(proc, n)
    procedure(iface) :: proc
    integer, intent(in) :: n
    call proc(n)
  end subroutine
end module
program p
  use m
  implicit none
  type(t) :: a
  type(t), allocatable :: arr(:)
  print *, associated(a%f)
  call set(a)
  call a%f(3)
  call run(a%f, 4)
  print *, associated(a%f)
  call clear(a)
  print *, associated(a%f)
  allocate(arr(2))
  arr(1)%f => hello
  arr(2)%f => bye
  call run(arr(2)%f, 5)
  call run(arr(1)%f, 6)
end program
