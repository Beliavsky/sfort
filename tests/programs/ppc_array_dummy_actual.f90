! A procedure pointer component of an element of an array of structures
! that is a dummy argument, passed as an actual procedure (TestLite).
module ppm
  implicit none
  abstract interface
    subroutine col_i(n)
      integer, intent(out) :: n
    end subroutine
  end interface
  type :: suite_t
    character(len=:), allocatable :: name
    procedure(col_i), pointer, nopass :: collect => null()
  end type
contains
  subroutine run_all(ts)
    type(suite_t), intent(in) :: ts(:)
    integer :: i
    do i = 1, size(ts)
      print *, ts(i)%name
      call run(ts(i)%collect)
    end do
  end subroutine
  subroutine c1(n)
    integer, intent(out) :: n
    n = 1
  end subroutine
  subroutine c2(n)
    integer, intent(out) :: n
    n = 2
  end subroutine
  function new_suite(name, collect) result(s)
    character(*), intent(in) :: name
    procedure(col_i) :: collect
    type(suite_t) :: s
    s%name = name
    s%collect => collect
  end function
  subroutine run(collect)
    procedure(col_i) :: collect
    integer :: n
    call collect(n)
    print *, n
  end subroutine
end module
program p
  use ppm
  type(suite_t), allocatable :: ts(:)
  integer :: i
  ts = [new_suite('a', c1), new_suite('bb', c2)]
  call run_all(ts)
end program
