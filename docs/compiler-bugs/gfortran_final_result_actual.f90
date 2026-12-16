! The ALLOCATABLE CLASS result of make(), passed to a procedure, must be
! finalized after the statement (F2018 7.5.6.3). gfortran 17 does not
! finalize it; ifx does.
module m
  implicit none
  type :: t
    integer :: n = 0
  contains
    final :: t_final
  end type
contains
  subroutine t_final(x)
    type(t), intent(inout) :: x
    print *, 'final', x%n
  end subroutine
  function make(n) result(s)
    integer, intent(in) :: n
    class(t), allocatable :: s
    allocate (s, source=t(n))
  end function
  subroutine show(s)
    class(t), intent(in) :: s
    print *, 'show', s%n
  end subroutine
end module

program final_result_actual
  use m
  implicit none
  call show(make(3))
  print *, 'end'
end program
