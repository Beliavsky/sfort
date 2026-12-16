! The result of a reference to a function whose result is an ALLOCATABLE
! CLASS(t) scalar is finalized after the statement (F2018 7.5.6.3), whatever
! uses it. gfortran 17 does not finalize the result passed to a procedure,
! `call describe(make('rect', 3.0))`; ifx does, and the .out is its output.
! BACKEND-SKIP: gfortran does not finalize a function result passed to a procedure (ifx builds the translation right)
module shapes
  implicit none
  type, abstract :: shape
  end type
  type, extends(shape) :: rect
    real :: w = 1.0
  contains
    final :: rect_final
  end type
contains
  subroutine rect_final(x)
    type(rect), intent(inout) :: x
    print *, 'final rect', x%w
  end subroutine
  function make(x) result(s)
    real, intent(in) :: x
    class(shape), allocatable :: s
    allocate(s, source=rect(x))
  end function
  subroutine describe(s)
    class(shape), intent(in) :: s
    select type (s)
    type is (rect)
      print *, 'rect', s%w
    end select
  end subroutine
end module

program class_alloc_result_final
  use shapes
  implicit none
  class(shape), allocatable :: a
  call describe(make(3.0))
  print *, 'copy'
  allocate(a, source=make(4.0))
  call describe(a)
  print *, 'end'
end program
