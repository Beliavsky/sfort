! A function whose type has a keyword selector, integer(kind=8) or
! character(len=5): in an interface body, as an external function after the
! main program, and in a module (as M_io's interfaces to C functions are).
module function_prefix_kind_keyword_m
  implicit none
contains
  character(len=5) function shout(s)
    character(*), intent(in) :: s
    shout = s//'!!!!!'
  end function shout
end module

program function_prefix_kind_keyword
  use function_prefix_kind_keyword_m
  implicit none
  interface
    integer(kind=8) function twice(i)
      integer, intent(in) :: i
    end function twice
    real(kind=kind(1.0d0)) function half(x)
      real(kind=8), intent(in) :: x
    end function half
  end interface
  print *, twice(21), half(3.0d0), shout('hi')
end program

integer(kind=8) function twice(i)
  integer, intent(in) :: i
  twice = 2*i
end function twice

real(kind=kind(1.0d0)) function half(x)
  real(kind=8), intent(in) :: x
  half = x/2
end function half
