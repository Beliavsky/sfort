! Default values of scalar components of derived type: structure
! constructors of constants, keyword or positional, nested; omitted
! components keep their own defaults.
module m
  use iso_fortran_env, only: int8
  type code
    integer(int8) :: style = -1_int8, fg = -1_int8
    character(len=3) :: tag = 'abc'
  end type
  type pair
    type(code) :: a = code(1_int8), b = code(fg=7_int8, tag='x')
  end type
  type outer
    integer :: n = 5
    type(pair) :: p = pair(b=code(2_int8, 3_int8, 'yz'))
    type(code) :: plain
    type(code) :: reset = code()
  end type
end module
program p
  use m
  type(outer) :: o
  type(outer), allocatable :: v(:)
  print *, o%n, o%p%a%style, o%p%a%fg, o%p%a%tag, o%p%b%style, o%p%b%fg, o%p%b%tag
  print *, o%plain%style, o%plain%tag, o%reset%fg
  allocate(v(2))
  print *, v(2)%p%b%tag, v(1)%p%a%style
end program
