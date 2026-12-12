! An INTRINSIC statement makes the name the intrinsic procedure's in its
! scoping unit, hiding an entity of that name of the host (as M_match's
! procedures say "intrinsic char" in a module with a constant CHAR).
module intrinsic_stmt_hides_host_m
  implicit none
  integer, parameter :: char = 3, len = 7
contains
  function f(i) result(s)
    integer, intent(in) :: i
    character :: s
    intrinsic char
    s = char(i)
  end function
  ! (INTRINSIC before the dummy's declaration, as M_strings's sep has it.)
  integer function k(line)
    intrinsic index, len
    character(len=*), intent(in) :: line
    k = len(line) + index(line, 'b')
  end function
  integer function g()
    g = char + len
  end function
  integer function h(s)
    character(*), intent(in) :: s
    intrinsic len
    h = len(s)
    block
      intrinsic char
      if (char(65) /= 'A') h = -1
    end block
  end function
end module

program intrinsic_stmt_hides_host
  use intrinsic_stmt_hides_host_m
  implicit none
  intrinsic abs, sqrt
  print *, f(66), g(), h('abcd'), k('abc'), abs(-2), sqrt(16.0)
end program
