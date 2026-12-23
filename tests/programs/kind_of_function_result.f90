! KIND of a function's result in its own declarations, where an external
! function of the same name and another kind exists (Fujitsu 0063): the
! result, not the external function.
module kind_of_function_result_m
  implicit none
  integer, parameter :: c = 4
contains
  integer(8) function outer()
    integer, parameter :: c = 8
    outer = kind(f3())
  contains
    integer(c) function f3()
      character(kind=kind(f3)/8) :: z = 'a'
      f3 = len(z)
    end function f3
  end function outer
end module kind_of_function_result_m

program kind_of_function_result
  use kind_of_function_result_m, only: outer
  implicit none
  print *, outer()
end program kind_of_function_result

integer function f3()
  implicit none
  f3 = 3
end function f3
