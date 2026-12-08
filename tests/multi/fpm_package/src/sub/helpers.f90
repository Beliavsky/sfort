module helpers
implicit none
contains
pure real function twice(x)
   real, intent(in) :: x
   twice = 2 * x
end function twice
end module helpers
