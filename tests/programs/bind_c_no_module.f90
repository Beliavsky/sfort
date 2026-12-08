! BIND(C) without ISO_C_BINDING (default kinds are interoperable here): the
! backend copies such units as written.
module bind_c_no_module_m
implicit none
type, bind(c) :: pair
   integer :: a, b
end type pair
contains
integer function total(p) bind(c)
   type(pair), intent(in) :: p
   total = p%a + p%b
end function total
end module bind_c_no_module_m
program bind_c_no_module
use bind_c_no_module_m
implicit none
print *, total(pair(2, 40))
end program bind_c_no_module
