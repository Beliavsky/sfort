program p
print *, f(-1)
contains
function f(k) result(r)
integer, intent(in) :: k
integer, allocatable :: r
if (k > 0) r = k
end function
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: alloc_scalar_result_unset.f90:4:1: error: function "f" returns without allocating its result "r"
