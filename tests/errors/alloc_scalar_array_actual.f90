program p
integer, allocatable :: k(:)
call s(k)
contains
subroutine s(n)
integer, allocatable, intent(inout) :: n
n = 1
end subroutine
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_scalar_array_actual.f90:3:8: error: argument "n" of subroutine "s" is an ALLOCATABLE scalar, so it must be an ALLOCATABLE scalar variable
