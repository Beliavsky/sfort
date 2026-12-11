module m
contains
subroutine sub(s)
    character(len=:), allocatable, intent(in out) :: s
    s = 'x'
end subroutine sub
end module m
program p
    use m
    character(len=5) :: c
    call sub(c)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_char_scalar_dummy_fixed.f90:11:14: error: argument "s" of "sub" is an ALLOCATABLE CHARACTER scalar of deferred length, so it must be such a variable
