module m
    implicit none
    type :: t
        integer :: k = 0
    end type t
    type(t), protected :: s
end module m
program p
    use m
    s%k = 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: modvar_protected_component.f90:10:7: error: "s%k" is PROTECTED, so only its module can change it
