module m
    implicit none
contains
    impure elemental subroutine say(x)
        real, intent(in) :: x
        print *, x
    end subroutine say
    pure subroutine q(x)
        real, intent(in) :: x
        call say(x)
    end subroutine q
end module m
program p
    use m
    implicit none
    call q(1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: impure_elemental_from_pure.f90:10:9: error: "say" is not pure, so pure subroutine "q" cannot call it
