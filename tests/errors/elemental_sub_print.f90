module m
    implicit none
contains
    elemental subroutine say(x)
        real, intent(in) :: x
        print *, x
    end subroutine say
end module m
program p
    use m
    implicit none
    call say(1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: elemental_sub_print.f90:6:9: error: PRINT is not allowed in pure subroutine "say"
