subroutine s(a, b)
    real, intent(in) :: a, b
end subroutine s
program p
    implicit none
    interface
        subroutine s(a)
            real, intent(in) :: a
        end subroutine s
    end interface
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ext_interface_arg_count.f90:7:9: error: the interface of "s" has 1 arguments, but the subroutine has 2
