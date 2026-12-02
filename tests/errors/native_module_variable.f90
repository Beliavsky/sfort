! EXPECT-EXIT: 1
! EXPECT-STDERR: native_module_variable.f90:5:1: error: native module "counter" cannot have variables, such as "calls" (its library would keep its own copy)
! A native module's variables would live in its library, apart from sfort's.
!$sfort native
module counter
    implicit none
    integer :: calls = 0
contains
    subroutine bump()
        calls = calls + 1
    end subroutine bump
end module counter

program main
    use counter
    call bump()
end program main
