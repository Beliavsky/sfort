program p
    implicit none
    integer :: n = 0
    print *, f(1)
contains
    pure integer function f(k)
        integer, intent(in) :: k
        n = k
        f = k
    end function f
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: internal_pure_changes_host.f90:8:9: error: pure function "f" cannot change "n", a variable of its host
