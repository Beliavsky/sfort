program p
    implicit none
    integer :: s
    s = 1
contains
    subroutine s()
    end subroutine s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: internal_name_is_variable.f90:6:5: error: internal procedure "s" has the name of an entity of its host, declared there or made accessible by USE
