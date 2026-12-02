! EXPECT-EXIT: 2
! EXPECT-STDERR: native_unsupported_argument.f90:8:5: error: native procedure "shout" cannot be called from sfort: argument "s" is CHARACTER (not supported yet)
! CHARACTER arguments cannot be passed to a native procedure yet.
!$sfort native
module text
    implicit none
contains
    subroutine shout(s)
        character(*), intent(in) :: s
        print *, s
    end subroutine shout
end module text

program main
    use text
    call shout('hi')
end program main
