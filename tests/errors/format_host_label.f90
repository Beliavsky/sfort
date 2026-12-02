! Labels are local to a procedure: an internal procedure cannot use its
! host's FORMAT statements.
program p
    implicit none
10  format (i5)
    call s()
contains
    subroutine s()
        print 10, 1
    end subroutine s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: format_host_label.f90:9:15: error: no FORMAT statement has the label 10
