! SFORT-OPTIONS: --allow-undefined
! With --allow-undefined a CALL of a subroutine no file defines compiles, as
! a call of an external procedure the program using the code would supply;
! reaching it is a run-time error, after what comes before it has run.
program p
    implicit none
    integer :: n
    n = 3
    print *, 'before', n
    if (n > 5) call never_reached(n)
    call user_hook(n)
    print *, 'after', n
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: allow_undefined_reached.f90:11:5: error: the subroutine "user_hook" is defined in no source file
