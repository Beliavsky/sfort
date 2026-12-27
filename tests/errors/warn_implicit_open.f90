! -Wimplicit-open: READ or WRITE on a constant unit that no OPEN statement
! opens, which is connected to a file the compiler names (fort.N): usually
! a mistyped unit or a missing OPEN. Reported once per unit. Not units 0,
! 5 and 6 (preconnected), units an OPEN names (through a named constant
! too), * or internal files.
! SFORT-OPTIONS: -Wimplicit-open
program warn_implicit_open
    implicit none
    integer, parameter :: log_unit = 11
    character(20) :: buf
    integer :: i
    open (10, status='scratch')
    open (unit=log_unit, status='scratch')
    write (10, *) 1
    write (log_unit, *) 2
    write (12, *) 3
    write (12, *) 4
    write (6, *) 'out'
    write (*, *) 'star'
    write (buf, '(i5)') 5
    rewind (12)
    read (12, *) i
    write (13, *) i
    close (12, status='delete')
    close (13, status='delete')
end program warn_implicit_open
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_implicit_open.f90:16:5: warning: unit 12 is used but no OPEN statement opens it: it is connected to a file the compiler names (fort.12 with gfortran) [-Wimplicit-open]
! (Then:)
! warn_implicit_open.f90:23:5: warning: unit 13 is used but no OPEN statement opens it: it is connected to a file the compiler names (fort.13 with gfortran) [-Wimplicit-open]
