! SFORT-OPTIONS: -std=f2018
! A period as a component selector is an extension: an error with -std.
program dot_component_std
    implicit none
    type :: point
        real :: x = 1
    end type point
    type(point) :: p
    print *, p.x
end program dot_component_std
! EXPECT-EXIT: 1
! EXPECT-STDERR: dot_component_std.f90:9:15: error: A period as a component selector (p.x for p%x) is not standard Fortran, not allowed with -std=f2018
