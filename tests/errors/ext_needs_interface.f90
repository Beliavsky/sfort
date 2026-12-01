subroutine s(v)
    real, intent(in) :: v(:)
    print *, v
end subroutine s
program p
    implicit none
    call s([1.0, 2.0])
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ext_needs_interface.f90:7:5: error: calling subroutine "s" needs an interface block, since it has an assumed-shape array argument
