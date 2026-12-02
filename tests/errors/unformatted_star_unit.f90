program p
    implicit none
    write (*) 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unformatted_star_unit.f90:3:5: error: an unformatted WRITE needs a unit number, not *
