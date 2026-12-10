program p
    print *, 'a'
    pause
end program p
! SFORT-OPTIONS: -std=f95
! EXPECT-EXIT: 1
! EXPECT-STDERR: pause_f95.f90:3:5: error: PAUSE was deleted in Fortran 95, not allowed with -std=f95
