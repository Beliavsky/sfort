program p
    implicit none
    include 'include_files/nowhere.inc'
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: include_missing.f90:3:5: error: cannot find the INCLUDE file "include_files/nowhere.inc"
