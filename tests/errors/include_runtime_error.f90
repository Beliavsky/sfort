program p
    implicit none
    include 'include_files/bad_index.inc'
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: include_files/bad_index.inc:3:10: error: index 4 is outside the bounds 1:3 of array "v"
