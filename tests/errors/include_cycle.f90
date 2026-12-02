program p
    implicit none
    include 'include_files/loop_a.inc'
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: include_files/loop_b.inc:1:1: error: the INCLUDE file "include_files/loop_a.inc" includes itself
