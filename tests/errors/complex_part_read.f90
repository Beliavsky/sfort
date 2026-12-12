program p
implicit none
complex :: z
read (*, *) z%im
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: complex_part_read.f90:4:15: error: the complex part designator %im as an input item is not supported yet
