program p
character(len=8) :: m
m = 'sideways'
write (*, '(f5.1)', round=m) 1.5
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: io_mode_runtime_value.f90:4:21: error: ROUND="sideways" in a READ or WRITE statement is not one of UP DOWN ZERO NEAREST COMPATIBLE PROCESSOR_DEFINED
