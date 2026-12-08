program p
end critical
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: coarray_end_critical.f90:2:1: error: END CRITICAL without a matching CRITICAL
