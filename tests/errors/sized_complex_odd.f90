program p
complex*7 :: z
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: sized_complex_odd.f90:2:9: error: COMPLEX*7 is not a size of COMPLEX
