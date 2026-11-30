program unterminated_string
  implicit none
  print *, 'hello
end program unterminated_string
! EXPECT-EXIT: 1
! EXPECT-STDERR: unterminated_string.f90:3:12: error: unterminated character literal
