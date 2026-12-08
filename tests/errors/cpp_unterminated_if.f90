program p
#ifdef X
print *, 1
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_unterminated_if.f90:2:2: error: unterminated #ifdef
