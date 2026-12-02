program p
#ifdef FOO
print *, 'foo'
#else
print *, 'bar'
#endif
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_cpp.f90:2:1: error: preprocessor lines, such as #ifdef, are not supported
