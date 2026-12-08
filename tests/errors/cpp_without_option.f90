program p
#ifdef FOO
print *, 'foo'
#else
print *, 'bar'
#endif
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_without_option.f90:2:1: error: preprocessor lines, such as #ifdef, are only for preprocessed files: give -cpp, or name the file .F90
