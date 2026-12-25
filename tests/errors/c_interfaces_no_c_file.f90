! SFORT-OPTIONS: --c-interfaces
! --c-interfaces without a C file.
program c_interfaces_no_c_file
end program c_interfaces_no_c_file
! EXPECT-EXIT: 1
! EXPECT-STDERR: sfort: --c-interfaces needs a C source or header file (file.c, file.h)
