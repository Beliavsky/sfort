program p
use, intrinsic :: iso_fortran_env
print *, len(compiler_version()) > 0
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_iso_env_proc.f90:3:14: error: the intrinsic function "compiler_version" is not supported yet
