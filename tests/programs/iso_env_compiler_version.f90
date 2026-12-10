! COMPILER_VERSION of ISO_FORTRAN_ENV (sfort's own: compared only for its length).
program iso_env_compiler_version
use, intrinsic :: iso_fortran_env
print *, len(compiler_version()) > 0
end program iso_env_compiler_version
