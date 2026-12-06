program p
use, intrinsic :: iso_c_binding
integer(c_int) :: i = 3
real(c_double) :: x = 2
print *, i, x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_iso_c_binding.f90:2:1: error: intrinsic module "iso_c_binding" is not supported; only ISO_FORTRAN_ENV and IEEE_ARITHMETIC are
