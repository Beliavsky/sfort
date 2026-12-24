! gfortran 17 and 16.2: an array pointer initialized with an array target
! (F2008 pointer initialization, "real, pointer :: pt(:) => table") is wrong
! when the pointer is used: gfortran 17.0.0 20261220 prints an empty line, as
! if pt had size zero; 20261129 and 16.2 crash (SIGSEGV). A scalar pointer
! initialized with a scalar target works. Expected: 1.0 2.0 3.0 4.0
program gfortran_pointer_init_array
implicit none
real, target :: table(4) = [1., 2., 3., 4.]
real, pointer :: pt(:) => table
print *, pt
end program gfortran_pointer_init_array
