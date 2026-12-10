! COMMON blocks of scalars shared by the main program and external
! procedures: blank and named common, the COMMON statement before or after
! the declarations, several objects in a block.
program common_scalars
implicit none
integer :: nrhs, i
real :: xmax
double precision :: scale
common nrhs
common /limits/ scale, xmax
real, external :: z1
nrhs = 0
xmax = 2.0
scale = 10
do i = 1, 3
   call derivs()
end do
print *, nrhs
print *, z1(1.0), z1(3.0)
end program common_scalars

subroutine derivs()
implicit none
integer :: nrhs
common nrhs
nrhs = nrhs + 1
end subroutine derivs

real function z1(x)
implicit none
real, intent(in) :: x
common /limits/ scale, xmax
real :: xmax
double precision :: scale
z1 = real(scale) * (xmax - x)
xmax = xmax + 1
end function z1
