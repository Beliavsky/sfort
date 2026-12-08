! Title: TYPEOF declarations
! Standard: Fortran 2023
! TYPEOF(x) declares entities of the type and kind (and length type
! parameters) of x, so a declaration follows when the type of x changes.
program typeof_demo
implicit none
integer, parameter :: wp = selected_real_kind(12)
real(wp) :: total = 0
typeof(total) :: values(3) = [1.5_wp, 2.25_wp, 4.0_wp]
character(len=5) :: tag = 'sum ='
typeof(tag) :: other
integer :: i
do i = 1, size(values)
   total = total + values(i)
end do
other = tag
print '(a, 1x, f0.3, 1x, i0)', other, total, kind(values)
end program typeof_demo
