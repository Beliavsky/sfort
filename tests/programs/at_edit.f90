! The AT edit descriptor (F2023): a CHARACTER value without its trailing
! blanks. gfortran 17 does not have it; ifx and rfortran give the output in
! at_edit.out.
! BACKEND-SKIP: AT edit descriptor (gfortran lacks it)
program at_edit
implicit none
character(10) :: s = 'abc', names(3) = [character(10) :: 'x', 'longer', '']
character(len=:), allocatable :: d
integer :: i
print '("[",at,"]")', s
print '("[",a,"]")', s
print '(3(at,:,","))', names
write(*, '(at,i3)') 'value  ', 42
d = 'deferred   '
print '(2at)', d, '|'
do i = 1, 3
   write(*, '(a,at,a)', advance='no') '<', names(i), '>'
end do
print *
end program at_edit
