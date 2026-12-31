! The AT edit descriptor (F2023): a CHARACTER value without its trailing
! blanks, for scalars, arrays (of any rank, and sections) and implied DOs,
! alone or with A in one format (format reversion included). gfortran 17
! does not have it, so sfort --compile writes A with each item trimmed;
! ifx and rfortran give the output in at_edit.out.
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
write (*, "(*(1x,at))") names
write (*, "(*(1x,a))") (trim(names(i)), i = 1, size(names))
print '(*(at,:,","))', reshape(names, [1, 3]), s
print '(*(at))', (names(i), '/', i = 1, 3)
print '(a,"|",at,"|"/(at,a))', s, s, 'x  ', 'y  ', 'z  ', 'w  '
end program at_edit
! EMIT-CONTAINS: (trim(names(sfort_k)), sfort_k = lbound(names, dim=1), ubound(names, dim=1))
! EMIT-LACKS: pack(names, .true.)
