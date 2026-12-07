! The LEADING_ZERO= specifier (F2023) of WRITE and OPEN: the optional zero
! before the decimal symbol of F, E, D and G output written ("PRINT") or
! left out ("SUPPRESS"); the LZ edit descriptors override it within a
! format. gfortran 17 does not have it; the expected output is in
! leading_zero_specifier.out.
! BACKEND-SKIP: LEADING_ZERO= (gfortran lacks it)
program leading_zero_specifier
implicit none
character(len=20) :: lz
character(len=40) :: line
integer :: u
real :: x = 0.25
write (*, '(f6.2,1x,e10.3)', leading_zero='suppress') x, x
write (*, '(f3.2,1x,f0.2)', leading_zero='print') x, x
write (*, '(f6.2,lzp,f6.2)', leading_zero='suppress') x, x
open (newunit=u, file='leading_zero_specifier.tmp', status='replace', leading_zero='suppress')
inquire (u, leading_zero=lz)
print '(a)', trim(lz)
write (u, '(f6.2)') x
write (u, '(f6.2)', leading_zero='processor_defined') x
rewind (u)
read (u, '(a)') line
print '(a)', trim(line)
read (u, '(a)') line
print '(a)', trim(line)
close (u, status='delete')
inquire (6, leading_zero=lz)
print '(a)', trim(lz)
end program leading_zero_specifier
