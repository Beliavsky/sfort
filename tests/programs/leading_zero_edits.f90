! The LZ, LZS and LZP edit descriptors (F2023): the optional zero before the
! decimal symbol of F, E, D and G output left out (LZS) or written (LZP,
! asterisks when the field has no room for it); LZ is gfortran's default.
! gfortran 17 does not have them; the expected output is in
! leading_zero_edits.out.
! BACKEND-SKIP: LZ edit descriptors (gfortran lacks them)
program leading_zero_edits
implicit none
real :: x = 0.25, y = -0.5, z = 3.75
double precision :: d = 0.125d0
print '(f6.2,1x,lz,f6.2,1x,lzs,f6.2,1x,lzp,f6.2)', x, x, x, x
print '(lzs,f6.2,1x,f6.2,1x,f6.2)', y, z, 0.0
print '(lzs,e10.3,1x,d12.4,1x,es10.3,1x,g10.3)', x, d, x, x
print '(lzp,f3.2,1x,f4.2,1x,lzs,f0.3,1x,lzp,f0.3)', x, x, x, x
print '(lzs,f5.0,1x,dc,f6.2)', 0.4, x
print '(lzs,f6.2,lz,f6.2)', x, x
end program leading_zero_edits
