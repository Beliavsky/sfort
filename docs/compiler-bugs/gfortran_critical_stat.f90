! gfortran 17 (-fcoarray=single): CRITICAL (STAT=st) leaves st undefined;
! with no error, the standard makes it 0. Expected: 0. gfortran prints
! whatever st held (here -1, its initial value).
program gfortran_critical_stat
implicit none
integer :: st = -1, x = 0
critical (stat=st)
   x = x + 1
end critical
print *, st
end program gfortran_critical_stat
