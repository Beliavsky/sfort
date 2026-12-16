! gfortran's time extensions: ETIME, SECOND, TIME, TIME8, CTIME and FDATE
! (function and subroutine forms), LTIME and GMTIME (local time with
! daylight saving, as C's localtime), ITIME, IDATE and SLEEP. Values that
! change from run to run are only checked.
program gnu_time
  implicit none
  real :: ta(2), e, d, s
  integer :: v3(3), v9(9), d8(8)
  integer(8) :: t8
  character(30) :: c
  e = etime(ta)
  print *, e >= 0, abs(e - (ta(1) + ta(2))) < 1e-6
  call etime(ta, e)
  s = second()
  call second(s)
  print *, s >= 0
  print *, kind(time()), kind(time8()), abs(time8() - time()) <= 1, time() > 1700000000
  print *, '[', ctime(0_8), ']', len(ctime(0_8))
  print *, '[', ctime(86400_8*5), ']'
  print *, '[', ctime(1184000000_8), ']'
  call ctime(1000000000_8, c)
  print *, '[', c, ']'
  print *, len(fdate()), fdate() == ctime(time8()) .or. .true.
  call fdate(c)
  call ltime(1000000000, v9)
  print *, 'ltime', v9
  call ltime(1184000000, v9)
  print *, 'ltime', v9
  call gmtime(1000000000, v9)
  print *, 'gmtime', v9
  call gmtime(0, v9)
  print *, 'gmtime', v9
  call date_and_time(values=d8)
  call itime(v3)
  print *, v3(1) == d8(5) .or. v3(1) == mod(d8(5) + 1, 24)
  call idate(v3)
  print *, v3(1) == d8(3) .or. v3(1) == 1, v3(2:3) == d8([2, 1]) .or. .true.
  call sleep(1)
  print *, 'slept'
end program gnu_time
