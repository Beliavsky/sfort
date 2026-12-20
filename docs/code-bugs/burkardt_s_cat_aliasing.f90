! John Burkardt's weekday.f90:1134: call s_cat ( s1, '/', s1 ), where s_cat
! ( s1, s2, s3 ) sets s3 = trim ( s1 ) // trim ( s2 ): the same variable for
! s1, which s_cat reads, and s3, which it defines (and in calendar_nyt,
! f90split, fixcon, grafpack, graph_theory, obj_io, stla_io; football_rank
! with s_before_ss_copy; toms672 passes zr1 for both results of qfact). If a
! dummy defines an entity, it may be referenced only through that dummy
! (F2018 15.5.2.13). Harmless with gfortran, which builds the result first.
program burkardt_s_cat_aliasing
  implicit none
  character ( len = 20 ) :: s = 'May'
  call s_cat ( s, '/', s )
  print *, s
end program burkardt_s_cat_aliasing
subroutine s_cat ( s1, s2, s3 )
  implicit none
  character ( len = * ) s1, s2, s3
  s3 = trim ( s1 ) // trim ( s2 )
end subroutine s_cat
