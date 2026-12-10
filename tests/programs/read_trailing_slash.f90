! A '/' at the end of an input format skips a record after the last item,
! as in Numerical Recipes' "(15x,12a5/)"; so does one inside a group.
program read_trailing_slash
  implicit none
  character(5) :: mon(3)
  character(15) :: fate
  integer :: n(3), k
  read (*, '(a)')
  read (*, '(15x,3a5/)') mon
  read (*, '(a15,3i5)') fate, n
  print *, mon
  print *, fate, n
  read (*, '(i3,2(/))') k
  read (*, '(i3)') k
  print *, k
end program
