! Comments in the places --emit-fortran keeps them: whole-line ones, trailing
! ones (not a "!" in a string), between continuation lines, in ELSE blocks,
! after a line too long to take them.
program p
  implicit none
  integer :: i, j ! two
  character(20) :: s = 'hi! there' ! string has !
  real :: a(3) = [1.0, & ! first part
                  2.0, &
                  ! between continuation lines
                  3.0]
  i = 1; j = 2 ! semicolons
  if (i < j) then ! compare
     print *, s, "x!y" ! print it
  else
     ! in else
     print *, a
  end if ! after endif
  print *, 'a very long line that goes on and on and on and on and on and on and on and on and on and on', i ! long trailing comment here
end program
