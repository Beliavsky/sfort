! Hollerith edit descriptors (nHtext) in format strings, as old programs
! (Numerical Recipes' "(1h ,(6f12.6))") write carriage control: the next n
! characters, blanks too, written as a string.
program ho
  real :: a(3) = [1., 2., 3.]
  write (*, '(1h ,(3f6.2))') a
  write (*, '(5HHello,1x,3Ha,b)')
  write (*, "(2x,4hx = ,i3)") 42
end program
