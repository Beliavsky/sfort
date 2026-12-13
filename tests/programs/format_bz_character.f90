! B, O and Z editing of a CHARACTER output item, an extension of gfortran
! (M_strings' percent_encode writes '%' with Z2.2): the code of the first
! character. With -std= it is an error (tests/errors/std_z_character.f90).
program format_bz_character
  implicit none
  character(len=1) :: c
  character(len=3) :: s
  character(len=12) :: enc
  c = '['
  s = 'ABC'
  write (*, '(z2.2)') c
  write (*, '("[",z0,"]")') c
  write (*, '("[",z6,"]")') s
  write (*, '("[",z8.8,"]")') s
  write (*, '("[",o0,"]")') c
  write (*, '("[",b0,"]")') c
  write (*, '("[",z3,"]")') achar(233)
  write (enc, '(a1,z2.2,a1,z2.2)') '%', ' ', '%', ']'
  print *, enc
end program format_bz_character
