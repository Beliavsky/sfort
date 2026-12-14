! CHARACTER literals with a kind, 1_'a' and tfc_'\' with a named constant
! (as M_fixedform's bootstrap fpm.F90 writes them); an '&' in a literal
! followed by more text, a '!' too, is part of it: only an '&' that ends the
! line continues a literal (as in M_fixedform's fpm-man.f90).
program char_literal_kind
  implicit none
  integer, parameter :: tfc = selected_char_kind('DEFAULT')
  integer, parameter :: ascii = selected_char_kind('ASCII')
  character(kind=tfc, len=1) :: backslash = tfc_'\'
  character(len=50) :: lines(3)
  character(len=*), parameter :: both = 1_'ab'//tfc_"cd"
  lines = [character(len=50) :: &
    '  nen = char(int( z''5e74'' ),ucs4), & ! year', &
    '  x = 1 ! & y', &
    'continued &
    &here']
  print '(a)', lines
  print '(a)', backslash, both, ascii_'e'
  print *, len(both), kind(tfc_'x'), 'f'//1_'g'
end program char_literal_kind
