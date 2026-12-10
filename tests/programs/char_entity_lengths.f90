! CHARACTER entities of different lengths in one declaration, name*n, in
! a main program, a procedure, a BLOCK and a derived type.
module char_entity_lengths_m
  implicit none
  type t
    character a*2, b*5
  end type
contains
  subroutine s(z)
    character z*3, w*6
    w = 'abcdefghij'
    print *, len(z), len(w), w
  end subroutine
end module

program char_entity_lengths
  use char_entity_lengths_m
  implicit none
  integer, parameter :: ni = 2, nmon = 3
  character fate(ni)*15, mon(nmon)*5, text*64
  character*4 a, b*2, c
  character d*3, e
  type(t) :: x
  fate(1) = 'abcdefghijklmnopqrst'
  mon(2) = 'january'
  text = 'hello'
  a = 'abcdefg'
  b = 'abcdefg'
  c = 'xyzxyzxyz'
  d = 'pqrst'
  e = 'uvw'
  print *, len(fate), len(mon), len(text), len(a), len(b), len(c), len(d), len(e)
  print *, fate(1), '|', mon(2), '|', a, '|', b, '|', c, '|', d, '|', e
  x%a = 'xyz'
  x%b = 'abcdefg'
  print *, len(x%a), len(x%b), x%a, x%b
  call s('qqq')
  block
    character g*2, h*7
    print *, len(g), len(h)
  end block
end program
