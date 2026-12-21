! CHARACTER entities of different lengths in one declaration with an
! assumed length: name*(*) beside name*n (SLATEC's DMOUT has
! CHARACTER IFMT*(*),ICOL*3), CHARACTER*(*) with an entity of a length of
! its own, and an entity of length 1 after name*(*).
subroutine show ( ifmt, p, q, r )
  implicit none
  character ifmt*(*), icol*3
  character*(*) p, q*2
  character r*(*), one
  icol = 'COLUMN'
  one = 'xyz'
  print *, len ( ifmt ), len ( icol ), len ( p ), len ( q ), len ( r ), len ( one )
  print *, ifmt, '|', icol, '|', p, '|', q, '|', r, '|', one
  call more ( 'pq', 'rstu' )
end

subroutine more ( a, b )
  implicit none
  character a*2, b*(*)
  print *, len ( a ), len ( b ), a, '|', b
end

program char_entity_lengths_star
  implicit none
  call show ( '(1x,i5)', 'hello', 'xx', 'longer text' )
end
