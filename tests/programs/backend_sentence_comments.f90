! SFORT-OPTIONS: --sentence-case-comments
! --sentence-case-comments: comments in capitals only written in sentence
! case, a sentence going on across the lines of a paragraph; comments with
! lower-case letters, like these, kept as written.
program backend_sentence_comments
  implicit none
  integer :: n
  ! THE NUMBER OF TERMS. IT IS ASSUMED
  ! THAT N IS POSITIVE.
  n = 3 ! SET N
  ! Mixed Case Stays.
  print *, n
end program backend_sentence_comments
! EMIT-CONTAINS: ! The number of terms. It is assumed
! EMIT-CONTAINS: ! that n is positive.
! EMIT-CONTAINS: n = 3  ! Set n
! EMIT-CONTAINS: ! Mixed Case Stays.
