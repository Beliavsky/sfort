! M_strings (commit 928e157), src/M_strings.F90, in paragraph: after
! allocate(character(len=max(length,iword_max)) :: paragraph(ilines)) the
! function assigns paragraph=' ', which reallocates the deferred-length
! result with length 1 (F2018 10.2.1.3: the length of expr differs). Then
! paragraph(ilines)(:ilength) is a substring outside the string. gfortran
! keeps the old length (see compiler-bugs.md); ifx and sfort give length 1.
program m_strings_paragraph_length
  implicit none
  character(len=:), allocatable :: p(:)
  allocate (character(len=10) :: p(2))
  p = ' '
  print *, len(p)
  p(1) = p(1)(:4)//'abc'
end program
