! The element length of zero-size CHARACTER arrays: sections, constructors and
! deferred-length arrays assigned them. gfortran 17 gives 0 for len(s) after
! s = [character(len=5) ::] (the first line); ifx gives 5, as the standard
! requires (an allocatable takes the length of the value assigned). ifx 2025
! gives 0 for len(c) of the ASSOCIATE name, gfortran 6, its selector's length.
! BACKEND-SKIP: gfortran gives 0 for len(s) after s = [character(len=5) ::]; ifx, 0 for len of the ASSOCIATE name
program zero_size_char_length
implicit none
character(:), allocatable :: s(:), t(:)
character(len=4) :: w(3) = ['ab  ', 'cd  ', 'ef  ']
s = [character(len=5) ::]
print *, size(s), len(s)
t = w(3:2)
print *, size(t), len(t)
s = w(1:0)
print *, size(s), len(s)
print *, len(w(2:1)), len([character(len=7) ::])
associate (c => [character(len=6) ::])
   print *, size(c), len(c)
end associate
t = ['xyz']
print *, size(t), len(t)
end program zero_size_char_length
