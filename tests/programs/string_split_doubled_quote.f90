! A doubled quote split by a continuation, 'it'& &'s', is one quote in the
! literal, as gfortran reads it.
program string_split_doubled_quote
    implicit none
    character(len=*), parameter :: s = 'it'&
        &'s'
    print *, s, len(s)
    print *, 'don'&
             &'t'
end program string_split_doubled_quote
