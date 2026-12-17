! READ into substrings: of a scalar, with bounds read earlier in the same
! list, of an array element, without an upper bound, and unformatted.
program rs
    implicit none
    character(len=12) :: buf, words(2)
    character(len=6) :: s
    integer :: n, u
    buf = 'abcdefghijkl'
    read (*, '(a)') buf(5:8)
    print *, '[', buf, ']'
    read (*, *) n, s(2:n)
    print *, n, '[', s(2:n), ']'
    read (*, '(a)') words(2)(3:)
    print *, '[', words(2)(3:), ']'
    open (newunit=u, status='scratch', form='unformatted')
    write (u) 'WXYZ'
    rewind (u)
    read (u) buf(9:)
    close (u)
    print *, '[', buf, ']'
end program rs
