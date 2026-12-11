! Elements and sections of a deferred-length CHARACTER array assigned: the
! value is padded or cut to the array's length, which only assigning the
! whole array (or ALLOCATE) changes.
program deferred_char_array_elements
implicit none
character(len=:), allocatable :: c(:)
c = ['abcdefg', 'hij    ', 'klm    ']
c(1) = 'q'
c(2) = 'a value longer than seven'
print *, len(c), '[', c(1), '][', c(2), ']'
c(2:3) = 'zz'
print *, '[', c, ']'
c(1:2) = ['123456789', '1        ']
print *, '[', c, ']'
c(3)(2:3) = 'XY'
print *, '[', c(3), ']'
c = ['ab', 'cd']
c(1) = 'xyz'
print *, len(c), '[', c, ']'
end program deferred_char_array_elements
