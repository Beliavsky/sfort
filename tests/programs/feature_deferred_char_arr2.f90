program p
character(:), allocatable :: s(:)
s = [character(4) :: 'ab', 'cdef']
print *, s, len(s), size(s)
end program p
