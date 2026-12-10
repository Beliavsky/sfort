! EQUIVALENCE of a scalar with an element of an array of the same type.
program equivalence_element
integer :: a(2), b
equivalence (a(2), b)
a = 0
b = 7
print *, a
end program equivalence_element
