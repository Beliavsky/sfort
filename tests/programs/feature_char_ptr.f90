program p
character(5), target :: s = 'hello'
character(5), pointer :: q
q => s
print *, q
end program p
