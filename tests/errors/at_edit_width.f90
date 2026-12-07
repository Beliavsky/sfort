program p
print '(at5)', 'abc'
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: at_edit_width.f90:2:11: error: invalid format: AT cannot have a width
