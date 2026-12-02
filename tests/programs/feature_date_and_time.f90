program p
character(8) :: d
integer :: v(8)
call date_and_time(date=d, values=v)
print *, len(d), v(1) > 2000
end program p
