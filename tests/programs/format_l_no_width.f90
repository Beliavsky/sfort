! The L edit descriptor without a width, as gfortran takes it: L1.
program format_l_no_width
character(len=*), parameter :: f = "(a,*(1x,l))"
write (*, f) 'x', .true., .false.
write (*, "(l,'|',l)") .true., .false.
end program format_l_no_width
