program p
    implicit none
    include nowhere
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: include_bad_form.f90:3:5: error: an INCLUDE line has the form INCLUDE 'file', alone on its line
