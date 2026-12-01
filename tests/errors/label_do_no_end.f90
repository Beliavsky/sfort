program p
    implicit none
    integer :: i
    do 10 i = 1, 3
        print *, i
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: label_do_no_end.f90:4:5: error: no statement has the label 10 that ends this DO loop
