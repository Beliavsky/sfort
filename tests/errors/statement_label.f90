program statement_label
  implicit none
10 continue
end program statement_label
! EXPECT-EXIT: 1
! EXPECT-STDERR: statement_label.f90:3:1: error: statement labels are not supported yet
