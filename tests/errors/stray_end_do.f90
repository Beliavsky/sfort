program stray_end_do
  implicit none
  print *, 1
  end do
end program stray_end_do
! EXPECT-EXIT: 1
! EXPECT-STDERR: stray_end_do.f90:4:3: error: END DO without a matching DO
