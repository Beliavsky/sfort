program p
call s([1,2])
contains
subroutine s(x)
integer, intent(in) :: x(:)
integer :: i
do concurrent (i = 1:2) local(x)
end do
end subroutine
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_local_intent_in.f90:7:31: error: the INTENT(IN) argument "x" cannot be LOCAL or LOCAL_INIT
