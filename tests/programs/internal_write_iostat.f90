! IOSTAT= of an internal WRITE that succeeds is 0 (M_strings' value_to_string
! reads it afterwards).
program internal_write_iostat
  implicit none
  character(len=40) :: chars
  character(len=:), allocatable :: fmt_local
  character(len=1024) :: iomsg
  integer :: ios
  fmt_local = '(i0)'
  write (chars, fmt_local, iostat=ios, iomsg=iomsg) 42
  print *, trim(chars), ios
  write (chars, *, iostat=ios, iomsg=iomsg) 3.5
  print *, trim(chars), ios
  call sub(7)
contains
  subroutine sub(g)
    class(*), intent(in) :: g
    character(len=1024) :: msg
    select type (g)
    type is (integer)
      write (chars, '(i0)', iostat=ios, iomsg=msg) g
    end select
    print *, trim(chars), ios
  end subroutine
end program
