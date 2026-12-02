program t9
    implicit none
    character(len=100) :: a, dir, cmd
    character(len=3) :: short
    integer :: i, n, ln, st
    n = command_argument_count()
    print *, 'count', n
    do i = 1, n
        call get_command_argument(i, a, ln, st)
        print *, i, trim(a), ln, st
    end do
    call get_command_argument(n + 1, a, status=st)
    print *, 'past the end', st
    call get_command_argument(1, short)
    print *, short
    call get_environment_variable('T9_VAR', a, ln, st)
    print *, trim(a), ln, st
    call get_environment_variable('T9_NOT_SET', a, status=st)
    print *, 'unset', st
    call getcwd(dir)
    print *, len_trim(dir) > 0
    call get_command(cmd, ln)
    print *, ln > 0
end program t9
