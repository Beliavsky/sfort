program t18
    implicit none
    integer :: es, cs
    character(len=200) :: msg
    print *, 'before'
    call execute_command_line('echo from the shell', exitstat=es)
    print *, 'after', es
    call execute_command_line('exit 3', exitstat=es, cmdstat=cs)
    print *, es, cs
end program t18
