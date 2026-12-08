! Title: The AT edit descriptor
! Standard: Fortran 2023
! AT writes a character value without its trailing blanks, so a table of
! names in fixed-length variables needs no TRIM in every output list.
program at_edit
implicit none
character(len=12) :: names(3) = [character(len=12) :: 'Ada', 'Grace', 'Katherine']
integer :: years(3) = [1843, 1952, 1962], i
do i = 1, 3
   write (*, '(AT, ": ", I0)') names(i), years(i)
end do
write (*, '(*(AT, :, ", "))') names
end program at_edit
