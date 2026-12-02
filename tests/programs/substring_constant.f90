! Substrings of character constants, as in "0123456789"(d:d).
program substring_constant
    implicit none
    integer :: i, temp, digit
    character(len=20) :: ch
    temp = 4705
    ch = ''
    do
        digit = mod(temp, 10) + 1
        ch = "0123456789"(digit:digit) // ch
        temp = temp / 10
        if (temp == 0) exit
    end do
    print *, trim(ch), 'abcdef'(2:4), len('abcdef'(3:)), 'xyz'(:1)
    do i = 1, 3
        print *, 'MTW'(i:i)
    end do
end program substring_constant
