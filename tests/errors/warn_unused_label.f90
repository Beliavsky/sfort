! -Wunused-label (sfort -Wunused-label): labels nothing branches to, as
! gfortran's. Used: a GO TO's target, a computed GO TO's and an arithmetic
! IF's, END= and ERR=, the statement a labeled DO loop ends at (also
! shared by two loops), the FORMAT a WRITE uses; labels are each unit's.
! SFORT-OPTIONS: -Wunused-label
program warn_unused_label
    implicit none
    integer :: i, j, k, ios
    real :: x
    k = 2
    do 10 i = 1, 2
        do 10 j = 1, 2
            write (*, 100) i, j
10  continue
    go to (20, 30), k
20  print *, 'twenty'
30  print *, 'thirty'
40  print *, 'forty'
    if (k - 2) 50, 60, 50
50  print *, 'fifty'
60  continue
    read (*, *, end=70, err=70, iostat=ios) x
70  call sub()
100 format (2i3)
200 format (i5)
end program warn_unused_label

subroutine sub()
    integer :: n
    n = 1
    if (n > 0) go to 10
    print *, 'not here'
10  print *, 'sub'
20  return
end subroutine sub
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_unused_label.f90:18:5: warning: label 40 defined but not used [-Wunused-label]
! (Then:)
! warn_unused_label.f90:25:5: warning: label 200 defined but not used [-Wunused-label]
! warn_unused_label.f90:34:5: warning: label 20 defined but not used [-Wunused-label]
