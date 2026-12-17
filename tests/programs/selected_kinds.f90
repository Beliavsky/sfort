! SELECTED_REAL_KIND and SELECTED_INT_KIND give sfort's kinds (REAL 4, 8 and
! 16, INTEGER 1 to 8) and the standard's negative values for no kind: not
! gfortran's, which also has REAL kind 10 and INTEGER 16, so the output is
! in selected_kinds.out.
! BACKEND-SKIP: the compiled program has gfortran's kinds
program selected_kinds
implicit none
integer, parameter :: ep = selected_real_kind(18), qp = selected_real_kind(30)
print *, selected_real_kind(6), selected_real_kind(15), ep, qp
print *, selected_real_kind(33, 4931), selected_real_kind(34), selected_real_kind(5, 5000), selected_real_kind(40, 5000)
print *, selected_real_kind(r=300), selected_real_kind(r=400), selected_real_kind(p=18, r=4000)
print *, selected_int_kind(9), selected_int_kind(18), selected_int_kind(20), selected_int_kind(38), selected_int_kind(39)
if (qp > 8) print *, 'quadruple precision is kind', qp
end program selected_kinds
