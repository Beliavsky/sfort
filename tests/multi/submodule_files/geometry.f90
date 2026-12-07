module geometry
   implicit none
   interface
      module function hyp(a, b) result(c)
         real, intent(in) :: a, b
         real :: c
      end function hyp
   end interface
end module geometry
