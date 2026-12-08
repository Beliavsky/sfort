! A test that fails (its exit status is 1).
program test_wrong
use adder
use checks
call check(add(2, 2) == 5, "2 + 2 == 5")
end program test_wrong
