program p
    write (*, "(a, 3x)", advance="no") "ab"
    write (*, "(a, t10, a)", advance="no") "c", "d"
    write (*, "(2x)", advance="no")
    print "(a)", "|"
end program p
