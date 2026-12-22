program by_flag
    use link_order, only: get_answer
    implicit none

    if (get_answer() /= 42) error stop 1
    print '(a)', "by_flag: 42"
end program by_flag
