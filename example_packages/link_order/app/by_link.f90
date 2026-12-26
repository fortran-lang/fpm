program by_link
    use link_order, only: get_answer
    implicit none

    if (get_answer() /= 42) error stop 1
    print '(a)', "by_link: 42"
end program by_link
