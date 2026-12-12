module features_library_type
    implicit none
    private

    public :: count_calls

    !> Module state: a shared library needs position-independent code to export it
    integer, public, save :: ncalls = 0

contains

    !> Count the calls made so far
    subroutine count_calls()
        ncalls = ncalls + 1
        print '(a,i0)', 'features_library_type: call ', ncalls
    end subroutine count_calls

end module features_library_type
