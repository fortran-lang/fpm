!> Calls a function of the external static library `ext` from the package library
module link_order
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none
    private

    public :: get_answer

    interface
        function ext_answer() result(answer) bind(c, name="ext_answer")
            import :: c_int
            integer(c_int) :: answer
        end function ext_answer
    end interface

contains

    integer function get_answer()
        get_answer = int(ext_answer())
    end function get_answer

end module link_order
