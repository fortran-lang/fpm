!> Interface to the external fypp preprocessor.
!>
!> `fypp_t` wraps the `fypp` executable the way `fpm_compiler` wraps the compiler:
!> `init` locates it (`FPM_FYPP` environment variable, or `fypp` on the path) and checks
!> that it runs; `preprocess` expands one file with the given macros (`-D`) and include
!> directories (`-I`). Commands are spawned as argument lists with `run_argv`: no shell
!> interpolation, and safe to call while the parallel build is running.
module fpm_fypp
    use fpm_error, only: error_t, fatal_error
    use fpm_environment, only: get_env, os_is_unix
    use fpm_filesystem, only: exists, run_argv, which
    use fpm_strings, only: string_t, add_strings
    use shlex_module, only: sh_split => split, ms_split
    implicit none
    private

    public :: fypp_t

    type :: fypp_t
        type(string_t), allocatable :: command(:)
    contains
        procedure :: init => fypp_init
        procedure :: preprocess => fypp_preprocess
    end type fypp_t

contains

subroutine fypp_init(this, error)
    class(fypp_t), intent(inout) :: this
    type(error_t), allocatable, intent(out) :: error

    character(:), allocatable :: command, parts(:), executable
    logical :: ok
    integer :: i, stat
    type(string_t), allocatable :: version_args(:)

    command = get_env("FPM_FYPP", "fypp")
    if (os_is_unix()) then
        parts = sh_split(command, success=ok)
    else
        parts = ms_split(command, success=ok)
    end if
    if (.not.ok) then
        call unavailable(error, command)
        return
    end if
    if (size(parts) == 0) then
        call unavailable(error, command)
        return
    end if

    if (allocated(this%command)) deallocate(this%command)
    allocate(this%command(size(parts)))
    do i = 1, size(parts)
        this%command(i)%s = trim(parts(i))
    end do

    executable = this%command(1)%s
    if (len_trim(which(executable)) == 0 .and. .not.exists(executable)) then
        call unavailable(error, command)
        return
    end if

    version_args = this%command
    call add_strings(version_args, string_t("--version"))
    call run_argv(version_args, echo=.false., exitstat=stat, verbose=.false.)
    if (stat /= 0) call unavailable(error, command)

end subroutine fypp_init

subroutine fypp_preprocess(this, input, output, macros, include_dirs, verbose, error)
    class(fypp_t), intent(in) :: this
    character(*), intent(in) :: input, output
    type(string_t), allocatable, intent(in) :: macros(:), include_dirs(:)
    logical, intent(in) :: verbose
    type(error_t), allocatable, intent(out) :: error

    type(string_t), allocatable :: args(:)
    integer :: i, stat

    args = this%command
    if (allocated(macros)) then
        do i = 1, size(macros)
            call add_strings(args, string_t("-D" // macros(i)%s))
        end do
    end if
    if (allocated(include_dirs)) then
        do i = 1, size(include_dirs)
            call add_strings(args, string_t("-I" // trim(include_dirs(i)%s)))
        end do
    end if
    call add_strings(args, string_t(input))
    call add_strings(args, string_t(output))

    call run_argv(args, echo=verbose, exitstat=stat, verbose=.true.)
    if (stat /= 0) then
        call fatal_error(error, "fypp preprocessing failed for '" // input // "'")
    end if

end subroutine fypp_preprocess

subroutine unavailable(error, command)
    type(error_t), allocatable, intent(out) :: error
    character(*), intent(in) :: command

    call fatal_error(error, "Cannot run fypp ('" // command // " --version' failed). " // &
        "fypp is required to preprocess .fypp sources: install it (e.g. 'pip install fypp') " // &
        "or point the FPM_FYPP environment variable to it.")

end subroutine unavailable

end module fpm_fypp
