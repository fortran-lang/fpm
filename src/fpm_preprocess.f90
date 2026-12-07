!> fypp preprocessing of `.fypp` sources.
!>
!> When a package enables fypp (`[preprocess.fypp]`), every `.fypp` file in its source
!> directories is expanded by fypp into
!>
!>     <build_dir>/preprocess/<package>/<source-dir>/<relative path>.F90
!>
!> and the generated sources are added to the model like hand-written ones. The output is
!> always `.F90`: when the package also enables cpp, the generated sources are chained
!> through it like any other `.F90` source.
!>
!> fypp runs on every build; incremental compilation of the generated sources is handled
!> by fpm's own build targets and backend. A `.fypp` file with a same-name `.f90`/`.F90`
!> source next to it is an error: it would produce two definitions of the same modules.
module fpm_preprocess
    use fpm_error, only: error_t, fatal_error
    use fpm_filesystem, only: canon_path, dirname, exists, join_path, list_files, mkdir
    use fpm_model, only: srcfile_t
    use fpm_sources, only: add_sources_from_dir, is_fypp_file
    use fpm_strings, only: add_strings, lower, string_t, str_ends_with
    use fpm_manifest_preprocess, only: preprocess_config_t
    use fpm_fypp, only: fypp_t
    implicit none
    private

    public :: preprocess_fypp_dir

contains

!> Expand current `.fypp` inputs and add only their generated sources to the model.
subroutine preprocess_fypp_dir(sources, src_dir, out_dir, scope, fypp_config, cpp_config, include_dirs, &
                               with_executables, verbose, error)
    type(srcfile_t), allocatable, intent(inout), target :: sources(:)
    character(*), intent(in) :: src_dir, out_dir
    integer, intent(in) :: scope
    type(preprocess_config_t), intent(in) :: fypp_config, cpp_config
    type(string_t), allocatable, intent(in) :: include_dirs(:)
    logical, intent(in) :: with_executables, verbose
    type(error_t), allocatable, intent(out) :: error

    type(string_t), allocatable :: files(:), inputs(:), outputs(:)
    type(fypp_t) :: fypp
    character(:), allocatable :: rel, output, stem
    integer :: i

    call list_files(src_dir, files, recurse=.true.)
    allocate(inputs(0), outputs(0))
    do i = 1, size(files)
        if (is_fypp_file(files(i)%s)) call add_strings(inputs, string_t(canon_path(files(i)%s)))
    end do
    if (size(inputs) == 0) return

    call fypp%init(error)
    if (allocated(error)) return

    do i = 1, size(inputs)
        stem = inputs(i)%s(1:len(inputs(i)%s) - len(".fypp"))
        if (has_fortran_twin(stem)) then
            call fatal_error(error, "Both '" // inputs(i)%s // "' and a same-name Fortran source exist; " // &
                "remove the duplicate source or rename one of them.")
            return
        end if

        rel = relative_path(inputs(i)%s, canon_path(src_dir))
        output = canon_path(join_path(out_dir, strip_fypp_ext(rel) // ".F90"))
        call mkdir(dirname(output), echo=.false.)
        call fypp%preprocess(inputs(i)%s, output, fypp_config%macros, include_dirs, verbose, error)
        if (allocated(error)) return
        call add_strings(outputs, string_t(output))
    end do

    call add_sources_from_dir(sources, out_dir, scope, with_executables=with_executables, &
        error=error, preprocess=cpp_config, include_dirs=include_dirs, only_files=outputs)

end subroutine preprocess_fypp_dir

logical function has_fortran_twin(stem)
    character(*), intent(in) :: stem

    has_fortran_twin = exists(stem // ".f90") .or. exists(stem // ".F90")

end function has_fortran_twin

function relative_path(path, base) result(rel)
    character(*), intent(in) :: path, base
    character(:), allocatable :: rel

    rel = path
    if (base == "." .or. len(base) == 0) return
    if (len(path) > len(base) + 1) then
        if (path(1:len(base)) == base .and. path(len(base)+1:len(base)+1) == "/") &
            rel = path(len(base)+2:)
    end if

end function relative_path

function strip_fypp_ext(path) result(stem)
    character(*), intent(in) :: path
    character(:), allocatable :: stem

    stem = path
    if (str_ends_with(lower(path), ".fypp")) stem = path(1:len(path) - len(".fypp"))

end function strip_fypp_ext

end module fpm_preprocess
