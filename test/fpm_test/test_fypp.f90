!> Tests for fypp preprocessing: manifest options and output naming rules
module test_fypp
    use testsuite, only : new_unittest, unittest_t, error_t, test_failed, check_string
    use fpm_filesystem, only : get_temp_filename
    use fpm_manifest, only : package_config_t, get_package_data
    use fpm_manifest_preprocess, only : preprocess_config_t
    implicit none
    private

    public :: collect_fypp

contains

    !> Collect all exported unit tests
    subroutine collect_fypp(tests)
        type(unittest_t), allocatable, intent(out) :: tests(:)

        tests = [ &
            & new_unittest("manifest-fypp-options", test_manifest_options), &
            & new_unittest("manifest-fypp-cpp-options-rejected", test_manifest_cpp_options, should_fail=.true.), &
            & new_unittest("manifest-cpp-only-no-fypp", test_manifest_cpp_only), &
            & new_unittest("separate-configs", test_separate_configs) &
            ]

    end subroutine collect_fypp

    !> Read a manifest made of the given lines
    subroutine read_manifest(lines, package, error)
        character(*), intent(in) :: lines(:)
        type(package_config_t), intent(out) :: package
        type(error_t), allocatable, intent(out) :: error

        character(:), allocatable :: manifest
        integer :: unit, i

        manifest = get_temp_filename()
        open(file=manifest, newunit=unit)
        write(unit, '(a)') 'name = "example"'
        do i = 1, size(lines)
            write(unit, '(a)') trim(lines(i))
        end do
        close(unit)

        call get_package_data(package, manifest, error)

        open(file=manifest, newunit=unit)
        close(unit, status='delete')

    end subroutine read_manifest

    !> Find the fypp table of a package
    subroutine get_fypp(package, fypp, error)
        type(package_config_t), intent(in) :: package
        type(preprocess_config_t), intent(out) :: fypp
        type(error_t), allocatable, intent(out) :: error
        integer :: i

        if (allocated(package%preprocess)) then
            do i = 1, size(package%preprocess)
                if (package%preprocess(i)%is_fypp()) then
                    fypp = package%preprocess(i)
                    return
                end if
            end do
        end if
        call test_failed(error, "no fypp preprocessor in package")

    end subroutine get_fypp

    subroutine test_manifest_options(error)
        type(error_t), allocatable, intent(out) :: error

        type(package_config_t) :: package
        type(preprocess_config_t) :: fypp

        call read_manifest([character(60) :: &
            & '[preprocess]', &
            & '[preprocess.fypp]', &
            & 'macros = ["MAXRANK=4"]'], package, error)
        if (allocated(error)) return

        call get_fypp(package, fypp, error)
        if (allocated(error)) return

        if (size(fypp%macros) /= 1) then
            call test_failed(error, "fypp macro should be read")
            return
        end if
        call check_string(error, fypp%macros(1)%s, "MAXRANK=4", "fypp macro")

        call package%test_serialization('test_fypp_manifest_options', error)

    end subroutine test_manifest_options

    subroutine test_manifest_cpp_options(error)
        type(error_t), allocatable, intent(out) :: error

        type(package_config_t) :: package

        call read_manifest([character(60) :: '[preprocess]', '[preprocess.fypp]', &
                            'output_suffix = "f90"'], package, error)

    end subroutine test_manifest_cpp_options

    !> A cpp table must not enable fypp, even with fypp-only keys in it
    subroutine test_manifest_cpp_only(error)
        type(error_t), allocatable, intent(out) :: error

        type(package_config_t) :: package
        type(preprocess_config_t) :: merged
        integer :: i

        call read_manifest([character(60) :: &
            & '[preprocess]', &
            & '[preprocess.cpp]', &
            & 'macros = ["CPP_ONLY=1"]'], package, error)
        if (allocated(error)) return

        do i = 1, size(package%preprocess)
            call merged%add_config(package%preprocess(i))
        end do
        if (merged%has_fypp()) call test_failed(error, "a cpp-only table enabled fypp")

    end subroutine test_manifest_cpp_only

    !> cpp and fypp settings remain independent when added to package configurations
    subroutine test_separate_configs(error)
        type(error_t), allocatable, intent(out) :: error

        type(package_config_t) :: package
        type(preprocess_config_t) :: cpp, fypp

        call read_manifest([character(60) :: &
            & '[preprocess]', &
            & '[preprocess.cpp]', &
            & 'macros = ["MAXRANK=7"]', &
            & '[preprocess.fypp]', &
            & 'macros = ["VERSION=1"]'], package, error)
        if (allocated(error)) return

        call cpp%add_config(package%preprocess(1))
        call fypp%add_config(package%preprocess(2))

        call cpp%add_config(package%preprocess(2))
        if (cpp%has_fypp()) then
            call test_failed(error, "adding fypp settings must not enable fypp in the cpp config")
            return
        end if
        if (size(cpp%macros) /= 1 .or. cpp%macros(1)%s /= "MAXRANK=7") then
            call test_failed(error, "cpp config must retain only cpp macros")
            return
        end if
        if (size(fypp%macros) /= 1 .or. fypp%macros(1)%s /= "VERSION=1") then
            call test_failed(error, "fypp config must retain only fypp macros")
            return
        end if
    end subroutine test_separate_configs

end module test_fypp
