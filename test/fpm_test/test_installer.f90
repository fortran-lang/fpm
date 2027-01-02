!> Define tests for the `fpm_installer` module
!>
!> The tests here setup a mock environment to allow testing for Unix and Windows
!> platforms at the same time.
module test_installer
    use testsuite, only : new_unittest, unittest_t, error_t, test_failed, &
        & check_string
    use fpm_environment, only : OS_WINDOWS, OS_LINUX, OS_MACOS, os_is_unix
    use fpm_filesystem, only : join_path, mkdir, os_delete_dir
    use fpm_installer
    use fpm_strings, only : string_t, operator(.in.), add_strings
    use fpm_targets, only: build_target_t, build_target_ptr, add_target, FPM_TARGET_ARCHIVE, &
        FPM_TARGET_SHARED
    implicit none
    private

    public :: collect_installer


    type, extends(installer_t) :: mock_installer_t
        character(len=:), allocatable :: expected_dir
        character(len=:), allocatable :: expected_run
        !> Executable argument expected by `install_name_tool`
        character(len=:), allocatable :: expected_exe
    contains
        procedure :: make_dir
        procedure :: run
    end type mock_installer_t

    !> Installer that records its commands instead of running them
    type, extends(installer_t) :: recording_installer_t
        type(string_t), allocatable :: runs(:)
    contains
        procedure :: make_dir => recording_make_dir
        procedure :: run => recording_run
    end type recording_installer_t

    !> Scratch directory for the data tests, relative to the working directory
    character(len=*), parameter :: data_root = "fpm_test_install_data"

contains

    !> Collect all exported unit tests
    subroutine collect_installer(testsuite)
        !> Collection of tests
        type(unittest_t), allocatable, intent(out) :: testsuite(:)

        testsuite = [ &
            & new_unittest("install-lib", test_install_lib), &
            & new_unittest("install-pkgconfig", test_install_pkgconfig), &
            & new_unittest("install-sitepackages", test_install_sitepackages), &
            & new_unittest("install-mod", test_install_mod), &
            & new_unittest("install-module-custom", test_install_module_custom), &
            & new_unittest("install-exe-unix", test_install_exe_unix), &
            & new_unittest("install-exe-win", test_install_exe_win), &
            & new_unittest("install-exe-macos-spaces", test_install_exe_macos_spaces), &
            & new_unittest("install-test-unix", test_install_tests_unix), &
            & new_unittest("install-test-win", test_install_tests_win), &
            & new_unittest("install-shared-lib-unix", test_install_shared_library_unix), &
            & new_unittest("install-shared-lib-win-error", test_install_shared_library_win_error, &
            &              should_fail=.true.), &
            & new_unittest("install-data-file", test_install_data_file), &
            & new_unittest("install-data-dir", test_install_data_dir), &
            & new_unittest("install-data-datadir", test_install_data_datadir), &
            & new_unittest("install-data-missing", test_install_data_missing, should_fail=.true.), &
            & new_unittest("install-data-entry-checks", test_install_data_entry_checks)]

    end subroutine collect_installer

    subroutine test_install_exe_unix(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(mock_installer_t) :: mock
        type(installer_t) :: installer

        call new_installer(installer, prefix="PREFIX", verbosity=0, copy="mock")
        mock%installer_t = installer
        mock%os = OS_LINUX
        mock%expected_dir = "PREFIX/bin"
        mock%expected_run = 'mock "name" "'//mock%expected_dir//'"'

        call mock%install_executable("name", error)

    end subroutine test_install_exe_unix

    subroutine test_install_exe_win(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(mock_installer_t) :: mock
        type(installer_t) :: installer

        call new_installer(installer, prefix="PREFIX", verbosity=0, copy="mock")
        mock%installer_t = installer
        mock%os = OS_WINDOWS
        mock%expected_dir = "PREFIX\bin"
        mock%expected_run = 'mock "name.exe" "'//mock%expected_dir//'"'

        call mock%install_executable("name", error)

    end subroutine test_install_exe_win

    !> The rpath commands must quote the installed path, like the copy command does
    subroutine test_install_exe_macos_spaces(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(mock_installer_t) :: mock
        type(installer_t) :: installer

        call new_installer(installer, prefix="MY PREFIX", verbosity=0, copy="mock")
        mock%installer_t = installer
        mock%os = OS_MACOS
        mock%expected_dir = "MY PREFIX/bin"
        mock%expected_run = 'mock "name" "'//mock%expected_dir//'"'
        mock%expected_exe = '"'//join_path(mock%expected_dir, "name")//'"'

        call mock%install_executable("name", error)

    end subroutine test_install_exe_macos_spaces

    subroutine test_install_tests_unix(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(mock_installer_t) :: mock
        type(installer_t) :: installer

        call new_installer(installer, prefix="PREFIX", testdir="tdir", verbosity=0, copy="mock")
        mock%installer_t = installer
        mock%os = OS_LINUX
        mock%expected_dir = "PREFIX/tdir"
        mock%expected_run = 'mock "name" "'//mock%expected_dir//'"'

        call mock%install_test("name", error)

    end subroutine test_install_tests_unix

    subroutine test_install_tests_win(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(mock_installer_t) :: mock
        type(installer_t) :: installer

        call new_installer(installer, prefix="PREFIX", testdir="tdir", verbosity=0, copy="mock")
        mock%installer_t = installer
        mock%os = OS_WINDOWS
        mock%expected_dir = "PREFIX\tdir"
        mock%expected_run = 'mock "name.exe" "'//mock%expected_dir//'"'

        call mock%install_test("name", error)

    end subroutine test_install_tests_win

    subroutine test_install_lib(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(mock_installer_t) :: mock
        type(installer_t) :: installer
        type(build_target_ptr), allocatable :: targets(:)

        call new_installer(installer, prefix="PREFIX", verbosity=0, copy="mock")
        mock%installer_t = installer
        mock%expected_dir = join_path("PREFIX", "lib")
        mock%expected_run = 'mock "name" "'//join_path("PREFIX", "lib")//'"'
        
        call add_target(targets,"name",FPM_TARGET_ARCHIVE,"name")

        call mock%install_library(targets(1)%ptr, error)
        
        deallocate(targets(1)%ptr)

    end subroutine test_install_lib

    subroutine test_install_pkgconfig(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(mock_installer_t) :: mock
        type(installer_t) :: installer        

        call new_installer(installer, prefix="PREFIX", verbosity=0, copy="mock")
        mock%installer_t = installer
        mock%os = OS_WINDOWS
        mock%expected_dir = "PREFIX\lib\pkgconfig"
        mock%expected_run = 'mock "name" "'//mock%expected_dir//'"'
        
        call mock%install("name", "lib/pkgconfig", error)
        
    end subroutine test_install_pkgconfig

    subroutine test_install_sitepackages(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(mock_installer_t) :: mock
        type(installer_t) :: installer

        call new_installer(installer, prefix="PREFIX", verbosity=0, copy="mock")
        mock%installer_t = installer
        mock%os = OS_LINUX
        mock%expected_dir = "PREFIX/lib/python3.7/site-packages"
        mock%expected_run = 'mock "name" "'//mock%expected_dir//'"'

        call mock%install("name", join_path("lib", "python3.7", "site-packages"), &
            error)

    end subroutine test_install_sitepackages

    subroutine test_install_mod(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(mock_installer_t) :: mock
        type(installer_t) :: installer

        call new_installer(installer, prefix="PREFIX", verbosity=0, copy="mock")
        mock%installer_t = installer
        mock%expected_dir = join_path("PREFIX", "include")
        mock%expected_run = 'mock "name" "'//join_path("PREFIX", "include")//'"'

        call mock%install_header("name", error)

    end subroutine test_install_mod

    subroutine test_install_module_custom(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(mock_installer_t) :: mock
        type(installer_t) :: installer

        call new_installer(installer, prefix="PREFIX", moduledir="custom_modules", verbosity=0, copy="mock")
        mock%installer_t = installer
        mock%expected_dir = join_path("PREFIX", "custom_modules")
        mock%expected_run = 'mock "test_module.mod" "'//join_path("PREFIX", "custom_modules")//'"'

        call mock%install_module("test_module.mod", error)

    end subroutine test_install_module_custom

    subroutine test_install_shared_library_unix(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(mock_installer_t) :: mock
        type(installer_t) :: installer
        character(len=*), parameter :: libname = "libname.so"
        type(build_target_ptr), allocatable :: targets(:)        

        call new_installer(installer, prefix="PREFIX", verbosity=0, copy="mock")
        mock%installer_t = installer
        mock%expected_dir = join_path("PREFIX", "lib")
        mock%expected_run = 'mock "'//libname//'" "'//mock%expected_dir//'"'
        
        call add_target(targets,"name",FPM_TARGET_SHARED,libname)

        call mock%install_library(targets(1)%ptr, error)
        
        deallocate(targets(1)%ptr)

    end subroutine test_install_shared_library_unix

    !> A DLL that cannot be copied is an error, even if its import library can be
    subroutine test_install_shared_library_win_error(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(mock_installer_t) :: mock
        type(installer_t) :: installer
        type(build_target_t) :: library
        character(len=:), allocatable :: implib
        integer :: unit

        call new_installer(installer, prefix="PREFIX", verbosity=0, copy="mock")
        mock%installer_t = installer
        mock%os = OS_WINDOWS
        mock%expected_dir = mock%install_destination("lib")

        library%target_type = FPM_TARGET_SHARED
        library%package_name = "name"
        library%output_dir = data_root
        library%output_file = join_path(data_root, "name.dll")
        implib = join_path(data_root, "name.dll.a")

        call mkdir(data_root, echo=.false.)
        open(newunit=unit, file=implib, status="replace")
        close(unit)

        ! The mock only accepts the copy of the import library
        mock%expected_run = 'mock "'//implib//'" "'//mock%expected_dir//'"'

        call mock%install_library(library, error)
        call os_delete_dir(os_is_unix(), data_root, echo=.false.)

    end subroutine test_install_shared_library_win_error

    !> Create `data_root` with a file at its top and one in a subdirectory
    subroutine make_data_tree()
        integer :: unit

        call mkdir(join_path(data_root, "sub"), echo=.false.)
        open(newunit=unit, file=join_path(data_root, "top.dat"), status="replace")
        write(unit, '(a)') "top"
        close(unit)
        open(newunit=unit, file=join_path(data_root, "sub", "nested.dat"), status="replace")
        write(unit, '(a)') "nested"
        close(unit)

    end subroutine make_data_tree

    !> Copy command the installer runs for `source` into `destination`
    function data_command(rec, source, destination) result(command)
        type(recording_installer_t), intent(inout) :: rec
        character(len=*), intent(in) :: source, destination
        character(len=:), allocatable :: command

        command = 'mock "'//source//'" "'//rec%install_destination(destination)//'"'

    end function data_command

    !> A data file keeps its path relative to the package root
    subroutine test_install_data_file(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(recording_installer_t) :: rec
        type(installer_t) :: installer
        character(len=:), allocatable :: source

        call make_data_tree()
        source = join_path(data_root, "top.dat")

        call new_installer(installer, prefix="PREFIX", verbosity=0, copy="mock")
        rec%installer_t = installer
        allocate(rec%runs(0))

        call rec%install_data("pkg", source, error)
        call os_delete_dir(os_is_unix(), data_root, echo=.false.)
        if (allocated(error)) return

        if (size(rec%runs) /= 1) then
            call test_failed(error, "Expected one copy command for a data file")
            return
        end if
        call check_string(error, rec%runs(1)%s, &
            data_command(rec, source, join_path("share", "pkg", data_root)), "run")

    end subroutine test_install_data_file

    !> A data directory is installed file by file, subdirectories included
    subroutine test_install_data_dir(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(recording_installer_t) :: rec
        type(installer_t) :: installer
        type(string_t) :: expected(2)
        integer :: ii

        call make_data_tree()

        call new_installer(installer, prefix="PREFIX", verbosity=0, copy="mock")
        rec%installer_t = installer
        allocate(rec%runs(0))

        call rec%install_data("pkg", data_root, error)
        call os_delete_dir(os_is_unix(), data_root, echo=.false.)
        if (allocated(error)) return

        expected(1)%s = data_command(rec, join_path(data_root, "top.dat"), &
            join_path("share", "pkg", data_root))
        expected(2)%s = data_command(rec, join_path(data_root, "sub", "nested.dat"), &
            join_path("share", "pkg", join_path(data_root, "sub")))

        if (size(rec%runs) /= size(expected)) then
            call test_failed(error, "Expected one copy command per file in the data directory")
            return
        end if
        do ii = 1, size(expected)
            if (.not.(expected(ii)%s .in. rec%runs)) then
                call test_failed(error, "Missing copy command: "//expected(ii)%s)
                return
            end if
        end do

    end subroutine test_install_data_dir

    !> The data directory can be changed, as with `--datadir`
    subroutine test_install_data_datadir(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(recording_installer_t) :: rec
        type(installer_t) :: installer
        character(len=:), allocatable :: source

        call make_data_tree()
        source = join_path(data_root, "top.dat")

        call new_installer(installer, prefix="PREFIX", verbosity=0, copy="mock", datadir="data")
        rec%installer_t = installer
        allocate(rec%runs(0))

        call rec%install_data("pkg", source, error)
        call os_delete_dir(os_is_unix(), data_root, echo=.false.)
        if (allocated(error)) return

        if (size(rec%runs) /= 1) then
            call test_failed(error, "Expected one copy command for a data file")
            return
        end if
        call check_string(error, rec%runs(1)%s, &
            data_command(rec, source, join_path("data", "pkg", data_root)), "run")

    end subroutine test_install_data_datadir

    !> A data entry that does not exist is an error
    subroutine test_install_data_missing(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(recording_installer_t) :: rec
        type(installer_t) :: installer

        call new_installer(installer, prefix="PREFIX", verbosity=0, copy="mock")
        rec%installer_t = installer
        allocate(rec%runs(0))

        call rec%install_data("pkg", join_path(data_root, "missing.dat"), error)

    end subroutine test_install_data_missing

    !> Data entries must be paths inside the package
    subroutine test_install_data_entry_checks(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(error_t), allocatable :: entry_error
        character(len=*), parameter :: rejected(*) = [character(len=16) :: &
            "/abs/data", "C:\abs\data", "\abs\data", "..", "../data", "data/../../x", "data\..\..\x"]
        integer :: ii

        call make_data_tree()

        call check_data_entry(data_root, entry_error)
        if (allocated(entry_error)) then
            call os_delete_dir(os_is_unix(), data_root, echo=.false.)
            call test_failed(error, "An existing directory should be accepted: "//entry_error%message)
            return
        end if

        call check_data_entry(join_path(data_root, "sub", "nested.dat"), entry_error)
        call os_delete_dir(os_is_unix(), data_root, echo=.false.)
        if (allocated(entry_error)) then
            call test_failed(error, "An existing file should be accepted: "//entry_error%message)
            return
        end if

        call check_data_entry("", entry_error)
        if (.not.allocated(entry_error)) then
            call test_failed(error, "An empty data entry should be rejected")
            return
        end if

        ! Check the message too: these paths do not exist either
        do ii = 1, size(rejected)
            call check_data_entry(trim(rejected(ii)), entry_error)
            if (.not.allocated(entry_error)) then
                call test_failed(error, "Data entry should be rejected: '"//trim(rejected(ii))//"'")
                return
            end if
            if (index(entry_error%message, "inside the package") == 0) then
                call test_failed(error, "Data entry '"//trim(rejected(ii))// &
                    "' should be rejected as outside the package: "//entry_error%message)
                return
            end if
        end do

    end subroutine test_install_data_entry_checks

    !> Record nothing for directories: the data tests check the copy commands
    subroutine recording_make_dir(self, dir, error)
        !> Instance of the installer
        class(recording_installer_t), intent(inout) :: self
        !> Directory to be created
        character(len=*), intent(in) :: dir
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

    end subroutine recording_make_dir

    !> Record an installation command instead of running it
    subroutine recording_run(self, command, error)
        !> Instance of the installer
        class(recording_installer_t), intent(inout) :: self
        !> Command to be launched
        character(len=*), intent(in) :: command
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        call add_strings(self%runs, string_t(command))

    end subroutine recording_run


    !> Create a new directory in the prefix
    subroutine make_dir(self, dir, error)
        !> Instance of the installer
        class(mock_installer_t), intent(inout) :: self
        !> Directory to be created
        character(len=*), intent(in) :: dir
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        call check_string(error, self%expected_dir, dir, "dir")

    end subroutine make_dir

    !> Run an installation command
    subroutine run(self, command, error)
        !> Instance of the installer
        class(mock_installer_t), intent(inout) :: self
        !> Command to be launched
        character(len=*), intent(in) :: command
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        if (index(command, "install_name_tool") == 1) then
            call check_string(error, self%expected_exe, command(index(command, ' "')+1:), "run")
        else
            call check_string(error, self%expected_run, command, "run")
        end if
    end subroutine run

end module test_installer
