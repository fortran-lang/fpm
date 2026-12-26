module test_filesystem
    use testsuite, only: new_unittest, unittest_t, error_t, test_failed
    use fpm_filesystem, only: basename, canon_path, is_dir, mkdir, os_delete_dir, &
                              join_path, is_absolute_path, get_home, &
                              delete_file, read_lines, get_temp_filename, &
                              command_program, command_not_found, getfile, run
    use fpm_environment, only: OS_WINDOWS, get_os_type, os_is_unix
    use fpm_strings, only: string_t, split_lines_first_last, glob
    implicit none
    private

    public :: collect_filesystem

contains

    !> Collect all exported unit tests
    subroutine collect_filesystem(tests)

        !> Collection of tests
        type(unittest_t), allocatable, intent(out) :: tests(:)

        tests = [ &
            & new_unittest("canon-path", test_canon_path), &
            & new_unittest("basename", test_basename), &
            & new_unittest("create-delete-directory", test_mkdir_rmdir), &
            & new_unittest("directory-with-spaces", test_directory_with_spaces), &
            & new_unittest("delete-directory-with-spaces", test_delete_directory_with_spaces), &
            & new_unittest("test-is-absolute-path", test_is_absolute_path), &
            & new_unittest("test-get-home", test_get_home), &
            & new_unittest("test-split-lines-first-last", test_split_lines_first_last), &
            & new_unittest("test-crlf-lines", test_dir_with_crlf), &
            & new_unittest("glob", test_glob), &
            & new_unittest("command-program-standard", test_command_program_standard), &
            & new_unittest("command-not-found-missing", test_command_not_found_missing), &
            & new_unittest("command-not-found-present", test_command_not_found_present), &
            & new_unittest("getfile", test_getfile), &
            & new_unittest("delete-file", test_delete_file), &
            & new_unittest("run-exit-status", test_run_exit_status), &
            & new_unittest("get-temp-filename-prefix", test_get_temp_filename_prefix) &
            ]

    end subroutine collect_filesystem

    subroutine test_canon_path(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        call check_string(error, &
            & canon_path("git/project/src/origin"), "git/project/src/origin")
        if (allocated(error)) return

        call check_string(error,  &
            & canon_path("./project/src/origin"), "project/src/origin")
        if (allocated(error)) return

        call check_string(error, &
            & canon_path("./project/src///origin/"), "project/src/origin")
        if (allocated(error)) return

        call check_string(error, &
            & canon_path("../project/./src/origin/"), "../project/src/origin")
        if (allocated(error)) return

        call check_string(error, &
            & canon_path("/project//src/origin/"), "/project/src/origin")
        if (allocated(error)) return

        call check_string(error, &
            & canon_path("/project/src/../origin/"), "/project/origin")
        if (allocated(error)) return

        call check_string(error, &
            & canon_path("/project/src/../origin/.."), "/project")
        if (allocated(error)) return

        call check_string(error, &
            & canon_path("/project/src//../origin/."), "/project/origin")
        if (allocated(error)) return

        call check_string(error, &
            & canon_path("../project/src/./../origin/."), "../project/origin")
        if (allocated(error)) return

        call check_string(error, &
            & canon_path("../project/src/../../../origin/."), "../../origin")
        if (allocated(error)) return

        call check_string(error, &
            & canon_path("/../.."), "/")
        if (allocated(error)) return

        call check_string(error, &
            & canon_path("././././././/////a/b/.///././////.///c/../../../"), ".")
        if (allocated(error)) return

        call check_string(error, &
            & canon_path("/./././././/////a/b/.///././////.///c/../../../"), "/")
        if (allocated(error)) return

    end subroutine test_canon_path

    !> Check a character variable against a reference value
    subroutine check_string(error, actual, expected)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        !> Actual string value
        character(len=*), intent(in) :: actual

        !> Expected string value
        character(len=*), intent(in) :: expected

        if (actual /= expected) then
            call test_failed(error, &
                             "Character value mismatch "// &
                             "expected '"//expected//"' but got '"//actual//"'")
        end if

    end subroutine check_string

    subroutine test_mkdir_rmdir(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        call check_mkdir(error, join_path("tmpdir", "subdir"))
        if (allocated(error)) return

        call check_rmdir(error, "tmpdir")
        if (allocated(error)) return

    end subroutine test_mkdir_rmdir

    subroutine test_directory_with_spaces(error)
        type(error_t), allocatable, intent(out) :: error
        character(:), allocatable :: marker, directory
        integer :: stat, unit
        logical :: valid

        marker = get_temp_filename()
        directory = marker//' directory with spaces'
        call execute_command_line('mkdir "'//directory//'"', exitstat=stat)
        if (stat /= 0) then
            call test_failed(error, 'cannot create directory-with-spaces fixture')
            return
        end if
        valid = is_dir(directory)
        valid = valid .and. .not. is_dir(directory//'/missing')
        valid = valid .and. .not. is_dir('')
        open(newunit=unit, file=directory//'/ordinary-file', status='new')
        close(unit)
        valid = valid .and. .not. is_dir(directory//'/ordinary-file')
        open(newunit=unit, file=directory//'/ordinary-file', status='old')
        close(unit, status='delete')
        call execute_command_line('rmdir "'//directory//'"', exitstat=stat)
        if (stat /= 0) then
            call test_failed(error, 'cannot remove directory-with-spaces fixture')
        else if (.not. valid) then
            call test_failed(error, &
                'directory checks distinguish spaced directories, files and missing paths')
        end if
    end subroutine test_directory_with_spaces

    !> os_delete_dir deletes a path with a space or a quote, and nothing else (#1451)
    subroutine test_delete_directory_with_spaces(error)
        type(error_t), allocatable, intent(out) :: error
        character(:), allocatable :: decoy, spaced, quoted
        integer :: stat
        logical :: valid

        ! Without quotes, the shell would cut both paths at the space, leaving the decoy as one argument
        decoy = get_temp_filename()
        spaced = decoy//' spaced-delete-test'
        quoted = decoy//" it's"
        call execute_command_line('mkdir "'//decoy//'"', exitstat=stat)
        if (stat == 0) call execute_command_line('mkdir "'//spaced//'"', exitstat=stat)
        if (stat == 0) call execute_command_line('mkdir "'//quoted//'"', exitstat=stat)
        if (stat /= 0) then
            call test_failed(error, 'cannot create delete-directory-with-spaces fixtures')
            return
        end if

        call os_delete_dir(os_is_unix(), spaced, echo=.false.)
        call os_delete_dir(os_is_unix(), quoted, echo=.false.)
        valid = .not. is_dir(spaced) .and. .not. is_dir(quoted) .and. is_dir(decoy)

        if (is_dir(spaced)) call execute_command_line('rmdir "'//spaced//'"')
        if (is_dir(quoted)) call execute_command_line('rmdir "'//quoted//'"')
        if (is_dir(decoy)) call execute_command_line('rmdir "'//decoy//'"')
        if (.not. valid) then
            call test_failed(error, 'os_delete_dir must delete only the path with a space or a quote')
        end if
    end subroutine test_delete_directory_with_spaces

    !> Create a directory and verify its existence
    subroutine check_mkdir(error, path)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        !> Directory path
        character(len=*), intent(in) :: path

        ! Directory shouldn't exist before it's created
        if (is_dir(path)) then
            call test_failed(error, &
                             "Directory path "//path//" already exists before its creation")
            return
        end if

        ! Create directory
        call mkdir(path)

        ! Check that directory is indeed created
        if (.not. is_dir(path)) then
            call test_failed(error, &
                             "Directory path "//path//" cannot be created")
        end if

    end subroutine check_mkdir

    !> Create a directory and verify its existence
    subroutine check_rmdir(error, path)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        !> Directory path
        character(len=*), intent(in) :: path

        ! Directory should exist before it's deleted
        if (.not. is_dir(path)) then
            call test_failed(error, &
                             "Directory path "//path//" doesn't exist before its deletion")
            return
        end if

        ! Delete directory
        call os_delete_dir(os_is_unix(), path)

        ! Check that directory is indeed deleted
        if (is_dir(path)) then
            call test_failed(error, &
                             "Directory path "//path//" cannot be deleted")
        end if

    end subroutine check_rmdir

    subroutine test_basename(error)
        type(error_t), allocatable, intent(out) :: error

        call check_basename(error, "app/main.f90", .true., "main.f90")
        if (allocated(error)) return
        call check_basename(error, "app/main.f90", .false., "main")
        if (allocated(error)) return
        call check_basename(error, "app/my.prog.f90", .false., "my.prog")
        if (allocated(error)) return
        call check_basename(error, "archive.tar.gz", .false., "archive.tar")
        if (allocated(error)) return
        call check_basename(error, "src/noext", .false., "noext")
        if (allocated(error)) return
        call check_basename(error, "dir/.hidden", .false., ".hidden")

    end subroutine test_basename

    subroutine check_basename(error, path, suffix, expected)
        type(error_t), allocatable, intent(out) :: error
        character(len=*), intent(in) :: path, expected
        logical, intent(in) :: suffix
        character(len=:), allocatable :: base

        base = basename(path, suffix=suffix)
        if (base /= expected) then
            call test_failed(error, "basename('"//path//"') returned '"//base// &
                & "' instead of '"//expected//"'")
        end if

    end subroutine check_basename

    subroutine test_is_absolute_path(error)
        type(error_t), allocatable, intent(out) :: error

        ! Unix tests
        if (is_absolute_path('', is_unix=.true.)) then
            call test_failed(error, "Empty path isn't absolute")
            return
        end if

        if (is_absolute_path('.', is_unix=.true.)) then
            call test_failed(error, "Path '.' isn't absolute")
            return
        end if

        if (is_absolute_path('abc', is_unix=.true.)) then
            call test_failed(error, "Path 'abc' isn't absolute")
            return
        end if

        if (is_absolute_path('~a', is_unix=.true.)) then
            call test_failed(error, "Path '~a' isn't absolute")
            return
        end if

        if (is_absolute_path('C:', is_unix=.true.)) then
            call test_failed(error, "Path 'C:' isn't absolute on Unix")
            return
        end if

        if (is_absolute_path('~', is_unix=.true.)) then
            call test_failed(error, "Path '~' isn't absolute")
            return
        end if

        if (is_absolute_path('~/', is_unix=.true.)) then
            call test_failed(error, "Path '~/' isn't absolute")
            return
        end if

        if (.not. is_absolute_path('/', is_unix=.true.)) then
            call test_failed(error, "Path '/' is absolute")
            return
        end if

        if (.not. is_absolute_path('/a', is_unix=.true.)) then
            call test_failed(error, "Path '/a' is absolute")
            return
        end if

        ! Windows tests
        if (is_absolute_path('abc', is_unix=.false.)) then
            call test_failed(error, "Path 'abc' isn't absolute")
            return
        end if

        if (is_absolute_path('..', is_unix=.false.)) then
            call test_failed(error, "Path '..' isn't absolute")
            return
        end if

        if (is_absolute_path('~', is_unix=.false.)) then
            call test_failed(error, "Path '~' isn't absolute")
            return
        end if

        if (is_absolute_path('/', is_unix=.false.)) then
            call test_failed(error, "Path '/' isn't absolute on Windows")
            return
        end if

        if (is_absolute_path('c/', is_unix=.false.)) then
            call test_failed(error, "Path 'c/' isn't absolute")
            return
        end if

        if (is_absolute_path('1:', is_unix=.false.)) then
            call test_failed(error, "Path '1:' isn't absolute")
            return
        end if

        if (is_absolute_path('C', is_unix=.false.)) then
            call test_failed(error, "Path 'C' isn't absolute")
            return
        end if

        if (.not. is_absolute_path('C:', is_unix=.false.)) then
            call test_failed(error, "Path 'C:' is absolute")
            return
        end if

        if (.not. is_absolute_path('x:', is_unix=.false.)) then
            call test_failed(error, "Path 'x:' is absolute")
            return
        end if

        if (.not. is_absolute_path('x:xyz', is_unix=.false.)) then
            call test_failed(error, "Path 'x:xyz' is absolute")
            return
        end if

    end subroutine test_is_absolute_path

    subroutine test_get_home(error)
        type(error_t), allocatable, intent(out) :: error
        character(len=:), allocatable :: home
        character(len=*), parameter :: letters = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz'

        call get_home(home, error)
        if (allocated(error)) return

        if (os_is_unix()) then
            if (home(1:1) /= '/') then
                call test_failed(error, "This doesn't seem to be the correct home path: '"//home//"'")
                return
            end if
        else
            if (index(letters, home(1:1)) == 0 .or. home(2:2) /= ':') then
                call test_failed(error, "This doesn't seem to be the correct home path: '"//home//"'")
                return
            end if
        end if

    end subroutine test_get_home
    
    ! Test line splitting on MS windows
    subroutine test_split_lines_first_last(error)
        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        character,    parameter :: CR = achar(13)
        character,    parameter :: LF = new_line('A')
        character(*), parameter :: CRLF = CR//LF
        integer, allocatable    :: first(:), last(:)
        
        call split_lines_first_last(CR//LF//'line1'//CR//'line2'//LF//'line3'//CR//LF//'hello', first, last)
        if (.not.(all(first==[3,9,15,22]) .and. all(last==[7,13,19,26]))) then 
            call test_failed(error, "Test split_lines_first_last #1 failed")
            return
        end if

        call split_lines_first_last('single_line', first, last)
        if (.not.(all(first==[1]) .and. all(last==[11]))) then 
            call test_failed(error, "Test split_lines_first_last #2 failed")
            return
        end if

        call split_lines_first_last(CR//LF//CR//LF//'test', first, last)
        if (.not.(all(first == [5]) .and. all(last == [8]))) then 
            call test_failed(error, "Test split_lines_first_last #3 failed")
            return
        end if

        call split_lines_first_last('a'//CR//'b'//LF//'c'//CR//LF//'d', first, last)
        if (.not.(all(first == [1, 3, 5, 8]) .and. all(last == [1, 3, 5, 8]))) then 
            call test_failed(error, "Test split_lines_first_last #4 failed")
            return
        end if

        call split_lines_first_last('', first, last)
        if (.not.(size(first) == 0 .and. size(last) == 0)) then 
            call test_failed(error, "Test split_lines_first_last #5 failed")
            return
        end if
        
        call split_lines_first_last('build.f90'//CRLF//&
                                    'dependency.f90'//CRLF//&
                                    'example.f90'//CRLF//&
                                    'executable.f90'//CRLF//&
                                    'fortran.f90'//CRLF, &
                                    first, last)

        if (.not.(all(first == [1,12,28,41,57]) .and. all(last == [9,25,38,54,67]))) then 
            call test_failed(error, "Test split_lines_first_last #6 failed")
            return
        end if

    end subroutine test_split_lines_first_last    
    
    ! On MS windows, directory listings are printed to files with CR//LF endings. 
    ! Check that the lines can be properly read back from such files.
    subroutine test_dir_with_crlf(error)
        type(error_t), allocatable, intent(out) :: error
        
        character,    parameter :: CR = achar(13)
        character,    parameter :: LF = new_line('A')
        character(*), parameter :: CRLF = CR//LF
        
        character(*), parameter :: test_lines = 'build.f90'//CRLF//&
                                                'dependency.f90'//CRLF//&
                                                'example.f90'//CRLF//&
                                                'executable.f90'//CRLF//&
                                                'fortran.f90'//CRLF
                                               
        type(string_t), allocatable :: lines(:)
        character(len=:), allocatable :: temp_file
        character(256) :: msg
        integer :: unit, i, ios
        
        temp_file = get_temp_filename()
        
        open(newunit=unit,file=temp_file,access='stream',action='write',iostat=ios)
        if (ios/=0) then 
            call test_failed(error, "cannot create temporary file")
            return
        end if
        
        write(unit,iostat=ios) test_lines
        if (ios/=0) then 
            call test_failed(error, "cannot write to temporary file")
            return
        end if
                
        close(unit,iostat=ios)
        if (ios/=0) then 
            call test_failed(error, "cannot close temporary file")
            return
        end if        
        
        lines = read_lines(temp_file) 
        
        if (.not.allocated(lines)) then 
            write(msg, 1) 'no output'
            call test_failed(error, msg)
            return
        end if
        
        if (size(lines)/=5) then 
            write(msg, 1) 'wrong number of lines: expected ',5,', actual ',size(lines)
            call test_failed(error, msg)
            return
        end if
        
        if (lines(1)%s/='build.f90') then 
            call test_failed(error, "Failed reading file with CRLF: at build.f90")
            return
        end if
        if (lines(2)%s/='dependency.f90') then 
            call test_failed(error, "Failed reading file with CRLF: at dependency.f90")
            return
        end if
        if (lines(3)%s/='example.f90') then 
            call test_failed(error, "Failed reading file with CRLF: at example.f90")
            return
        end if
        if (lines(4)%s/='executable.f90') then 
            call test_failed(error, "Failed reading file with CRLF: at executable.f90")
            return
        end if
        if (lines(5)%s/='fortran.f90') then 
            call test_failed(error, "Failed reading file with CRLF: at fortran.f90")
            return
        end if                                
        
        call delete_file(temp_file)
        
        1 format("Failed reading file with CRLF: ",a,:,i0,:,a,:,i0)
        
    end subroutine test_dir_with_crlf

    !> Pin command_program against the real command shapes fpm emits, so it always
    !> returns the invoked program and never a flag/path fragment (which would risk a
    !> false "program not found" abort on a healthy build). Assertions are chosen to
    !> hold under both the POSIX (sh_split) and Windows (ms_split) lexers.
    subroutine test_command_program_standard(error)
        type(error_t), allocatable, intent(out) :: error

        ! The exact forum regression line: a normal gfortran compile -> 'gfortran'
        call check_string(error, command_program( &
            'gfortran -c ./src/first_steps.f90 -Wall -Wextra -fPIC -fmax-errors=1 -g '// &
            '-fcheck=bounds -fcheck=array-temps -fbacktrace -fcoarray=single -fimplicit-none '// &
            '-Werror=implicit-interface -ffree-form -J build/x -Ibuild/x -o build/x/a.o'), 'gfortran')
        if (allocated(error)) return

        call check_string(error, command_program('gcc -c foo.c -o foo.o'), 'gcc')
        if (allocated(error)) return

        call check_string(error, command_program('gfortran foo.o -o app'), 'gfortran')
        if (allocated(error)) return

        call check_string(error, command_program('ar -rs libfoo.a foo.o'), 'ar')
        if (allocated(error)) return

        call check_string(error, command_program('gfortran-mp-15 -c foo.f90'), 'gfortran-mp-15')
        if (allocated(error)) return

        ! Compiler wrapper carrying its own arguments -> the wrapper itself
        call check_string(error, command_program('mpifort -fc=gfortran -c foo.f90'), 'mpifort')
        if (allocated(error)) return

        ! The compiler-id probe shape (redirection appended) -> still the wrapper
        call check_string(error, command_program('mpifort -show > /tmp/out 2>&1'), 'mpifort')
        if (allocated(error)) return

        call check_string(error, command_program('/usr/bin/gfortran -c foo.f90'), '/usr/bin/gfortran')
        if (allocated(error)) return

        ! Quoted path with spaces -> a single, unquoted token (keep_quotes defaults to .false.)
        call check_string(error, command_program('"/opt/my tools/gfortran" -c foo.f90'), '/opt/my tools/gfortran')
        if (allocated(error)) return

        ! Graceful on empty / blank input
        call check_string(error, command_program(''), '')
        if (allocated(error)) return

        call check_string(error, command_program('   '), '')
        if (allocated(error)) return

    end subroutine test_command_program_standard

    !> A program that is absent from PATH must be flagged (this drives the new message).
    subroutine test_command_not_found_missing(error)
        type(error_t), allocatable, intent(out) :: error

        if (.not. command_not_found('a_missing_prog_xyz123 -c foo.f90')) then
            call test_failed(error, &
                "command_not_found should be .true. for a program absent from PATH")
        end if

    end subroutine test_command_not_found_missing

    !> An existing program (here a temp file used as a stand-in, just like a present
    !> compiler or wrapper) must NOT be flagged -> no false abort.
    subroutine test_command_not_found_present(error)
        type(error_t), allocatable, intent(out) :: error

        character(len=:), allocatable :: temp_file
        integer :: unit, ios

        temp_file = get_temp_filename()
        open(newunit=unit, file=temp_file, access='stream', action='write', iostat=ios)
        if (ios /= 0) then
            call test_failed(error, "could not create temp file for present-program test")
            return
        end if
        write(unit, iostat=ios) "x"
        close(unit)

        ! Quote the path so a temp dir containing spaces tokenizes to a single program.
        if (command_not_found('"'//temp_file//'" --version')) then
            call test_failed(error, &
                "command_not_found should be .false. for an existing program path")
        end if

        call delete_file(temp_file)

    end subroutine test_command_not_found_present

    !> getfile reads a whole file, keeping inner CRLF line ends and dropping trailing ones
    subroutine test_getfile(error)
        type(error_t), allocatable, intent(out) :: error

        character(len=*), parameter :: crlf = achar(13)//new_line('a')
        character(len=*), parameter :: expected = 'a = 1'//crlf//'b = 2'
        character(len=:), allocatable :: file, content, message
        integer :: unit, stat
        logical :: exist

        file = get_temp_filename()
        open(newunit=unit, file=file, access='stream', form='unformatted', action='write')
        write(unit) expected//crlf//crlf
        close(unit)

        content = getfile(file, iostat=stat, delete=.true.)
        if (stat /= 0) then
            call test_failed(error, "getfile could not read an existing file")
            return
        end if
        if (len(content) /= len(expected) .or. content /= expected) then
            call test_failed(error, "getfile should keep inner line ends and drop trailing ones")
            return
        end if

        inquire(file=file, exist=exist)
        if (exist) then
            call test_failed(error, "getfile did not delete the file")
            return
        end if

        content = getfile(file, iostat=stat, iomsg=message)
        if (stat == 0 .or. len(message) == 0) then
            call test_failed(error, "getfile should report a missing file")
        end if

    end subroutine test_getfile

    !> delete_file removes a file, and succeeds on a missing one
    subroutine test_delete_file(error)
        type(error_t), allocatable, intent(out) :: error

        character(len=:), allocatable :: file
        integer :: unit, stat
        logical :: exist

        file = get_temp_filename()
        open(newunit=unit, file=file, action='write')
        write(unit, '(a)') 'x'
        close(unit)

        call delete_file(file, stat)
        inquire(file=file, exist=exist)
        if (stat /= 0 .or. exist) then
            call test_failed(error, "delete_file did not delete the file")
            return
        end if

        call delete_file(file, stat)
        if (stat /= 0) then
            call test_failed(error, "delete_file should succeed on a missing file")
        end if

    end subroutine test_delete_file

    !> run() returns a command's exit code, also where execute_command_line
    !> reports the raw wait status (NAG)
    subroutine test_run_exit_status(error)
        type(error_t), allocatable, intent(out) :: error

        integer :: stat
        character(len=12) :: got

        call run("exit 3", echo=.false., verbose=.false., exitstat=stat)
        if (stat /= 3) then
            write(got, '(i0)') stat
            call test_failed(error, "Expected exit status 3, got "//trim(got))
        end if

    end subroutine test_run_exit_status

    subroutine test_glob(error)
        type(error_t), allocatable, intent(out) :: error

        call check_glob(error, "", "*??", .false.)
        if (allocated(error)) return
        ! A '*' must be able to backtrack over repeated characters
        call check_glob(error, "aaabb", "*b", .true.)
        if (allocated(error)) return
        call check_glob(error, "unit_test_test", "*_test", .true.)
        if (allocated(error)) return
        call check_glob(error, "bbbbb", "b*b", .true.)
        if (allocated(error)) return
        call check_glob(error, "bb", "*b", .true.)
        if (allocated(error)) return
        call check_glob(error, "mississippi", "*sip*", .true.)
        if (allocated(error)) return
        call check_glob(error, "abcd", "?b*??", .true.)
        if (allocated(error)) return
        call check_glob(error, "ab", "*?*?*", .true.)
        if (allocated(error)) return
        call check_glob(error, "a12b12", "*12*23", .false.)
        if (allocated(error)) return
        call check_glob(error, "abcd", "?a*??", .false.)
        if (allocated(error)) return
        call check_glob(error, "bLah", "bLaH", .false.)

    end subroutine test_glob

    subroutine check_glob(error, tame, wild, expected)
        type(error_t), allocatable, intent(out) :: error
        character(len=*), intent(in) :: tame, wild
        logical, intent(in) :: expected

        if (glob(tame, wild) .neqv. expected) then
            call test_failed(error, "glob('"//tame//"', '"//wild//"') should be "// &
                & merge("true ", "false", expected))
        end if

    end subroutine check_glob

    subroutine test_get_temp_filename_prefix(error)
        type(error_t), allocatable, intent(out) :: error
        character(:), allocatable :: tempfile

        tempfile = get_temp_filename()

        if (index(basename(tempfile), "fpm-") /= 1) then
        call test_failed(error, &
            "Temporary filename does not start with fpm-: "//tempfile)
        end if

    end subroutine test_get_temp_filename_prefix

end module test_filesystem
