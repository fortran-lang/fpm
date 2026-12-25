!> Tests for the `fpm_git` module
module test_git
    use testsuite, only : new_unittest, unittest_t, error_t, test_failed
    use fpm_environment, only : os_is_unix
    use fpm_filesystem, only : get_temp_filename, join_path, mkdir, os_delete_dir, run
    use fpm_git, only : git_describe
    implicit none
    private

    public :: collect_git

contains

    !> Collect all exported unit tests
    subroutine collect_git(tests)

        !> Collection of tests
        type(unittest_t), allocatable, intent(out) :: tests(:)

        tests = [ &
            & new_unittest("describe-commit", test_describe_commit), &
            & new_unittest("describe-tag", test_describe_tag), &
            & new_unittest("describe-untracked-package", test_describe_untracked), &
            & new_unittest("describe-no-checkout", test_describe_no_checkout) &
            ]

    end subroutine collect_git

    !> The commit is a hash, with the suffix -dirty once a tracked file is modified
    subroutine test_describe_commit(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        character(:), allocatable :: dir, clean, dirty

        call new_checkout(dir, error)
        if (allocated(error)) return

        clean = git_describe(dir)
        call write_file(join_path(dir, "fpm.toml"), 'name = "changed"')
        dirty = git_describe(dir)
        call os_delete_dir(os_is_unix(), dir)

        if (len(clean) < 12 .or. verify(clean, "0123456789abcdef") /= 0) then
            call test_failed(error, "Expected an abbreviated hash, but got '"//clean//"'")
        else if (dirty /= clean//"-dirty") then
            call test_failed(error, "Expected '"//clean//"-dirty', but got '"//dirty//"'")
        end if

    end subroutine test_describe_commit

    !> An annotated tag names the commit, without the characters that a shell would interpret
    subroutine test_describe_tag(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        character(:), allocatable :: dir, commit

        call new_checkout(dir, error)
        if (allocated(error)) return

        call git(dir, 'tag -a -m "Release" "v1.0;echo"', error)
        commit = git_describe(dir)
        call os_delete_dir(os_is_unix(), dir)
        if (allocated(error)) return

        if (commit /= "v1.0_echo") then
            call test_failed(error, "Expected 'v1.0_echo', but got '"//commit//"'")
        end if

    end subroutine test_describe_tag

    !> A package that git does not track has no commit, although its directory is in a checkout
    subroutine test_describe_untracked(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        character(:), allocatable :: dir, commit

        call new_checkout(dir, error)
        if (allocated(error)) return

        call mkdir(join_path(dir, "dependency"), echo=.false.)
        call write_file(join_path(dir, "dependency", "fpm.toml"), 'name = "dependency"')
        commit = git_describe(join_path(dir, "dependency"))
        call os_delete_dir(os_is_unix(), dir)

        if (len(commit) /= 0) then
            call test_failed(error, "Expected no commit for an untracked package, but got '"//commit//"'")
        end if

    end subroutine test_describe_untracked

    !> A package outside a checkout has no commit
    subroutine test_describe_no_checkout(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        character(:), allocatable :: dir, commit

        dir = get_temp_filename()
        call mkdir(dir, echo=.false.)
        call write_file(join_path(dir, "fpm.toml"), 'name = "package"')
        commit = git_describe(dir)
        call os_delete_dir(os_is_unix(), dir)

        if (len(commit) /= 0) then
            call test_failed(error, "Expected no commit outside a checkout, but got '"//commit//"'")
        end if

    end subroutine test_describe_no_checkout

    !> Create a git checkout with one commit that contains a package manifest
    subroutine new_checkout(dir, error)

        !> Directory of the checkout
        character(:), allocatable, intent(out) :: dir

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        dir = get_temp_filename()
        call mkdir(dir, echo=.false.)
        call write_file(join_path(dir, "fpm.toml"), 'name = "package"')
        call git(dir, "init -q", error)
        if (.not.allocated(error)) call git(dir, "add fpm.toml", error)
        if (.not.allocated(error)) call git(dir, "commit -q -m Initial", error)
        if (allocated(error)) call os_delete_dir(os_is_unix(), dir)

    end subroutine new_checkout

    !> Run a git command in `dir`, independently of the user's git configuration
    subroutine git(dir, args, error)
        character(*), intent(in) :: dir, args
        type(error_t), allocatable, intent(out) :: error

        integer :: stat

        call run('git -C "'//dir//'" -c user.name=fpm -c user.email=fpm@example.com '// &
            & '-c commit.gpgsign=false -c tag.gpgsign=false '//args, &
            & echo=.false., exitstat=stat, verbose=.false.)
        if (stat /= 0) call test_failed(error, "Could not run git "//args)

    end subroutine git

    !> Write a file with one line
    subroutine write_file(path, line)
        character(*), intent(in) :: path, line

        integer :: unit

        open(newunit=unit, file=path, status="replace", action="write")
        write(unit, '(a)') line
        close(unit)

    end subroutine write_file

end module test_git
