!> Test implementation of version data type
module test_versioning
    use testsuite, only : new_unittest, unittest_t, error_t, test_failed
    use fpm_versioning
    use fpm_release, only: fpm_version
    implicit none
    private

    public :: collect_versioning


contains


    !> Collect all exported unit tests
    subroutine collect_versioning(tests)

        !> Collection of tests
        type(unittest_t), allocatable, intent(out) :: tests(:)

        tests = [ &
            & new_unittest("fpm-version", test_fpm_version), &        
            & new_unittest("valid-version", test_valid_version), &
            & new_unittest("valid-equals", test_valid_equals), &
            & new_unittest("valid-notequals", test_valid_notequals), &
            & new_unittest("valid-compare", test_valid_compare), &
            & new_unittest("valid-match", test_valid_match), &
            & new_unittest("valid-string", test_valid_string), &
            & new_unittest("valid-prerelease", test_valid_prerelease), &
            & new_unittest("prerelease-order", test_prerelease_order), &
            & new_unittest("prerelease-match", test_prerelease_match), &
            & new_unittest("build-metadata", test_build_metadata), &
            & new_unittest("invalid-empty", test_invalid_empty, should_fail=.true.), &
            & new_unittest("invalid-version1", test_invalid_version1, should_fail=.true.), &
            & new_unittest("invalid-version2", test_invalid_version2, should_fail=.true.), &
            & new_unittest("invalid-version3", test_invalid_version3, should_fail=.true.), &
            & new_unittest("invalid-overflow", test_invalid_overflow, should_fail=.true.), &
            & new_unittest("invalid-suffixes", test_invalid_suffixes)]

    end subroutine collect_versioning

    !> Test fpm self-version query
    subroutine test_fpm_version(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(version_t) :: self_version

        self_version = fpm_version()

    end subroutine test_fpm_version

    !> Read valid version strings
    subroutine test_valid_version(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(version_t) :: version

        call new_version(version, "8.9.0", error)
        if (allocated(error)) return

        call new_version(version, "2020.10.003", error)

    end subroutine test_valid_version


    !> Compare versions for equality
    subroutine test_valid_equals(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(version_t) :: v1, v2
        type(version_t) :: varray(4)

        call new_version(v1, [1, 2, 0])
        call new_version(v2, [1, 2])

        if (.not. v1 == v2) then
           call test_failed(error, "Version comparison failed")
           return
        end if

        if (.not. v2 == v1) then
           call test_failed(error, "Version comparison failed")
           return
        end if

        call new_version(v1, [0, 9, 0])
        call new_version(v2, [0, 9])

        if (.not. v1==v2) then
           call test_failed(error, "Version comparison failed")
           return
        end if

        if (.not. v2==v1) then
           call test_failed(error, "Version comparison failed")
           return
        end if

        call new_version(v1, [2020])
        call new_version(v2, [2020, 0])

        if (.not. v1 == v2) then
           call test_failed(error, "Version comparison failed")
           return
        end if

        if (.not. v2 == v1) then
           call test_failed(error, "Version comparison failed")
           return
        end if

        call new_version(v1, [20, 1])
        call new_version(varray(1), [19])
        call new_version(varray(2), [18, 2])
        call new_version(varray(3), [20, 1])
        call new_version(varray(4), [1, 3, 1])

        if (.not. any(v1 == varray)) then
           call test_failed(error, "Version comparison failed")
           return
        end if

    end subroutine test_valid_equals


    !> Compare versions for mismatch
    subroutine test_valid_notequals(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(version_t) :: v1, v2
        type(version_t) :: varray(4)

        call new_version(v1, [2020, 3, 1])
        call new_version(v2, [2020, 3])

        if (.not. v1 /= v2) then
           call test_failed(error, "Version comparison failed")
           return
        end if

        if (.not. v2 /= v1) then
           call test_failed(error, "Version comparison failed")
           return
        end if

        call new_version(v1, [0, 9, 1])
        call new_version(v2, [0, 9])

        if (.not. v1/=v2) then
           call test_failed(error, "Version comparison failed")
           return
        end if

        if (.not. v2/=v1) then
           call test_failed(error, "Version comparison failed")
           return
        end if

        call new_version(v1, [2020])
        call new_version(v2, [0, 2020])

        if (.not. v2 /= v1) then
           call test_failed(error, "Version comparison failed")
           return
        end if

        if (.not. v1 /= v2) then
           call test_failed(error, "Version comparison failed")
           return
        end if

        call new_version(v1, [20, 1])
        call new_version(varray(1), [19])
        call new_version(varray(2), [18, 2])
        call new_version(varray(3), [18, 1])
        call new_version(varray(4), [1, 3, 1])

        if (.not. any(v1 /= varray)) then
           call test_failed(error, "Version comparison failed")
           return
        end if

    end subroutine test_valid_notequals


    !> Relative comparison of versions
    subroutine test_valid_compare(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(version_t) :: v1, v2
        type(version_t) :: varray(4)

        call new_version(v1, [10])
        call new_version(v2, [1])

        if (.not. v1 > v2) then
           call test_failed(error, "Version comparison failed (gt)")
           return
        end if

        if (.not. v1 >= v2) then
           call test_failed(error, "Version comparison failed (ge)")
           return
        end if

        if (.not. v2 < v1) then
           call test_failed(error, "Version comparison failed (lt)")
           return
        end if

        if (.not. v2 <= v1) then
           call test_failed(error, "Version comparison failed (le)")
           return
        end if

        call new_version(v1, [1, 0, 8])
        call new_version(v2, [1, 0])

        if (.not. v1 > v2) then
           call test_failed(error, "Version comparison failed (gt)")
           return
        end if

        if (.not. v1 >= v2) then
           call test_failed(error, "Version comparison failed (ge)")
           return
        end if

        if (.not. v2 < v1) then
           call test_failed(error, "Version comparison failed (lt)")
           return
        end if

        if (.not. v2 <= v1) then
           call test_failed(error, "Version comparison failed (le)")
           return
        end if

        call new_version(v1, [1, 2])
        call new_version(v2, [1, 2, 0])

        if (v1 > v2) then
           call test_failed(error, "Version comparison failed (gt)")
           return
        end if

        if (.not. v1 >= v2) then
           call test_failed(error, "Version comparison failed (ge)")
           return
        end if

        if (v2 < v1) then
           call test_failed(error, "Version comparison failed (lt)")
           return
        end if

        if (.not. v2 <= v1) then
           call test_failed(error, "Version comparison failed (le)")
           return
        end if

        call new_version(v1, [20, 1])
        call new_version(varray(1), [19])
        call new_version(varray(2), [18, 2])
        call new_version(varray(3), [18, 1])
        call new_version(varray(4), [1, 3, 1])

        if (.not. all(v1 > varray)) then
           call test_failed(error, "Version comparison failed (gt)")
           return
        end if

        call new_version(v1, [1, 2, 3])
        call new_version(v2, [2, 0, 0])

        if (v1 > v2) then
            call test_failed(error, "Version comparison failed (gt)")
            return
        end if

        if (v1 >= v2) then
            call test_failed(error, "Version comparison failed (ge)")
            return
        end if

        if (v2 < v1) then
            call test_failed(error, "Version comparison failed (lt)")
            return
        end if

        if (v2 <= v1) then
            call test_failed(error, "Version comparison failed (le)")
            return
        end if

        call new_version(v1, [1, 2, 3])
        call new_version(v2, [1, 0, 4])

        if (v2 > v1) then
            call test_failed(error, "Version comparison failed (gt)")
            return
        end if

        if (v2 >= v1) then
            call test_failed(error, "Version comparison failed (ge)")
            return
        end if

        if (v1 < v2) then
            call test_failed(error, "Version comparison failed (lt)")
            return
        end if

        if (v1 <= v2) then
            call test_failed(error, "Version comparison failed (le)")
            return
        end if

        call new_version(v1, [1, 0, 8])
        call new_version(v2, [1])

        if (.not. v1 > v2) then
           call test_failed(error, "Version comparison failed (gt)")
           return
        end if

        if (.not. v1 >= v2) then
           call test_failed(error, "Version comparison failed (ge)")
           return
        end if

        if (.not. v2 < v1) then
           call test_failed(error, "Version comparison failed (lt)")
           return
        end if

        if (.not. v2 <= v1) then
           call test_failed(error, "Version comparison failed (le)")
           return
        end if

        call new_version(v1, [1])
        call new_version(v2, [1, 0, 8])

        if (v1 > v2) then
           call test_failed(error, "Version comparison failed (gt)")
           return
        end if

        if (v1 >= v2) then
           call test_failed(error, "Version comparison failed (ge)")
           return
        end if

        if (v2 < v1) then
           call test_failed(error, "Version comparison failed (lt)")
           return
        end if

        if (v2 <= v1) then
           call test_failed(error, "Version comparison failed (le)")
           return
        end if

    end subroutine test_valid_compare


    !> Semantic version matching
    subroutine test_valid_match(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(version_t) :: v1, v2

        call new_version(v1, [1, 1, 0])
        call new_version(v2, [1])

        if (.not. (v1 .match. v2)) then
           call test_failed(error, "Version comparison failed (match)")
           return
        end if

        if (v2 .match. v1) then
           call test_failed(error, "Version comparison failed (match)")
           return
        end if

        call new_version(v1, [0, 5, 8])
        call new_version(v2, [0, 5])

        if (.not. (v1 .match. v2)) then
           call test_failed(error, "Version comparison failed (match)")
           return
        end if

        if (v2 .match. v1) then
           call test_failed(error, "Version comparison failed (match)")
           return
        end if

        call new_version(v1, [1, 2])
        call new_version(v2, [1, 2, 0])

        if (.not. (v1 .match. v2)) then
           call test_failed(error, "Version comparison failed (match)")
           return
        end if

        if (.not. (v2 .match. v1)) then
           call test_failed(error, "Version comparison failed (match)")
           return
        end if

    end subroutine test_valid_match


    !> Test if version string is preserved
    subroutine test_valid_string(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        character(len=*), parameter :: str_in = "20.1.100"
        type(version_t) :: version

        call new_version(version, str_in, error)
        if (allocated(error)) return

        if (str_in /= version%s()) then
           call test_failed(error, "Expected "//str_in//" but got "//version%s())
        end if

    end subroutine test_valid_string


    !> Versions with pre-release identifiers and build metadata are read and preserved
    subroutine test_valid_prerelease(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        character(len=*), parameter :: versions(*) = [character(len=32) :: &
            & "1.0.0-alpha", "4.0.0-alpha.1", "1.0.0-0.3.7", "1.0.0-x.7.z.92", &
            & "1.0.0-x-y-z.--", "1.0.0-alpha+001", "1.0.0-beta+exp.sha.5114f85", "2.1-rc.1", &
            & "1.0.0+20130313144700", "0.1.0+dev", "1.0.0+a-b"]
        type(version_t) :: version
        integer :: ii

        ! The first eight versions are pre-releases
        do ii = 1, size(versions)
            call new_version(version, trim(versions(ii)), error)
            if (allocated(error)) return

            if (version%s() /= trim(versions(ii))) then
                call test_failed(error, "Expected "//trim(versions(ii))//" but got "//version%s())
                return
            end if

            if (version%is_prerelease() .neqv. ii <= 8) then
                call test_failed(error, "Wrong pre-release status for "//trim(versions(ii)))
                return
            end if
        end do

    end subroutine test_valid_prerelease


    !> Pre-releases are ordered as in section 11 of the semantic versioning specification
    subroutine test_prerelease_order(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        !> In increasing order
        character(len=*), parameter :: versions(*) = [character(len=32) :: &
            & "0.9.9", "1.0.0-1", "1.0.0-9", "1.0.0-10", "1.0.0-20261224120000", "1.0.0-alpha", &
            & "1.0.0-alpha.1", "1.0.0-alpha.beta", "1.0.0-beta", "1.0.0-beta.2", &
            & "1.0.0-beta.11", "1.0.0-rc.1", "1.0.0", "1.0.1-alpha", "1.0.1"]
        type(version_t) :: v1, v2
        integer :: ii, jj

        do ii = 1, size(versions)
            call new_version(v1, trim(versions(ii)), error)
            if (allocated(error)) return
            do jj = 1, size(versions)
                call new_version(v2, trim(versions(jj)), error)
                if (allocated(error)) return

                if (any([v1 < v2, v1 > v2, v1 == v2, v1 /= v2, v1 <= v2, v1 >= v2] .neqv. &
                    & [ii < jj, ii > jj, ii == jj, ii /= jj, ii <= jj, ii >= jj])) then
                    call test_failed(error, "Wrong order of "//v1%s()//" and "//v2%s())
                    return
                end if
            end do
        end do

    end subroutine test_prerelease_order


    !> A pre-release of the next version does not match a constraint on the current one
    subroutine test_prerelease_match(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(version_t) :: v1, v2

        call new_version(v2, "1.0", error)
        if (allocated(error)) return

        call new_version(v1, "1.0.5-alpha", error)
        if (allocated(error)) return
        if (.not. (v1 .match. v2)) then
            call test_failed(error, "Expected 1.0.5-alpha to match 1.0")
            return
        end if

        call new_version(v1, "1.1.0-alpha", error)
        if (allocated(error)) return
        if (v1 .match. v2) then
            call test_failed(error, "Expected 1.1.0-alpha not to match 1.0")
            return
        end if

        call new_version(v1, "1.0.0-alpha", error)
        if (allocated(error)) return
        if (v1 .match. v2) then
            call test_failed(error, "Expected 1.0.0-alpha not to match 1.0")
        end if

    end subroutine test_prerelease_match


    !> Build metadata does not affect the order, but tells two versions apart
    subroutine test_build_metadata(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(version_t) :: v1, v2, v3

        call new_version(v1, "1.0.0+1", error)
        if (allocated(error)) return
        call new_version(v2, "1.0.0+2", error)
        if (allocated(error)) return
        call new_version(v3, "1.0+1", error)
        if (allocated(error)) return

        if (v1 > v2 .or. v1 < v2) then
            call test_failed(error, "Build metadata should not affect the order of versions")
            return
        end if

        if (v1 == v2 .or. .not.(v1 /= v2)) then
            call test_failed(error, "Versions with different build metadata should not be equal")
            return
        end if

        if (v1 /= v3) then
            call test_failed(error, "Expected 1.0.0+1 and 1.0+1 to be equal")
        end if

    end subroutine test_build_metadata


    !> Empty string does not represent a version
    subroutine test_invalid_empty(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(version_t) :: version

        call new_version(version, "", error)

    end subroutine test_invalid_empty


    !> Version is invalid with trailing dots
    subroutine test_invalid_version1(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(version_t) :: version

        call new_version(version, "1.", error)

    end subroutine test_invalid_version1


    !> Version is invalid with multiple dots
    subroutine test_invalid_version2(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(version_t) :: version

        call new_version(version, "1..1", error)

    end subroutine test_invalid_version2


    !> Version is invalid if it is not a version
    subroutine test_invalid_version3(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(version_t) :: version

        call new_version(version, "one", error)

    end subroutine test_invalid_version3


    !> Check if overflows of the internal size constraint are handled gracefully
    subroutine test_invalid_overflow(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        type(version_t) :: version

        call new_version(version, "0.0.0.0.0.0.0.0.0.0.0.0.0.0.0.0.0.0.0", error)

    end subroutine test_invalid_overflow


    !> Invalid pre-release identifiers and build metadata are rejected
    subroutine test_invalid_suffixes(error)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        character(len=*), parameter :: versions(*) = [character(len=32) :: &
            & "1.0.0-", "1.0.0+", "1.0.0-+dev", "1.0.0-alpha.", "1.0.0-.alpha", "1.0.0-a..b", &
            & "1.0.0-alpha_1", "1.0.0-01", "1.0.0-alpha.00", "1.0.0+a+b", "1.0.0+a..b", &
            & "1.0.-alpha", "-alpha", "+dev", "1.0.0.0-alpha", "0.4.3a1"]
        type(version_t) :: version
        integer :: ii

        do ii = 1, size(versions)
            call new_version(version, trim(versions(ii)), error)
            if (.not.allocated(error)) then
                call test_failed(error, "Expected "//trim(versions(ii))//" to be rejected")
                return
            end if
            deallocate(error)
        end do

    end subroutine test_invalid_suffixes


end module test_versioning
