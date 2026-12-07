! Copyright (c) 2026, The Regents of the University of California
! Terms of use are as specified in src/fpm/find/LICENSE.txt
!> Tests for the fpm_find package search types (indexed_package_t, package_index_t).
!> All test data is in-memory; no network access required.
!> Adapted from berkeleylab/fpm-find test/test-fpm-find.F90.
module test_find
    use testsuite,         only : new_unittest, unittest_t, error_t, test_failed
    use fpm_strings,       only : string_t
    use fpm_find_indexed_package, only : indexed_package_t
    use fpm_find_package_index,   only : package_index_t
    use fpm_cmd_find,             only : minutes_since_epoch
    implicit none
    private
    public :: collect_find

    ! ---------------------------------------------------------------------------
    ! Shared fixture data (parameter arrays of string_t are not allowed, so we
    ! build them inside each test via a helper).
    ! ---------------------------------------------------------------------------

contains

    subroutine collect_find(testsuite)
        type(unittest_t), allocatable, intent(out) :: testsuite(:)
        testsuite = [ &
            new_unittest("find-all-fields",        test_find_all_fields), &
            new_unittest("find-url-case-sensitive", test_find_url_case_sensitive), &
            new_unittest("find-name-only",          test_find_name_only), &
            new_unittest("find-nothing",            test_find_nothing), &
            new_unittest("find-two-matches",        test_find_two_matches), &
            new_unittest("find-cache-clock",        test_find_cache_clock) &
        ]
    end subroutine

    ! ---------------------------------------------------------------------------
    ! Test: search all fields (no --name, no --url flags) finds the right entry
    ! ---------------------------------------------------------------------------
    subroutine test_find_all_fields(error)
        type(error_t), allocatable, intent(out) :: error
        type(package_index_t) :: index
        type(indexed_package_t), allocatable :: results(:)
        type(indexed_package_t) :: expected
        index = build_berkeley_index()
        results = index%find("formal", search_name=.false., search_url=.false., case_sensitive=.false.)
        if (size(results) /= 1) then
            call test_failed(error, "expected 1 result for all-fields search 'formal', got " // &
                to_str(size(results))); return
        end if
        expected = indexed_package_t(formal_entry())
        if (results(1)%as_text() /= expected%as_text()) &
            call test_failed(error, "all-fields search 'formal': wrong package returned")
    end subroutine

    ! ---------------------------------------------------------------------------
    ! Test: case-sensitive URL search
    ! ---------------------------------------------------------------------------
    subroutine test_find_url_case_sensitive(error)
        type(error_t), allocatable, intent(out) :: error
        type(package_index_t) :: index
        type(indexed_package_t), allocatable :: results(:)
        type(indexed_package_t) :: expected
        index = build_berkeley_index()
        results = index%find("BerkeleyLab", search_name=.false., search_url=.true., case_sensitive=.true.)
        if (size(results) /= 1) then
            call test_failed(error, "expected 1 result for case-sensitive URL search 'BerkeleyLab', got " // &
                to_str(size(results))); return
        end if
        expected = indexed_package_t(fiats_entry())
        if (results(1)%as_text() /= expected%as_text()) &
            call test_failed(error, "case-sensitive URL search 'BerkeleyLab': wrong package returned")
    end subroutine

    ! ---------------------------------------------------------------------------
    ! Test: name-only search
    ! ---------------------------------------------------------------------------
    subroutine test_find_name_only(error)
        type(error_t), allocatable, intent(out) :: error
        type(package_index_t) :: index
        type(indexed_package_t), allocatable :: results(:)
        type(indexed_package_t) :: expected
        index = build_berkeley_index()
        results = index%find("caffeine", search_name=.true., search_url=.false., case_sensitive=.false.)
        if (size(results) /= 1) then
            call test_failed(error, "expected 1 result for name search 'caffeine', got " // &
                to_str(size(results))); return
        end if
        expected = indexed_package_t(caffeine_entry())
        if (results(1)%as_text() /= expected%as_text()) &
            call test_failed(error, "name search 'caffeine': wrong package returned")
    end subroutine

    ! ---------------------------------------------------------------------------
    ! Test: search returns nothing for an unlisted term
    ! ---------------------------------------------------------------------------
    subroutine test_find_nothing(error)
        type(error_t), allocatable, intent(out) :: error
        type(package_index_t) :: index
        type(indexed_package_t), allocatable :: results(:)
        index = build_berkeley_index()
        results = index%find("nonexistent", search_name=.true., search_url=.false., case_sensitive=.false.)
        if (size(results) /= 0) &
            call test_failed(error, "expected 0 results for 'nonexistent', got " // to_str(size(results)))
    end subroutine

    ! ---------------------------------------------------------------------------
    ! Test: search term that matches two packages
    ! ---------------------------------------------------------------------------
    subroutine test_find_two_matches(error)
        type(error_t), allocatable, intent(out) :: error
        type(package_index_t) :: index
        type(indexed_package_t), allocatable :: results(:)
        type(indexed_package_t) :: expected_julienne, expected_assert
        index = build_berkeley_index()
        ! "assert" appears in both julienne's description and the assert package's name
        results = index%find("assert", search_name=.false., search_url=.false., case_sensitive=.false.)
        if (size(results) /= 2) then
            call test_failed(error, "expected 2 results for 'assert', got " // to_str(size(results))); return
        end if
        expected_julienne = indexed_package_t(julienne_entry())
        expected_assert   = indexed_package_t(assert_entry())
        if (results(1)%as_text() /= expected_julienne%as_text()) then
            call test_failed(error, "'assert' two-match: first result wrong"); return
        end if
        if (results(2)%as_text() /= expected_assert%as_text()) &
            call test_failed(error, "'assert' two-match: second result wrong")
    end subroutine

    ! ---------------------------------------------------------------------------
    ! Test: the clock that decides whether the cached index is out of date
    ! ---------------------------------------------------------------------------
    subroutine test_find_cache_clock(error)
        type(error_t), allocatable, intent(out) :: error
        ! date_and_time values: year, month, day, UTC offset (min), hour, minute, second, ms
        if (minutes_since_epoch([1970, 1, 1, 0, 0, 0, 0, 0]) /= 0) then
            call test_failed(error, "1970-01-01 00:00 UTC is not minute 0"); return
        end if
        if (minutes_since_epoch([2000, 3, 1, 0, 0, 0, 0, 0]) /= 11017*24*60) then
            call test_failed(error, "2000-03-01 00:00 UTC is not day 11017"); return
        end if
        if (minutes_since_epoch([2024, 3, 1, 0, 0, 0, 0, 0]) &
            - minutes_since_epoch([2024, 2, 29, 0, 23, 59, 0, 0]) /= 1) then
            call test_failed(error, "leap day 2024-02-29 23:59 is not one minute before March"); return
        end if
        if (minutes_since_epoch([2026, 12, 7, 60, 10, 30, 0, 0]) &
            /= minutes_since_epoch([2026, 12, 7, 0, 9, 30, 0, 0])) &
            call test_failed(error, "10:30 at UTC+1 is not 09:30 UTC")
    end subroutine

    ! ---------------------------------------------------------------------------
    ! Fixture helpers
    ! ---------------------------------------------------------------------------

    function build_berkeley_index() result(index)
        type(package_index_t) :: index
        type(string_t), allocatable :: all_lines(:)
        all_lines = [ &
            string_t("# File Header"), &
            string_t("#"), &
            formal_entry(), &
            string_t(""), &
            string_t("# Section Header"), &
            julienne_entry(), &
            string_t(""), &
            assert_entry(), &
            fiats_entry(), &
            string_t(""), &
            caffeine_entry() &
        ]
        index = package_index_t(all_lines)
    end function

    function formal_entry() result(lines)
        type(string_t), allocatable :: lines(:)
        lines = [ &
            string_t("- name: formal"), &
            string_t("  github: berkeleylab/formal"), &
            string_t("  description: Formulaic mimetic abstraction language"), &
            string_t("  categories: numerical"), &
            string_t("  tags: partial-differential-equations domain-specific-language mimetic-discretizations"), &
            string_t("  license: BSD"), &
            string_t("  version: 0.3.0") &
        ]
    end function

    function julienne_entry() result(lines)
        type(string_t), allocatable :: lines(:)
        lines = [ &
            string_t("- name: julienne"), &
            string_t("  github: berkeleylab/julienne"), &
            string_t("  description: A correctness-checking framework supporting expressive idioms " // &
                     "for writing assertions and tests"), &
            string_t("  categories: testing"), &
            string_t("  tags: unit-testing assertions pure-procedure-diagnostic-output"), &
            string_t("  version: 3.4.1") &
        ]
    end function

    function assert_entry() result(lines)
        type(string_t), allocatable :: lines(:)
        lines = [ &
            string_t("- name: assert"), &
            string_t("  url: https://github.com/berkeleylab/assert"), &
            string_t("  description: A library for the run-time checking of program invariants"), &
            string_t("  categories: testing"), &
            string_t("  tags: programming-utilities learning high-performance-computing"), &
            string_t("  license: BSD") &
        ]
    end function

    function fiats_entry() result(lines)
        type(string_t), allocatable :: lines(:)
        lines = [ &
            string_t("- name : fiats"), &
            string_t("  description : A deep learning library for high-performance computing in modern Fortran"), &
            string_t("  categories : numerical"), &
            string_t("  tags : machine-learning deep-learning high-performance-computing"), &
            string_t("  url : https://github.com/BerkeleyLab/fiats") &
        ]
    end function

    function caffeine_entry() result(lines)
        type(string_t), allocatable :: lines(:)
        lines = [ &
            string_t("- name: caffeine"), &
            string_t("  github: berkeleylab/caffeine"), &
            string_t("  description: CoArray Fortran Framework of Efficient Interfaces to Network Environments"), &
            string_t("  categories: compiler"), &
            string_t("  tags: parallel-runtime-library prif llvm-flang lfortran gasnet") &
        ]
    end function

    function to_str(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=20) :: buf
        write(buf, '(i0)') i
        s = trim(buf)
    end function

end module test_find
