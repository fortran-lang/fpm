!> Implementation of versioning data for comparing packages
module fpm_versioning
    use fpm_error, only : error_t, syntax_error
    use fpm_strings, only: string_t
    use regex_module, only: regex
    implicit none
    private

    public :: version_t, new_version
    public :: regex_version_from_text


    type :: version_t
        private

        !> Version numbers found
        integer, allocatable :: num(:)

        !> Pre-release identifiers, "alpha.1" in "1.0.0-alpha.1"
        character(len=:), allocatable :: prerelease

        !> Build metadata, "dev" in "1.0.0+dev"
        character(len=:), allocatable :: build

    contains

        generic :: operator(==) => equals
        procedure, private :: equals

        generic :: operator(/=) => not_equals
        procedure, private :: not_equals

        generic :: operator(>) => greater
        procedure, private :: greater

        generic :: operator(<) => less
        procedure, private :: less

        generic :: operator(>=) => greater_equals
        procedure, private :: greater_equals

        generic :: operator(<=) => less_equals
        procedure, private :: less_equals

        !> Compare a version against a version constraint (x.x.0 <= v < x.x.HUGE)
        generic :: operator(.match.) => match
        procedure, private :: match

        !> Whether the version has pre-release identifiers
        procedure :: is_prerelease

        !> Create a printable string from a version data type
        procedure :: s

    end type version_t


    !> Arbitrary internal limit of the version parser
    integer, parameter :: max_limit = 3

    character(len=*), parameter :: digit_chars = '0123456789'

    !> Characters allowed in pre-release and build identifiers
    character(len=*), parameter :: identifier_chars = digit_chars// &
        & 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz-'


    interface new_version
        module procedure :: new_version_from_string
        module procedure :: new_version_from_int
    end interface new_version


contains


    !> Create a new version from a string
    subroutine new_version_from_int(self, num)

        !> Instance of the versioning data
        type(version_t), intent(out) :: self

        !> Subversion numbers to define version data
        integer, intent(in) :: num(:)

        self%num = num

    end subroutine new_version_from_int


    !> Create a new version from a string: up to three numbers, optionally followed by
    !> pre-release identifiers and build metadata as in semantic versioning (https://semver.org)
    subroutine new_version_from_string(self, string, error)

        !> Instance of the versioning data
        type(version_t), intent(out) :: self

        !> String describing the version information
        character(len=*), intent(in) :: string

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        integer :: istart, iend, stat, nn
        integer :: ncore, ipre, ibuild
        integer :: num(max_limit)
        logical :: is_number

        ! Positions of the "-" and "+" that end the version numbers
        ibuild = index(string, '+')
        if (ibuild == 0) ibuild = len(string) + 1
        ipre = index(string(:ibuild-1), '-')
        if (ipre == 0) ipre = ibuild
        ncore = ipre - 1

        nn = 0
        iend = 0
        istart = 0
        is_number = .false.

        do while(iend < ncore)
            call next(string, ncore, istart, iend, is_number, error)
            if (allocated(error)) exit
            if (is_number) then
                if (nn >= max_limit) then
                    call token_error(error, string, istart, iend, &
                        & "Too many subversions found")
                    exit
                end if
                nn = nn + 1
                read(string(istart:iend), *, iostat=stat) num(nn)
                if (stat /= 0) then
                    call token_error(error, string, istart, iend, &
                        & "Failed to parse version number")
                    exit
                end if
            end if
        end do
        if (allocated(error)) return
        if (.not.is_number) then
            call token_error(error, string, istart, iend, &
                & "Expected version number, but no characters are left")
            return
        end if

        if (ipre < ibuild) then
            call check_identifiers(string, ipre + 1, ibuild - 1, .true., error)
            if (allocated(error)) return
        end if
        if (ibuild <= len(string)) then
            call check_identifiers(string, ibuild + 1, len(string), .false., error)
            if (allocated(error)) return
        end if

        call new_version(self, num(:nn))
        if (ipre < ibuild) self%prerelease = string(ipre+1:ibuild-1)
        if (ibuild <= len(string)) self%build = string(ibuild+1:)

    end subroutine new_version_from_string


    !> Check the dot-separated identifiers in string(istart:iend)
    subroutine check_identifiers(string, istart, iend, prerelease, error)

        !> String describing the version information
        character(len=*), intent(in) :: string

        !> First and last character of the identifiers
        integer, intent(in) :: istart, iend

        !> Pre-release identifiers, where numbers must not have leading zeros
        logical, intent(in) :: prerelease

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        integer :: first, last, invalid

        first = istart
        do
            last = identifier_end(string(:iend), first)
            if (last < first) then
                call token_error(error, string, first, first, &
                    & "Expected an identifier in version number")
                return
            end if
            invalid = verify(string(first:last), identifier_chars)
            if (invalid > 0) then
                call token_error(error, string, first + invalid - 1, first + invalid - 1, &
                    & "Invalid character in version number")
                return
            end if
            if (prerelease .and. last > first .and. string(first:first) == '0' &
                & .and. is_numeric(string(first:last))) then
                call token_error(error, string, first, last, &
                    & "Leading zero in pre-release version number")
                return
            end if
            if (last >= iend) return
            first = last + 2
        end do

    end subroutine check_identifiers


    !> Last character of the dot-separated identifier that starts at first
    pure integer function identifier_end(string, first) result(last)

        !> Dot-separated identifiers
        character(len=*), intent(in) :: string

        !> First character of the identifier
        integer, intent(in) :: first

        last = index(string(first:), '.')
        if (last == 0) then
            last = len(string)
        else
            last = first + last - 2
        end if

    end function identifier_end


    !> Whether an identifier only has digits
    pure logical function is_numeric(identifier)

        !> Pre-release identifier
        character(len=*), intent(in) :: identifier

        is_numeric = verify(identifier, digit_chars) == 0

    end function is_numeric


    !> Tokenize a version string
    subroutine next(string, nn, istart, iend, is_number, error)

        !> String describing the version information
        character(len=*), intent(in) :: string

        !> Length of the leading part of the string to tokenize
        integer, intent(in) :: nn

        !> Start of last token, start of next token on exit
        integer, intent(inout) :: istart

        !> End of last token on entry, end of next token on exit
        integer, intent(inout) :: iend

        !> Token produced is a number
        logical, intent(inout) :: is_number

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        integer :: ii
        logical :: was_number
        character :: tok

        was_number = is_number

        if (iend >= nn) then
            istart = nn
            iend = nn
            return
        end if

        ii = min(iend + 1, nn)
        tok = string(ii:ii)

        is_number = tok /= '.'
        if (is_number .eqv. was_number) then
            call token_error(error, string, istart, ii, &
                & "Unexpected token found")
            return
        end if

        if (.not.is_number) then
            is_number = .false.
            istart = ii
            iend = ii
            return
        end if

        istart = ii
        do ii = min(iend + 1, nn), nn
            tok = string(ii:ii)
            select case(tok)
            case default
                call token_error(error, string, istart, ii, &
                    & "Invalid character in version number")
                exit
            case('.')
                exit
            case('0', '1', '2', '3', '4', '5', '6', '7', '8', '9')
                iend = ii
                cycle
            end select
        end do

    end subroutine next


    !> Create an error on an invalid token, provide some visual context as well
    subroutine token_error(error, string, istart, iend, message)

        !> Error handling
        type(error_t), allocatable, intent(out) :: error

        !> String describing the version information
        character(len=*), intent(in) :: string

        !> Start of last token, start of next token on exit
        integer, intent(in) :: istart

        !> End of last token on entry, end of next token on exit
        integer, intent(in) :: iend

        !> Error message
        character(len=*), intent(in) :: message

        character(len=*), parameter :: nl = new_line('a')

        allocate(error)
        error%message = message // nl // "  | " // string // nl // &
            & "  |" // repeat('-', istart) // repeat('^', iend - istart + 1)

    end subroutine token_error


    pure function s(self) result(string)

        !> Version number
        class(version_t), intent(in) :: self

        !> Character representation of the version
        character(len=:), allocatable :: string

        integer, parameter :: buffersize = 64
        character(len=buffersize) :: buffer
        integer :: ii

        do ii = 1, ndigits(self)
            if (allocated(string)) then
                write(buffer, '(".", i0)') self%num(ii)
                string = string // trim(buffer)
            else
                write(buffer, '(i0)') self%num(ii)
                string = trim(buffer)
            end if
        end do

        if (.not.allocated(string)) then
            string = '0'
        end if

        if (allocated(self%prerelease)) string = string // '-' // self%prerelease
        if (allocated(self%build)) string = string // '+' // self%build

    end function s


    !> Whether the version has pre-release identifiers
    elemental logical function is_prerelease(self)

        !> Version number
        class(version_t), intent(in) :: self

        is_prerelease = allocated(self%prerelease)

    end function is_prerelease


    !> Check two version numbers for equality. Build metadata does not affect the order of
    !> two versions, but versions with different build metadata are not equal.
    elemental function equals(lhs, rhs) result(is_equal)

        !> First version number
        class(version_t), intent(in) :: lhs

        !> Second version number
        class(version_t), intent(in) :: rhs

        !> Version match
        logical :: is_equal

        is_equal = .not.(lhs > rhs)
        if (is_equal) then
            is_equal = .not.(rhs > lhs)
        end if
        if (is_equal) then
            is_equal = allocated(lhs%build) .eqv. allocated(rhs%build)
        end if
        if (is_equal .and. allocated(lhs%build)) then
            is_equal = lhs%build == rhs%build
        end if

    end function equals


    !> Check two versions for inequality
    elemental function not_equals(lhs, rhs) result(not_equal)

        !> First version number
        class(version_t), intent(in) :: lhs

        !> Second version number
        class(version_t), intent(in) :: rhs

        !> Version mismatch
        logical :: not_equal

        not_equal = .not.(lhs == rhs)

    end function not_equals


    !> Relative comparison of two versions
    elemental function greater(lhs, rhs) result(is_greater)

        !> First version number
        class(version_t), intent(in) :: lhs

        !> Second version number
        class(version_t), intent(in) :: rhs

        !> First version is greater
        logical :: is_greater

        integer :: ii

        do ii = 1, max(ndigits(lhs), ndigits(rhs))
            if (subversion(lhs, ii) /= subversion(rhs, ii)) then
                is_greater = subversion(lhs, ii) > subversion(rhs, ii)
                return
            end if
        end do

        ! With the same numbers, a pre-release comes before the release
        if (allocated(lhs%prerelease) .and. allocated(rhs%prerelease)) then
            is_greater = compare_prerelease(lhs%prerelease, rhs%prerelease) > 0
        else
            is_greater = allocated(rhs%prerelease)
        end if

    end function greater


    !> Order of two lists of pre-release identifiers: negative if lhs comes before rhs,
    !> zero if they are the same, positive if lhs comes after rhs
    pure integer function compare_prerelease(lhs, rhs) result(order)

        !> First and second list of dot-separated identifiers
        character(len=*), intent(in) :: lhs, rhs

        integer :: lfirst, llast, rfirst, rlast

        lfirst = 1
        rfirst = 1
        do while (lfirst <= len(lhs) .and. rfirst <= len(rhs))
            llast = identifier_end(lhs, lfirst)
            rlast = identifier_end(rhs, rfirst)
            order = compare_identifier(lhs(lfirst:llast), rhs(rfirst:rlast))
            if (order /= 0) return
            lfirst = llast + 2
            rfirst = rlast + 2
        end do

        ! All shared identifiers are the same, the longer list comes last
        order = merge(1, 0, lfirst <= len(lhs)) - merge(1, 0, rfirst <= len(rhs))

    end function compare_prerelease


    !> Order of two pre-release identifiers, see compare_prerelease for the result
    pure integer function compare_identifier(lhs, rhs) result(order)

        !> First and second identifier
        character(len=*), intent(in) :: lhs, rhs

        if (is_numeric(lhs) .neqv. is_numeric(rhs)) then
            ! Numbers come before alphanumeric identifiers
            order = merge(-1, 1, is_numeric(lhs))
        else if (is_numeric(lhs) .and. len(lhs) /= len(rhs)) then
            ! There are no leading zeros, so the longer number is larger
            order = len(lhs) - len(rhs)
        else
            order = merge(1, 0, lgt(lhs, rhs)) - merge(1, 0, llt(lhs, rhs))
        end if

    end function compare_identifier


    !> Relative comparison of two versions
    elemental function less(lhs, rhs) result(is_less)

        !> First version number
        class(version_t), intent(in) :: lhs

        !> Second version number
        class(version_t), intent(in) :: rhs

        !> First version is less
        logical :: is_less

        is_less = rhs > lhs

    end function less


    !> Relative comparison of two versions
    elemental function greater_equals(lhs, rhs) result(is_greater_equal)

        !> First version number
        class(version_t), intent(in) :: lhs

        !> Second version number
        class(version_t), intent(in) :: rhs

        !> First version is greater or equal
        logical :: is_greater_equal

        is_greater_equal = .not. (rhs > lhs)

    end function greater_equals


    !> Relative comparison of two versions
    elemental function less_equals(lhs, rhs) result(is_less_equal)

        !> First version number
        class(version_t), intent(in) :: lhs

        !> Second version number
        class(version_t), intent(in) :: rhs

        !> First version is less or equal
        logical :: is_less_equal

        is_less_equal = .not. (lhs > rhs)

    end function less_equals


    !> Try to match first version against second version
    elemental function match(lhs, rhs)

        !> First version number
        class(version_t), intent(in) :: lhs

        !> Second version number
        class(version_t), intent(in) :: rhs

        !> Version match following semantic versioning rules
        logical :: match

        type(version_t) :: tmp, core

        match = .not.(rhs > lhs)
        if (match) then
            tmp%num = rhs%num
            tmp%num(size(tmp%num)) = tmp%num(size(tmp%num)) + 1
            ! Compare the numbers only: 1.1.0-alpha does not match 1.0
            core%num = lhs%num
            match = tmp > core
        end if

    end function match

    !> Number of digits
    elemental integer function ndigits(self)
       class(version_t), intent(in) :: self

       if (allocated(self%num)) then
          ndigits = size(self%num)
       else
          ndigits = 0
       end if

    end function ndigits

    !> Subversion number at a given position, zero if there is none
    elemental integer function subversion(self, ii)

        !> Version number
        class(version_t), intent(in) :: self

        !> Position of the subversion number
        integer, intent(in) :: ii

        subversion = 0
        if (ii <= ndigits(self)) subversion = self%num(ii)

    end function subversion

    ! Extract canonical version flags "1.0.0" or "1.0" as the first instance inside a text
    ! (whatever long) using regex
    type(string_t) function regex_version_from_text(text,what,error) result(ver)
        character(*), intent(in) :: text
        character(*), intent(in) :: what
        type(error_t), allocatable, intent(out) :: error

        integer :: ire, length

        if (len_trim(text)<=0) then
            call syntax_error(error,'cannot retrieve '//what//' version: empty input string')
            return
        end if

        ! Extract 3-sized version "1.0.4"
        ire = regex(text,'\d+\.\d+\.\d+',length=length)
        if (ire>0 .and. length>0) then
            ! Parse version into the object (this should always work)
            ver = string_t(text(ire:ire+length-1))
        else

            ! Try 2-sized version "1.0"
            ire = regex(text,'\d+\.\d+',length=length)

            if (ire>0 .and. length>0) then
                ver = string_t(text(ire:ire+length-1))
            else
                call syntax_error(error,'cannot retrieve '//what//' version.')
            end if

        end if

    end function regex_version_from_text

end module fpm_versioning
