module dep
  implicit none
  private
  public :: greet
contains
  subroutine greet
    print *, "Hello from a pre-release"
  end subroutine greet
end module dep
