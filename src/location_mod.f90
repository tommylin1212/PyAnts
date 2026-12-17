! Point stored by Location.py. The running simulation uses Vector instead.
module location_mod
  use, intrinsic :: iso_fortran_env, only: real64
  implicit none
  private
  public :: location, make_location

  type :: location
    real(real64) :: x = 0.0_real64
    real(real64) :: y = 0.0_real64
  contains
    procedure :: get_x => location_get_x
    procedure :: get_y => location_get_y
    procedure :: set_loc => location_set
  end type location

contains

  pure function make_location(x, y) result(loc)
    real(real64), intent(in) :: x, y
    type(location) :: loc
    loc%x = x
    loc%y = y
  end function make_location

  pure function location_get_x(this) result(x)
    class(location), intent(in) :: this
    real(real64) :: x
    x = this%x
  end function location_get_x

  pure function location_get_y(this) result(y)
    class(location), intent(in) :: this
    real(real64) :: y
    y = this%y
  end function location_get_y

  pure subroutine location_set(this, x, y)
    class(location), intent(inout) :: this
    real(real64), intent(in) :: x, y
    this%x = x
    this%y = y
  end subroutine location_set

end module location_mod
