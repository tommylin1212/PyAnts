! 2D vector used by the ant simulation.
! Vector.py accepts longer tuples, but length, norm, and angle only use the
! first two components, and every caller in this project is 2D.
module vector_mod
  use, intrinsic :: iso_fortran_env, only: real64
  implicit none
  private

  real(real64), parameter, public :: pi = acos(-1.0_real64)

  type, public :: vector
    real(real64) :: x = 0.0_real64
    real(real64) :: y = 0.0_real64
    real(real64) :: length = 0.0_real64
  contains
    procedure :: norm => vector_norm
    procedure :: get_length => vector_get_length
    procedure :: get_angle => vector_get_angle
    procedure :: get_x => vector_get_x
    procedure :: get_y => vector_get_y
  end type vector

  public :: make_vector
  public :: operator(+), operator(-), operator(*), operator(/), operator(==)

  interface operator(+)
    module procedure vector_add
    module procedure vector_pos
  end interface

  interface operator(-)
    module procedure vector_sub
    module procedure vector_neg
  end interface

  interface operator(*)
    module procedure vector_mul_real
    module procedure real_mul_vector
    module procedure vector_dot
  end interface

  interface operator(/)
    module procedure vector_div_real
  end interface

  interface operator(==)
    module procedure vector_eq
  end interface

contains

  pure function make_vector(x, y) result(v)
    real(real64), intent(in) :: x, y
    type(vector) :: v

    v%x = x
    v%y = y
    v%length = sqrt(x * x + y * y)
  end function make_vector

  pure function vector_get_x(this) result(x)
    class(vector), intent(in) :: this
    real(real64) :: x
    x = this%x
  end function vector_get_x

  pure function vector_get_y(this) result(y)
    class(vector), intent(in) :: this
    real(real64) :: y
    y = this%y
  end function vector_get_y

  pure function vector_get_length(this) result(length)
    class(vector), intent(in) :: this
    real(real64) :: length
    length = this%length
  end function vector_get_length

  pure function vector_get_angle(this) result(degrees)
    class(vector), intent(in) :: this
    real(real64) :: degrees
    degrees = atan2(this%y, this%x) * 180.0_real64 / pi
  end function vector_get_angle

  ! A zero vector has no direction. Vector.py raises ZeroDivisionError here;
  ! the simulation treats that as "stay put" instead of aborting the frame.
  pure function vector_norm(this) result(out)
    class(vector), intent(in) :: this
    type(vector) :: out

    if (this%length == 0.0_real64) then
      out = make_vector(0.0_real64, 0.0_real64)
    else
      out = make_vector(this%x / this%length, this%y / this%length)
    end if
  end function vector_norm

  pure function vector_add(a, b) result(c)
    type(vector), intent(in) :: a, b
    type(vector) :: c
    c = make_vector(a%x + b%x, a%y + b%y)
  end function vector_add

  pure function vector_pos(a) result(c)
    type(vector), intent(in) :: a
    type(vector) :: c
    c = a
  end function vector_pos

  pure function vector_sub(a, b) result(c)
    type(vector), intent(in) :: a, b
    type(vector) :: c
    c = make_vector(a%x - b%x, a%y - b%y)
  end function vector_sub

  pure function vector_neg(a) result(c)
    type(vector), intent(in) :: a
    type(vector) :: c
    c = make_vector(-a%x, -a%y)
  end function vector_neg

  pure function vector_mul_real(a, s) result(c)
    type(vector), intent(in) :: a
    real(real64), intent(in) :: s
    type(vector) :: c
    c = make_vector(a%x * s, a%y * s)
  end function vector_mul_real

  pure function real_mul_vector(s, a) result(c)
    real(real64), intent(in) :: s
    type(vector), intent(in) :: a
    type(vector) :: c
    c = make_vector(a%x * s, a%y * s)
  end function real_mul_vector

  pure function vector_dot(a, b) result(dot)
    type(vector), intent(in) :: a, b
    real(real64) :: dot
    dot = a%x * b%x + a%y * b%y
  end function vector_dot

  pure function vector_div_real(a, s) result(c)
    type(vector), intent(in) :: a
    real(real64), intent(in) :: s
    type(vector) :: c
    c = make_vector(a%x / s, a%y / s)
  end function vector_div_real

  pure function vector_eq(a, b) result(eq)
    type(vector), intent(in) :: a, b
    logical :: eq
    eq = a%x == b%x .and. a%y == b%y
  end function vector_eq

end module vector_mod
