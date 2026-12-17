! Moving triangle. Steering matches Entity.update_new_pos / get_new_heading.
module entity_mod
  use, intrinsic :: iso_fortran_env, only: real64
  use vector_mod
  implicit none
  private
  public :: entity, make_entity, entity_update, entity_triangle, entity_velocity

  type :: entity
    character(len=16) :: kind = ""
    type(vector) :: location = vector()
    character(len=16) :: shape = ""
    real(real64) :: size = 0.0_real64
    real(real64) :: speed = 0.0_real64
    type(vector) :: heading = vector()
    real(real64) :: max_speed = 0.0_real64
    real(real64) :: max_force = 0.0_real64
    real(real64) :: mass = 0.0_real64
  end type entity

contains

  function make_entity(kind, x, y, speed, heading_deg, size, shape, &
       max_speed, max_force, mass) result(e)
    character(len=*), intent(in) :: kind, shape
    real(real64), intent(in) :: x, y, speed, heading_deg, size
    real(real64), intent(in) :: max_speed, max_force, mass
    type(entity) :: e
    type(vector) :: raw
    real(real64) :: radians

    ! Entity.py accepts speed and mass, then overwrites them.
    e%kind = kind
    e%location = make_vector(x, y)
    e%shape = shape
    e%size = size
    e%speed = 4.0_real64 / size + 0.0_real64 * speed
    radians = heading_deg * pi / 180.0_real64
    raw = make_vector(cos(radians), sin(radians))
    e%heading = raw%norm()
    e%max_speed = max_speed
    e%max_force = max_force
    e%mass = size * size + 0.0_real64 * mass
  end function make_entity

  function entity_velocity(this) result(v)
    type(entity), intent(in) :: this
    type(vector) :: v
    v = this%heading * this%speed
  end function entity_velocity

  subroutine entity_update(this, target)
    type(entity), intent(inout) :: this
    type(vector), intent(in) :: target
    type(vector) :: desired, turning, new_heading, unit_turn

    desired = target - this%location
    turning = desired - this%heading
    if (turning%length * this%mass < this%max_force) then
      new_heading = desired
    else
      unit_turn = turning%norm()
      new_heading = (unit_turn / this%mass) + this%heading
    end if
    this%heading = new_heading%norm()
    this%location = this%location + (this%heading * this%speed)
  end subroutine entity_update

  ! Nose points along the heading. The same three local points as
  ! Entity.rotate_triangle, rotated by pygame's Vector2.rotate(get_angle()):
  ! degrees from atan2, converted back to radians.
  subroutine entity_triangle(this, xs, ys)
    type(entity), intent(in) :: this
    real(real64), intent(out) :: xs(3), ys(3)
    real(real64) :: local(2, 3), angle, ca, sa, px, py, rx, ry
    integer :: i

    local(:, 1) = [-0.5_real64, -0.866_real64]
    local(:, 2) = [-0.5_real64, 0.866_real64]
    local(:, 3) = [2.0_real64, 0.0_real64]
    angle = this%heading%get_angle() * pi / 180.0_real64
    ca = cos(angle)
    sa = sin(angle)
    do i = 1, 3
      px = local(1, i)
      py = local(2, i)
      rx = px * ca - py * sa
      ry = px * sa + py * ca
      xs(i) = this%location%x + rx * this%size
      ys(i) = this%location%y + ry * this%size
    end do
  end subroutine entity_triangle

end module entity_mod
