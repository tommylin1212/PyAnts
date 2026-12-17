! Agent wraps an entity plus health.
! Agent.py does not run: Entity's no-arg constructor is overwritten, the
! second initializer is named __int__, and the getters read missing fields.
! This module is the same data and the calls those methods were aiming at.
module agent_mod
  use, intrinsic :: iso_fortran_env, only: real64
  use vector_mod
  use entity_mod
  implicit none
  private
  public :: agent, make_agent

  type :: agent
    type(entity) :: body
    real(real64) :: health = 0.0_real64
  contains
    procedure :: do_sim => agent_do_sim
    procedure :: do_move => agent_do_move
    procedure :: do_eval => agent_do_eval
    procedure :: set_health => agent_set_health
    procedure :: set_speed => agent_set_speed
    procedure :: set_location => agent_set_location
    procedure :: set_heading => agent_set_heading
    procedure :: set_size => agent_set_size
    procedure :: get_health => agent_get_health
    procedure :: get_speed => agent_get_speed
    procedure :: get_location => agent_get_location
    procedure :: get_heading => agent_get_heading
    procedure :: get_size => agent_get_size
  end type agent

contains

  function make_agent(x, y, speed, heading_deg, size, shape, health) result(a)
    real(real64), intent(in) :: x, y, speed, heading_deg, size, health
    character(len=*), intent(in) :: shape
    type(agent) :: a

    a%body = make_entity("Agent", x, y, speed, heading_deg, size, shape, &
         1.0_real64, 1.0_real64, 0.003_real64)
    a%health = health
  end function make_agent

  subroutine agent_do_sim(this, area)
    class(agent), intent(inout) :: this
    type(vector), intent(in) :: area
    call this%do_move(area)
  end subroutine agent_do_sim

  subroutine agent_do_move(this, area)
    class(agent), intent(inout) :: this
    type(vector), intent(in) :: area
    ! World.do_step moves entities directly. Agent.do_move is a stub.
    if (area%length < 0.0_real64) this%health = this%health + area%x
  end subroutine agent_do_move

  subroutine agent_do_eval(this, area)
    class(agent), intent(inout) :: this
    type(vector), intent(in) :: area
    if (area%length < 0.0_real64) this%health = this%health + area%y
  end subroutine agent_do_eval

  subroutine agent_set_health(this, health)
    class(agent), intent(inout) :: this
    real(real64), intent(in) :: health
    this%health = health
  end subroutine agent_set_health

  subroutine agent_set_speed(this, speed)
    class(agent), intent(inout) :: this
    real(real64), intent(in) :: speed
    this%body%speed = speed
  end subroutine agent_set_speed

  subroutine agent_set_location(this, loc)
    class(agent), intent(inout) :: this
    type(vector), intent(in) :: loc
    this%body%location = loc
  end subroutine agent_set_location

  subroutine agent_set_heading(this, heading)
    class(agent), intent(inout) :: this
    type(vector), intent(in) :: heading
    this%body%heading = heading
  end subroutine agent_set_heading

  subroutine agent_set_size(this, new_size)
    class(agent), intent(inout) :: this
    real(real64), intent(in) :: new_size
    this%body%size = new_size
  end subroutine agent_set_size

  function agent_get_health(this) result(health)
    class(agent), intent(in) :: this
    real(real64) :: health
    health = this%health
  end function agent_get_health

  function agent_get_speed(this) result(speed)
    class(agent), intent(in) :: this
    real(real64) :: speed
    speed = this%body%speed
  end function agent_get_speed

  function agent_get_location(this) result(loc)
    class(agent), intent(in) :: this
    type(vector) :: loc
    loc = this%body%location
  end function agent_get_location

  function agent_get_heading(this) result(heading)
    class(agent), intent(in) :: this
    type(vector) :: heading
    heading = this%body%heading
  end function agent_get_heading

  function agent_get_size(this) result(agent_size)
    class(agent), intent(in) :: this
    real(real64) :: agent_size
    agent_size = this%body%size
  end function agent_get_size

end module agent_mod
