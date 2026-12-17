! One hundred agents, each chasing a random point, matching World.py.
module world_mod
  use, intrinsic :: iso_fortran_env, only: real64
  use random_mod
  use vector_mod
  use entity_mod
  implicit none
  private
  public :: world, world_start, world_step

  type :: world
    integer :: width = 0
    integer :: height = 0
    integer :: n = 0
    type(entity), allocatable :: entities(:)
    type(vector), allocatable :: desired(:)
  end type world

contains

  subroutine world_start(this, width, height, agent_num)
    type(world), intent(out) :: this
    integer, intent(in) :: width, height, agent_num
    integer :: i
    real(real64) :: ignored_speed, heading, sz, x, y

    this%width = width
    this%height = height
    this%n = agent_num
    allocate(this%entities(agent_num), this%desired(agent_num))
    do i = 1, agent_num
      ! Same random-call order as World.start, including the speed value
      ! Entity.__init__ generates and then ignores.
      x = real(random_randint(0, width), real64)
      y = real(random_randint(0, height), real64)
      ignored_speed = random_uniform(0.0_real64, 2.0_real64)
      heading = random_uniform(0.0_real64, 360.0_real64)
      sz = random_uniform(6.0_real64, 10.0_real64)
      this%entities(i) = make_entity("agent", x, y, ignored_speed, heading, &
           sz, "circle", 1.0_real64, 1.0_real64, 0.003_real64)
      this%desired(i) = make_vector( &
           random_uniform(0.0_real64, real(width, real64)), &
           random_uniform(0.0_real64, real(height, real64)))
    end do
  end subroutine world_start

  subroutine world_step(this)
    type(world), intent(inout) :: this
    integer :: i
    type(vector) :: delta

    do i = 1, this%n
      delta = this%entities(i)%location - this%desired(i)
      if (delta%length < 1.0_real64) then
        this%desired(i) = make_vector( &
             real(random_randint(0, this%width), real64), &
             real(random_randint(0, this%height), real64))
      end if
      call entity_update(this%entities(i), this%desired(i))
    end do
  end subroutine world_step

end module world_mod
