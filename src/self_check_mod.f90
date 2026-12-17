! Locks the steering math to values produced by Vector.py and Entity.py.
module self_check_mod
  use, intrinsic :: iso_fortran_env, only: real64
  use random_mod
  use vector_mod
  use location_mod
  use entity_mod
  use agent_mod
  use world_mod
  implicit none
  private
  public :: run_self_check

  real(real64), parameter :: tol = 1.0e-8_real64

contains

  subroutine run_self_check(status)
    integer, intent(out) :: status
    logical :: ok

    ok = .true.
    call check_vector(ok)
    call check_entity(ok)
    call check_agent(ok)
    call check_location(ok)
    call check_world(ok)
    if (ok) then
      write(*, "(A)") "self-check: ok"
      status = 0
    else
      status = 1
    end if
  end subroutine run_self_check

  subroutine check_vector(ok)
    logical, intent(inout) :: ok
    type(vector) :: v, n, s

    v = make_vector(3.0_real64, 4.0_real64)
    call expect_close("len(3,4)", v%get_length(), 5.0_real64, ok)
    n = v%norm()
    call expect_close("norm x", n%get_x(), 3.0_real64 / 5.0_real64, ok)
    call expect_close("norm y", n%get_y(), 4.0_real64 / 5.0_real64, ok)
    call expect_close("norm len", n%get_length(), 1.0_real64, ok)
    call expect_close("dot", v * v, 25.0_real64, ok)
    s = v - make_vector(1.0_real64, 1.0_real64)
    call expect_close("sub x", s%x, 2.0_real64, ok)
    call expect_close("sub y", s%y, 3.0_real64, ok)
    s = (v / 2.0_real64) + ((-v) * 0.5_real64)
    call expect_close("cancel x", s%x, 0.0_real64, ok)
    call expect_close("cancel y", s%y, 0.0_real64, ok)
    if (.not. ((+v) == v)) then
      write(*, "(A)") "FAIL unary plus / equality"
      ok = .false.
    end if
    s = make_vector(0.0_real64, 0.0_real64)
    n = s%norm()
    call expect_close("zero norm x", n%x, 0.0_real64, ok)
    call expect_close("zero norm y", n%y, 0.0_real64, ok)
  end subroutine check_vector

  subroutine check_entity(ok)
    logical, intent(inout) :: ok
    type(entity) :: e, other
    type(vector) :: velocity
    real(real64) :: xs(3), ys(3), x0, y0
    real(real64) :: exp_loc(2, 5), exp_head(2, 5), exp_tri0(2, 3), exp_tri5(2, 3)
    integer :: step

    exp_loc(:, 1) = [10.48284214553022_real64, 20.129859395115535_real64]
    exp_head(:, 1) = [0.9656842910604418_real64, 0.25971879023107236_real64]
    exp_loc(:, 2) = [10.965564349738589_real64, 20.260163936725622_real64]
    exp_head(:, 2) = [0.9654444084167363_real64, 0.26060908322017134_real64]
    exp_loc(:, 3) = [11.448167435704118_real64, 20.39090896116842_real64]
    exp_head(:, 3) = [0.9652061719310578_real64, 0.26149004888559885_real64]
    exp_loc(:, 4) = [11.930652223135398_real64, 20.52208986640006_real64]
    exp_head(:, 4) = [0.9649695748625615_real64, 0.26236181046327495_real64]
    exp_loc(:, 5) = [12.413019528219932_real64, 20.653702111215978_real64]
    exp_head(:, 5) = [0.9647346101690657_real64, 0.2632244896318366_real64]
    exp_tri0(:, 1) = [7.929395039313991_real64, 12.272789695059252_real64]
    exp_tri0(:, 2) = [4.343198350373463_real64, 25.65665794412058_real64]
    exp_tri0(:, 3) = [25.45481322062509_real64, 24.141104721640332_real64]
    exp_tri5(:, 1) = [10.377700351713033_real64, 12.917122773437345_real64]
    exp_tri5(:, 2) = [6.730461823374306_real64, 26.284485531939918_real64]
    exp_tri5(:, 3) = [27.84877329092498_real64, 24.865293945325362_real64]

    e = make_entity("agent", 10.0_real64, 20.0_real64, 1.25_real64, 15.0_real64, &
         8.0_real64, "circle", 1.0_real64, 1.0_real64, 0.003_real64)
    other = make_entity("agent", 10.0_real64, 20.0_real64, 0.2_real64, 15.0_real64, &
         8.0_real64, "circle", 1.0_real64, 1.0_real64, 9.0_real64)
    call expect_close("speed", e%speed, 0.5_real64, ok)
    call expect_close("speed ignored", other%speed, e%speed, ok)
    call expect_close("mass", e%mass, 64.0_real64, ok)
    call expect_close("mass ignored", other%mass, e%mass, ok)
    call expect_close("max_force", e%max_force, 1.0_real64, ok)
    call expect_close("max_speed", e%max_speed, 1.0_real64, ok)
    call expect_close("heading x", e%heading%x, 0.9659258262890683_real64, ok)
    call expect_close("heading y", e%heading%y, 0.25881904510252074_real64, ok)

    call entity_triangle(e, xs, ys)
    call expect_close("tri0 x1", xs(1), exp_tri0(1, 1), ok)
    call expect_close("tri0 y1", ys(1), exp_tri0(2, 1), ok)
    call expect_close("tri0 x2", xs(2), exp_tri0(1, 2), ok)
    call expect_close("tri0 y2", ys(2), exp_tri0(2, 2), ok)
    call expect_close("tri0 x3", xs(3), exp_tri0(1, 3), ok)
    call expect_close("tri0 y3", ys(3), exp_tri0(2, 3), ok)

    do step = 1, 5
      x0 = e%location%x
      y0 = e%location%y
      call entity_update(e, make_vector(100.0_real64, 50.0_real64))
      velocity = entity_velocity(e)
      call expect_close("step dx", e%location%x - x0, velocity%x, ok)
      call expect_close("step dy", e%location%y - y0, velocity%y, ok)
      call expect_close("step x", e%location%x, exp_loc(1, step), ok)
      call expect_close("step y", e%location%y, exp_loc(2, step), ok)
      call expect_close("step hx", e%heading%x, exp_head(1, step), ok)
      call expect_close("step hy", e%heading%y, exp_head(2, step), ok)
    end do

    call entity_triangle(e, xs, ys)
    call expect_close("tri5 x1", xs(1), exp_tri5(1, 1), ok)
    call expect_close("tri5 y1", ys(1), exp_tri5(2, 1), ok)
    call expect_close("tri5 x2", xs(2), exp_tri5(1, 2), ok)
    call expect_close("tri5 y2", ys(2), exp_tri5(2, 2), ok)
    call expect_close("tri5 x3", xs(3), exp_tri5(1, 3), ok)
    call expect_close("tri5 y3", ys(3), exp_tri5(2, 3), ok)

    ! desired is already the unit heading, so the force limit is not applied.
    e = make_entity("agent", 0.0_real64, 0.0_real64, 0.0_real64, 0.0_real64, &
         8.0_real64, "circle", 1.0_real64, 1.0_real64, 0.003_real64)
    call entity_update(e, make_vector(1.0_real64, 0.0_real64))
    call expect_close("branch x", e%location%x, 0.5_real64, ok)
    call expect_close("branch y", e%location%y, 0.0_real64, ok)
    call expect_close("branch hx", e%heading%x, 1.0_real64, ok)
    call expect_close("branch hy", e%heading%y, 0.0_real64, ok)
  end subroutine check_entity

  subroutine check_agent(ok)
    logical, intent(inout) :: ok
    type(agent) :: a
    type(vector) :: loc, heading, area
    real(real64) :: x0, y0

    a = make_agent(1.0_real64, 2.0_real64, 0.0_real64, 90.0_real64, 8.0_real64, &
         "circle", 7.0_real64)
    call expect_close("agent health", a%get_health(), 7.0_real64, ok)
    call expect_close("agent speed", a%get_speed(), 0.5_real64, ok)
    call expect_close("agent size", a%get_size(), 8.0_real64, ok)
    loc = a%get_location()
    call expect_close("agent loc x", loc%x, 1.0_real64, ok)
    call expect_close("agent loc y", loc%y, 2.0_real64, ok)
    heading = a%get_heading()
    call expect_close("agent head x", heading%x, 0.0_real64, ok)
    call expect_close("agent head y", heading%y, 1.0_real64, ok)
    x0 = loc%x
    y0 = loc%y
    area = make_vector(800.0_real64, 800.0_real64)
    call a%do_sim(area)
    call a%do_eval(area)
    loc = a%get_location()
    call expect_close("agent stayed x", loc%x, x0, ok)
    call expect_close("agent stayed y", loc%y, y0, ok)
    call a%set_health(3.0_real64)
    call a%set_speed(2.0_real64)
    call a%set_size(9.0_real64)
    call a%set_location(make_vector(4.0_real64, 5.0_real64))
    call a%set_heading(make_vector(1.0_real64, 0.0_real64))
    call expect_close("agent set health", a%get_health(), 3.0_real64, ok)
    call expect_close("agent set speed", a%get_speed(), 2.0_real64, ok)
    call expect_close("agent set size", a%get_size(), 9.0_real64, ok)
    loc = a%get_location()
    heading = a%get_heading()
    call expect_close("agent set x", loc%x, 4.0_real64, ok)
    call expect_close("agent set hx", heading%x, 1.0_real64, ok)
  end subroutine check_agent

  subroutine check_location(ok)
    logical, intent(inout) :: ok
    type(location) :: loc

    loc = make_location(3.0_real64, 4.0_real64)
    call expect_close("loc x", loc%get_x(), 3.0_real64, ok)
    call expect_close("loc y", loc%get_y(), 4.0_real64, ok)
    call loc%set_loc(8.0_real64, 9.0_real64)
    call expect_close("loc set x", loc%get_x(), 8.0_real64, ok)
    call expect_close("loc set y", loc%get_y(), 9.0_real64, ok)
  end subroutine check_location

  subroutine check_world(ok)
    logical, intent(inout) :: ok
    type(world) :: w
    real(real64) :: x0, y0

    w%width = 800
    w%height = 800
    w%n = 1
    allocate(w%entities(1), w%desired(1))

    ! Distance is exactly 1, so the target stays put.
    w%entities(1) = make_entity("agent", 0.0_real64, 0.0_real64, 0.0_real64, &
         0.0_real64, 8.0_real64, "circle", 1.0_real64, 1.0_real64, 0.003_real64)
    w%desired(1) = make_vector(1.0_real64, 0.0_real64)
    call world_step(w)
    call expect_close("keep target x", w%desired(1)%x, 1.0_real64, ok)
    call expect_close("keep target y", w%desired(1)%y, 0.0_real64, ok)

    ! Distance is under 1, so the target is replaced by an in-range integer point.
    w%entities(1) = make_entity("agent", 10.0_real64, 10.0_real64, 0.0_real64, &
         0.0_real64, 8.0_real64, "circle", 1.0_real64, 1.0_real64, 0.003_real64)
    w%desired(1) = make_vector(10.5_real64, 10.5_real64)
    x0 = w%entities(1)%location%x
    y0 = w%entities(1)%location%y
    call seed_random(99)
    call world_step(w)
    if (abs(w%desired(1)%x - 10.5_real64) <= tol .and. &
         abs(w%desired(1)%y - 10.5_real64) <= tol) then
      write(*, "(A)") "FAIL retarget left the old desired point"
      ok = .false.
    end if
    if (w%desired(1)%x < 0.0_real64 .or. w%desired(1)%x > 800.0_real64 .or. &
         w%desired(1)%y < 0.0_real64 .or. w%desired(1)%y > 800.0_real64) then
      write(*, "(A)") "FAIL retarget left the field"
      ok = .false.
    end if
    call expect_close("retarget x integer", w%desired(1)%x, &
         real(nint(w%desired(1)%x), real64), ok)
    call expect_close("retarget y integer", w%desired(1)%y, &
         real(nint(w%desired(1)%y), real64), ok)
    if (abs(w%entities(1)%location%x - x0) <= tol .and. &
         abs(w%entities(1)%location%y - y0) <= tol) then
      write(*, "(A)") "FAIL entity did not move after retarget"
      ok = .false.
    end if
  end subroutine check_world

  subroutine expect_close(name, got, expected, ok)
    character(len=*), intent(in) :: name
    real(real64), intent(in) :: got, expected
    logical, intent(inout) :: ok

    if (abs(got - expected) > tol) then
      write(*, "(A, A, 2(1X, ES24.16))") "FAIL", name, got, expected
      ok = .false.
    end if
  end subroutine expect_close

end module self_check_mod
