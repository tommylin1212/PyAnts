! PyAnts: 100 triangles on an 800x800 field, each steering toward a point.
! Same frame order as main.py: step, draw, then poll for quit.
program pyants
  use, intrinsic :: iso_fortran_env, only: real64
  use, intrinsic :: iso_c_binding, only: c_int
  use, intrinsic :: ieee_arithmetic
  use random_mod
  use vector_mod
  use entity_mod
  use world_mod
  use self_check_mod
  use sdl2_mod
  implicit none

  integer, parameter :: screen_w = 800
  integer, parameter :: screen_h = 800
  integer, parameter :: agent_count = 100
  integer, parameter :: frame_ms = 16

  logical :: headless, fast, do_self_check, do_draw_check, have_steps, have_seed
  logical :: do_window, do_headless
  integer :: steps, seed, status

  call parse_args(headless, fast, do_self_check, do_draw_check, have_steps, &
       have_seed, steps, seed)

  if (do_self_check) then
    call run_self_check(status)
    if (status /= 0) call quit_program(1)
  end if

  do_headless = headless
  do_window = .not. headless .and. .not. do_self_check .and. .not. do_draw_check

  if (do_draw_check) then
    if (.not. run_draw_check(have_seed, seed)) call quit_program(1)
  end if
  if (do_headless) then
    if (.not. run_headless(have_seed, seed, have_steps, steps)) call quit_program(1)
  end if
  if (do_window) then
    if (.not. run_window(have_seed, seed, have_steps, steps, fast)) call quit_program(1)
  end if

contains

  subroutine parse_args(headless_flag, fast_flag, self_flag, draw_flag, &
       steps_flag, seed_flag, step_count, seed_value)
    logical, intent(out) :: headless_flag, fast_flag, self_flag, draw_flag
    logical, intent(out) :: steps_flag, seed_flag
    integer, intent(out) :: step_count, seed_value
    integer :: argc, i, ios, eq
    character(len=64) :: arg

    headless_flag = .false.
    fast_flag = .false.
    self_flag = .false.
    draw_flag = .false.
    steps_flag = .false.
    seed_flag = .false.
    step_count = 0
    seed_value = 0
    argc = command_argument_count()
    i = 1
    do while (i <= argc)
      call get_command_argument(i, arg)
      eq = index(arg, "=")
      select case (arg)
      case ("--help", "-h")
        call print_usage()
        call quit_program(0)
      case ("--headless")
        headless_flag = .true.
      case ("--fast")
        fast_flag = .true.
      case ("--self-check")
        self_flag = .true.
      case ("--draw-check")
        draw_flag = .true.
      case ("--steps")
        call read_following(i, argc, step_count, "steps")
        if (step_count < 0) call usage_error("steps must be >= 0")
        steps_flag = .true.
      case ("--seed")
        call read_following(i, argc, seed_value, "seed")
        seed_flag = .true.
      case default
        if (eq > 1 .and. arg(:eq - 1) == "--steps") then
          read(arg(eq + 1:), *, iostat=ios) step_count
          if (ios /= 0 .or. step_count < 0) call usage_error("steps must be >= 0")
          steps_flag = .true.
        else if (eq > 1 .and. arg(:eq - 1) == "--seed") then
          read(arg(eq + 1:), *, iostat=ios) seed_value
          if (ios /= 0) call usage_error("seed must be an integer")
          seed_flag = .true.
        else
          call usage_error("unknown argument: " // trim(arg))
        end if
      end select
      i = i + 1
    end do
  end subroutine parse_args

  subroutine read_following(i, argc, value, label)
    integer, intent(inout) :: i
    integer, intent(in) :: argc
    integer, intent(out) :: value
    character(len=*), intent(in) :: label
    character(len=64) :: text
    integer :: ios

    i = i + 1
    if (i > argc) call usage_error(trim(label) // " needs a value")
    call get_command_argument(i, text)
    read(text, *, iostat=ios) value
    if (ios /= 0) call usage_error(trim(label) // " must be an integer")
  end subroutine read_following

  subroutine usage_error(message)
    character(len=*), intent(in) :: message
    write(*, "(A)") trim(message)
    call print_usage()
    call quit_program(2)
  end subroutine usage_error

  subroutine print_usage()
    write(*, "(A)") "PyAnts — Fortran rewrite of the ant simulation."
    write(*, "(A)") ""
    write(*, "(A)") "  pyants [--seed N] [--steps N] [--fast] [--headless]"
    write(*, "(A)") "         [--self-check] [--draw-check]"
    write(*, "(A)") ""
    write(*, "(A)") "  --headless    run the simulation without a window"
    write(*, "(A)") "  --steps N     stop after N frames (default 200 when headless)"
    write(*, "(A)") "  --seed N      deterministic spawn"
    write(*, "(A)") "  --fast        no delay between frames"
    write(*, "(A)") "  --self-check  compare steering with the Python simulation"
    write(*, "(A)") "  --draw-check  draw one frame and read the pixels back"
  end subroutine print_usage

  subroutine init_world(w, seed_flag, seed_value)
    type(world), intent(out) :: w
    logical, intent(in) :: seed_flag
    integer, intent(in) :: seed_value
    real(real64) :: discarded_heading

    if (seed_flag) then
      call seed_random(seed_value)
    else
      call seed_random()
    end if
    ! main.py consumes one unused heading before World.start.
    discarded_heading = random_uniform(0.0_real64, 360.0_real64)
    if (discarded_heading /= discarded_heading) call quit_program(1)
    call world_start(w, screen_w, screen_h, agent_count)
  end subroutine init_world

  subroutine draw_world(w)
    type(world), intent(in) :: w
    integer :: i
    real(real64) :: xs(3), ys(3)

    call sdl_clear(0, 0, 0)
    do i = 1, w%n
      call sdl_set_color(0, 255, 0, 255)
      call sdl_fill_circle(nint(w%desired(i)%x), nint(w%desired(i)%y), 1)
      call entity_triangle(w%entities(i), xs, ys)
      call sdl_set_color(255, 0, 0, 255)
      call sdl_stroke_polygon(xs, ys)
    end do
  end subroutine draw_world

  function run_window(seed_flag, seed_value, steps_flag, step_count, fast_flag) &
       result(ok)
    logical, intent(in) :: seed_flag, steps_flag, fast_flag
    integer, intent(in) :: seed_value, step_count
    logical :: ok
    type(world) :: w
    integer :: frames

    call init_world(w, seed_flag, seed_value)
    ok = sdl_start(screen_w, screen_h, "PyAnts")
    if (.not. ok) return
    frames = 0
    do
      if (steps_flag .and. frames >= step_count) exit
      call world_step(w)
      call draw_world(w)
      call sdl_present()
      if (sdl_quit_requested()) exit
      frames = frames + 1
      if (.not. fast_flag) call sdl_delay(frame_ms)
    end do
    call sdl_shutdown()
    ok = .true.
  end function run_window

  function run_headless(seed_flag, seed_value, steps_flag, step_count) result(ok)
    logical, intent(in) :: seed_flag, steps_flag
    integer, intent(in) :: seed_value, step_count
    logical :: ok
    type(world) :: w
    real(real64), allocatable :: x0(:), y0(:)
    real(real64) :: moved, dx, dy, hlen
    integer :: i, nsteps

    if (steps_flag) then
      nsteps = step_count
    else
      nsteps = 200
    end if
    call init_world(w, seed_flag, seed_value)
    allocate(x0(w%n), y0(w%n))
    do i = 1, w%n
      x0(i) = w%entities(i)%location%x
      y0(i) = w%entities(i)%location%y
    end do
    do i = 1, nsteps
      call world_step(w)
    end do

    ok = .true.
    moved = 0.0_real64
    if (w%n /= agent_count) ok = .false.
    do i = 1, w%n
      if (.not. entity_sane(w%entities(i))) ok = .false.
      if (.not. point_on_field(w%desired(i))) ok = .false.
      dx = w%entities(i)%location%x - x0(i)
      dy = w%entities(i)%location%y - y0(i)
      moved = max(moved, sqrt(dx * dx + dy * dy))
      hlen = w%entities(i)%heading%length
      if (abs(hlen - 1.0_real64) > 1.0e-8_real64) ok = .false.
    end do
    if (nsteps > 0 .and. moved < 1.0_real64) ok = .false.

    write(*, "(A, I0)") "agents=", w%n
    write(*, "(A, I0)") "steps=", nsteps
    write(*, "(A, F0.6, A, F0.6)") "entity1=", w%entities(1)%location%x, ",", &
         w%entities(1)%location%y
    write(*, "(A, F0.6)") "max_move=", moved
    if (ok) then
      write(*, "(A)") "headless: ok"
    else
      write(*, "(A)") "headless: failed"
    end if
  end function run_headless

  function entity_sane(e) result(ok)
    type(entity), intent(in) :: e
    logical :: ok
    ok = ieee_is_finite(e%location%x) .and. ieee_is_finite(e%location%y) &
         .and. ieee_is_finite(e%heading%x) .and. ieee_is_finite(e%heading%y) &
         .and. e%size >= 6.0_real64 .and. e%size < 10.0_real64 &
         .and. abs(e%speed - 4.0_real64 / e%size) <= 1.0e-12_real64 &
         .and. abs(e%mass - e%size * e%size) <= 1.0e-9_real64 &
         .and. trim(e%kind) == "agent" .and. trim(e%shape) == "circle"
  end function entity_sane

  function point_on_field(p) result(ok)
    type(vector), intent(in) :: p
    logical :: ok
    ok = p%x >= 0.0_real64 .and. p%x <= real(screen_w, real64) &
         .and. p%y >= 0.0_real64 .and. p%y <= real(screen_h, real64)
  end function point_on_field

  function run_draw_check(seed_flag, seed_value) result(ok)
    logical, intent(in) :: seed_flag
    integer, intent(in) :: seed_value
    logical :: ok
    type(world) :: w
    integer :: r, g, b, reds, greens, i, x, y, ix, iy
    integer :: x0, y0, x1, y1
    real(real64) :: xs(3), ys(3)
    logical :: pixel_ok, saw_agent

    ok = .false.
    if (.not. sdl_start(screen_w, screen_h, "PyAnts")) return

    call sdl_clear(0, 0, 0)
    call sdl_set_color(255, 0, 0, 255)
    call sdl_draw_point(40, 50)
    call sdl_set_color(0, 255, 0, 255)
    call sdl_fill_circle(80, 90, 1)
    if (.not. pixel_is(40, 50, 255, 0, 0)) then
      call report_pixel("red point", 40, 50)
      call sdl_shutdown()
      return
    end if
    if (.not. pixel_is(80, 90, 0, 255, 0)) then
      call report_pixel("green circle", 80, 90)
      call sdl_shutdown()
      return
    end if
    if (.not. pixel_is(0, 0, 0, 0, 0)) then
      call report_pixel("cleared pixel", 0, 0)
      call sdl_shutdown()
      return
    end if

    if (seed_flag) then
      call init_world(w, .true., seed_value)
    else
      call init_world(w, .true., 1)
    end if

    saw_agent = .false.
    do i = 1, w%n
      call entity_triangle(w%entities(i), xs, ys)
      if (minval(xs) < 5.0_real64 .or. maxval(xs) > real(screen_w - 5, real64)) cycle
      if (minval(ys) < 5.0_real64 .or. maxval(ys) > real(screen_h - 5, real64)) cycle
      call sdl_clear(0, 0, 0)
      call sdl_set_color(255, 0, 0, 255)
      call sdl_stroke_polygon(xs, ys)
      x0 = max(0, minval(nint(xs)) - 2)
      x1 = min(screen_w - 1, maxval(nint(xs)) + 2)
      y0 = max(0, minval(nint(ys)) - 2)
      y1 = min(screen_h - 1, maxval(nint(ys)) + 2)
      reds = 0
      do y = y0, y1
        do x = x0, x1
          call sdl_read_rgb(x, y, r, g, b, pixel_ok)
          if (pixel_ok .and. r > 200 .and. g < 40 .and. b < 40) reds = reds + 1
        end do
      end do
      if (reds < 5) then
        write(*, "(A, I0)") "draw-check: triangle produced red pixels=", reds
        call sdl_shutdown()
        return
      end if
      saw_agent = .true.
      exit
    end do
    if (.not. saw_agent) then
      write(*, "(A)") "draw-check: no agent triangle fit on screen"
      call sdl_shutdown()
      return
    end if

    greens = 0
    do i = 1, w%n
      ix = nint(w%desired(i)%x)
      iy = nint(w%desired(i)%y)
      if (ix < 3 .or. iy < 3 .or. ix > screen_w - 4 .or. iy > screen_h - 4) cycle
      call sdl_clear(0, 0, 0)
      call sdl_set_color(0, 255, 0, 255)
      call sdl_fill_circle(ix, iy, 1)
      do y = iy - 1, iy + 1
        do x = ix - 1, ix + 1
          call sdl_read_rgb(x, y, r, g, b, pixel_ok)
          if (pixel_ok .and. g > 200 .and. r < 40 .and. b < 40) greens = greens + 1
        end do
      end do
      exit
    end do
    if (greens < 1) then
      write(*, "(A)") "draw-check: target circle was not green"
      call sdl_shutdown()
      return
    end if

    call sdl_present()
    call sdl_shutdown()
    write(*, "(A)") "draw-check: ok"
    ok = .true.
  end function run_draw_check

  function pixel_is(x, y, er, eg, eb) result(match)
    integer, intent(in) :: x, y, er, eg, eb
    logical :: match
    integer :: r, g, b
    logical :: pixel_ok
    call sdl_read_rgb(x, y, r, g, b, pixel_ok)
    match = pixel_ok .and. r == er .and. g == eg .and. b == eb
  end function pixel_is

  subroutine quit_program(code)
    integer, intent(in) :: code
    interface
      subroutine c_exit(status) bind(C, name="exit")
        import :: c_int
        integer(c_int), value :: status
      end subroutine c_exit
    end interface
    call c_exit(int(code, c_int))
  end subroutine quit_program

  subroutine report_pixel(label, x, y)
    character(len=*), intent(in) :: label
    integer, intent(in) :: x, y
    integer :: r, g, b
    logical :: pixel_ok
    call sdl_read_rgb(x, y, r, g, b, pixel_ok)
    if (.not. pixel_ok) then
      write(*, "(A, A)") "draw-check: could not read ", label
    else
      write(*, "(A, A, A, I0, A, I0, A, I0, A)") "draw-check: ", label, &
           " rgb=(", r, ",", g, ",", b, ")"
    end if
  end subroutine report_pixel

end program pyants
