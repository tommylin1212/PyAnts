! Minimal SDL2 window. Color and pixel read go through src/sdl_glue.c so
! the Uint8 arguments stay on the C side of the ABI.
module sdl2_mod
  use, intrinsic :: iso_c_binding
  use, intrinsic :: iso_fortran_env, only: real64
  implicit none
  private
  public :: sdl_start, sdl_shutdown, sdl_clear, sdl_set_color
  public :: sdl_draw_point, sdl_fill_circle, sdl_stroke_polygon
  public :: sdl_present, sdl_delay, sdl_quit_requested, sdl_read_rgb

  type(c_ptr) :: window = c_null_ptr
  type(c_ptr) :: renderer = c_null_ptr
  logical :: active = .false.

  integer(c_int32_t), parameter :: sdl_init_video = int(z"20", c_int32_t)
  integer(c_int32_t), parameter :: sdl_windowpos_centered = int(z"2FFF0000", c_int32_t)
  integer(c_int32_t), parameter :: sdl_window_shown = 4_c_int32_t
  integer(c_int32_t), parameter :: sdl_renderer_software = 1_c_int32_t
  integer(c_int32_t), parameter :: sdl_renderer_accelerated = 2_c_int32_t
  integer(c_int32_t), parameter :: sdl_quit_event = 256_c_int32_t

  interface
    function c_SDL_Init(flags) bind(C, name="SDL_Init")
      import :: c_int, c_int32_t
      integer(c_int32_t), value :: flags
      integer(c_int) :: c_SDL_Init
    end function c_SDL_Init

    subroutine c_SDL_Quit() bind(C, name="SDL_Quit")
    end subroutine c_SDL_Quit

    function c_SDL_CreateWindow(title, x, y, w, h, flags) bind(C, name="SDL_CreateWindow")
      import :: c_ptr, c_char, c_int, c_int32_t
      character(kind=c_char), intent(in) :: title(*)
      integer(c_int), value :: x, y, w, h
      integer(c_int32_t), value :: flags
      type(c_ptr) :: c_SDL_CreateWindow
    end function c_SDL_CreateWindow

    subroutine c_SDL_DestroyWindow(win) bind(C, name="SDL_DestroyWindow")
      import :: c_ptr
      type(c_ptr), value :: win
    end subroutine c_SDL_DestroyWindow

    function c_SDL_CreateRenderer(win, idx, flags) bind(C, name="SDL_CreateRenderer")
      import :: c_ptr, c_int, c_int32_t
      type(c_ptr), value :: win
      integer(c_int), value :: idx
      integer(c_int32_t), value :: flags
      type(c_ptr) :: c_SDL_CreateRenderer
    end function c_SDL_CreateRenderer

    subroutine c_SDL_DestroyRenderer(ren) bind(C, name="SDL_DestroyRenderer")
      import :: c_ptr
      type(c_ptr), value :: ren
    end subroutine c_SDL_DestroyRenderer

    function c_SDL_RenderClear(ren) bind(C, name="SDL_RenderClear")
      import :: c_ptr, c_int
      type(c_ptr), value :: ren
      integer(c_int) :: c_SDL_RenderClear
    end function c_SDL_RenderClear

    subroutine c_SDL_RenderPresent(ren) bind(C, name="SDL_RenderPresent")
      import :: c_ptr
      type(c_ptr), value :: ren
    end subroutine c_SDL_RenderPresent

    function c_SDL_RenderDrawLine(ren, x1, y1, x2, y2) bind(C, name="SDL_RenderDrawLine")
      import :: c_ptr, c_int
      type(c_ptr), value :: ren
      integer(c_int), value :: x1, y1, x2, y2
      integer(c_int) :: c_SDL_RenderDrawLine
    end function c_SDL_RenderDrawLine

    function c_SDL_RenderDrawPoint(ren, x, y) bind(C, name="SDL_RenderDrawPoint")
      import :: c_ptr, c_int
      type(c_ptr), value :: ren
      integer(c_int), value :: x, y
      integer(c_int) :: c_SDL_RenderDrawPoint
    end function c_SDL_RenderDrawPoint

    function c_SDL_PollEvent(event) bind(C, name="SDL_PollEvent")
      import :: c_int, c_int8_t
      integer(c_int8_t), intent(inout) :: event(*)
      integer(c_int) :: c_SDL_PollEvent
    end function c_SDL_PollEvent

    subroutine c_SDL_Delay(ms) bind(C, name="SDL_Delay")
      import :: c_int32_t
      integer(c_int32_t), value :: ms
    end subroutine c_SDL_Delay

    function c_SDL_GetError() bind(C, name="SDL_GetError")
      import :: c_ptr
      type(c_ptr) :: c_SDL_GetError
    end function c_SDL_GetError

    function pyants_set_draw_color(ren, r, g, b, a) bind(C, name="pyants_set_draw_color")
      import :: c_ptr, c_int
      type(c_ptr), value :: ren
      integer(c_int), value :: r, g, b, a
      integer(c_int) :: pyants_set_draw_color
    end function pyants_set_draw_color

    function pyants_read_rgb(ren, x, y, r, g, b) bind(C, name="pyants_read_rgb")
      import :: c_ptr, c_int
      type(c_ptr), value :: ren
      integer(c_int), value :: x, y
      integer(c_int), intent(out) :: r, g, b
      integer(c_int) :: pyants_read_rgb
    end function pyants_read_rgb
  end interface

contains

  function sdl_start(width, height, title) result(ok)
    integer, intent(in) :: width, height
    character(len=*), intent(in) :: title
    logical :: ok
    character(kind=c_char) :: ctitle(256)
    integer(c_int) :: rc

    ok = .false.
    if (active) call sdl_shutdown()
    rc = c_SDL_Init(sdl_init_video)
    if (rc /= 0) then
      call sdl_report("SDL_Init failed: ")
      return
    end if
    active = .true.
    call fill_cstr(ctitle, trim(title))
    window = c_SDL_CreateWindow(ctitle, &
         int(sdl_windowpos_centered, c_int), int(sdl_windowpos_centered, c_int), &
         int(width, c_int), int(height, c_int), sdl_window_shown)
    if (.not. c_associated(window)) then
      call sdl_report("SDL_CreateWindow failed: ")
      call sdl_shutdown()
      return
    end if
    renderer = c_SDL_CreateRenderer(window, -1_c_int, sdl_renderer_accelerated)
    if (.not. c_associated(renderer)) then
      renderer = c_SDL_CreateRenderer(window, -1_c_int, sdl_renderer_software)
    end if
    if (.not. c_associated(renderer)) then
      call sdl_report("SDL_CreateRenderer failed: ")
      call sdl_shutdown()
      return
    end if
    ok = .true.
  end function sdl_start

  subroutine sdl_shutdown()
    if (c_associated(renderer)) call c_SDL_DestroyRenderer(renderer)
    if (c_associated(window)) call c_SDL_DestroyWindow(window)
    renderer = c_null_ptr
    window = c_null_ptr
    if (active) call c_SDL_Quit()
    active = .false.
  end subroutine sdl_shutdown

  subroutine sdl_set_color(r, g, b, a)
    integer, intent(in) :: r, g, b, a
    integer(c_int) :: rc
    if (.not. c_associated(renderer)) return
    rc = pyants_set_draw_color(renderer, int(r, c_int), int(g, c_int), &
         int(b, c_int), int(a, c_int))
    if (rc /= 0) call sdl_report("SDL_SetRenderDrawColor failed: ")
  end subroutine sdl_set_color

  subroutine sdl_clear(r, g, b)
    integer, intent(in) :: r, g, b
    integer(c_int) :: rc
    if (.not. c_associated(renderer)) return
    call sdl_set_color(r, g, b, 255)
    rc = c_SDL_RenderClear(renderer)
    if (rc /= 0) call sdl_report("SDL_RenderClear failed: ")
  end subroutine sdl_clear

  subroutine sdl_draw_point(x, y)
    integer, intent(in) :: x, y
    integer(c_int) :: rc
    if (.not. c_associated(renderer)) return
    rc = c_SDL_RenderDrawPoint(renderer, int(x, c_int), int(y, c_int))
    if (rc /= 0) call sdl_report("SDL_RenderDrawPoint failed: ")
  end subroutine sdl_draw_point

  subroutine sdl_fill_circle(cx, cy, radius)
    integer, intent(in) :: cx, cy, radius
    integer :: x, y, limit
    limit = radius * radius
    do y = -radius, radius
      do x = -radius, radius
        if (x * x + y * y <= limit) call sdl_draw_point(cx + x, cy + y)
      end do
    end do
  end subroutine sdl_fill_circle

  subroutine sdl_stroke_polygon(xs, ys)
    real(real64), intent(in) :: xs(:), ys(:)
    integer :: i, n
    n = size(xs)
    if (size(ys) < n .or. n < 2) return
    do i = 1, n - 1
      call sdl_draw_segment(xs(i), ys(i), xs(i + 1), ys(i + 1))
    end do
    call sdl_draw_segment(xs(n), ys(n), xs(1), ys(1))
  end subroutine sdl_stroke_polygon

  subroutine sdl_draw_segment(x1, y1, x2, y2)
    real(real64), intent(in) :: x1, y1, x2, y2
    integer(c_int) :: rc
    if (.not. c_associated(renderer)) return
    rc = c_SDL_RenderDrawLine(renderer, int(nint(x1), c_int), int(nint(y1), c_int), &
         int(nint(x2), c_int), int(nint(y2), c_int))
    if (rc /= 0) call sdl_report("SDL_RenderDrawLine failed: ")
  end subroutine sdl_draw_segment

  subroutine sdl_present()
    if (.not. c_associated(renderer)) return
    call c_SDL_RenderPresent(renderer)
  end subroutine sdl_present

  subroutine sdl_delay(ms)
    integer, intent(in) :: ms
    call c_SDL_Delay(int(ms, c_int32_t))
  end subroutine sdl_delay

  function sdl_quit_requested() result(quit)
    logical :: quit
    integer(c_int8_t) :: event(128)
    integer(c_int) :: rc
    integer(c_int32_t) :: etype

    quit = .false.
    if (.not. active) return
    do
      event = 0_c_int8_t
      rc = c_SDL_PollEvent(event)
      if (rc <= 0) exit
      etype = transfer(event(1:4), 0_c_int32_t)
      if (etype == sdl_quit_event) quit = .true.
    end do
  end function sdl_quit_requested

  subroutine sdl_read_rgb(x, y, r, g, b, ok)
    integer, intent(in) :: x, y
    integer, intent(out) :: r, g, b
    logical, intent(out) :: ok
    integer(c_int) :: rc, cr, cg, cb

    r = 0
    g = 0
    b = 0
    ok = .false.
    if (.not. c_associated(renderer)) return
    rc = pyants_read_rgb(renderer, int(x, c_int), int(y, c_int), cr, cg, cb)
    if (rc /= 0) then
      call sdl_report("SDL_RenderReadPixels failed: ")
      return
    end if
    r = int(cr)
    g = int(cg)
    b = int(cb)
    ok = .true.
  end subroutine sdl_read_rgb

  subroutine fill_cstr(buf, text)
    character(kind=c_char), intent(out) :: buf(:)
    character(len=*), intent(in) :: text
    integer :: i, n
    buf = c_null_char
    n = min(len_trim(text), size(buf) - 1)
    do i = 1, n
      buf(i) = text(i:i)
    end do
  end subroutine fill_cstr

  subroutine sdl_report(prefix)
    character(len=*), intent(in) :: prefix
    write(*, "(A, A)") prefix, trim(cstr_to_f(c_SDL_GetError()))
  end subroutine sdl_report

  function cstr_to_f(ptr) result(text)
    type(c_ptr), intent(in) :: ptr
    character(len=512) :: text
    character(kind=c_char), pointer :: ch
    integer(c_intptr_t) :: addr
    integer :: i

    text = ""
    if (.not. c_associated(ptr)) return
    addr = transfer(ptr, addr)
    do i = 1, len(text)
      call c_f_pointer(transfer(addr, ptr), ch)
      if (ch == c_null_char) exit
      text(i:i) = ch
      addr = addr + 1_c_intptr_t
    end do
  end function cstr_to_f

end module sdl2_mod
