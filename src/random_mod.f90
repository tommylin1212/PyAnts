! Random helpers for the simulation.
! Python's random.uniform is [a, b) and random.randint is inclusive.
module random_mod
  use, intrinsic :: iso_fortran_env, only: real64, int64
  implicit none
  private
  public :: seed_random, random_uniform, random_randint

contains

  subroutine seed_random(seed_in)
    integer, intent(in), optional :: seed_in
    integer :: n, i, mixed
    integer(int64) :: clock
    integer, allocatable :: seed(:)

    call random_seed(size=n)
    allocate(seed(n))
    if (present(seed_in)) then
      clock = int(seed_in, int64)
    else
      call system_clock(clock)
    end if
    do i = 1, n
      mixed = int(mod(clock + int(i, int64) * 104729_int64, 2147483647_int64))
      if (mixed == 0) mixed = i
      seed(i) = mixed
    end do
    call random_seed(put=seed)
  end subroutine seed_random

  function random_uniform(a, b) result(r)
    real(real64), intent(in) :: a, b
    real(real64) :: r, u

    call random_number(u)
    r = a + (b - a) * u
  end function random_uniform

  function random_randint(a, b) result(n)
    integer, intent(in) :: a, b
    integer :: n
    real(real64) :: u

    call random_number(u)
    n = a + int(u * real(b - a + 1, real64))
    if (n > b) n = b
    if (n < a) n = a
  end function random_randint

end module random_mod
