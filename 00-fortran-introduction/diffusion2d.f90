! 2D diffusion, explicit FTCS. Compile: gfortran -O2 -o diffusion2d_f diffusion2d.f90
program diffusion2d
  use, intrinsic :: iso_fortran_env, only: dp => real64, int64
  implicit none
  integer, parameter :: nx = 2001, ny = 2001, nt = 500
  real(dp), parameter :: nu = 0.05_dp, sigma = 0.25_dp
  real(dp) :: dx, dy, dt, rx, ry, x, y
  real(dp), allocatable :: u(:,:), un(:,:)
  integer :: i, j, n
  integer(int64) :: c0, c1, rate

  dx = 2.0_dp / (nx - 1);  dy = 2.0_dp / (ny - 1)
  dt = sigma * dx * dy / nu
  rx = nu * dt / dx**2;    ry = nu * dt / dy**2

  ! Fortran is column-major: u(i, j) with i (x) first so the inner loop
  ! runs over contiguous memory.
  allocate(u(nx, ny), un(nx, ny))
  do j = 1, ny
    do i = 1, nx
      x = (i - 1) * dx;  y = (j - 1) * dy
      if (x >= 0.5_dp .and. x <= 1.0_dp .and. y >= 0.5_dp .and. y <= 1.0_dp) then
        u(i, j) = 2.0_dp
      else
        u(i, j) = 1.0_dp
      end if
    end do
  end do

  call system_clock(c0, rate)
  do n = 1, nt
    un = u
    do j = 2, ny - 1
      do i = 2, nx - 1
        u(i, j) = un(i, j) &
          + rx * (un(i+1, j) - 2.0_dp * un(i, j) + un(i-1, j)) &
          + ry * (un(i, j+1) - 2.0_dp * un(i, j) + un(i, j-1))
      end do
    end do
  end do
  call system_clock(c1)

  print '(a, f0.6, a, f0.6, a, f0.3, a)', 'sum(u) = ', sum(u), '  max(u) = ', maxval(u), &
        '  time = ', real(c1 - c0, dp) / rate, ' s'
end program diffusion2d
