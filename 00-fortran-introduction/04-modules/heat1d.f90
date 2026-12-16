program heat1d
  use heat1d_mod, only: dp, step_ftcs, l2_error, write_csv
  implicit none
  integer, parameter :: nx = 101, nt = 2000
  real(dp), parameter :: pi = acos(-1.0_dp)
  real(dp) :: dx, r, x(nx), t_end
  real(dp), allocatable :: u(:), uexact(:)
  integer :: i, n
  character(len=:), allocatable :: filename

  filename = 'results.csv'
  dx = 1.0_dp / (nx - 1)
  r  = 0.4_dp                          ! nu*dt/dx**2, with nu = 1
  x  = [(real(i - 1, dp) * dx, i = 1, nx)]   ! implied-do array constructor
  allocate(u(nx))
  u = sin(pi * x)                      ! elemental intrinsic on a whole array

  do n = 1, nt
    call step_ftcs(u, r)
  end do

  ! Exact solution: u = exp(-pi**2 t) sin(pi x), with t = nt * r * dx**2
  t_end = nt * r * dx**2
  uexact = exp(-pi**2 * t_end) * sin(pi * x)
  print '(a, es10.3)', 'max error = ', maxval(abs(u - uexact))
  print '(a, es10.3)', 'RMS error = ', l2_error(uexact, u)

  call write_csv(filename, x, u)
end program heat1d
