program heat1d
  use heat1d_mod, only: dp, step_ftcs, l2_error, write_csv
  implicit none
  integer, parameter :: nxs(3) = [51, 101, 201] 
  real(dp), parameter :: pi = acos(-1.0_dp)
  real(dp), parameter :: r = 0.4_dp
  real(dp), parameter :: t_end = 0.08_dp
  real(dp) :: dxs(3), errs(3), dx
  real(dp), allocatable :: x(:), u(:), uexact(:)
  integer :: k, i, n, nx, nt

  do k = 1, size(nxs)
    nx = nxs(k)   ! Select the correct nx
    dx = 1.0_dp / (nx - 1)  ! Calculate dx
    nt = nint(t_end / (r * dx**2))  

    allocate(x(nx), u(nx), uexact(nx))
    x = [(real(i - 1, dp) * dx, i = 1, nx)]
    u = sin(pi * x)

    do n = 1, nt
      call step_ftcs(u, r)
    end do

    uexact = exp(-pi**2 * t_end) * sin(pi * x)
    dxs(k)  = dx
    errs(k) = l2_error(u, uexact)
    print '(a, i4, a, i6, a, es10.3)', 'nx = ', nx, '  nt = ', nt, '  L2 error = ', errs(k)

    deallocate(x, u, uexact)
  end do

  call write_csv('convergence.csv', dxs, errs)
end program heat1d