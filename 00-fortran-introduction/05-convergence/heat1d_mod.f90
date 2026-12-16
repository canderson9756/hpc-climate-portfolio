module heat1d_mod
  use, intrinsic :: iso_fortran_env, only: dp => real64
  implicit none
  private
  public :: dp, step_ftcs, l2_error, write_csv

contains

  ! Function defining the l2 error measuring the distance between the numerical solution
  ! and the exact answer
  pure function l2_error(uexact, u) result(error)
    real(dp), intent(in) :: uexact(:)
    real(dp), intent(in) :: u(:)
    real(dp) :: error

    error = sqrt(sum((u-uexact)**2)/size(u))
  end function l2_error

  ! Advance u by one forward-time, centred-space step of u_t = nu * u_xx.
  ! r = nu*dt/dx**2 must be <= 0.5 for stability.
  subroutine step_ftcs(u, r)
    real(dp), intent(inout) :: u(:)        ! assumed-shape array: size comes with it
    real(dp), intent(in)    :: r
    integer :: n
    n = size(u)
    ! Whole-array slice expression: the right-hand side is evaluated
    ! completely before assignment, so this is a correct explicit update.
    u(2:n-1) = u(2:n-1) + r * (u(3:n) - 2.0_dp * u(2:n-1) + u(1:n-2))
  end subroutine step_ftcs

  ! Add the results to a csv so that it can be plotted using python
  subroutine write_csv(filename, x, u)
    character(len=*), intent(in) :: filename
    real(dp), intent(in) :: x(:), u(:)
    integer :: unit, i

    open(newunit=unit, file=filename, action='write')
    do i = 1, size(x)
        write(unit, '(es23.15, ",", es23.15)') x(i), u(i)
    end do    
    close(unit)
  end subroutine write_csv

end module heat1d_mod
