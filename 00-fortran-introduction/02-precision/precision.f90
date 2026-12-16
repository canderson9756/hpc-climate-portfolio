program precision
    use, intrinsic :: iso_fortran_env, only: dp => real64
    implicit none

    real(dp) :: a, b, a_sum, b_sum
    integer :: n_sums
    integer :: i

    a = 0.1
    a_sum = 0.0
    b = 0.1_dp
    b_sum = 0.0_dp

    print *, 'Precision of the non dp suffix:'
    print '(f22.18)', a
    print *, 'Precision of the dp suffix:'
    print '(f22.18)', b

    n_sums = 10000000
    do i=1, n_sums
        a_sum = a_sum + a
        b_sum = b_sum + b
    end do
    
    print *, 'Precision of the non dp suffix after 10 million additions:'
    print '(f30.18)', a_sum
    print *, 'Precision of the dp suffix after 10 million additions:'
    print '(f30.18)', b_sum
    
end program precision