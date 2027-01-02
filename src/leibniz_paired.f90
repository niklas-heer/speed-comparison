! Leibniz series with eight terms combined into one fraction, all in 64 bits.
! Each pair of terms, centred on m = 4, 8, 12, ..., is
!   1/(m-1) - 1/(m+1) = 2/(m**2 - 1)
! and four pairs share one division through 1/a + 1/b = (a+b)/(ab).
! The smallest terms are summed first. Sums exactly rounds + 1 terms.
program Leibniz_paired
    use, intrinsic :: iso_fortran_env, only: output_unit, dp => real64, i8 => int64
    implicit none
    integer, parameter :: block_groups = 2**20
    integer :: file_unit, rc, j, n
    integer(i8) :: i, rounds, groups
    real(dp) :: s, pairs, sign, top, m, a, b, c, d, ab, cd

    open (newunit=file_unit, file='rounds.txt', status='old', action='read', iostat=rc)
    if (rc /= 0) error stop 'Cannot open rounds.txt'
    read (file_unit, *, iostat=rc) rounds
    if (rc /= 0) error stop 'Cannot read rounds.txt'
    close (file_unit)

    groups = rounds / 8_i8

    ! s is the amount subtracted from the leading 1.
    ! First the one to seven terms left after the complete groups of eight.
    s = 0.0_dp
    sign = 1.0_dp
    do i = 8_i8 * groups + 1_i8, rounds
        s = s + sign / real(2_i8 * i + 1_i8, dp)
        sign = -sign
    end do

    ! Then eight terms (four pairs) per pass. Blocks keep the inner counter in
    ! 32 bits, which vectorizes better, whatever the number of rounds.
    pairs = 0.0_dp
    do while (groups > 0_i8)
        n = int(min(groups, int(block_groups, i8)))
        top = 16.0_dp * real(groups, dp)
        do j = 0, n - 1
            m = top - 16.0_dp * real(j, dp)
            a = m * m - 1.0_dp
            b = (m - 4.0_dp) * (m - 4.0_dp) - 1.0_dp
            c = (m - 8.0_dp) * (m - 8.0_dp) - 1.0_dp
            d = (m - 12.0_dp) * (m - 12.0_dp) - 1.0_dp
            ab = a * b
            cd = c * d
            pairs = pairs + ((a + b) * cd + (c + d) * ab) / (ab * cd)
        end do
        groups = groups - n
    end do

    write (output_unit, '(f18.16)') 4.0_dp * (1.0_dp - (s + 2.0_dp * pairs))
end program Leibniz_paired
