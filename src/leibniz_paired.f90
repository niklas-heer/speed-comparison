! Leibniz series with each -/+ pair of terms combined into one fraction:
!   1/(2i+1) - 1/(2i+3) = 2/((2i+1)(2i+3))
! This halves the number of divisions. The sum runs from the smallest terms to
! the largest to limit rounding error, and covers exactly rounds + 1 terms.
program Leibniz_paired
    use, intrinsic :: iso_fortran_env, only: output_unit, dp => real64, i8 => int64
    implicit none
    integer :: file_unit, rc
    integer(i8) :: i, rounds, full_rounds
    real(dp) :: pi, s, sign, x

    open (newunit=file_unit, file='rounds.txt', status='old', action='read', iostat=rc)
    if (rc /= 0) error stop 'Cannot open rounds.txt'
    read (file_unit, *, iostat=rc) rounds
    if (rc /= 0) error stop 'Cannot read rounds.txt'
    close (file_unit)

    full_rounds = (rounds / 4_i8) * 4_i8

    ! s is the amount subtracted from the leading 1.
    ! First the one to three terms left after the complete groups of four.
    s = 0.0_dp
    sign = 1.0_dp
    do i = full_rounds + 1_i8, rounds
        s = s + sign / real(2_i8 * i + 1_i8, dp)
        sign = -sign
    end do

    ! Then four terms (two pairs) per pass.
    do i = full_rounds - 3_i8, 1_i8, -4_i8
        x = 2.0_dp * real(i, dp)
        s = s + 2.0_dp / ((x + 1.0_dp) * (x + 3.0_dp)) &
              + 2.0_dp / ((x + 5.0_dp) * (x + 7.0_dp))
    end do

    pi = 4.0_dp * (1.0_dp - s)
    write (output_unit, '(f18.16)') pi
end program Leibniz_paired
