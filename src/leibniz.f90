program Leibniz
    use, intrinsic :: iso_fortran_env, only: output_unit, dp => real64
    implicit none
    integer :: i, file_unit, rc, rounds, full_rounds
    real(dp) :: pi, s0, s1, s2, s3, sign

    open (action='read', file="rounds.txt", iostat=rc, newunit=file_unit)
    read (file_unit, *, iostat=rc) rounds
    close (file_unit)

    full_rounds = (rounds / 4) * 4
    s0 = 0.0_dp
    s1 = 0.0_dp
    s2 = 0.0_dp
    s3 = 0.0_dp
    do i = 1, full_rounds, 4
        s0 = s0 - 1.0_dp / real(2 * i + 1, dp)
        s1 = s1 + 1.0_dp / real(2 * i + 3, dp)
        s2 = s2 - 1.0_dp / real(2 * i + 5, dp)
        s3 = s3 + 1.0_dp / real(2 * i + 7, dp)
    end do

    pi = 1.0_dp + (s0 + s1) + (s2 + s3)
    sign = -1.0_dp
    do i = full_rounds + 1, rounds
        pi = pi + sign / real(2 * i + 1, dp)
        sign = -sign
    end do

    pi = 4.0_dp * pi
    write (output_unit, '(f18.16)') pi
end program Leibniz
