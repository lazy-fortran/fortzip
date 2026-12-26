    ! Included into each module that needs them, since the compiler inlines
    ! them only within a file. Offsets count from 0.

    pure integer(int64) function load64(a, i)
        !! The eight bytes from a(i) on, the first one lowest.
        integer(int8), intent(in) :: a(0:*)
        integer(int64), intent(in) :: i
        integer :: k
        if (LITTLE_ENDIAN) then
            load64 = transfer(a(i:i + 7), 0_int64)
        else
            load64 = 0
            do k = 7, 0, -1
                load64 = ior(shiftl(load64, 8), iand(int(a(i + k), int64), 255_int64))
            end do
        end if
    end function load64

    pure subroutine store64(a, i, word)
        integer(int8), intent(inout) :: a(0:*)
        integer(int64), intent(in) :: i, word
        integer :: k
        if (LITTLE_ENDIAN) then
            a(i:i + 7) = transfer(word, 0_int8, 8)
        else
            do k = 0, 7
                a(i + k) = transfer(int(iand(shiftr(word, 8 * k), 255_int64) - &
                    2 * iand(shiftr(word, 8 * k), 128_int64), int8), 0_int8)
            end do
        end if
    end subroutine store64
