module fortzip_zstd_tables
    !! Constants of Zstandard (RFC 8878) that reading and writing share.
    use iso_fortran_env, only: int8, int32, int64
    implicit none
    public

    integer(int64), parameter :: ZSTD_MAGIC = int(z'FD2FB528', int64)
    integer(int64), parameter :: ZSTD_SKIPPED_MAGIC = int(z'184D2A50', int64)     ! and the 15 after it
    integer, parameter :: ZSTD_BLOCK_MAX = 131072

    ! Symbols of the lengths of literals, of the lengths of matches and of the
    ! offsets: smallest value and number of bits that follow it.
    integer, parameter :: LL_LAST = 35, ML_LAST = 52, OF_LAST = 31
    integer :: i_
    integer(int32), parameter :: LL_FIRST(0:LL_LAST) = [(i_, i_ = 0, 15), 16, 18, 20, 22, 24, 28, 32, 40, &
        48, 64, 128, 256, 512, 1024, 2048, 4096, 8192, 16384, 32768, 65536]
    integer(int32), parameter :: LL_MORE(0:LL_LAST) = [(0, i_ = 0, 15), 1, 1, 1, 1, 2, 2, 3, 3, &
        4, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16]
    integer(int32), parameter :: ML_FIRST(0:ML_LAST) = [(i_ + 3, i_ = 0, 31), 35, 37, 39, 41, 43, 47, 51, 59, &
        67, 83, 99, 131, 259, 515, 1027, 2051, 4099, 8195, 16387, 32771, 65539]
    integer(int32), parameter :: ML_MORE(0:ML_LAST) = [(0, i_ = 0, 31), 1, 1, 1, 1, 2, 2, 3, 3, &
        4, 4, 5, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16]

    ! Smallest value and number of bits after it of each symbol, packed for reading: bits 8-15 the number, 32-63 the value
    integer(int64), parameter :: LL_VALUE(0:LL_LAST) = [(ior(shiftl(int(LL_FIRST(i_), int64), 32), &
        shiftl(int(LL_MORE(i_), int64), 8)), i_ = 0, LL_LAST)]
    integer(int64), parameter :: ML_VALUE(0:ML_LAST) = [(ior(shiftl(int(ML_FIRST(i_), int64), 32), &
        shiftl(int(ML_MORE(i_), int64), 8)), i_ = 0, ML_LAST)]
    integer(int64), parameter :: OF_VALUE(0:OF_LAST) = [(ior(shiftl(1_int64, 32 + i_), &
        shiftl(int(i_, int64), 8)), i_ = 0, OF_LAST)]

    ! Frequencies that need no table in the file, -1 for less than one.
    integer, parameter :: LL_COMMON_LOG = 6, ML_COMMON_LOG = 6, OF_COMMON_LOG = 5
    integer, parameter :: LL_LOG_MAX = 9, ML_LOG_MAX = 9, OF_LOG_MAX = 8
    integer(int32), parameter :: LL_COMMON(0:LL_LAST) = [4, 3, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 1, 1, 1, &
        2, 2, 2, 2, 2, 2, 2, 2, 2, 3, 2, 1, 1, 1, 1, 1, -1, -1, -1, -1]
    integer(int32), parameter :: ML_COMMON(0:ML_LAST) = [1, 4, 3, 2, 2, 2, 2, 2, 2, (1, i_ = 9, 45), &
        -1, -1, -1, -1, -1, -1, -1]
    integer(int32), parameter :: OF_COMMON(0:28) = [1, 1, 1, 1, 1, 1, 2, 2, 2, (1, i_ = 9, 23), &
        -1, -1, -1, -1, -1]

contains

    pure subroutine spread_symbols(frequency, last, log, symbol)
        !! The symbol of each state of a table with 2**log states.
        integer(int32), intent(in) :: frequency(0:)
        integer, intent(in) :: last, log
        integer(int32), intent(out) :: symbol(0:)
        integer :: high, mask, step, place, s, k
        mask = 2**log - 1
        high = mask
        do s = 0, last
            if (frequency(s) /= -1) cycle
            symbol(high) = s
            high = high - 1
        end do
        step = 2**(log - 1) + 2**log / 8 + 3
        place = 0
        do s = 0, last
            do k = 1, frequency(s)
                symbol(place) = s
                do
                    place = iand(place + step, mask)
                    if (place <= high) exit
                end do
            end do
        end do
    end subroutine spread_symbols

end module fortzip_zstd_tables
