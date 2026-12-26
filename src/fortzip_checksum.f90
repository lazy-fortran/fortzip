module fortzip_checksum
    !! CRC-32 (ISO 3309, as in gzip and PNG) and Adler-32 (RFC 1950).
    use iso_fortran_env, only: int8, int16, int32, int64
    implicit none
    private
    public :: crc32, adler32

    integer :: i_
    logical, parameter :: LITTLE_ENDIAN = transfer([1_int8, 0_int8, 0_int8, 0_int8], 0_int32) == 1_int32
    integer(int32), parameter :: ALL_BITS = -1, POLYNOMIAL = -306674912     ! EDB88320, reflected
    ! Remainders of the 256 bytes, after one to eight bits each, and then of a
    ! byte that k zero bytes follow. Constants, so that threads may share them.
    integer(int32), parameter :: B1(0:255) = [(ieor(shiftr(i_, 1), iand(-iand(i_, 1), POLYNOMIAL)), i_ = 0, 255)]
    integer(int32), parameter :: B2(0:255) = ieor(shiftr(B1, 1), iand(-iand(B1, 1), POLYNOMIAL))
    integer(int32), parameter :: B3(0:255) = ieor(shiftr(B2, 1), iand(-iand(B2, 1), POLYNOMIAL))
    integer(int32), parameter :: B4(0:255) = ieor(shiftr(B3, 1), iand(-iand(B3, 1), POLYNOMIAL))
    integer(int32), parameter :: B5(0:255) = ieor(shiftr(B4, 1), iand(-iand(B4, 1), POLYNOMIAL))
    integer(int32), parameter :: B6(0:255) = ieor(shiftr(B5, 1), iand(-iand(B5, 1), POLYNOMIAL))
    integer(int32), parameter :: B7(0:255) = ieor(shiftr(B6, 1), iand(-iand(B6, 1), POLYNOMIAL))
    integer(int32), parameter :: T0(0:255) = ieor(shiftr(B7, 1), iand(-iand(B7, 1), POLYNOMIAL))
    integer(int32), parameter :: T1(0:255) = [(ieor(shiftr(T0(i_), 8), T0(iand(T0(i_), 255))), i_ = 0, 255)]
    integer(int32), parameter :: T2(0:255) = [(ieor(shiftr(T1(i_), 8), T0(iand(T1(i_), 255))), i_ = 0, 255)]
    integer(int32), parameter :: T3(0:255) = [(ieor(shiftr(T2(i_), 8), T0(iand(T2(i_), 255))), i_ = 0, 255)]
    integer(int32), parameter :: T4(0:255) = [(ieor(shiftr(T3(i_), 8), T0(iand(T3(i_), 255))), i_ = 0, 255)]
    integer(int32), parameter :: T5(0:255) = [(ieor(shiftr(T4(i_), 8), T0(iand(T4(i_), 255))), i_ = 0, 255)]
    integer(int32), parameter :: T6(0:255) = [(ieor(shiftr(T5(i_), 8), T0(iand(T5(i_), 255))), i_ = 0, 255)]
    integer(int32), parameter :: T7(0:255) = [(ieor(shiftr(T6(i_), 8), T0(iand(T6(i_), 255))), i_ = 0, 255)]
    integer(int32), parameter :: T8(0:255) = [(ieor(shiftr(T7(i_), 8), T0(iand(T7(i_), 255))), i_ = 0, 255)]
    integer(int32), parameter :: T9(0:255) = [(ieor(shiftr(T8(i_), 8), T0(iand(T8(i_), 255))), i_ = 0, 255)]
    integer(int32), parameter :: T10(0:255) = [(ieor(shiftr(T9(i_), 8), T0(iand(T9(i_), 255))), i_ = 0, 255)]
    integer(int32), parameter :: T11(0:255) = [(ieor(shiftr(T10(i_), 8), T0(iand(T10(i_), 255))), i_ = 0, 255)]
    integer(int32), parameter :: T12(0:255) = [(ieor(shiftr(T11(i_), 8), T0(iand(T11(i_), 255))), i_ = 0, 255)]
    integer(int32), parameter :: T13(0:255) = [(ieor(shiftr(T12(i_), 8), T0(iand(T12(i_), 255))), i_ = 0, 255)]
    integer(int32), parameter :: T14(0:255) = [(ieor(shiftr(T13(i_), 8), T0(iand(T13(i_), 255))), i_ = 0, 255)]
    integer(int32), parameter :: T15(0:255) = [(ieor(shiftr(T14(i_), 8), T0(iand(T14(i_), 255))), i_ = 0, 255)]

contains

    integer(int32) function crc32(data, previous) result(crc)
        !! CRC-32 of data, continuing from `previous` (0 for an empty prefix).
        integer(int8), intent(in), contiguous :: data(:)
        integer(int32), intent(in), optional :: previous
        crc = 0
        if (present(previous)) crc = previous
        crc = not(crc_of(data, size(data, kind=int64), not(crc)))
    end function crc32

    pure integer(int32) function crc_of(data, n, start) result(c)
        !! Sixteen bytes at a time (slicing, Kounavis and Berry 2005).
        integer(int64), intent(in) :: n
        integer(int8), intent(in) :: data(0:n - 1)
        integer(int32), intent(in) :: start
        integer(int64) :: k, a, b
        c = start
        do k = 0, n - 16, 16
            a = ieor(load64(data, k), iand(int(c, int64), 4294967295_int64))
            b = load64(data, k + 8)
            c = ieor(ieor(ieor(ieor(ieor(ieor(ieor( &
                T15(iand(a, 255_int64)), T14(ibits(a, 8, 8))), T13(ibits(a, 16, 8))), &
                T12(ibits(a, 24, 8))), T11(ibits(a, 32, 8))), T10(ibits(a, 40, 8))), &
                T9(ibits(a, 48, 8))), T8(shiftr(a, 56)))
            c = ieor(ieor(ieor(ieor(ieor(ieor(ieor(ieor(c, &
                T7(iand(b, 255_int64))), T6(ibits(b, 8, 8))), T5(ibits(b, 16, 8))), &
                T4(ibits(b, 24, 8))), T3(ibits(b, 32, 8))), T2(ibits(b, 40, 8))), &
                T1(ibits(b, 48, 8))), T0(shiftr(b, 56)))
        end do
        do k = 16 * (n / 16), n - 1
            c = ieor(T0(iand(ieor(c, int(data(k), int32)), 255)), shiftr(c, 8))
        end do
    end function crc_of

    integer(int32) function adler32(data, previous) result(adler)
        !! Adler-32 of data, continuing from `previous` (1 for an empty prefix).
        integer(int8), intent(in), contiguous :: data(:)
        integer(int32), intent(in), optional :: previous
        adler = 1
        if (present(previous)) adler = previous
        adler = adler_of(data, size(data, kind=int64), adler)
    end function adler32

    pure integer(int32) function adler_of(data, n, start) result(adler)
        !! With a the sum of the bytes and b the sum of all values of a, a row of
        !! WIDTH bytes adds to b WIDTH times the value of a before it, and each
        !! byte times its distance to the end of the row. `column` sums the
        !! bytes of each column, `before` the values of `column` before each
        !! row: over ROWS rows in 16 bits, at most 120 * 255, and over GROUPS
        !! groups in 32 bits.
        integer(int64), intent(in) :: n
        integer(int8), intent(in) :: data(0:n - 1)
        integer(int32), intent(in) :: start
        integer, parameter :: WIDTH = 32, ROWS = 16, GROUPS = 16
        integer(int64), parameter :: BASE = 65521, BLOCK = WIDTH * ROWS * GROUPS
        integer(int16) :: column(0:WIDTH - 1), before(0:WIDTH - 1)
        integer(int32) :: columns(0:WIDTH - 1), befores(0:WIDTH - 1)
        integer(int64) :: a, b, k, row
        integer :: g, r, j
        a = iand(start, 65535)
        b = shiftr(start, 16)
        row = 0
        do while (n - row >= BLOCK)
            columns = 0
            befores = 0
            do g = 1, GROUPS
                column = 0
                before = 0
                do r = 1, ROWS
                    do j = 0, WIDTH - 1
                        before(j) = before(j) + column(j)
                        column(j) = column(j) + iand(int(data(row + j), int16), 255_int16)
                    end do
                    row = row + WIDTH
                end do
                do j = 0, WIDTH - 1
                    befores(j) = befores(j) + ROWS * columns(j) + before(j)
                    columns(j) = columns(j) + column(j)
                end do
            end do
            b = b + BLOCK * a
            do j = 0, WIDTH - 1
                b = b + int(WIDTH, int64) * befores(j) + int(WIDTH - j, int64) * columns(j)
                a = a + columns(j)
            end do
            a = modulo(a, BASE)
            b = modulo(b, BASE)
        end do
        do k = row, n - 1
            a = a + iand(int(data(k), int64), 255_int64)
            b = b + a
        end do
        a = modulo(a, BASE)
        b = modulo(b, BASE)
        adler = ior(shiftl(int(b - 65536 * shiftr(b, 15), int32), 16), int(a, int32))
    end function adler_of

    include "fortzip_memory.inc"

end module fortzip_checksum
