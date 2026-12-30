module fortzip_checksum
    !! CRC-32 (ISO 3309, as in gzip and PNG), Adler-32 (RFC 1950) and XXH64.
    use iso_fortran_env, only: int8, int16, int32, int64
    implicit none
    private
    public :: crc32, adler32, xxh64

    integer :: i_, k_
    logical, parameter :: LITTLE_ENDIAN = transfer([1_int8, 0_int8, 0_int8, 0_int8], 0_int32) == 1_int32
    ! Remainders of the single bits of a byte that 0 to 15 zero bytes follow,
    ! modulo the reflected polynomial EDB88320. Literals, because nvfortran does
    ! not finish with constants that refer to each other sixteen levels deep.
    integer(int32), parameter :: BITS(0:7, 0:15) = reshape([integer(int32) :: &
        1996959894, -301047508, 124634137, 249268274, 498536548, 997073096, 1994146192, &
        -306674912, 421212481, 842424962, 1684849924, -925267448, 1254232657, -1786501982, &
        -260485371, 998479947, 29518391, 59036782, 118073564, 236147128, 472294256, 944588512, &
        1889177024, -516613248, -1195612315, -1442199413, -1889364137, -978048785, 1343838111, &
        -1607291074, -1693165507, -312887749, 1029712304, 2059424608, -176118080, 812665793, &
        1625331586, -1044304124, 1492342857, -1310281582, -883108955, 1304994059, -1684979178, &
        -330071443, 64357019, 128714038, 257428076, 514856152, -1502147660, -1751183063, &
        -196140013, 871321191, 1742642382, -809682532, 1141601657, -2011763982, -861273954, &
        1109723005, -2075521286, -739959883, 2092642603, -109682090, 698204909, 1396409818, &
        393942083, 787884166, 1575768332, -1143430632, -1396686223, -2098101597, -560856313, &
        1716846671, -272471234, 83218493, 166436986, 332873972, 665747944, 1331495888, &
        -1631975520, -435877631, -1047601216, 1483520449, -1327926398, -1161567931, &
        -1359559477, -2036559913, -699917841, 2011248031, -1683665809, -331637089, 50740095, &
        101480190, 202960380, 405920760, 811841520, 1623683040, -577316475, 1616688459, &
        -1061590378, 1510200173, -1274566950, -1283568651, -1114795605, -1603656425, &
        -1659903626, -512834387, 430739227, 861478454, 1722956908, -849053480, 1102706673, &
        -2089553950, -1174676504, -1467567727, -1971559069, -813052793, 1147313999, &
        -2000339298, -889488515, 1317531835, -1368878703, -2019547805, -734966649, 1930665807, &
        -433635682, 390036349, 780072698, 1560145396], [8, 16])
    ! The remainders of all bytes. Constants, so that threads may share them.
    integer(int32), parameter :: T(0:255, 0:15) = reshape([((ieor(ieor( &
        ieor(BITS(0, k_) * iand(shiftr(i_, 0), 1), BITS(1, k_) * iand(shiftr(i_, 1), 1)), &
        ieor(BITS(2, k_) * iand(shiftr(i_, 2), 1), BITS(3, k_) * iand(shiftr(i_, 3), 1))), ieor( &
        ieor(BITS(4, k_) * iand(shiftr(i_, 4), 1), BITS(5, k_) * iand(shiftr(i_, 5), 1)), &
        ieor(BITS(6, k_) * iand(shiftr(i_, 6), 1), BITS(7, k_) * iand(shiftr(i_, 7), 1)))), &
        i_ = 0, 255), k_ = 0, 15)], [256, 16])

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
                T(iand(a, 255_int64), 15), T(ibits(a, 8, 8), 14)), T(ibits(a, 16, 8), 13)), &
                T(ibits(a, 24, 8), 12)), T(ibits(a, 32, 8), 11)), T(ibits(a, 40, 8), 10)), &
                T(ibits(a, 48, 8), 9)), T(shiftr(a, 56), 8))
            c = ieor(ieor(ieor(ieor(ieor(ieor(ieor(ieor(c, &
                T(iand(b, 255_int64), 7)), T(ibits(b, 8, 8), 6)), T(ibits(b, 16, 8), 5)), &
                T(ibits(b, 24, 8), 4)), T(ibits(b, 32, 8), 3)), T(ibits(b, 40, 8), 2)), &
                T(ibits(b, 48, 8), 1)), T(shiftr(b, 56), 0))
        end do
        do k = 16 * (n / 16), n - 1
            c = ieor(T(iand(ieor(c, int(data(k), int32)), 255), 0), shiftr(c, 8))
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

    pure integer(int64) function xxh64(data, seed) result(h)
        !! XXH64 of data, the checksum of Zstandard. The products are meant
        !! modulo 2**64, which is what the processor computes.
        integer(int8), intent(in), contiguous :: data(:)
        integer(int64), intent(in), optional :: seed
        integer(int64) :: start
        start = 0
        if (present(seed)) start = seed
        h = xxh64_of(data, size(data, kind=int64), start)
    end function xxh64

    pure integer(int64) function xxh64_of(data, n, seed) result(h)
        integer(int64), intent(in) :: n, seed
        integer(int8), intent(in) :: data(0:n - 1)
        integer(int64), parameter :: P1 = -7046029288634856825_int64, P2 = -4417276706812531889_int64, &
            P3 = 1609587929392839161_int64, P4 = -8796714831421723037_int64, P5 = 2870177450012600261_int64
        integer(int64) :: a, b, c, d, k, word
        integer :: j
        k = 0
        if (n >= 32) then
            a = seed + P1 + P2
            b = seed + P2
            c = seed
            d = seed - P1
            do k = 0, n - 32, 32
                a = P1 * ishftc(a + P2 * load64(data, k), 31)
                b = P1 * ishftc(b + P2 * load64(data, k + 8), 31)
                c = P1 * ishftc(c + P2 * load64(data, k + 16), 31)
                d = P1 * ishftc(d + P2 * load64(data, k + 24), 31)
            end do
            h = ishftc(a, 1) + ishftc(b, 7) + ishftc(c, 12) + ishftc(d, 18)
            h = joined(joined(joined(joined(h, a), b), c), d)
        else
            h = seed + P5
        end if
        h = h + n
        do while (k + 8 <= n)
            h = ishftc(ieor(h, P1 * ishftc(P2 * load64(data, k), 31)), 27) * P1 + P4
            k = k + 8
        end do
        if (k + 4 <= n) then
            word = 0
            do j = 3, 0, -1
                word = ior(shiftl(word, 8), iand(int(data(k + j), int64), 255_int64))
            end do
            h = ishftc(ieor(h, P1 * word), 23) * P2 + P3
            k = k + 4
        end if
        do k = k, n - 1
            h = ishftc(ieor(h, P5 * iand(int(data(k), int64), 255_int64)), 11) * P1
        end do
        h = P2 * ieor(h, shiftr(h, 33))
        h = P3 * ieor(h, shiftr(h, 29))
        h = ieor(h, shiftr(h, 32))
    contains
        pure integer(int64) function joined(h, lane)
            integer(int64), intent(in) :: h, lane
            joined = P1 * ieor(h, P1 * ishftc(P2 * lane, 31)) + P4
        end function joined
    end function xxh64_of

    include "fortzip_memory.inc"

end module fortzip_checksum
