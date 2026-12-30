program test_zstd
    !! Against the zstd library of the system, on inputs generated here: what it
    !! writes at every level is read, it reads what we write, and damaged frames
    !! end with an error or with the bytes that zstd reads from them. A number
    !! as argument makes that many changes to each frame, 150 without it.
    use iso_fortran_env, only: int8, int32, int64, real64
    use fortzip
    use zstd_reference
    implicit none
    integer, parameter :: LEVELS(10) = [-50, -5, 1, 2, 3, 5, 9, 13, 19, 22]
    integer, parameter :: SIZES(22) = [0, 1, 2, 3, 4, 5, 6, 7, 8, 15, 16, 31, 32, 63, 255, 256, 257, 1000, 4097, 70000, &
        131073, 500000]
    integer :: failures = 0, checked = 0, k, j, kind, rounds
    character(len=20) :: argument
    type(zstd_write_work_t), allocatable :: writing
    integer(int64) :: seed = 88172645463325252_int64
    type(zstd_read_work_t), allocatable :: work

    if (.not. zstd_open()) error stop "the zstd library is missing"
    allocate (work, writing)
    rounds = 150
    call get_command_argument(1, argument)
    if (argument /= "") read (argument, *) rounds
    call check_checksum()
    do k = 1, size(SIZES)
        do kind = 1, 7
            call check_input(made(kind, SIZES(k)), kind)
        end do
    end do
    call check_frames()
    call check_damage()
    write (*, '(a, i0, a, i0, a)') "zstd: ", checked, " checks, ", failures, " failures"
    if (failures > 0) error stop 1

contains

    subroutine check_checksum()
        ! From the specification of xxHash, seeds 0 and 2654435761 (sanity checks).
        integer(int8) :: none(0)
        call check(xxh64(none) == int(z'EF46DB3751D8E999', int64), "XXH64 of nothing")
        call check(xxh64([97_int8, 98_int8, 99_int8]) == int(z'44BC2CF5AD770999', int64), "XXH64 of abc")
    end subroutine check_checksum

    subroutine check_input(data, kind)
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: kind
        integer(int8), allocatable :: packed(:), back(:)
        character(len=60) :: name
        integer :: status, l
        do l = 1, size(LEVELS)
            if (size(data) > 200000 .and. LEVELS(l) > 13) cycle
            write (name, '(a, i0, a, i0, a, i0)') "kind ", kind, ", size ", size(data), ", level ", LEVELS(l)
            call ref_zstd_set(ZSTD_CHECKSUM_FLAG, modulo(l, 2))
            call ref_zstd_set(ZSTD_CONTENT_SIZE_FLAG, modulo(l / 2, 2))
            packed = ref_zstd_compress(data, LEVELS(l))
            call zstd_decompress(packed, back, status)
            call check(status == ZIP_OK, trim(name)//" is read")
            call check(same(back, data), trim(name)//" has the same bytes")
            call check_least(packed, data, trim(name))
        end do
        call check_writing(data, kind)
    end subroutine check_input

    subroutine check_least(packed, data, name)
        !! The first bytes are right, and what comes far behind them is not looked at.
        integer(int8), intent(in) :: packed(:), data(:)
        character(len=*), intent(in) :: name
        integer(int8), allocatable :: room(:), broken(:)
        integer(int64) :: n, least
        integer :: status, part
        allocate (room(size(data)))
        do part = 0, 4
            least = (size(data, kind=int64) * part) / 4
            room = 99_int8
            call zstd_decompress_into(packed, room, n, status, work, least)
            call check(status == ZIP_OK .and. n >= least .and. n <= size(data), name//" gives the least number of bytes")
            if (n < least .or. n > size(data)) return
            call check(same(room(:n), data(:n)), name//" gives the first bytes")
        end do
        if (size(data) < 200000) return
        broken = packed(:size(packed) - 1)
        call zstd_decompress_into(broken, room, n, status, work, 1000_int64)
        call check(status == ZIP_OK .and. n < 200000, name//" ends early")
        call zstd_decompress_into(broken, room, n, status, work)
        call check(status /= ZIP_OK, name//" misses its end")
    end subroutine check_least

    subroutine check_writing(data, kind)
        !! The same memory for all levels and sizes, as a program would use it.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: kind
        integer(int8), allocatable :: packed(:), theirs(:), ours(:)
        character(len=60) :: name
        integer(int64) :: n, needed
        integer :: status, l
        allocate (packed(zstd_bound(size(data, kind=int64)) + 100))
        do l = 1, 9
            write (name, '(a, i0, a, i0, a, i0)') "written: kind ", kind, ", size ", size(data), ", level ", l
            packed = 99_int8
            call zstd_compress_into(data, packed(:size(packed) - 100), n, status, writing, l, modulo(l, 3) /= 0)
            call check(status == ZIP_OK, trim(name)//" has room")
            call check(all(packed(size(packed) - 99:) == 99_int8), trim(name)//" stays in its room")
            call check(ref_zstd_decompress(packed(1:n), size(data), theirs), trim(name)//" is read by zstd")
            call check(same(theirs, data), trim(name)//" has the same bytes for zstd")
            call zstd_decompress(packed(1:n), ours, status)
            call check(status == ZIP_OK .and. same(ours, data), trim(name)//" is read by us")
            needed = n
            call zstd_compress_into(data, packed(:needed - 1), n, status, writing, l, modulo(l, 3) /= 0)
            if (status == ZIP_OK) then       ! a tighter room may lead to another way that fits
                call check(ref_zstd_decompress(packed(1:n), size(data), theirs), trim(name)//" is read from less room")
            else
                call check(status == ZIP_ERR_SPACE, trim(name)//" notices missing room")
            end if
        end do
    end subroutine check_writing

    subroutine check_frames()
        integer(int8), allocatable :: a(:), b(:), packed(:), back(:)
        integer(int8) :: room(1000), skipped(11)
        integer(int64) :: n
        integer :: status
        a = made(3, 700)
        b = made(4, 300)
        ! a skippable frame of three bytes, as RFC 8878 3.1.2 describes it
        skipped = [int(z'5E', int8), int(z'2A', int8), int(z'4D', int8), int(z'18', int8), 3_int8, 0_int8, 0_int8, 0_int8, &
            1_int8, 2_int8, 3_int8]
        call ref_zstd_set(ZSTD_CHECKSUM_FLAG, 1)
        call ref_zstd_set(ZSTD_CONTENT_SIZE_FLAG, 1)
        packed = [ref_zstd_compress(a, 3), skipped, ref_zstd_compress(b, 9)]
        call zstd_decompress_into(packed, room, n, status, work)
        call check(status == ZIP_OK .and. n == 1000, "two frames and a skipped one")
        call check(same(room, [a, b]), "two frames have the same bytes")
        call zstd_decompress_into(packed, room(:999), n, status, work)
        call check(status == ZIP_ERR_SPACE, "one byte too little room")
        call check(zstd_content_size(packed) == 700, "the size in the header")
        packed = ref_zstd_compress(a, 3)
        packed(size(packed)) = ieor(packed(size(packed)), 1_int8)
        call zstd_decompress(packed, back, status)
        call check(status == ZIP_ERR_CHECKSUM, "a wrong checksum")
        call zstd_decompress(packed(1:0), back, status)
        call check(status == ZIP_ERR_TRUNCATED, "no frame at all")
    end subroutine check_frames

    subroutine check_damage()
        ! What both read has the same bytes. zstd also reads frames with a stream
        ! that is not used up to its last bit, which RFC 8878, 4.2.2, calls damaged.
        integer(int8), allocatable :: data(:), packed(:), broken(:), theirs(:), ours(:)
        integer(int64) :: n, m
        integer :: status, l, changes, bit, at, accepted
        logical :: is_read
        allocate (theirs(200000), ours(200000))
        accepted = 0
        do kind = 2, 7
            data = made(kind, 3000 + 1000 * kind)
            do l = 3, 9, 2
                call ref_zstd_set(ZSTD_CHECKSUM_FLAG, 0)
                packed = ref_zstd_compress(data, LEVELS(l))
                do k = 1, rounds
                    broken = packed
                    changes = 1 + int(modulo(random(), 3_int64))
                    do j = 1, changes
                        at = 1 + int(modulo(random(), int(size(packed), int64)))
                        if (modulo(j, 2) == 1) at = 1 + modulo(at, min(200, size(packed)))
                        bit = int(modulo(random(), 8_int64))
                        broken(at) = ieor(broken(at), int(ibset(0, bit) - merge(256, 0, bit == 7), int8))
                    end do
                    if (modulo(k, 10) == 0) broken = broken(1:1 + int(modulo(random(), int(size(packed), int64))))
                    is_read = ref_zstd_decompress_into(broken, theirs, n)
                    ours = 77_int8
                    call zstd_decompress_into(broken, ours(:150000), m, status, work)
                    call check(all(ours(150001:) == 77_int8), "nothing is written behind the room")
                    if (.not. is_read) cycle
                    if (n > 150000) cycle
                    if (status == ZIP_OK) then
                        accepted = accepted + 1
                        call check(same(ours(1:m), theirs(1:n)), "a changed frame gives the same bytes")
                    else
                        call check(status == ZIP_ERR_DATA, "a changed frame is refused as damaged")
                    end if
                end do
            end do
        end do
        call check(accepted > rounds, "enough changed frames are readable")
    end subroutine check_damage

    function made(kind, n) result(data)
        integer, intent(in) :: kind, n
        integer(int8), allocatable :: data(:)
        character(len=8), parameter :: WORDS(12) = [character(len=8) :: "the ", "plasma ", "of ", "field ", "and ", &
            "search ", "engine", ", ", ". ", "in ", "crawler ", "page "]
        integer :: i, length, distance, c
        allocate (data(n))
        i = 1
        select case (kind)
        case (1)
            data = 65_int8
        case (2)
            do i = 1, n
                data(i) = int(modulo(random(), 256_int64) - 128, int8)
            end do
        case (3)                          ! words
            do while (i <= n)
                distance = 1 + int(modulo(iand(random(), random()), 12_int64))
                do c = 1, len_trim(WORDS(distance)) + 1
                    if (i > n) exit
                    data(i) = int(iachar(WORDS(distance)(c:c)), int8)
                    i = i + 1
                end do
            end do
        case (4)                          ! few symbols, unevenly
            do i = 1, n
                data(i) = int(48 + trailz(ior(random(), 512_int64)), int8)
            end do
        case (5)                          ! matches at all distances, short ones too
            do while (i <= n)
                if (i < 10 .or. modulo(random(), 3_int64) == 0) then
                    data(i) = int(modulo(random(), 256_int64) - 128, int8)
                    i = i + 1
                else
                    distance = 1 + int(modulo(random(), int(min(i - 1, ishft(1, int(modulo(random(), 19_int64)))), int64)))
                    do c = 1, 3 + int(modulo(random(), 40_int64))
                        if (i > n) exit
                        data(i) = data(i - distance)
                        i = i + 1
                    end do
                end if
            end do
        case (6)                          ! numbers that change slowly
            do i = 1, n
                data(i) = int(modulo(i / 8 / 256**modulo(i, 4), 128), int8)
            end do
        case (7)                          ! runs
            do while (i <= n)
                length = 1 + int(modulo(random(), 400_int64))
                data(i:min(n, i + length - 1)) = int(modulo(random(), 7_int64), int8)
                i = i + length
            end do
        end select
    end function made

    integer(int64) function random()
        !! Xorshift, the same on every machine. Not negative.
        seed = ieor(seed, shiftl(seed, 13))
        seed = ieor(seed, shiftr(seed, 7))
        seed = ieor(seed, shiftl(seed, 17))
        random = iand(seed, huge(seed))
    end function random

    logical function same(a, b)
        integer(int8), intent(in) :: a(:), b(:)
        same = size(a) == size(b)
        if (same) same = all(a == b)
    end function same

    subroutine check(ok, name)
        logical, intent(in) :: ok
        character(len=*), intent(in) :: name
        checked = checked + 1
        if (ok) return
        failures = failures + 1
        if (failures < 30) write (*, '(2a)') "FAIL ", name
    end subroutine check
end program test_zstd
