module fortzip_unzstd
    !! Reading of Zstandard (RFC 8878). Bit streams are read from their end. The
    !! place in one is the number of bits before it in the whole input, so that
    !! a damaged stream is noticed by a place in front of its start.
    use iso_fortran_env, only: int8, int16, int32, int64
    use fortzip_checksum, only: xxh64
    use fortzip_inflate, only: ZIP_OK, ZIP_ERR_DATA, ZIP_ERR_TRUNCATED, ZIP_ERR_CHECKSUM, &
        ZIP_ERR_HEADER, ZIP_ERR_SPACE
    use fortzip_zstd_tables
    implicit none
    private
    public :: zstd_decompress, zstd_decompress_into, zstd_content_size, zstd_read_work_t

    logical, parameter :: LITTLE_ENDIAN = transfer([1_int8, 0_int8, 0_int8, 0_int8], 0_int32) == 1_int32
    integer, parameter :: HUFFMAN_LOG_MAX = 11, WEIGHT_LOG_MAX = 6
    integer(int64), parameter :: MARGIN = 32     ! that copies may write behind their end
    ! Of the 57 bits that are read at once, the next three states need this many at most
    integer, parameter :: ENOUGH = 57 - LL_LOG_MAX - ML_LOG_MAX - OF_LOG_MAX

    type :: codes_t
        !! For each state: bits 0-7 the bits that lead to the next one, 8-15 the
        !! bits that follow the value, 16-31 the smallest next state, 32-63 the smallest value.
        integer(int64) :: state(0:511) = 0
        integer :: log = -1              ! -1: there is no table yet
    end type codes_t

    type :: zstd_read_work_t
        !! Memory that one call after another may use, each thread its own.
        private
        integer(int8) :: literals(0:ZSTD_BLOCK_MAX + MARGIN - 1) = 0_int8
        integer(int16) :: huffman(0:2**HUFFMAN_LOG_MAX - 1) = 0_int16     ! bits 0-7 length of the code, then the byte
        logical :: has_huffman = .false.
        type(codes_t) :: ll, ml, of
    end type zstd_read_work_t

contains

    pure integer(int64) function zstd_content_size(src) result(n)
        !! Size of the content by the header of the first frame, -1 if it is not
        !! stated or there is none.
        integer(int8), intent(in), contiguous :: src(:)
        integer(int64) :: pos
        logical :: has_sum
        integer :: status
        pos = 0
        call frame_header(src, size(src, kind=int64), pos, n, has_sum, status)
        if (status /= ZIP_OK) n = -1
    end function zstd_content_size

    subroutine zstd_decompress(src, out, status, work)
        !! The content of all frames of src. Many small calls are faster with `work`.
        integer(int8), intent(in), contiguous :: src(:)
        integer(int8), allocatable, intent(out) :: out(:)
        integer, intent(out) :: status
        type(zstd_read_work_t), intent(inout), optional, target :: work
        type(zstd_read_work_t), pointer :: memory
        integer(int8), allocatable :: buffer(:)
        integer(int64) :: n, room
        if (present(work)) then
            memory => work
        else
            allocate (memory)
        end if
        ! A stated size may be a lie. No block of 4 bytes gives more than ZSTD_BLOCK_MAX.
        room = zstd_content_size(src)
        if (room < 0) room = max(4096_int64, 4 * size(src, kind=int64))
        room = min(room, (size(src, kind=int64) / 4 + 1) * ZSTD_BLOCK_MAX)
        do
            allocate (buffer(room))
            call zstd_decompress_into(src, buffer, n, status, memory)
            if (status /= ZIP_ERR_SPACE) exit
            deallocate (buffer)
            room = 2 * room + 4096
        end do
        if (.not. present(work)) deallocate (memory)
        if (status /= ZIP_OK) n = 0
        if (n == room) then
            call move_alloc(buffer, out)
        else
            allocate (out(n))
            out(:) = buffer(1:n)
        end if
    end subroutine zstd_decompress

    subroutine zstd_decompress_into(src, dst, n, status, work, least)
        !! The content of all frames of src in the first `n` bytes of the
        !! caller's dst. ZIP_ERR_SPACE if it does not fit. Bytes of dst behind it
        !! may change. Frames that need a dictionary are refused.
        !!
        !! With `least` it may end as soon as there are so many bytes, of which
        !! no checksum has been compared then. The caller has to know in another
        !! way that they are right.
        integer(int8), intent(in), contiguous :: src(:)
        integer(int8), intent(inout), contiguous :: dst(:)
        integer(int64), intent(out) :: n
        integer, intent(out) :: status
        type(zstd_read_work_t), intent(inout) :: work
        integer(int64), intent(in), optional :: least
        integer(int64) :: pos, total, wanted
        wanted = huge(wanted)
        if (present(least)) wanted = least
        n = 0
        pos = 0
        total = size(src, kind=int64)
        status = ZIP_ERR_TRUNCATED
        do
            if (pos + 4 > total) return
            if (iand(little(src, pos, 4), -16_int64) == ZSTD_SKIPPED_MAGIC) then
                if (pos + 8 > total) return
                pos = pos + 8 + little(src, pos + 4, 4)
                if (pos > total) return
                status = ZIP_OK
            else
                call frame(src, total, dst, size(dst, kind=int64), wanted, pos, n, status, work)
                if (status /= ZIP_OK .or. n >= wanted) return
            end if
            if (pos == total) return
            status = ZIP_ERR_TRUNCATED
        end do
    end subroutine zstd_decompress_into

    ! --- frames and blocks --------------------------------------------------

    pure subroutine frame_header(src, total, pos, content, has_sum, status)
        integer(int64), intent(in) :: total
        integer(int8), intent(in) :: src(0:total - 1)
        integer(int64), intent(inout) :: pos
        integer(int64), intent(out) :: content
        logical, intent(out) :: has_sum
        integer, intent(out) :: status
        integer, parameter :: ID_SIZE(0:3) = [0, 1, 2, 4]
        integer :: flags, id_bytes, content_bytes
        logical :: is_single
        content = -1
        has_sum = .false.
        status = ZIP_ERR_TRUNCATED
        if (pos + 5 > total) return
        status = ZIP_ERR_HEADER
        if (little(src, pos, 4) /= ZSTD_MAGIC) return
        flags = int(little(src, pos + 4, 1))
        pos = pos + 5
        if (btest(flags, 3)) return
        has_sum = btest(flags, 2)
        is_single = btest(flags, 5)
        id_bytes = ID_SIZE(iand(flags, 3))
        content_bytes = 0
        if (is_single) content_bytes = 1
        if (flags >= 64) content_bytes = 2**ibits(flags, 6, 2)
        status = ZIP_ERR_TRUNCATED
        if (.not. is_single) pos = pos + 1     ! the window, all output is at hand anyway
        if (pos + id_bytes + content_bytes > total) return
        status = ZIP_ERR_HEADER
        if (little(src, pos, id_bytes) /= 0) return
        pos = pos + id_bytes
        if (content_bytes > 0) then
            content = little(src, pos, content_bytes)
            if (content_bytes == 2) content = content + 256
            if (content < 0) return
        end if
        pos = pos + content_bytes
        status = ZIP_OK
    end subroutine frame_header

    subroutine frame(src, total, dst, room, wanted, pos, n, status, work)
        integer(int64), intent(in) :: total, room, wanted
        integer(int8), intent(in) :: src(0:total - 1)
        integer(int8), intent(inout) :: dst(0:room - 1)
        integer(int64), intent(inout) :: pos, n
        integer, intent(out) :: status
        type(zstd_read_work_t), intent(inout) :: work
        integer(int64) :: content, start, header, length, repeated(3)
        logical :: has_sum
        call frame_header(src, total, pos, content, has_sum, status)
        if (status /= ZIP_OK) return
        start = n
        repeated = [1, 4, 8]
        work%has_huffman = .false.
        work%ll%log = -1
        work%ml%log = -1
        work%of%log = -1
        do
            status = ZIP_ERR_TRUNCATED
            if (pos + 3 > total) return
            header = little(src, pos, 3)
            pos = pos + 3
            length = shiftr(header, 3)
            status = ZIP_ERR_DATA
            if (length > ZSTD_BLOCK_MAX) return
            select case (ibits(header, 1, 2))
            case (0)
                status = ZIP_ERR_TRUNCATED
                if (pos + length > total) return
                status = ZIP_ERR_SPACE
                if (n + length > room) return
                dst(n:n + length - 1) = src(pos:pos + length - 1)
                pos = pos + length
                n = n + length
            case (1)
                status = ZIP_ERR_TRUNCATED
                if (pos + 1 > total) return
                status = ZIP_ERR_SPACE
                if (n + length > room) return
                dst(n:n + length - 1) = src(pos)
                pos = pos + 1
                n = n + length
            case (2)
                status = ZIP_ERR_TRUNCATED
                if (pos + length > total) return
                call block(src, pos, pos + length, dst, room, wanted, start, n, repeated, work, status)
                if (status /= ZIP_OK .or. n >= wanted) return
                pos = pos + length
            case default
                return
            end select
            if (btest(header, 0)) exit
            status = ZIP_OK
            if (n >= wanted) return
        end do
        status = ZIP_ERR_DATA
        if (content >= 0 .and. content /= n - start) return
        if (has_sum) then
            status = ZIP_ERR_TRUNCATED
            if (pos + 4 > total) return
            status = ZIP_ERR_CHECKSUM
            if (little(src, pos, 4) /= iand(xxh64(dst(start:n - 1)), 4294967295_int64)) return
            pos = pos + 4
        end if
        status = ZIP_OK
    end subroutine frame

    subroutine block(src, first, end, dst, room, wanted, start, n, repeated, work, status)
        !! The compressed block src(first:end - 1).
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(in) :: first, end, room, wanted, start
        integer(int8), intent(inout) :: dst(0:room - 1)
        integer(int64), intent(inout) :: n, repeated(3)
        type(zstd_read_work_t), intent(inout) :: work
        integer, intent(out) :: status
        integer(int64) :: pos, literals, sequences
        integer :: modes
        logical :: is_right
        status = ZIP_ERR_DATA
        pos = first
        call read_literals(src, pos, end, work, literals, is_right)
        if (.not. is_right .or. pos >= end) return
        sequences = little(src, pos, 1)
        pos = pos + 1
        if (sequences == 255) then
            if (pos + 2 > end) return
            sequences = little(src, pos, 2) + 32512
            pos = pos + 2
        else if (sequences >= 128) then
            if (pos + 1 > end) return
            sequences = 256 * (sequences - 128) + little(src, pos, 1)
            pos = pos + 1
        end if
        if (sequences == 0) then
            if (pos /= end) return
            if (n + literals > room) then
                status = ZIP_ERR_SPACE
                return
            end if
            dst(n:n + literals - 1) = work%literals(0:literals - 1)
            n = n + literals
            status = ZIP_OK
            return
        end if
        if (pos >= end) return
        modes = int(little(src, pos, 1))
        pos = pos + 1
        if (iand(modes, 3) /= 0) return
        call read_codes(src, pos, end, ibits(modes, 6, 2), LL_COMMON, LL_COMMON_LOG, LL_LOG_MAX, LL_LAST, &
            LL_VALUE, work%ll, is_right)
        if (.not. is_right) return
        call read_codes(src, pos, end, ibits(modes, 4, 2), OF_COMMON, OF_COMMON_LOG, OF_LOG_MAX, OF_LAST, &
            OF_VALUE, work%of, is_right)
        if (.not. is_right) return
        call read_codes(src, pos, end, ibits(modes, 2, 2), ML_COMMON, ML_COMMON_LOG, ML_LOG_MAX, ML_LAST, &
            ML_VALUE, work%ml, is_right)
        if (.not. is_right) return
        call run_sequences(src, pos, end, sequences, work%ll, work%ml, work%of, work%literals, literals, &
            dst, room, wanted, start, n, repeated, status)
    end subroutine block

    ! --- literals -----------------------------------------------------------

    subroutine read_literals(src, pos, end, work, n, is_right)
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(inout) :: pos
        integer(int64), intent(in) :: end
        type(zstd_read_work_t), intent(inout) :: work
        integer(int64), intent(out) :: n
        logical, intent(out) :: is_right
        integer(int64) :: header, packed, last, part, ends(4), starts(4)
        integer :: kind, form, bytes
        is_right = .false.
        n = 0
        if (pos >= end) return
        header = little(src, pos, 1)
        kind = int(iand(header, 3_int64))
        form = int(ibits(header, 2, 2))
        if (kind < 2) then
            bytes = 1
            if (form == 1) bytes = 2
            if (form == 3) bytes = 3
        else
            bytes = max(3, form + 2)
        end if
        if (pos + bytes > end) return
        header = little(src, pos, bytes)
        pos = pos + bytes
        if (kind < 2) then
            n = shiftr(header, 4)
            if (bytes == 1) n = shiftr(header, 3)
            if (n > ZSTD_BLOCK_MAX) return
            if (kind == 0) then
                if (pos + n > end) return
                work%literals(0:n - 1) = src(pos:pos + n - 1)
                pos = pos + n
            else
                if (pos >= end) return
                work%literals(0:n - 1) = src(pos)
                pos = pos + 1
            end if
            is_right = .true.
            return
        end if
        select case (form)
        case (0, 1)
            n = ibits(header, 4, 10)
            packed = ibits(header, 14, 10)
        case (2)
            n = ibits(header, 4, 14)
            packed = ibits(header, 18, 14)
        case (3)
            n = ibits(header, 4, 18)
            packed = ibits(header, 22, 18)
        end select
        if (n > ZSTD_BLOCK_MAX .or. pos + packed > end) return
        last = pos + packed
        if (kind == 2) then
            call read_huffman(src, pos, last, work%huffman, work%has_huffman)
        end if
        if (.not. work%has_huffman) return
        if (form == 0) then
            ends(1) = stream_end(src, pos, last)
            if (ends(1) < 0) return
            call one_stream(src, work%huffman, ends(1), work%literals, 0_int64, n)
            is_right = ends(1) == 8 * pos
        else
            if (pos + 6 > last .or. n < 6) return
            starts(1) = pos + 6
            starts(2) = starts(1) + little(src, pos, 2)
            starts(3) = starts(2) + little(src, pos + 2, 2)
            starts(4) = starts(3) + little(src, pos + 4, 2)
            if (starts(4) >= last) return
            ends(1) = stream_end(src, starts(1), starts(2))
            ends(2) = stream_end(src, starts(2), starts(3))
            ends(3) = stream_end(src, starts(3), starts(4))
            ends(4) = stream_end(src, starts(4), last)
            part = (n + 3) / 4
            if (any(ends < 0) .or. 3 * part > n) return
            call four_streams(src, work%huffman, ends, work%literals, part, n)
            is_right = all(ends == 8 * starts)
        end if
        pos = last
    end subroutine read_literals

    subroutine four_streams(src, table, place, out, part, n)
        !! Four streams at once, since the processor works on them side by side.
        integer(int8), intent(in) :: src(0:*)
        integer(int16), intent(in) :: table(0:*)
        integer(int64), intent(inout) :: place(4)
        integer(int8), intent(inout) :: out(0:*)
        integer(int64), intent(in) :: part, n
        integer(int64) :: p1, p2, p3, p4, w1, w2, w3, w4, k, i, rounds
        integer(int32) :: e1, e2, e3, e4, s1, s2, s3, s4
        integer :: j
        p1 = place(1)
        p2 = place(2)
        p3 = place(3)
        p4 = place(4)
        k = 0
        do
            ! As many rounds as surely stay behind the start of the input.
            rounds = min((n - 3 * part - k) / 5, (min(p1, p2, p3, p4) - 64) / (5 * HUFFMAN_LOG_MAX))
            if (rounds < 1) exit
            do i = 1, rounds
                w1 = bits_inside(src, p1)
                w2 = bits_inside(src, p2)
                w3 = bits_inside(src, p3)
                w4 = bits_inside(src, p4)
                s1 = 0
                s2 = 0
                s3 = 0
                s4 = 0
                !GCC$ unroll 5
                do j = 0, 4
                    e1 = table(shiftr(w1, 64 - HUFFMAN_LOG_MAX))
                    e2 = table(shiftr(w2, 64 - HUFFMAN_LOG_MAX))
                    e3 = table(shiftr(w3, 64 - HUFFMAN_LOG_MAX))
                    e4 = table(shiftr(w4, 64 - HUFFMAN_LOG_MAX))
                    w1 = shiftl(w1, iand(e1, 63))
                    w2 = shiftl(w2, iand(e2, 63))
                    w3 = shiftl(w3, iand(e3, 63))
                    w4 = shiftl(w4, iand(e4, 63))
                    out(k + j) = int(shifta(e1, 8), int8)
                    out(k + j + part) = int(shifta(e2, 8), int8)
                    out(k + j + 2 * part) = int(shifta(e3, 8), int8)
                    out(k + j + 3 * part) = int(shifta(e4, 8), int8)
                    s1 = s1 + e1
                    s2 = s2 + e2
                    s3 = s3 + e3
                    s4 = s4 + e4
                end do
                p1 = p1 - iand(s1, 255)  ! the five lengths together stay below 256
                p2 = p2 - iand(s2, 255)
                p3 = p3 - iand(s3, 255)
                p4 = p4 - iand(s4, 255)
                k = k + 5
            end do
        end do
        place = [p1, p2, p3, p4]
        call one_stream(src, table, place(1), out, k, part)
        call one_stream(src, table, place(2), out, part + k, 2 * part)
        call one_stream(src, table, place(3), out, 2 * part + k, 3 * part)
        call one_stream(src, table, place(4), out, 3 * part + k, n)
    end subroutine four_streams

    pure subroutine one_stream(src, table, place, out, from, to)
        integer(int8), intent(in) :: src(0:*)
        integer(int16), intent(in) :: table(0:*)
        integer(int64), intent(inout) :: place
        integer(int8), intent(inout) :: out(0:*)
        integer(int64), intent(in) :: from, to
        integer(int64) :: k, w
        integer(int32) :: entry
        integer :: left
        left = 0
        do k = from, to - 1
            if (left == 0) then
                w = bits_before(src, place)
                left = 5
            end if
            left = left - 1
            entry = table(shiftr(w, 64 - HUFFMAN_LOG_MAX))
            out(k) = int(shifta(entry, 8), int8)
            w = shiftl(w, iand(entry, 63))
            place = place - iand(entry, 63)
        end do
    end subroutine one_stream

    pure subroutine read_huffman(src, pos, end, table, is_right)
        !! The table always has 2**HUFFMAN_LOG_MAX entries, so that its index
        !! is a shift by a constant.
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(inout) :: pos
        integer(int64), intent(in) :: end
        integer(int16), intent(inout) :: table(0:2**HUFFMAN_LOG_MAX - 1)
        logical, intent(out) :: is_right
        integer(int32) :: weight(0:255), next(HUFFMAN_LOG_MAX + 2)
        integer(int16) :: entry
        integer :: head, n, k, sum, rest, width, to
        is_right = .false.
        if (pos >= end) return
        head = int(little(src, pos, 1))
        pos = pos + 1
        weight = 0
        if (head >= 128) then
            n = head - 127
            if (pos + (n + 1) / 2 > end) return
            do k = 0, n - 1
                weight(k) = int(ibits(little(src, pos + k / 2, 1), 4 - 4 * iand(k, 1), 4))
            end do
            pos = pos + (n + 1) / 2
        else
            if (pos + head > end) return
            call read_weights(src, pos, pos + head, weight, n)
            if (n == 0) return
            pos = pos + head
        end if
        if (any(weight(0:n - 1) > HUFFMAN_LOG_MAX)) return
        ! The weight of the last symbol fills the sum up to a power of two.
        sum = 0
        do k = 0, n - 1
            if (weight(k) > 0) sum = sum + 2**(weight(k) - 1)
        end do
        if (sum == 0) return
        k = bit_size(sum) - leadz(sum)
        if (k > HUFFMAN_LOG_MAX) return
        rest = 2**k - sum
        if (popcnt(rest) /= 1) return
        weight(n) = trailz(rest) + 1
        ! Symbols of small weight, which have long codes, come first.
        next = 0
        do head = 0, n
            if (weight(head) > 0) next(weight(head) + 1) = next(weight(head) + 1) + 2**(weight(head) - 1)
        end do
        do head = 2, size(next)
            next(head) = next(head) + next(head - 1)
        end do
        do head = 0, n
            if (weight(head) == 0) cycle
            width = shiftl(1, weight(head) - 1 + HUFFMAN_LOG_MAX - k)
            entry = int(256 * (head - 2 * iand(head, 128)) + k + 1 - weight(head), int16)
            to = shiftl(next(weight(head)), HUFFMAN_LOG_MAX - k)
            next(weight(head)) = next(weight(head)) + shiftl(1, weight(head) - 1)
            if (width >= 4) then
                do to = to, to + width - 1, 4
                    table(to:to + 3) = entry
                end do
            else
                table(to) = entry
                table(to + width - 1) = entry
            end if
        end do
        is_right = .true.
    end subroutine read_huffman

    pure subroutine read_weights(src, first, end, weight, n)
        !! The weights in src(first:end - 1), packed with two states that take turns.
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(in) :: first, end
        integer(int32), intent(inout) :: weight(0:)
        integer, intent(out) :: n
        integer(int32) :: frequency(0:HUFFMAN_LOG_MAX), next(0:HUFFMAN_LOG_MAX)
        integer(int32), dimension(0:2**WEIGHT_LOG_MAX - 1) :: symbol, bits, base
        integer(int64) :: pos, place
        integer :: log, last, k, state(2), turn
        n = 0
        pos = first
        call read_frequencies(src, pos, end, HUFFMAN_LOG_MAX, WEIGHT_LOG_MAX, frequency, last, log)
        if (log == 0) return
        call spread_symbols(frequency, last, log, symbol)
        next = abs(frequency)
        do k = 0, 2**log - 1
            bits(k) = log - (31 - leadz(next(symbol(k))))
            base(k) = shiftl(next(symbol(k)), bits(k)) - 2**log
            next(symbol(k)) = next(symbol(k)) + 1
        end do
        place = stream_end(src, pos, end)
        if (place < 0) return
        do turn = 1, 2
            state(turn) = int(taken(bits_before(src, place), log))
            place = place - log
        end do
        if (place < 8 * pos) return
        turn = 1
        do
            if (n > 253) then
                n = 0
                return
            end if
            weight(n) = symbol(state(turn))
            n = n + 1
            k = bits(state(turn))
            state(turn) = base(state(turn)) + int(taken(bits_before(src, place), k))
            place = place - k
            turn = 3 - turn
            if (place < 8 * pos) exit
        end do
        weight(n) = symbol(state(turn))
        n = n + 1
    end subroutine read_weights

    ! --- tables of the sequences --------------------------------------------

    pure subroutine read_codes(src, pos, end, mode, common, common_log, log_max, last_max, value, codes, is_right)
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(inout) :: pos
        integer(int64), intent(in) :: end
        integer, intent(in) :: mode, common_log, log_max, last_max
        integer(int32), intent(in) :: common(0:)
        integer(int64), intent(in) :: value(0:*)
        type(codes_t), intent(inout) :: codes
        logical, intent(out) :: is_right
        integer(int32) :: frequency(0:ML_LAST), next(0:ML_LAST), symbol(0:511)
        integer :: last, log, k, s, bits
        is_right = .false.
        select case (mode)
        case (0)
            last = ubound(common, 1)
            frequency(0:last) = common
            log = common_log
        case (1)
            if (pos >= end) return
            s = int(little(src, pos, 1))
            pos = pos + 1
            if (s > last_max) return
            codes%log = 0
            codes%state(0) = value(s)
            is_right = .true.
            return
        case (2)
            call read_frequencies(src, pos, end, last_max, log_max, frequency, last, log)
            if (log == 0) return
        case default
            is_right = codes%log >= 0
            return
        end select
        call spread_symbols(frequency, last, log, symbol)
        next(0:last) = abs(frequency(0:last))
        do k = 0, 2**log - 1
            s = symbol(k)
            bits = log - (31 - leadz(next(s)))
            codes%state(k) = value(s) + bits + shiftl(int(shiftl(next(s), bits) - 2**log, int64), 16)
            next(s) = next(s) + 1
        end do
        codes%log = log
        is_right = .true.
    end subroutine read_codes

    pure subroutine read_frequencies(src, pos, end, last_max, log_max, frequency, last, log)
        !! Frequencies of the symbols of a table. log is 0 if they are wrong.
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(inout) :: pos
        integer(int64), intent(in) :: end
        integer, intent(in) :: last_max, log_max
        integer(int32), intent(out) :: frequency(0:)
        integer, intent(out) :: last, log
        integer(int64) :: place, w
        integer :: left, width, limit, value, wanted, again
        frequency = 0
        log = 0
        last = -1
        place = 8 * pos
        wanted = int(ibits(following(place), 0, 4)) + 5
        place = place + 4
        if (wanted > log_max) return
        left = 2**wanted + 1             ! one more than what is still to be given
        do while (left > 1)
            if (last >= last_max .or. place > 8 * end) return
            width = bit_size(left) - leadz(left)      ! values from 0 to `left` in `width` bits or one less
            w = following(place)
            limit = 2**width - 1 - left
            value = int(ibits(w, 0, width - 1))
            if (value < limit) then
                place = place + width - 1
            else
                value = int(ibits(w, 0, width))
                if (value >= 2**(width - 1)) value = value - limit
                place = place + width
            end if
            last = last + 1
            frequency(last) = value - 1
            left = left - abs(value - 1)
            if (value /= 1) cycle
            do                           ! how many more symbols do not occur
                again = int(ibits(following(place), 0, 2))
                place = place + 2
                last = last + again
                if (last > last_max .or. place > 8 * end) return
                if (again /= 3) exit
            end do
        end do
        if (left /= 1 .or. place > 8 * end) return
        pos = (place + 7) / 8
        log = wanted
    contains
        pure integer(int64) function following(place)
            integer(int64), intent(in) :: place
            integer(int64) :: byte
            byte = shiftr(place, 3)
            following = 0
            if (byte < end) following = shiftr(little(src, byte, int(min(4_int64, end - byte))), int(iand(place, 7_int64)))
        end function following
    end subroutine read_frequencies

    ! --- sequences ----------------------------------------------------------

    subroutine run_sequences(src, first, end, count, ll, ml, of, literals, literals_end, dst, room, wanted, &
            start, n, repeated, status)
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(in) :: first, end, count, literals_end, room, wanted, start
        type(codes_t), intent(in) :: ll, ml, of
        integer(int8), intent(in) :: literals(0:*)
        integer(int8), intent(inout) :: dst(0:room - 1)
        integer(int64), intent(inout) :: n, repeated(3)
        integer, intent(out) :: status
        integer(int64) :: place, w, i, ll_state, ml_state, of_state, a, b, c
        integer(int64) :: run, length, offset, from, r1, r2, r3, block_end, k, x, y
        integer(int64) :: next, easy_end, first_bit
        integer :: bits, more
        logical :: is_easy
        status = ZIP_ERR_DATA
        place = stream_end(src, first, end)
        if (place < 0) return
        w = bits_before(src, place)
        ll_state = taken(w, ll%log)
        w = shiftl(w, ll%log)
        of_state = taken(w, of%log)
        w = shiftl(w, of%log)
        ml_state = taken(w, ml%log)
        place = place - ll%log - of%log - ml%log
        r1 = repeated(1)
        r2 = repeated(2)
        r3 = repeated(3)
        from = 0
        block_end = n + ZSTD_BLOCK_MAX
        easy_end = min(block_end, room - MARGIN)
        first_bit = 8 * first
        do i = 1, count
            a = ll%state(ll_state)
            b = ml%state(ml_state)
            c = of%state(of_state)
            w = bits_inside(src, place)
            more = int(ibits(a, 8, 8) + ibits(b, 8, 8) + ibits(c, 8, 8))
            bits = int(ibits(c, 8, 8))
            offset = shiftr(c, 32) + taken(w, bits)
            w = shiftl(w, iand(bits, 63))
            bits = int(ibits(b, 8, 8))
            length = shiftr(b, 32) + taken(w, bits)
            w = shiftl(w, iand(bits, 63))
            bits = int(ibits(a, 8, 8))
            place = place - more
            if (more > ENOUGH) w = bits_before(src, place + bits)
            run = shiftr(a, 32) + taken(w, bits)
            w = shiftl(w, iand(bits, 63))
            if (i < count) then
                bits = int(iand(a, 63_int64))
                ll_state = ibits(a, 16, 16) + taken(w, bits)
                w = shiftl(w, bits)
                place = place - bits
                bits = int(iand(b, 63_int64))
                ml_state = ibits(b, 16, 16) + taken(w, bits)
                w = shiftl(w, bits)
                place = place - bits
                bits = int(iand(c, 63_int64))
                of_state = ibits(c, 16, 16) + taken(w, bits)
                place = place - bits
            end if

            if (offset > 3) then
                offset = offset - 3
                r3 = r2
                r2 = r1
            else
                if (run == 0) offset = offset + 1
                if (offset == 1) then
                    offset = r1
                else if (offset == 2) then
                    offset = r2
                    r2 = r1
                else
                    if (offset == 3) then
                        offset = r3
                    else
                        offset = r1 - 1
                    end if
                    r3 = r2
                    r2 = r1
                end if
            end if
            r1 = offset

            next = n + run + length
            is_easy = next <= easy_end .and. from + run <= literals_end .and. place >= first_bit .and. &
                offset <= n + run - start .and. offset > 0
            if (is_easy) then
                k = 0                    ! most are short, so the first 16 bytes come without a question
                do
                    x = load64(literals, from + k)
                    y = load64(literals, from + k + 8)
                    call store64(dst, n + k, x)
                    call store64(dst, n + k + 8, y)
                    k = k + 16
                    if (k >= run) exit
                end do
                n = n + run
                if (offset >= 16) then
                    k = n
                    do
                        x = load64(dst, k - offset)
                        y = load64(dst, k - offset + 8)
                        call store64(dst, k, x)
                        call store64(dst, k + 8, y)
                        k = k + 16
                        if (k >= n + length) exit
                    end do
                else
                    call copy_near(dst, n, offset, length)
                end if
            else
                if (place < first_bit .or. from + run > literals_end .or. offset < 1 .or. &
                    offset > n + run - start .or. next > block_end) return
                if (next > room) then
                    status = ZIP_ERR_SPACE
                    return
                end if
                do k = 0, run - 1
                    dst(n + k) = literals(from + k)
                end do
                n = n + run
                do k = n, n + length - 1
                    dst(k) = dst(k - offset)
                end do
            end if
            n = next
            from = from + run
            if (n >= wanted) then
                status = ZIP_OK
                return
            end if
        end do
        if (place /= 8 * first) return
        run = literals_end - from
        if (n + run > block_end) return
        if (n + run > room) then
            status = ZIP_ERR_SPACE
            return
        end if
        dst(n:n + run - 1) = literals(from:from + run - 1)
        n = n + run
        repeated = [r1, r2, r3]
        status = ZIP_OK
    end subroutine run_sequences

    pure subroutine copy_near(a, to, offset, length)
        !! From less than 16 bytes before. May write up to MARGIN - 1 bytes behind the end.
        integer(int8), intent(inout) :: a(0:*)
        integer(int64), intent(in) :: to, offset, length
        integer(int64) :: k, distance
        if (offset >= 8) then
            do k = to, to + length - 1, 8
                call store64(a, k, load64(a, k - offset))
            end do
        else
            ! What repeats after `offset` bytes also repeats after a multiple of
            ! it. The first bytes are copied one by one until that lies behind.
            distance = offset * ((7 + offset) / offset)
            do k = to, to + min(length, distance) - 1
                a(k) = a(k - offset)
            end do
            do k = to + distance, to + length - 1, 8
                call store64(a, k, load64(a, k - distance))
            end do
        end if
    end subroutine copy_near

    ! --- bits ---------------------------------------------------------------

    pure integer(int64) function bits_before(src, place) result(w)
        !! The bits before `place`, the last one highest. At least 57 are valid.
        !! In front of the input there are zeros.
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(in) :: place
        integer(int64) :: from
        integer :: k
        from = shifta(place + 7, 3) - 8
        if (from >= 0) then
            w = load64(src, from)
        else
            w = 0
            do k = 7, 0, -1
                w = shiftl(w, 8)
                if (from + k >= 0) w = ior(w, iand(int(src(from + k), int64), 255_int64))
            end do
        end if
        w = shiftl(w, int(iand(-place, 7_int64)))
    end function bits_before

    pure integer(int64) function bits_inside(src, place) result(w)
        !! The same for a place that has at least 57 bits before it.
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(in) :: place
        w = shiftl(load64(src, shiftr(place + 7, 3) - 8), int(iand(-place, 7_int64)))
    end function bits_inside

    pure integer(int64) function taken(w, n)
        !! The highest n bits of w, n < 64. Two shifts, since n may be 0. With
        !! the mask, which changes nothing, no code looks for shifts by 64.
        integer(int64), intent(in) :: w
        integer, intent(in) :: n
        taken = shiftr(shiftr(w, 1), iand(not(n), 63))
    end function taken

    pure integer(int64) function stream_end(src, first, end) result(place)
        !! Behind the last bit of the stream src(first:end - 1), which a single 1
        !! follows. -1 if there is none.
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(in) :: first, end
        integer :: last
        place = -1
        if (end <= first) return
        last = iand(int(src(end - 1)), 255)
        if (last == 0) return
        place = 8 * (end - 1) + (bit_size(last) - 1 - leadz(last))
    end function stream_end

    pure integer(int64) function little(src, i, n)
        !! n bytes from src(i) on, the first one lowest.
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(in) :: i
        integer, intent(in) :: n
        integer :: k
        little = 0
        do k = n - 1, 0, -1
            little = ior(shiftl(little, 8), iand(int(src(i + k), int64), 255_int64))
        end do
    end function little

    include "fortzip_memory.inc"

end module fortzip_unzstd
