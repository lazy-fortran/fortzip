module fortzip_zstd
    !! Writing of Zstandard (RFC 8878): matches at any distance within a window,
    !! literals in Huffman codes, sequences in codes of finite states.
    use iso_fortran_env, only: int8, int32, int64, real32
    use fortzip_checksum, only: xxh64
    use fortzip_inflate, only: ZIP_OK, ZIP_ERR_SPACE
    use fortzip_zstd_tables
    implicit none
    private
    public :: zstd_compress, zstd_compress_into, zstd_bound, zstd_write_work_t

    logical, parameter :: LITTLE_ENDIAN = transfer([1_int8, 0_int8, 0_int8, 0_int8], 0_int32) == 1_int32
    integer(int64), parameter :: WINDOW_LOG = 22, WINDOW = 2_int64**WINDOW_LOG
    integer(int64), parameter :: FRAME_MAX = 2_int64**30       ! positions stay in 32 bits
    integer(int32), parameter :: NONE = -huge(0_int32)
    integer, parameter :: HUFFMAN_LOG_MAX = 11, WEIGHT_LOG_MAX = 6
    integer, parameter :: SEQUENCES_MAX = ZSTD_BLOCK_MAX / 4 + 1    ! no match is shorter than 4

    ! For the levels 1 to 9: size of the tables as a power of two, how many
    ! candidates are tried, 0 for the quick search, and how many bytes further
    ! a better match may start.
    integer, parameter :: TABLE_LOG(9) = [14, 16, 17, 17, 17, 18, 18, 19, 19]
    integer, parameter :: TRIES(9) = [0, 0, 0, 4, 8, 16, 32, 96, 384]
    integer, parameter :: DEPTH(9) = [0, 0, 0, 0, 1, 1, 2, 2, 2]
    integer, parameter :: SKIP(9) = [6, 7, 8, 8, 8, 8, 9, 10, 10]

    type :: writer_t
        integer(int64) :: n = 0        ! whole bytes written
        integer(int64) :: bits = 0     ! not written yet, lowest first
        integer :: count = 0
    end type writer_t

    type :: coder_t
        !! For each symbol how many bits leave the state and where the next one stands.
        integer :: log = -1            ! -1: there is none
        integer(int32) :: frequency(0:ML_LAST) = 0
        integer(int32) :: drop(0:ML_LAST) = 0, offset(0:ML_LAST) = 0
        integer(int32) :: next(0:2**LL_LOG_MAX - 1) = 0
    end type coder_t

    type :: huffman_t
        integer :: log = 0             ! 0: there is none
        integer(int32) :: length(0:255) = 0, code(0:255) = 0
    end type huffman_t

    type :: zstd_write_work_t
        !! Memory that one call after another may use, each thread its own.
        private
        integer(int32), allocatable :: head(:), more(:)     ! latest position of a hash. `more`: chains or longer hashes
        integer(int32), allocatable :: run(:), length(:), offset(:)
        integer(int8), allocatable :: literals(:)
        type(huffman_t) :: huffman, huffman_new
        type(coder_t) :: kept(3), new(3), common(3)         ! of literals, offsets, matches
    end type zstd_write_work_t

contains

    pure integer(int64) function zstd_bound(n)
        !! No result of zstd_compress_into for `n` bytes is longer.
        integer(int64), intent(in) :: n
        zstd_bound = n + 3 * (n / ZSTD_BLOCK_MAX + 1) + 32 * (n / FRAME_MAX + 1) + 8
    end function zstd_bound

    subroutine zstd_compress(src, out, level, checksum)
        !! src as Zstandard data. Levels 1 to 9 trade speed for size.
        integer(int8), intent(in), contiguous :: src(:)
        integer(int8), allocatable, intent(out) :: out(:)
        integer, intent(in), optional :: level
        logical, intent(in), optional :: checksum
        type(zstd_write_work_t), allocatable :: work
        integer(int8), allocatable :: buffer(:)
        integer(int64) :: n
        integer :: status
        allocate (work, buffer(zstd_bound(size(src, kind=int64))))
        call zstd_compress_into(src, buffer, n, status, work, level, checksum)
        allocate (out(n))
        out(:) = buffer(1:n)
    end subroutine zstd_compress

    subroutine zstd_compress_into(src, dst, n, status, work, level, checksum)
        !! src as Zstandard data in the first `n` bytes of the caller's dst.
        !! ZIP_ERR_SPACE if they do not fit, which size(dst) >=
        !! zstd_bound(size(src)) excludes. Only the first call with `work`, or
        !! one with a higher level, allocates. More than 2**30 bytes become
        !! several frames. Without `checksum` .false. the content is checked when read.
        integer(int8), intent(in), contiguous :: src(:)
        integer(int8), intent(inout), contiguous :: dst(:)
        integer(int64), intent(out) :: n
        integer, intent(out) :: status
        type(zstd_write_work_t), intent(inout) :: work
        integer, intent(in), optional :: level
        logical, intent(in), optional :: checksum
        integer(int64) :: first, part, total
        integer :: chosen
        logical :: has_sum
        chosen = 3
        if (present(level)) chosen = max(1, min(9, level))
        has_sum = .true.
        if (present(checksum)) has_sum = checksum
        call prepare(work, chosen)
        total = size(src, kind=int64)
        first = 1
        n = 0
        do
            part = min(total - first + 1, FRAME_MAX)
            call frame(src(first:first + part - 1), part, dst, size(dst, kind=int64), n, chosen, has_sum, work, status)
            first = first + part
            if (first > total .or. status /= ZIP_OK) exit
        end do
    end subroutine zstd_compress_into

    subroutine prepare(work, level)
        type(zstd_write_work_t), intent(inout) :: work
        integer, intent(in) :: level
        if (.not. allocated(work%run)) then
            allocate (work%run(SEQUENCES_MAX), work%length(SEQUENCES_MAX), work%offset(SEQUENCES_MAX))
            allocate (work%literals(0:ZSTD_BLOCK_MAX - 1))
            call make_coder(LL_COMMON, LL_LAST, LL_COMMON_LOG, work%common(1))
            call make_coder(OF_COMMON, ubound(OF_COMMON, 1), OF_COMMON_LOG, work%common(2))
            call make_coder(ML_COMMON, ML_LAST, ML_COMMON_LOG, work%common(3))
        end if
        if (allocated(work%head)) then
            if (size(work%head) >= 2**TABLE_LOG(level)) return
            deallocate (work%head, work%more)
        end if
        allocate (work%head(0:2**TABLE_LOG(level) - 1), work%more(0:2**TABLE_LOG(level) - 1))
    end subroutine prepare

    ! --- frames and blocks --------------------------------------------------

    subroutine frame(src, total, dst, room, n, level, has_sum, work, status)
        integer(int64), intent(in) :: total, room
        integer(int8), intent(in) :: src(0:total - 1)
        integer(int8), intent(inout) :: dst(0:room - 1)
        integer(int64), intent(inout) :: n
        integer, intent(in) :: level
        logical, intent(in) :: has_sum
        type(zstd_write_work_t), intent(inout) :: work
        integer, intent(out) :: status
        integer(int64) :: start, end, packed, inserted
        integer(int32) :: repeated(3), before(3)
        integer :: flags, content_bytes, table_log_, count, literals
        logical :: is_last

        status = ZIP_ERR_SPACE
        if (n + 18 > room) return
        content_bytes = 1
        flags = 0
        if (total >= 256) then
            content_bytes = 2
            flags = 64
        end if
        if (total >= 65792) then
            content_bytes = 4
            flags = 128
        end if
        if (has_sum) flags = flags + 4
        if (total <= WINDOW) flags = flags + 32
        call put_little(dst, n, ZSTD_MAGIC, 4)
        call put_little(dst, n, int(flags, int64), 1)
        if (total > WINDOW) call put_little(dst, n, 8 * (WINDOW_LOG - 10), 1)
        call put_little(dst, n, total - merge(256, 0, content_bytes == 2), content_bytes)

        ! A small input does not pay for clearing large tables.
        table_log_ = min(TABLE_LOG(level), max(8, bit_size(total) + 1 - leadz(total)))
        work%head(0:2**table_log_ - 1) = NONE
        if (TRIES(level) == 0) work%more(0:2**table_log_ - 1) = NONE
        work%huffman%log = 0
        work%kept(:)%log = -1
        repeated = [1, 4, 8]
        inserted = 0
        start = 0
        do
            end = min(total, start + ZSTD_BLOCK_MAX)
            is_last = end == total
            before = repeated
            if (n + 3 > room) return
            packed = 0
            if (end - start > 8) then
                if (all_equal(src, start, end)) then
                    if (n + 4 > room) return
                    call put_little(dst, n, 8 * (end - start) + 2 + merge(1, 0, is_last), 3)
                    dst(n) = src(start)
                    n = n + 1
                    start = end
                    if (is_last) exit
                    cycle
                end if
                if (TRIES(level) == 0) then
                    call search_quickly(src, start, end, table_log_, SKIP(level), work%head, work%more, repeated, &
                        work%run, work%length, work%offset, count, work%literals, literals)
                else
                    call search_well(src, start, end, table_log_, TRIES(level), DEPTH(level), SKIP(level), work%head, &
                        work%more, inserted, repeated, work%run, work%length, work%offset, count, work%literals, literals)
                end if
                ! Only what is smaller than the bytes themselves is kept.
                call write_block(dst, min(room, n + 3 + end - start - 1), n + 3, work, count, literals, packed)
            end if
            if (packed > 0) then
                call put_little(dst, n, 8 * packed + 4 + merge(1, 0, is_last), 3)
                n = n + packed
            else
                repeated = before
                if (n + 3 + end - start > room) return
                call put_little(dst, n, 8 * (end - start) + merge(1, 0, is_last), 3)
                dst(n:n + end - start - 1) = src(start:end - 1)
                n = n + end - start
            end if
            start = end
            if (is_last) exit
        end do
        if (has_sum) then
            if (n + 4 > room) return
            call put_little(dst, n, xxh64(src), 4)
        end if
        status = ZIP_OK
    end subroutine frame

    pure logical function all_equal(src, start, end)
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(in) :: start, end
        integer(int64) :: k
        all_equal = .false.
        do k = start + 1, end - 1
            if (src(k) /= src(start)) return
        end do
        all_equal = .true.
    end function all_equal

    subroutine write_block(dst, room, first, work, count, literals, packed)
        !! The content of a compressed block from dst(first) on. `packed` is its
        !! size, 0 if it does not fit before `room`. Only a block that is used
        !! changes the tables that later ones may repeat.
        integer(int64), intent(in) :: room, first
        integer(int8), intent(inout) :: dst(0:room - 1)
        type(zstd_write_work_t), intent(inout) :: work
        integer, intent(in) :: count, literals
        integer(int64), intent(out) :: packed
        integer(int8) :: symbols(count, 3)
        integer(int64) :: n, place_of_modes
        integer :: k, mode(3)
        logical :: fits, new_huffman
        packed = 0
        n = first
        call write_literals(dst, room, n, work%literals, literals, work%huffman, work%huffman_new, new_huffman, fits)
        if (.not. fits .or. n + 4 > room) return
        if (count < 128) then
            call put_little(dst, n, int(count, int64), 1)
        else if (count < 32512) then
            call put_little(dst, n, int(count / 256 + 128, int64), 1)
            call put_little(dst, n, int(modulo(count, 256), int64), 1)
        else
            call put_little(dst, n, 255_int64, 1)
            call put_little(dst, n, int(count - 32512, int64), 2)
        end if
        if (count > 0) then
            place_of_modes = n
            n = n + 1
            do k = 1, count
                symbols(k, 1) = int(symbol_of_run(work%run(k)), int8)
                symbols(k, 2) = int(31 - leadz(work%offset(k)), int8)
                symbols(k, 3) = int(symbol_of_length(work%length(k)), int8)
            end do
            call choose_coder(dst, room, n, symbols(:, 1), count, LL_LAST, LL_LOG_MAX, work%common(1), work%kept(1), &
                work%new(1), mode(1), fits)
            if (.not. fits) return
            call choose_coder(dst, room, n, symbols(:, 2), count, OF_LAST, OF_LOG_MAX, work%common(2), work%kept(2), &
                work%new(2), mode(2), fits)
            if (.not. fits) return
            call choose_coder(dst, room, n, symbols(:, 3), count, ML_LAST, ML_LOG_MAX, work%common(3), work%kept(3), &
                work%new(3), mode(3), fits)
            if (.not. fits) return
            call put_little(dst, place_of_modes, int(64 * mode(1) + 16 * mode(2) + 4 * mode(3), int64), 1)
            call write_sequences(dst, room, n, work%run, work%length, work%offset, symbols, count, work%new, fits)
            if (.not. fits) return
            do k = 1, 3
                if (mode(k) == 3) cycle
                work%kept(k) = work%new(k)
                if (mode(k) < 2) work%kept(k)%log = -1
            end do
        end if
        if (new_huffman) work%huffman = work%huffman_new
        packed = n - first
    end subroutine write_block

    ! --- search -------------------------------------------------------------

    subroutine search_quickly(src, start, end, log, skip_log, short, long, repeated, run, length, offset, count, &
            literals, n_literals)
        !! One candidate that shares five bytes and one that shares eight.
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(in) :: start, end
        integer, intent(in) :: log, skip_log
        integer(int32), intent(inout) :: short(0:*), long(0:*), repeated(3), run(*), length(*), offset(*)
        integer(int8), intent(inout) :: literals(0:*)
        integer, intent(out) :: count, n_literals
        integer(int64) :: pos, anchor, last, word, a, b, n, distance, h
        count = 0
        n_literals = 0
        pos = start
        anchor = start
        last = end - 9                   ! eight bytes are read at once, also one byte further
        do while (pos <= last)
            word = load64(src, pos)
            h = hash8(word, log)
            a = long(h)
            long(h) = int(pos, int32)
            h = hash5(word, log)
            b = short(h)
            short(h) = int(pos, int32)
            distance = repeated(1)
            if (pos + 1 >= distance) then
                if (iand(ieor(load64(src, pos + 1), load64(src, pos + 1 - distance)), 4294967295_int64) == 0) then
                    pos = pos + 1
                    n = 4 + equal_bytes(src, pos + 4, pos + 4 - distance, end)
                    call take()
                    cycle
                end if
            end if
            if (pos - a <= WINDOW) then
                if (load64(src, a) == word) then
                    distance = pos - a
                    n = 8 + equal_bytes(src, pos + 8, a + 8, end)
                    call extend_back()
                    call take()
                    cycle
                end if
            end if
            if (pos - b <= WINDOW) then
                if (shiftl(ieor(load64(src, b), word), 24) == 0) then
                    distance = pos - b
                    n = 5 + equal_bytes(src, pos + 5, b + 5, end)
                    ! Eight equal bytes one byte further are often the better start.
                    word = load64(src, pos + 1)
                    h = hash8(word, log)
                    a = long(h)
                    if (n < 16 .and. pos + 1 - a <= WINDOW) then
                        if (load64(src, a) == word .and. a < pos + 1) then
                            pos = pos + 1
                            long(h) = int(pos, int32)
                            distance = pos - a
                            n = 8 + equal_bytes(src, pos + 8, a + 8, end)
                        end if
                    end if
                    call extend_back()
                    call take()
                    cycle
                end if
            end if
            pos = pos + 1 + shiftr(pos - anchor, skip_log)
        end do
        call add_literals(src, anchor, end, literals, n_literals)
    contains
        subroutine extend_back()
            do while (pos > anchor .and. pos - distance > 0)
                if (src(pos - 1) /= src(pos - 1 - distance)) exit
                pos = pos - 1
                n = n + 1
            end do
        end subroutine extend_back

        subroutine take()
            integer(int64) :: at
            call add_literals(src, anchor, pos, literals, n_literals)
            call add_sequence(pos - anchor, n, distance, repeated, run, length, offset, count)
            at = pos + 2
            pos = pos + n
            anchor = pos
            if (pos > last) return
            word = load64(src, at)
            long(hash8(word, log)) = int(at, int32)
            short(hash5(word, log)) = int(at, int32)
            word = load64(src, pos - 2)
            long(hash8(word, log)) = int(pos - 2, int32)
            word = load64(src, pos - 1)
            short(hash5(word, log)) = int(pos - 1, int32)
            do while (pos <= last)       ! the distance before the last one, right behind the match
                distance = repeated(2)
                if (pos < distance) exit
                if (iand(ieor(load64(src, pos), load64(src, pos - distance)), 4294967295_int64) /= 0) exit
                n = 4 + equal_bytes(src, pos + 4, pos + 4 - distance, end)
                word = load64(src, pos)
                long(hash8(word, log)) = int(pos, int32)
                short(hash5(word, log)) = int(pos, int32)
                call add_sequence(0_int64, n, distance, repeated, run, length, offset, count)
                pos = pos + n
                anchor = pos
            end do
        end subroutine take
    end subroutine search_quickly

    subroutine search_well(src, start, end, log, tries_, depth_, skip_log, head, chain, inserted, repeated, run, length, &
            offset, count, literals, n_literals)
        !! Chains of candidates that share four bytes. A match waits for a better
        !! one that starts up to `depth_` bytes later.
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(in) :: start, end
        integer, intent(in) :: log, tries_, depth_, skip_log
        integer(int32), intent(inout) :: head(0:*), chain(0:*), repeated(3), run(*), length(*), offset(*)
        integer(int64), intent(inout) :: inserted      ! positions before it are in the chains
        integer(int8), intent(inout) :: literals(0:*)
        integer, intent(out) :: count, n_literals
        integer(int64) :: pos, anchor, last, mask, n, distance, n2, distance2, later
        count = 0
        n_literals = 0
        mask = 2_int64**log - 1
        pos = start
        anchor = start
        last = end - 9
        do while (pos <= last)
            call best_match(pos, n, distance)
            if (n < 4) then
                pos = pos + 1 + shiftr(pos - anchor, skip_log)
                cycle
            end if
            later = 1
            do while (later <= depth_ .and. pos + later <= last)
                call best_match(pos + later, n2, distance2)
                if (n2 >= 4 .and. worth(n2, distance2) > worth(n, distance) + 4 * later) then
                    pos = pos + later
                    n = n2
                    distance = distance2
                    later = 1
                else
                    later = later + 1
                end if
            end do
            do while (pos > anchor .and. pos - distance > 0)
                if (src(pos - 1) /= src(pos - 1 - distance)) exit
                pos = pos - 1
                n = n + 1
            end do
            call add_literals(src, anchor, pos, literals, n_literals)
            call add_sequence(pos - anchor, n, distance, repeated, run, length, offset, count)
            pos = pos + n
            anchor = pos
        end do
        call add_literals(src, anchor, end, literals, n_literals)
    contains
        pure integer(int64) function worth(n, distance)
            !! Bits that a match saves, roughly: four for each byte, less its distance.
            integer(int64), intent(in) :: n, distance
            worth = 4 * n
            if (distance /= repeated(1)) worth = worth - (bit_size(distance) - leadz(distance))
        end function worth

        subroutine best_match(at, n, distance)
            integer(int64), intent(in) :: at
            integer(int64), intent(out) :: n, distance
            integer(int64) :: candidate, m, h, word
            integer :: k
            word = load64(src, at)
            n = 0
            distance = 1
            do k = 1, 2
                m = repeated(k)
                if (m > at) cycle
                if (iand(ieor(word, load64(src, at - m)), 4294967295_int64) /= 0) cycle
                m = 4 + equal_bytes(src, at + 4, at + 4 - m, end)
                if (m <= n) cycle
                n = m
                distance = repeated(k)
            end do
            do inserted = inserted, at - 1
                h = hash4(load64(src, inserted), log)
                chain(iand(inserted, mask)) = head(h)
                head(h) = int(inserted, int32)
            end do
            h = hash4(word, log)
            candidate = head(h)
            do k = 1, tries_
                if (candidate < 0 .or. at - candidate > WINDOW .or. at + n >= end) exit
                if (src(candidate + n) == src(at + n)) then
                    m = equal_bytes(src, at, candidate, end)
                    if (m >= 4 .and. (n == 0 .or. worth(m, at - candidate) > worth(n, distance))) then
                        n = m
                        distance = at - candidate
                    end if
                end if
                if (at - candidate > mask) exit      ! its entry belongs to a later position
                m = chain(iand(candidate, mask))
                if (m >= candidate) exit
                candidate = m
            end do
        end subroutine best_match
    end subroutine search_well

    pure subroutine add_literals(src, from, to, literals, n)
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(in) :: from, to
        integer(int8), intent(inout) :: literals(0:*)
        integer, intent(inout) :: n
        integer(int64) :: k
        do k = 0, to - from - 1
            literals(n + k) = src(from + k)
        end do
        n = n + int(to - from)
    end subroutine add_literals

    pure subroutine add_sequence(n_run, n, distance, repeated, run, length, offset, count)
        !! The last three distances have the short names 1 to 3. Behind no literals
        !! the last one cannot come again, so the names mean something else.
        integer(int64), intent(in) :: n_run, n, distance
        integer(int32), intent(inout) :: repeated(3), run(*), length(*), offset(*)
        integer, intent(inout) :: count
        integer(int32) :: d, name
        d = int(distance, int32)
        name = d + 3
        if (n_run > 0) then
            if (d == repeated(1)) then
                name = 1
            else if (d == repeated(2)) then
                name = 2
            else if (d == repeated(3)) then
                name = 3
            end if
        else
            if (d == repeated(2)) then
                name = 1
            else if (d == repeated(3)) then
                name = 2
            else if (d == repeated(1) - 1) then
                name = 3
            end if
        end if
        if (d == repeated(2) .and. name <= 2) then
            repeated(2) = repeated(1)
        else if (.not. (name == 1 .and. n_run > 0)) then
            repeated(3) = repeated(2)
            repeated(2) = repeated(1)
        end if
        repeated(1) = d
        count = count + 1
        run(count) = int(n_run, int32)
        length(count) = int(n, int32)
        offset(count) = name
    end subroutine add_sequence

    pure integer(int64) function equal_bytes(src, a, b, end) result(n)
        !! How many bytes from src(a) on equal those from src(b) on, b < a, before `end`.
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(in) :: a, b, end
        integer(int64) :: difference
        n = 0
        do while (a + n + 8 <= end)
            difference = ieor(load64(src, a + n), load64(src, b + n))
            if (difference /= 0) then
                n = n + trailz(difference) / 8
                return
            end if
            n = n + 8
        end do
        do while (a + n < end)
            if (src(a + n) /= src(b + n)) return
            n = n + 1
        end do
    end function equal_bytes

    ! The products are meant modulo 2**64, which is what the processor computes.
    pure integer(int64) function hash8(word, log)
        integer(int64), intent(in) :: word
        integer, intent(in) :: log
        hash8 = shiftr(word * (-3523014627327384477_int64), 64 - log)
    end function hash8

    pure integer(int64) function hash5(word, log)
        integer(int64), intent(in) :: word
        integer, intent(in) :: log
        hash5 = shiftr(shiftl(word, 24) * 889523592379_int64, 64 - log)
    end function hash5

    pure integer(int64) function hash4(word, log)
        integer(int64), intent(in) :: word
        integer, intent(in) :: log
        hash4 = shiftr(iand(word, 4294967295_int64) * 2654435761_int64 * 4294967296_int64, 64 - log)
    end function hash4

    ! --- literals -----------------------------------------------------------

    subroutine write_literals(dst, room, n, literals, count, old, new, uses_new, fits)
        integer(int64), intent(in) :: room
        integer(int8), intent(inout) :: dst(0:room - 1)
        integer(int64), intent(inout) :: n
        integer(int8), intent(in) :: literals(0:*)
        integer, intent(in) :: count
        type(huffman_t), intent(in) :: old
        type(huffman_t), intent(inout) :: new
        logical, intent(out) :: uses_new, fits
        integer(int32) :: often(0:255)
        integer(int8) :: description(130)
        integer(int64) :: size_new, size_old, head, start
        integer :: described, k, kind, bytes, form
        logical :: is_single
        uses_new = .false.
        fits = .false.
        kind = 0
        if (count >= 32) then
            call count_bytes(literals, count, often)
            if (maxval(often) == count) then
                kind = 1
            else if (maxval(often) > count / 128 + 4) then
                size_old = huge(size_old)
                if (old%log > 0) then
                    if (all(often == 0 .or. old%length > 0)) size_old = (sum(int(often, int64) * old%length) + 7) / 8
                end if
                call make_huffman(often, count, new)
                call describe_huffman(new, description, described)
                size_new = huge(size_new)
                if (described > 0) size_new = described + (sum(int(often, int64) * new%length) + 7) / 8
                kind = 2
                if (size_old <= size_new) kind = 3
                if (min(size_old, size_new) + 12 + count / 64 >= count) kind = 0
            end if
        end if
        if (kind < 2) then
            bytes = 1
            if (count > 31) bytes = 2
            if (count > 4095) bytes = 3
            if (n + bytes + merge(count, 1, kind == 0) > room) return
            select case (bytes)
            case (1)
                head = 8 * int(count, int64) + kind
            case (2)
                head = 16 * int(count, int64) + 4 + kind
            case default
                head = 16 * int(count, int64) + 12 + kind
            end select
            call put_little(dst, n, head, bytes)
            if (kind == 1) then
                dst(n) = literals(0)
                n = n + 1
            else
                do k = 0, count - 1
                    dst(n + k) = literals(k)
                end do
                n = n + count
            end if
            fits = .true.
            return
        end if

        uses_new = kind == 2
        is_single = count < 256
        form = 1
        if (is_single) form = 0
        if (count >= 1024) form = 2
        if (count >= 16384) form = 3
        bytes = max(3, form + 2)
        start = n + bytes
        if (start + 130 > room) return
        head = n
        n = start
        if (uses_new) then
            dst(n:n + described - 1) = description(1:described)
            n = n + described
            call write_streams(new)
        else
            call write_streams(old)
        end if
        if (.not. fits) return
        select case (form)
        case (0, 1)
            fits = n - start < 1024
            start = shiftl(n - start, 14)
        case (2)
            fits = n - start < 16384
            start = shiftl(n - start, 18)
        case default
            fits = n - start < 262144
            start = shiftl(n - start, 22)
        end select
        call put_little(dst, head, start + 16 * int(count, int64) + 4 * form + kind, bytes)
    contains
        subroutine write_streams(huffman)
            type(huffman_t), intent(in) :: huffman
            integer(int64) :: jump, begin
            integer :: part, j
            if (is_single) then
                call write_stream(dst, room, n, literals, 0, count, huffman, fits)
                return
            end if
            part = (count + 3) / 4
            jump = n
            n = n + 6
            do j = 0, 3
                begin = n
                call write_stream(dst, room, n, literals, j * part, min(count, (j + 1) * part), huffman, fits)
                if (.not. fits) return
                if (j < 3) call put_little(dst, jump, n - begin, 2)
            end do
        end subroutine write_streams
    end subroutine write_literals

    pure subroutine count_bytes(data, n, often)
        !! Four counters, so that equal neighbours do not wait for each other.
        integer(int8), intent(in) :: data(0:*)
        integer, intent(in) :: n
        integer(int32), intent(out) :: often(0:255)
        integer(int32) :: c(0:255, 4)
        integer :: k
        c = 0
        do k = 0, n - 4, 4
            c(iand(int(data(k)), 255), 1) = c(iand(int(data(k)), 255), 1) + 1
            c(iand(int(data(k + 1)), 255), 2) = c(iand(int(data(k + 1)), 255), 2) + 1
            c(iand(int(data(k + 2)), 255), 3) = c(iand(int(data(k + 2)), 255), 3) + 1
            c(iand(int(data(k + 3)), 255), 4) = c(iand(int(data(k + 3)), 255), 4) + 1
        end do
        do k = 4 * (n / 4), n - 1
            c(iand(int(data(k)), 255), 1) = c(iand(int(data(k)), 255), 1) + 1
        end do
        often = c(:, 1) + c(:, 2) + c(:, 3) + c(:, 4)
    end subroutine count_bytes

    subroutine write_stream(dst, room, n, literals, from, to, huffman, fits)
        !! From the last byte to the first, since streams are read from their end.
        integer(int64), intent(in) :: room
        integer(int8), intent(inout) :: dst(0:room - 1)
        integer(int64), intent(inout) :: n
        integer(int8), intent(in) :: literals(0:*)
        integer, intent(in) :: from, to
        type(huffman_t), intent(in) :: huffman
        logical, intent(out) :: fits
        type(writer_t) :: w
        integer :: k, j, byte
        fits = .false.
        w%n = n
        k = to - 1
        do while (k - 4 >= from)
            if (w%n + 8 > room) return
            do j = k, k - 4, -1
                byte = iand(int(literals(j)), 255)
                w%bits = ior(w%bits, shiftl(int(huffman%code(byte), int64), w%count))
                w%count = w%count + huffman%length(byte)
            end do
            call flush_bits(dst, w)
            k = k - 5
        end do
        if (w%n + 8 > room) return
        do j = k, from, -1
            byte = iand(int(literals(j)), 255)
            w%bits = ior(w%bits, shiftl(int(huffman%code(byte), int64), w%count))
            w%count = w%count + huffman%length(byte)
        end do
        call flush_bits(dst, w)
        call finish_stream(dst, room, w, fits)
        n = w%n
    end subroutine write_stream

    pure subroutine make_huffman(often, count, huffman)
        !! The shortest codes of at most HUFFMAN_LOG_MAX bits. At least two bytes occur.
        integer(int32), intent(in) :: often(0:255)
        integer, intent(in) :: count
        type(huffman_t), intent(inout) :: huffman
        integer(int32) :: order(256), parent(511), weight(511), depth_of(511), of_length(0:32), next(HUFFMAN_LOG_MAX + 2)
        integer :: n, k, leaf, node, last, pick(2), j, longest, limit, over, w
        n = 0
        do k = 0, 255
            if (often(k) == 0) cycle
            n = n + 1
            order(n) = k
        end do
        call sort_by_count(order, n, often)
        weight(1:n) = often(order(1:n))
        ! Two queues: the leaves and the joined nodes, both in rising order.
        leaf = 1
        node = n + 1
        do last = n + 1, 2 * n - 1
            do j = 1, 2
                if (node < last) then
                    if (leaf > n) then
                        pick(j) = node
                    else
                        pick(j) = merge(leaf, node, weight(leaf) <= weight(node))
                    end if
                else
                    pick(j) = leaf
                end if
                if (pick(j) <= n) then
                    leaf = leaf + 1
                else
                    node = node + 1
                end if
            end do
            weight(last) = weight(pick(1)) + weight(pick(2))
            parent(pick(1)) = last
            parent(pick(2)) = last
        end do
        depth_of(2 * n - 1) = 0
        ! A short text does not pay for long codes in the table of its reader.
        limit = max(min(HUFFMAN_LOG_MAX, bit_size(count) - leadz(count)), bit_size(n) - leadz(n) + 1)
        limit = min(limit, HUFFMAN_LOG_MAX)
        of_length = 0
        over = 0
        do k = 2 * n - 2, 1, -1
            depth_of(k) = depth_of(parent(k)) + 1
            if (k > n) cycle
            if (depth_of(k) > limit) over = over + 1
            of_length(min(depth_of(k), limit)) = of_length(min(depth_of(k), limit)) + 1
        end do
        if (over > 0) call shorten(of_length, limit)
        longest = limit
        do while (of_length(longest) == 0)
            longest = longest - 1
        end do
        huffman%length = 0
        huffman%code = 0
        huffman%log = longest
        k = 1                             ! the rarest bytes have the longest codes
        do j = longest, 1, -1
            huffman%length(order(k:k + of_length(j) - 1)) = j
            k = k + of_length(j)
        end do
        ! Codes count up from the longest ones, within a length by the byte.
        next = 0
        do j = longest, 1, -1
            w = longest + 1 - j
            next(w + 1) = next(w) + of_length(j) * 2**(w - 1)
        end do
        do k = 0, 255
            if (huffman%length(k) == 0) cycle
            w = longest + 1 - huffman%length(k)
            huffman%code(k) = shiftr(next(w), w - 1)
            next(w) = next(w) + 2**(w - 1)
        end do
    end subroutine make_huffman

    pure subroutine shorten(of_length, limit)
        !! Codes cut to `limit` bits need more room than there is. Shorter codes
        !! grow until all fit, then what is left over goes to the longest ones.
        integer(int32), intent(inout) :: of_length(0:32)
        integer, intent(in) :: limit
        integer :: used, j
        used = 0
        do j = 1, limit
            used = used + of_length(j) * 2**(limit - j)
        end do
        do while (used > 2**limit)
            j = limit - 1
            do while (of_length(j) == 0)
                j = j - 1
            end do
            of_length(j) = of_length(j) - 1
            of_length(j + 1) = of_length(j + 1) + 1
            used = used - 2**(limit - j - 1)
        end do
        do while (used < 2**limit)
            do j = 2, limit
                if (of_length(j) == 0 .or. 2**(limit - j) > 2**limit - used) cycle
                of_length(j) = of_length(j) - 1
                of_length(j - 1) = of_length(j - 1) + 1
                used = used + 2**(limit - j)
                exit
            end do
        end do
    end subroutine shorten

    pure subroutine sort_by_count(order, n, often)
        !! By rising count, equal ones by the byte (heap sort by one number for both).
        integer(int32), intent(inout) :: order(:)
        integer, intent(in) :: n
        integer(int32), intent(in) :: often(0:255)
        integer(int64) :: key(n), x
        integer :: k, root, child, last
        do k = 1, n
            key(k) = 256 * int(often(order(k)), int64) + order(k)
        end do
        do k = n / 2 + n, 2, -1
            if (k > n) then
                root = k - n
                last = n
            else
                x = key(k)
                key(k) = key(1)
                key(1) = x
                root = 1
                last = k - 1
            end if
            x = key(root)
            do
                child = 2 * root
                if (child > last) exit
                if (child < last) then
                    if (key(child + 1) > key(child)) child = child + 1
                end if
                if (key(child) <= x) exit
                key(root) = key(child)
                root = child
            end do
            key(root) = x
        end do
        order(1:n) = int(iand(key, 255_int64), int32)
    end subroutine sort_by_count

    subroutine describe_huffman(huffman, out, n)
        !! The weights of all bytes but the last one, which follows from them. n
        !! is 0 if the format has no way to say it.
        type(huffman_t), intent(in) :: huffman
        integer(int8), intent(out) :: out(130)
        integer, intent(out) :: n
        integer(int8) :: weight(0:255), packed(0:255)
        type(coder_t) :: coder
        integer :: last, k, bytes
        integer(int64) :: at
        out = 0
        last = 255
        do while (huffman%length(last) == 0)
            last = last - 1
        end do
        weight = 0
        do k = 0, last - 1
            if (huffman%length(k) > 0) weight(k) = int(huffman%log + 1 - huffman%length(k), int8)
        end do
        call pack_weights(weight, last, packed, bytes, coder)
        n = 0
        if (last <= 128 .and. (bytes == 0 .or. bytes > (last + 1) / 2)) then
            at = 0
            out(1) = byte_of(127 + last)
            do k = 0, last - 1, 2
                out(2 + k / 2) = byte_of(16 * weight(k) + weight(k + 1))
            end do
            n = 1 + (last + 1) / 2
        else if (bytes > 0 .and. bytes < 128) then
            out(1) = int(bytes, int8)
            out(2:1 + bytes) = packed(0:bytes - 1)
            n = 1 + bytes
        end if
    end subroutine describe_huffman

    subroutine pack_weights(weight, count, out, n, coder)
        !! With two states that take turns. n is 0 if it is not possible.
        integer(int8), intent(in) :: weight(0:255)
        integer, intent(in) :: count
        integer(int8), intent(out) :: out(0:255)
        integer, intent(out) :: n
        type(coder_t), intent(inout) :: coder
        integer(int32) :: often(0:HUFFMAN_LOG_MAX), frequency(0:HUFFMAN_LOG_MAX)
        type(writer_t) :: w
        integer :: k, log, last, state(0:1)
        logical :: fits
        n = 0
        out = 0
        if (count < 3) return
        often = 0
        do k = 0, count - 1
            often(weight(k)) = often(weight(k)) + 1
        end do
        if (maxval(often) == count .or. maxval(often) == 1) return
        last = HUFFMAN_LOG_MAX
        do while (often(last) == 0)
            last = last - 1
        end do
        log = table_log_for(count, last, WEIGHT_LOG_MAX)
        call normalise(often, last, count, log, frequency)
        call write_frequencies(out, 200_int64, w, frequency, last, log, fits)
        if (.not. fits) return
        call make_coder(frequency, last, log, coder)
        w%bits = 0
        w%count = 0
        do k = count - 1, 0, -1
            if (k >= count - 2) then
                state(iand(k, 1)) = first_state(coder, int(weight(k)))
            else
                call encode(coder, state(iand(k, 1)), int(weight(k)), w)
            end if
            call flush_bits(out, w)
            if (w%n > 200) return
        end do
        call add_bits(w, int(state(1), int64), log)
        call add_bits(w, int(state(0), int64), log)
        call flush_bits(out, w)
        call finish_stream(out, 256_int64, w, fits)
        if (fits) n = int(w%n)
    end subroutine pack_weights

    ! --- sequences ----------------------------------------------------------

    pure integer function symbol_of_run(n) result(s)
        integer(int32), intent(in) :: n
        integer :: k
        integer, parameter :: SMALL(0:63) = [(k, k = 0, 15), 16, 16, 17, 17, 18, 18, 19, 19, (20, k = 1, 4), (21, k = 1, 4), &
            (22, k = 1, 8), (23, k = 1, 8), (24, k = 1, 16)]
        if (n < 64) then
            s = SMALL(n)
        else
            s = 31 - leadz(n) + 19
        end if
    end function symbol_of_run

    pure integer function symbol_of_length(n) result(s)
        integer(int32), intent(in) :: n
        integer :: k
        integer, parameter :: SMALL(0:127) = [(k, k = 0, 31), 32, 32, 33, 33, 34, 34, 35, 35, (36, k = 1, 4), (37, k = 1, 4), &
            (38, k = 1, 8), (39, k = 1, 8), (40, k = 1, 16), (41, k = 1, 16), (42, k = 1, 32)]
        if (n - 3 < 128) then
            s = SMALL(n - 3)
        else
            s = 31 - leadz(n - 3) + 36
        end if
    end function symbol_of_length

    subroutine choose_coder(dst, room, n, symbols, count, last_max, log_max, common, kept, new, mode, fits)
        !! Mode 0: the common table, 1: one symbol for all, 2: a new table, written
        !! here, 3: the last one again. `new` is the coder to use.
        integer(int64), intent(in) :: room
        integer(int8), intent(inout) :: dst(0:room - 1)
        integer(int64), intent(inout) :: n
        integer, intent(in) :: count, last_max, log_max
        integer(int8), intent(in) :: symbols(count)
        type(coder_t), intent(in) :: common, kept
        type(coder_t), intent(inout) :: new
        integer, intent(out) :: mode
        logical, intent(out) :: fits
        integer(int32) :: often(0:ML_LAST), frequency(0:ML_LAST)
        integer(int8) :: described(0:127)
        real(real32) :: price(3)
        type(writer_t) :: w
        integer :: k, last, log
        fits = .false.
        often = 0
        do k = 1, count
            often(symbols(k)) = often(symbols(k)) + 1
        end do
        last = last_max
        do while (often(last) == 0)
            last = last - 1
        end do
        if (often(last) == count .and. count > 2) then
            mode = 1
            if (n >= room) return
            dst(n) = int(last, int8)
            n = n + 1
            new%log = 0
            new%drop(last) = 0
            new%offset(last) = 0
            new%next(0) = 0
            fits = .true.
            return
        end if
        price(1) = price_of(often, last, common)
        price(3) = price_of(often, last, kept)
        price(2) = huge(price)
        if (count > 8) then
            log = table_log_for(count, last, log_max)
            call normalise(often, last, count, log, frequency)
            described = 0
            call write_frequencies(described, 120_int64, w, frequency, last, log, fits)
            if (fits) price(2) = 8 * w%n + sum(often(0:last) * (log - log2_of(max(1, abs(frequency(0:last))))))
        end if
        if (price(3) <= min(price(1), price(2)) .and. price(3) < huge(price)) then
            mode = 3
            new = kept
        else if (price(1) <= price(2) .and. price(1) < huge(price)) then
            mode = 0
            new = common
        else
            if (.not. price(2) < huge(price)) then      ! a rare symbol among few
                log = table_log_for(count, last, log_max)
                call normalise(often, last, count, log, frequency)
                call write_frequencies(described, 120_int64, w, frequency, last, log, fits)
                if (.not. fits) return
            end if
            mode = 2
            fits = .false.
            if (n + w%n > room) return
            dst(n:n + w%n - 1) = described(0:w%n - 1)
            n = n + w%n
            call make_coder(frequency, last, log, new)
        end if
        fits = .true.
    end subroutine choose_coder

    pure real(real32) function price_of(often, last, coder) result(bits)
        integer(int32), intent(in) :: often(0:)
        integer, intent(in) :: last
        type(coder_t), intent(in) :: coder
        bits = huge(bits)
        if (coder%log < 0) return
        if (any(often(0:last) > 0 .and. coder%frequency(0:last) == 0)) return
        bits = sum(often(0:last) * (coder%log - log2_of(max(1, abs(coder%frequency(0:last))))))
    end function price_of

    elemental real(real32) function log2_of(n)
        integer(int32), intent(in) :: n
        integer :: k
        real(real32), parameter :: SMALL(512) = [(log(real(k, real32)) / log(2.0_real32), k = 1, 512)]
        log2_of = SMALL(n)
    end function log2_of

    subroutine write_sequences(dst, room, n, run, length, offset, symbols, count, coder, fits)
        !! From the last one to the first.
        integer(int64), intent(in) :: room
        integer(int8), intent(inout) :: dst(0:room - 1)
        integer(int64), intent(inout) :: n
        integer(int32), intent(in) :: run(*), length(*), offset(*)
        integer, intent(in) :: count
        integer(int8), intent(in) :: symbols(count, 3)
        type(coder_t), intent(in) :: coder(3)
        logical, intent(out) :: fits
        type(writer_t) :: w
        integer :: k, state(3), a, b, c
        fits = .false.
        w%n = n
        state(3) = first_state(coder(3), int(symbols(count, 3)))
        state(2) = first_state(coder(2), int(symbols(count, 2)))
        state(1) = first_state(coder(1), int(symbols(count, 1)))
        do k = count, 1, -1
            if (w%n + 24 > room) return
            a = symbols(k, 1)
            c = symbols(k, 2)
            b = symbols(k, 3)
            if (k < count) then
                call encode(coder(2), state(2), c, w)
                call encode(coder(3), state(3), b, w)
                call encode(coder(1), state(1), a, w)
            end if
            call add_bits(w, int(run(k) - LL_FIRST(a), int64), LL_MORE(a))
            call flush_bits(dst, w)
            call add_bits(w, int(length(k) - ML_FIRST(b), int64), ML_MORE(b))
            call add_bits(w, int(offset(k), int64), c)
            call flush_bits(dst, w)
        end do
        if (w%n + 16 > room) return
        call add_bits(w, int(state(3), int64), coder(3)%log)
        call add_bits(w, int(state(2), int64), coder(2)%log)
        call add_bits(w, int(state(1), int64), coder(1)%log)
        call flush_bits(dst, w)
        call finish_stream(dst, room, w, fits)
        n = w%n
    end subroutine write_sequences

    ! --- codes of finite states ---------------------------------------------

    pure integer function table_log_for(count, last, log_max) result(log)
        !! Fewer states for few symbols, since the table has to be written too.
        integer, intent(in) :: count, last, log_max
        log = min(log_max, bit_size(count) - 1 - leadz(count - 1) - 2)
        log = max(log, 5, min(bit_size(last) - leadz(last) + 1, log_max))
        log = min(log, log_max)
    end function table_log_for

    pure subroutine normalise(often, last, count, log, frequency)
        !! Frequencies that add up to 2**log, -1 for what is rarer than one of them.
        integer(int32), intent(in) :: often(0:)
        integer, intent(in) :: last, count, log
        integer(int32), intent(out) :: frequency(0:)
        integer(int64) :: scaled
        integer :: s, left, most
        frequency = 0
        left = 2**log
        most = 0
        do s = 0, last
            if (often(s) == 0) cycle
            scaled = shiftl(int(often(s), int64), log)
            if (scaled < count) then
                frequency(s) = -1
                left = left - 1
            else
                frequency(s) = int((2 * scaled + count) / (2 * count), int32)
                left = left - frequency(s)
            end if
            if (often(s) > often(most)) most = s
        end do
        if (left > 0 .or. frequency(most) + left > frequency(most) / 2) then
            if (frequency(most) + left >= 1) then
                frequency(most) = frequency(most) + left
                return
            end if
        end if
        do while (left < 0)              ! one by one where it costs least
            most = -1
            do s = 0, last
                if (frequency(s) < 2) cycle
                if (most >= 0) then
                    if (int(often(s), int64) * frequency(most) >= int(often(most), int64) * frequency(s)) cycle
                end if
                most = s
            end do
            frequency(most) = frequency(most) - 1
            left = left + 1
        end do
    end subroutine normalise

    pure subroutine write_frequencies(dst, room, w, frequency, last, log, fits)
        !! The reverse of read_frequencies in fortzip_unzstd. Ends at a whole byte.
        integer(int8), intent(inout) :: dst(0:*)
        integer(int64), intent(in) :: room
        type(writer_t), intent(inout) :: w
        integer(int32), intent(in) :: frequency(0:)
        integer, intent(in) :: last, log
        logical, intent(out) :: fits
        integer :: left, width, limit, value, s, zeros
        fits = .false.
        call add_bits(w, int(log - 5, int64), 4)
        left = 2**log + 1
        s = 0
        do while (left > 1 .and. s <= last)
            width = bit_size(left) - leadz(left)
            limit = 2**width - 1 - left
            value = frequency(s) + 1
            left = left - abs(frequency(s))
            if (value < limit) then
                width = width - 1
            else if (value >= 2**(width - 1)) then
                value = value + limit
            end if
            call add_bits(w, int(value, int64), width)
            s = s + 1
            if (value == 1) then
                zeros = 0
                do while (frequency(s + zeros) == 0)
                    zeros = zeros + 1
                end do
                s = s + zeros
                do while (zeros >= 3)
                    call add_bits(w, 3_int64, 2)
                    zeros = zeros - 3
                    if (w%count > 40) call flush_bits(dst, w)
                end do
                call add_bits(w, int(zeros, int64), 2)
            end if
            call flush_bits(dst, w)
            if (w%n + 8 > room) return
        end do
        if (w%count > 0) then
            w%n = w%n + 1                ! its bits are there already
            w%bits = 0
            w%count = 0
        end if
        fits = .true.
    end subroutine write_frequencies

    pure subroutine make_coder(frequency, last, log, coder)
        integer(int32), intent(in) :: frequency(0:)
        integer, intent(in) :: last, log
        type(coder_t), intent(inout) :: coder
        integer(int32) :: symbol(0:2**log - 1), place(0:last)
        integer :: s, k, total, bits
        call spread_symbols(frequency, last, log, symbol)
        coder%log = log
        coder%frequency = 0
        coder%frequency(0:last) = frequency(0:last)
        total = 0
        do s = 0, last
            place(s) = total
            select case (frequency(s))
            case (0)
                cycle
            case (-1, 1)
                coder%drop(s) = shiftl(log, 16) - 2**log
                coder%offset(s) = total - 1
                total = total + 1
            case default
                bits = log - (31 - leadz(frequency(s) - 1))
                coder%drop(s) = shiftl(bits, 16) - shiftl(frequency(s), bits)
                coder%offset(s) = total - frequency(s)
                total = total + frequency(s)
            end select
        end do
        do k = 0, 2**log - 1
            s = symbol(k)
            coder%next(place(s)) = 2**log + k
            place(s) = place(s) + 1
        end do
    end subroutine make_coder

    pure integer function first_state(coder, s) result(state)
        type(coder_t), intent(in) :: coder
        integer, intent(in) :: s
        integer :: bits
        bits = shiftr(coder%drop(s) + 32768, 16)
        state = shiftl(bits, 16) - coder%drop(s)
        state = coder%next(shiftr(state, bits) + coder%offset(s))
    end function first_state

    pure subroutine encode(coder, state, s, w)
        type(coder_t), intent(in) :: coder
        integer, intent(inout) :: state
        integer, intent(in) :: s
        type(writer_t), intent(inout) :: w
        integer :: bits
        bits = shiftr(state + coder%drop(s), 16)
        call add_bits(w, int(state, int64), bits)
        state = coder%next(shiftr(state, bits) + coder%offset(s))
    end subroutine encode

    ! --- bits ---------------------------------------------------------------

    pure subroutine add_bits(w, value, n)
        !! The lowest n bits of value. Between two calls of flush_bits up to 56.
        type(writer_t), intent(inout) :: w
        integer(int64), intent(in) :: value
        integer, intent(in) :: n
        w%bits = ior(w%bits, shiftl(iand(value, shiftl(1_int64, n) - 1), w%count))
        w%count = w%count + n
    end subroutine add_bits

    pure subroutine flush_bits(dst, w)
        !! Writes whole bytes, and up to eight behind them.
        integer(int8), intent(inout) :: dst(0:*)
        type(writer_t), intent(inout) :: w
        call store64(dst, w%n, w%bits)
        w%n = w%n + shiftr(w%count, 3)
        w%bits = shiftr(w%bits, iand(w%count, 56))
        w%count = iand(w%count, 7)
    end subroutine flush_bits

    pure subroutine finish_stream(dst, room, w, fits)
        !! A single 1 behind the last bit tells the reader where to begin.
        integer(int64), intent(in) :: room
        integer(int8), intent(inout) :: dst(0:room - 1)
        type(writer_t), intent(inout) :: w
        logical, intent(out) :: fits
        fits = w%n < room
        if (.not. fits) return
        dst(w%n) = byte_of(int(w%bits) + 2**w%count)
        w%n = w%n + 1
    end subroutine finish_stream

    pure integer(int8) function byte_of(v)
        integer, intent(in) :: v
        byte_of = int(v - 256 * (v / 128), int8)
    end function byte_of

    pure subroutine put_little(dst, n, value, bytes)
        !! The lowest bytes of value at dst(n), which moves behind them.
        integer(int8), intent(inout) :: dst(0:*)
        integer(int64), intent(inout) :: n
        integer(int64), intent(in) :: value
        integer, intent(in) :: bytes
        integer :: k
        do k = 0, bytes - 1
            dst(n + k) = byte_of(int(ibits(value, 8 * k, 8)))
        end do
        n = n + bytes
    end subroutine put_little

    include "fortzip_memory.inc"

end module fortzip_zstd
