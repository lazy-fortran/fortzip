module fortzip_deflate
    !! DEFLATE encoding (RFC 1951): LZ77 over a 32 KiB window, then each block
    !! as stored, fixed or dynamic Huffman, whichever is shortest.
    use iso_fortran_env, only: int8, int32, int64
    use fortzip_inflate, only: ZIP_OK, ZIP_ERR_SPACE
    use fortzip_tables, only: LEN_BASE, LEN_EXTRA, DIST_BASE, DIST_EXTRA, CL_ORDER
    implicit none
    private
    public :: deflate_raw, deflate_into, deflate_bound, deflate_work_t

    logical, parameter :: LITTLE_ENDIAN = transfer([1_int8, 0_int8, 0_int8, 0_int8], 0_int32) == 1_int32
    integer, parameter :: WINDOW = 32768, MAX_MATCH = 258, MAX_HASH_BITS = 15
    integer(int32), parameter :: NONE = -2 * WINDOW      ! too far back to be used
    ! A block ends with this many matches or, counted in steps of the search,
    ! this many literals and matches.
    integer, parameter :: BLOCK_MATCHES = 16384, BLOCK_SYMBOLS = 32768
    ! With at most 14 bits four literals fit into the bit buffer at once.
    integer, parameter :: MAX_BITS = 14, MAX_CL_BITS = 7
    integer(int64), parameter :: STORED_MAX = 65535
    integer(int64), parameter :: SEGMENT = 2_int64**30     ! positions stay in 32 bits

    ! For the levels 1 to 9: candidates tried for a match, the length that ends
    ! the search, whether a longer match one byte later wins, and after how
    ! many literals in a row, as a power of two, the search starts to skip.
    integer, parameter :: TRIES(9) = [1, 2, 4, 8, 16, 32, 64, 256, 1024]
    integer, parameter :: ENOUGH(9) = [32, 32, 32, 64, 64, 128, 258, 258, 258]
    logical, parameter :: LAZY(9) = [.false., .false., .false., .true., .true., .true., .true., .true., .true.]
    integer, parameter :: SKIP(9) = [5, 6, 7, 8, 8, 9, 10, 31, 31]

    type :: deflate_work_t
        !! Memory that one compression after another may use, each thread its
        !! own. Contents between two calls have no meaning.
        private
        integer(int32), allocatable :: head(:), prev(:), head3(:)
        ! literals before each match, and the match as length and distance
        integer(int32), allocatable :: literals(:), lengths(:), distances(:)
    end type deflate_work_t

    type :: writer_t
        integer(int64) :: n = 0         ! whole bytes written
        integer(int64) :: bits = 0      ! not written yet, lowest first
        integer :: count = 0
    end type writer_t

    type :: code_t
        !! Lengths and bit-reversed codes of literals and lengths or distances.
        integer(int32) :: len(0:287) = 0
        integer(int32) :: rev(0:287) = 0
    end type code_t

contains

    pure integer(int64) function deflate_bound(n)
        !! No raw DEFLATE data of deflate_into for `n` bytes is longer.
        integer(int64), intent(in) :: n
        deflate_bound = n + 5 * (n / STORED_MAX) + 6 * (n / BLOCK_MATCHES) + 64
    end function deflate_bound

    subroutine deflate_raw(src, out, level)
        !! src compressed into raw DEFLATE data; level 0 stores, 1..9 trade speed
        !! for size as in zlib (default 6).
        integer(int8), intent(in), contiguous :: src(:)
        integer(int8), allocatable, intent(out) :: out(:)
        integer, intent(in), optional :: level
        type(deflate_work_t) :: work
        integer(int8), allocatable :: buffer(:)
        integer(int64) :: n
        integer :: status
        allocate (buffer(deflate_bound(size(src, kind=int64))))
        call deflate_into(src, buffer, n, status, work, level)
        allocate (out(n))
        out(:) = buffer(1:n)
    end subroutine deflate_raw

    subroutine deflate_into(src, dst, n, status, work, level)
        !! src compressed into the caller's dst, of which the first `n` bytes
        !! hold the raw DEFLATE data. ZIP_ERR_SPACE if they do not fit, which
        !! size(dst) >= deflate_bound(size(src)) excludes. Bytes of dst behind
        !! the result may change.
        integer(int8), intent(in), contiguous :: src(:)
        integer(int8), intent(inout), contiguous :: dst(:)
        integer(int64), intent(out) :: n
        integer, intent(out) :: status
        type(deflate_work_t), intent(inout) :: work
        integer, intent(in), optional :: level
        type(writer_t) :: w
        integer(int64) :: first, part, total, room
        integer :: chosen
        chosen = 6
        if (present(level)) chosen = max(0, min(9, level))
        total = size(src, kind=int64)
        room = size(dst, kind=int64)
        status = ZIP_OK
        if (chosen == 0) then
            call store(src, total, .true., dst, room, w, status)
        else
            if (.not. allocated(work%head)) then
                allocate (work%head(0:2**MAX_HASH_BITS - 1), work%prev(0:WINDOW - 1), work%head3(0:2**MAX_HASH_BITS - 1))
                allocate (work%literals(BLOCK_MATCHES), work%lengths(BLOCK_MATCHES), work%distances(BLOCK_MATCHES))
            end if
            first = 1
            do
                part = min(total - first + 1, SEGMENT)
                call compress(src(first:first + part - 1), part, first + part > total, dst, room, w, chosen, &
                    work%head, work%prev, work%head3, work%literals, work%lengths, work%distances, status)
                first = first + part
                if (first > total .or. status /= ZIP_OK) exit
            end do
        end if
        n = w%n
        if (w%count == 0 .or. status /= ZIP_OK) return
        if (n == room) then
            status = ZIP_ERR_SPACE
            return
        end if
        dst(n + 1) = int(ibits(w%bits, 0, 8) - 2 * iand(w%bits, 128_int64), int8)
        n = n + 1
    end subroutine deflate_into

    ! --- matching -----------------------------------------------------------

    subroutine compress(src, n, last, dst, room, w, level, head, prev, head3, literals, lengths, distances, status)
        integer(int64), intent(in) :: n, room
        integer(int8), intent(in) :: src(0:n - 1)
        logical, intent(in) :: last
        integer(int8), intent(inout) :: dst(0:room - 1)
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: level
        integer(int32), intent(inout) :: head(0:*), prev(0:*), head3(0:*)
        integer(int32), intent(inout) :: literals(*), lengths(*), distances(*)
        integer, intent(inout) :: status
        integer(int64) :: pos, start, anchor, filled, end_of_search
        integer :: hash_bits, matches, symbols, length, distance, longer, next_distance, misses, chain

        ! A small input does not pay for clearing a large table.
        hash_bits = min(MAX_HASH_BITS, max(8, 65 - leadz(n)))
        head(0:2**hash_bits - 1) = NONE
        if (LAZY(level)) head3(0:2**hash_bits - 1) = NONE
        end_of_search = n - 8       ! eight bytes are read at once
        start = 0                   ! of the block
        anchor = 0                  ! behind the last match
        filled = 0                  ! all before it is in the tables
        pos = 0
        matches = 0
        symbols = 0                 ! of the block before `anchor`
        misses = 0
        chain = TRIES(level)
        do while (pos <= end_of_search)
            length = 3
            call search(src, n, pos, head, prev, hash_bits, chain, ENOUGH(level), length, distance)
            if (length == 3 .and. LAZY(level)) call search3(src, pos, head3, hash_bits, length, distance)
            if (length == 3 .and. distance == 0) then
                pos = pos + 1 + min(64, shiftr(misses, SKIP(level)))
                misses = misses + 1
                if (symbols + (pos - anchor) >= BLOCK_SYMBOLS) then
                    pos = min(pos, n)
                    call flush_block(pos == n)
                end if
                cycle
            end if
            misses = 0
            filled = pos + 1
            if (LAZY(level)) then
                do while (length < ENOUGH(level) .and. pos < end_of_search)
                    longer = length
                    call search(src, n, pos + 1, head, prev, hash_bits, &
                        max(1, shiftr(chain, merge(1, 2, length < 8))), ENOUGH(level), &
                        longer, next_distance)
                    filled = pos + 2
                    if (longer == length) exit
                    pos = pos + 1
                    length = longer
                    distance = next_distance
                end do
            end if
            matches = matches + 1
            literals(matches) = int(pos - anchor, int32)
            lengths(matches) = length
            distances(matches) = distance
            symbols = symbols + int(pos - anchor) + 1
            pos = pos + length
            anchor = pos
            if (level == 1) filled = max(filled, pos - 2)
            call insert(src, filled, min(pos - 1, end_of_search), head, prev, hash_bits)
            if (matches == BLOCK_MATCHES .or. symbols >= BLOCK_SYMBOLS) call flush_block(pos == n)
            if (status /= ZIP_OK) return
        end do
        if (status == ZIP_OK .and. (start < n .or. n == 0)) then
            pos = n
            call flush_block(.true.)
        end if
    contains
        subroutine flush_block(at_end)
            logical, intent(in) :: at_end
            if (status == ZIP_OK) call write_block(src(start:pos - 1), pos - start, matches, literals, lengths, &
                distances, at_end .and. last, dst, room, w, status)
            start = pos
            anchor = pos
            matches = 0
            symbols = 0
        end subroutine flush_block
    end subroutine compress

    pure integer(int64) function hash4(word, bits)
        !! Of the four lowest bytes.
        integer(int64), intent(in) :: word
        integer, intent(in) :: bits
        hash4 = ibits(iand(word, 4294967295_int64) * 506832829_int64, 32 - bits, bits)
    end function hash4

    pure logical function same4(a, i, j)
        integer(int8), intent(in) :: a(0:*)
        integer(int64), intent(in) :: i, j
        same4 = transfer(a(i:i + 3), 0_int32) == transfer(a(j:j + 3), 0_int32)
    end function same4

    pure subroutine search(src, n, at, head, prev, hash_bits, tries, enough, length, distance)
        !! The longest earlier match of the bytes at `at` that is longer than
        !! `length`, and `at` itself into the tables. `distance` 0 without one.
        integer(int64), intent(in) :: n, at
        integer(int8), intent(in) :: src(0:n - 1)
        integer(int32), intent(inout) :: head(0:*), prev(0:*)
        integer, intent(in) :: hash_bits, tries, enough
        integer, intent(inout) :: length
        integer, intent(out) :: distance
        integer(int64) :: word, differs, slot, older, limit, k
        integer :: try
        distance = 0
        word = load64(src, at)
        slot = hash4(word, hash_bits)
        older = head(slot)
        prev(iand(at, WINDOW - 1_int64)) = int(older, int32)
        head(slot) = int(at, int32)
        limit = min(int(MAX_MATCH, int64), n - at)
        if (length >= limit) return
        do try = 1, tries
            if (at - older > WINDOW) return
            if (same4(src, older + length - 3, at + length - 3)) then
                differs = ieor(load64(src, older), word)
                if (differs /= 0) then
                    ! int64, as nvfortran 26.11 fails on a shift of trailz itself.
                    k = shiftr(int(trailz(differs), int64), 3)
                else
                    k = 8
                    do
                        if (k + 8 > limit) then
                            do while (k < limit)
                                if (src(older + k) /= src(at + k)) exit
                                k = k + 1
                            end do
                            exit
                        end if
                        differs = ieor(load64(src, older + k), load64(src, at + k))
                        if (differs /= 0) then
                            k = k + shiftr(int(trailz(differs), int64), 3)
                            exit
                        end if
                        k = k + 8
                    end do
                end if
                if (k > length) then
                    length = int(k)
                    distance = int(at - older)
                    if (length >= enough .or. length >= limit) return
                end if
            end if
            older = prev(iand(older, WINDOW - 1_int64))
        end do
    end subroutine search

    pure subroutine search3(src, at, head3, hash_bits, length, distance)
        !! The last match of three bytes. A distant one costs more than it saves.
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(in) :: at
        integer(int32), intent(inout) :: head3(0:*)
        integer, intent(in) :: hash_bits
        integer, intent(inout) :: length
        integer, intent(out) :: distance
        integer(int64), parameter :: THREE_BYTES = 16777215
        integer(int64) :: word, slot, older
        distance = 0
        word = iand(load64(src, at), THREE_BYTES)
        slot = hash4(word, hash_bits)
        older = head3(slot)
        head3(slot) = int(at, int32)
        if (at - older > 4096) return
        if (iand(load64(src, older), THREE_BYTES) /= word) return
        length = 3
        distance = int(at - older)
    end subroutine search3

    pure subroutine insert(src, first, last, head, prev, hash_bits)
        integer(int8), intent(in) :: src(0:*)
        integer(int64), intent(in) :: first, last
        integer(int32), intent(inout) :: head(0:*), prev(0:*)
        integer, intent(in) :: hash_bits
        integer(int64) :: at, slot
        do at = first, last
            slot = hash4(load64(src, at), hash_bits)
            prev(iand(at, WINDOW - 1_int64)) = head(slot)
            head(slot) = int(at, int32)
        end do
    end subroutine insert

    ! --- blocks -------------------------------------------------------------

    subroutine write_block(src, n, matches, literals, lengths, distances, last, dst, room, w, status)
        !! The `n` bytes of src as one block in its cheapest form: before each
        !! match some literals, and the rest behind the last one.
        integer(int64), intent(in) :: n, room
        integer(int8), intent(in) :: src(0:n - 1)
        integer, intent(in) :: matches
        integer(int32), intent(in) :: literals(*), lengths(*), distances(*)
        logical, intent(in) :: last
        integer(int8), intent(inout) :: dst(0:room - 1)
        type(writer_t), intent(inout) :: w
        integer, intent(inout) :: status
        integer(int32) :: lit_freq(0:287), dist_freq(0:31), cl_freq(0:18), byte_freq(-128:127, 2), &
            length_freq(3:MAX_MATCH)
        type(code_t) :: lit, dist, cl
        integer :: symbol(320), extra(320), all_lengths(320), n_symbols, n_lit, n_dist, n_cl, k, code
        integer(int64) :: at, run_end, extra_bits, dynamic, fixed, stored

        ! Two counts in turn, since equal bytes in a row would wait for each other.
        byte_freq = 0
        length_freq = 0
        dist_freq = 0
        at = 0
        do k = 1, matches + 1
            run_end = n
            if (k <= matches) run_end = at + literals(k)
            do at = at, run_end - 2, 2
                byte_freq(src(at), 1) = byte_freq(src(at), 1) + 1
                byte_freq(src(at + 1), 2) = byte_freq(src(at + 1), 2) + 1
            end do
            if (at < run_end) byte_freq(src(at), 1) = byte_freq(src(at), 1) + 1
            if (k > matches) exit
            at = run_end + lengths(k)
            length_freq(lengths(k)) = length_freq(lengths(k)) + 1
            code = distance_code(distances(k))
            dist_freq(code) = dist_freq(code) + 1
        end do
        lit_freq = 0
        lit_freq(0:127) = byte_freq(0:127, 1) + byte_freq(0:127, 2)
        lit_freq(128:255) = byte_freq(-128:-1, 1) + byte_freq(-128:-1, 2)
        lit_freq(256) = 1
        do k = 3, MAX_MATCH
            code = 257 + length_code(k)
            lit_freq(code) = lit_freq(code) + length_freq(k)
        end do
        extra_bits = dot(lit_freq(257:285), LEN_EXTRA, 28) + dot(dist_freq, DIST_EXTRA, 29)

        call huffman_lengths(lit_freq(0:285), MAX_BITS, lit%len(0:285))
        call huffman_lengths(dist_freq(0:29), MAX_BITS, dist%len(0:29))
        n_lit = 286
        do while (n_lit > 257 .and. lit%len(n_lit - 1) == 0)
            n_lit = n_lit - 1
        end do
        n_dist = 30
        do while (n_dist > 1 .and. dist%len(max(0, n_dist - 1)) == 0)
            n_dist = n_dist - 1
        end do
        all_lengths(1:n_lit) = lit%len(0:n_lit - 1)
        all_lengths(n_lit + 1:n_lit + n_dist) = dist%len(0:n_dist - 1)
        call run_lengths(all_lengths(1:n_lit + n_dist), symbol, extra, n_symbols)
        cl_freq = 0
        do k = 1, n_symbols
            cl_freq(symbol(k)) = cl_freq(symbol(k)) + 1
        end do
        call huffman_lengths(cl_freq, MAX_CL_BITS, cl%len(0:18))
        n_cl = 19
        do while (n_cl > 4 .and. cl%len(CL_ORDER(n_cl)) == 0)
            n_cl = n_cl - 1
        end do

        dynamic = 3 + 14 + 3 * n_cl + extra_bits + dot(lit_freq, lit%len, 285) + dot(dist_freq, dist%len, 29) + &
            dot(cl_freq, cl%len, 18) + 2 * cl_freq(16) + 3 * cl_freq(17) + 7 * cl_freq(18)
        fixed = 3 + extra_bits + 5 * int(matches, int64) + 8 * sum(int(lit_freq(0:143), int64)) + &
            9 * sum(int(lit_freq(144:255), int64)) + 7 * sum(int(lit_freq(256:279), int64)) + &
            8 * sum(int(lit_freq(280:287), int64))
        stored = 3 + 7 + 40 * (n / STORED_MAX + 1) + 8 * n
        if (stored <= min(dynamic, fixed)) then
            call store(src, n, last, dst, room, w, status)
            return
        end if
        ! the writer puts eight bytes at a time
        if (w%n + shiftr(min(dynamic, fixed) + w%count, 3) + 9 > room) then
            status = ZIP_ERR_SPACE
            return
        end if
        call put(dst, w, merge(1, 0, last), 1)
        if (fixed <= dynamic) then
            call put(dst, w, 1, 2)
            lit%len(0:143) = 8
            lit%len(144:255) = 9
            lit%len(256:279) = 7
            lit%len(280:287) = 8
            dist%len(0:29) = 5
        else
            call put(dst, w, 2, 2)
            call put(dst, w, n_lit - 257, 5)
            call put(dst, w, n_dist - 1, 5)
            call put(dst, w, n_cl - 4, 4)
            do k = 1, n_cl
                call put(dst, w, cl%len(CL_ORDER(k)), 3)
            end do
            call make_codes(cl)
            do k = 1, n_symbols
                call put(dst, w, cl%rev(symbol(k)), cl%len(symbol(k)))
                if (symbol(k) == 16) call put(dst, w, extra(k), 2)
                if (symbol(k) == 17) call put(dst, w, extra(k), 3)
                if (symbol(k) == 18) call put(dst, w, extra(k), 7)
            end do
        end if
        call make_codes(lit)
        call make_codes(dist)
        call write_symbols(src, n, matches, literals, lengths, distances, lit, dist, dst, w)
    end subroutine write_block

    subroutine write_symbols(src, n, matches, literals, lengths, distances, lit, dist, dst, w)
        integer(int64), intent(in) :: n
        integer(int8), intent(in) :: src(0:n - 1)
        integer, intent(in) :: matches
        integer(int32), intent(in) :: literals(*), lengths(*), distances(*)
        type(code_t), intent(in) :: lit, dist
        integer(int8), intent(inout) :: dst(0:*)
        type(writer_t), intent(inout) :: w
        integer(int64) :: at, run_end, bits, out
        integer(int32) :: length_bits(3:MAX_MATCH), length_count(3:MAX_MATCH), literal(-128:127)
        integer :: k, count, code, s
        do k = 3, MAX_MATCH
            code = length_code(k)
            length_bits(k) = ior(lit%rev(257 + code), shiftl(k - LEN_BASE(code), lit%len(257 + code)))
            length_count(k) = lit%len(257 + code) + LEN_EXTRA(code)
        end do
        literal(0:127) = 16 * lit%rev(0:127) + lit%len(0:127)
        literal(-128:-1) = 16 * lit%rev(128:255) + lit%len(128:255)
        bits = w%bits
        count = w%count
        out = w%n
        at = 0
        do k = 1, matches + 1
            run_end = n
            if (k <= matches) run_end = at + literals(k)
            do while (run_end - at >= 4)
                do s = 0, 3
                    code = literal(src(at + s))
                    bits = ior(bits, shiftl(int(shiftr(code, 4), int64), iand(count, 63)))
                    count = count + iand(code, 15)
                end do
                at = at + 4
                call store64(dst, out, bits)
                out = out + shiftr(count, 3)
                bits = shiftr(bits, iand(count, 56))
                count = iand(count, 7)
            end do
            if (at < run_end) then
                do at = at, run_end - 1
                    code = literal(src(at))
                    bits = ior(bits, shiftl(int(shiftr(code, 4), int64), iand(count, 63)))
                    count = count + iand(code, 15)
                end do
                call store64(dst, out, bits)
                out = out + shiftr(count, 3)
                bits = shiftr(bits, iand(count, 56))
                count = iand(count, 7)
            end if
            if (k > matches) exit
            at = at + lengths(k)
            bits = ior(bits, shiftl(int(length_bits(lengths(k)), int64), iand(count, 63)))
            count = count + length_count(lengths(k))
            code = distance_code(distances(k))
            bits = ior(bits, shiftl(ior(int(dist%rev(code), int64), &
                shiftl(int(distances(k) - DIST_BASE(code), int64), iand(dist%len(code), 63))), iand(count, 63)))
            count = count + dist%len(code) + DIST_EXTRA(code)
            call store64(dst, out, bits)
            out = out + shiftr(count, 3)
            bits = shiftr(bits, iand(count, 56))
            count = iand(count, 7)
        end do
        w%bits = bits
        w%count = count
        w%n = out
        call put(dst, w, lit%rev(256), lit%len(256))
    end subroutine write_symbols

    subroutine store(src, n, last, dst, room, w, status)
        !! src as stored blocks of at most 65535 bytes.
        integer(int64), intent(in) :: n, room
        integer(int8), intent(in) :: src(0:n - 1)
        logical, intent(in) :: last
        integer(int8), intent(inout) :: dst(0:room - 1)
        type(writer_t), intent(inout) :: w
        integer, intent(inout) :: status
        integer(int64) :: first, part, header
        integer :: k
        if (w%n + n + 5 * (n / STORED_MAX + 1) + 1 > room) then
            status = ZIP_ERR_SPACE
            return
        end if
        first = 0
        do
            part = min(STORED_MAX, n - first)
            header = w%bits
            if (last .and. first + part == n) header = ior(header, shiftl(1_int64, w%count))
            k = 8 * ((w%count + 3 + 7) / 8)
            header = ior(header, shiftl(ior(part, shiftl(65535 - part, 16)), k))
            do k = 0, k / 8 + 3
                dst(w%n) = int(ibits(header, 8 * k, 8) - 2 * iand(shiftr(header, 8 * k), 128_int64), int8)
                w%n = w%n + 1
            end do
            dst(w%n:w%n + part - 1) = src(first:first + part - 1)
            w%n = w%n + part
            w%bits = 0
            w%count = 0
            first = first + part
            if (first == n) exit
        end do
    end subroutine store

    pure subroutine run_lengths(lengths, symbol, extra, n)
        !! Code lengths as code length symbols: 0..15 literally, 16 repeats the
        !! previous 3..6 times, 17 and 18 give 3..10 and 11..138 zeros.
        integer, intent(in) :: lengths(:)
        integer, intent(out) :: symbol(:), extra(:), n
        integer :: k, run, part, value
        n = 0
        k = 1
        do while (k <= size(lengths))
            value = lengths(k)
            run = 1
            do while (k + run <= size(lengths))
                if (lengths(k + run) /= value) exit
                run = run + 1
            end do
            k = k + run
            if (value /= 0) then
                n = n + 1
                symbol(n) = value
                extra(n) = 0
                run = run - 1
            end if
            do while (run > 0)
                n = n + 1
                part = 1
                symbol(n) = value
                extra(n) = 0
                if (value /= 0 .and. run >= 3) then
                    part = min(run, 6)
                    symbol(n) = 16
                    extra(n) = part - 3
                else if (value == 0 .and. run >= 11) then
                    part = min(run, 138)
                    symbol(n) = 18
                    extra(n) = part - 11
                else if (value == 0 .and. run >= 3) then
                    part = run
                    symbol(n) = 17
                    extra(n) = part - 3
                end if
                run = run - part
            end do
        end do
    end subroutine run_lengths

    ! --- Huffman codes ------------------------------------------------------

    pure subroutine huffman_lengths(freq, limit, lengths)
        !! Code lengths for the frequencies, none longer than `limit`. A single
        !! used symbol gets a second one, since some decoders want a full code.
        integer(int32), intent(in) :: freq(0:)
        integer, intent(in) :: limit
        integer(int32), intent(out) :: lengths(0:)
        integer(int64) :: sorted(size(freq)), weight(2 * size(freq)), item
        integer :: parent(2 * size(freq)), depth(2 * size(freq)), count(0:32), used, nodes, leaf, node, k, j, gap, total
        lengths = 0
        used = 0
        do k = 0, size(freq) - 1
            if (freq(k) == 0) cycle
            used = used + 1
            sorted(used) = 512_int64 * freq(k) + k
        end do
        if (used == 0) return
        if (used == 1) then
            k = int(iand(sorted(1), 511_int64))
            lengths(k) = 1
            lengths(merge(1, 0, k == 0)) = 1
            return
        end if
        ! Shell sort by frequency, then symbol
        gap = 121
        do while (gap > 0)
            do k = gap + 1, used
                item = sorted(k)
                j = k - gap
                do while (j > 0)
                    if (sorted(j) <= item) exit
                    sorted(j + gap) = sorted(j)
                    j = j - gap
                end do
                sorted(j + gap) = item
            end do
            gap = gap / 3
        end do
        ! The two lightest nodes come from two queues, the leaves and the nodes
        ! made so far, which are sorted both.
        weight(1:used) = shiftr(sorted(1:used), 9)
        leaf = 1
        node = used + 1
        do nodes = used + 1, 2 * used - 1
            weight(nodes) = 0
            do k = 1, 2
                if (node < nodes .and. leaf <= used) then
                    j = merge(leaf, node, weight(min(leaf, used)) <= weight(node))
                else
                    j = merge(leaf, node, leaf <= used)
                end if
                if (j == leaf .and. leaf <= used) then
                    leaf = leaf + 1
                else
                    node = node + 1
                end if
                weight(nodes) = weight(nodes) + weight(j)
                parent(j) = nodes
            end do
        end do
        count = 0
        depth(2 * used - 1) = 0
        do k = 2 * used - 2, 1, -1
            depth(k) = depth(parent(k)) + 1
            if (k <= used) count(min(depth(k), limit)) = count(min(depth(k), limit)) + 1
        end do
        ! Too long codes were cut to `limit`. Others get longer until the sum of
        ! 2**-length is 1 again.
        total = 0
        do k = 1, limit
            total = total + shiftl(count(k), limit - k)
        end do
        do while (total > 2**limit)
            count(limit) = count(limit) - 1
            do k = limit - 1, 1, -1
                if (count(k) == 0) cycle
                count(k) = count(k) - 1
                count(k + 1) = count(k + 1) + 2
                exit
            end do
            total = total - 1
        end do
        j = 0
        do k = limit, 1, -1
            do gap = 1, count(k)
                j = j + 1
                lengths(iand(sorted(j), 511_int64)) = k
            end do
        end do
    end subroutine huffman_lengths

    pure subroutine make_codes(c)
        !! The canonical codes of the lengths, first bit lowest.
        type(code_t), intent(inout) :: c
        integer :: count(0:15), next(0:15), k, code, len
        count = 0
        do k = 0, 287
            count(c%len(k)) = count(c%len(k)) + 1
        end do
        count(0) = 0
        code = 0
        next = 0
        do len = 1, 15
            code = 2 * (code + count(len - 1))
            next(len) = code
        end do
        do k = 0, 287
            len = c%len(k)
            if (len == 0) cycle
            code = next(len)
            next(len) = code + 1
            code = ior(iand(shiftr(code, 1), int(z'5555')), shiftl(iand(code, int(z'5555')), 1))
            code = ior(iand(shiftr(code, 2), int(z'3333')), shiftl(iand(code, int(z'3333')), 2))
            code = ior(iand(shiftr(code, 4), int(z'0F0F')), shiftl(iand(code, int(z'0F0F')), 4))
            code = ior(shiftr(code, 8), shiftl(iand(code, 255), 8))
            c%rev(k) = shiftr(code, 16 - len)
        end do
    end subroutine make_codes

    pure integer(int64) function dot(freq, lengths, last)
        integer, intent(in) :: last
        integer(int32), intent(in) :: freq(0:last), lengths(0:last)
        integer :: k
        dot = 0
        do k = 0, last
            dot = dot + int(freq(k), int64) * lengths(k)
        end do
    end function dot

    pure integer function length_code(length) result(code)
        !! Eight codes of one length each, then four for each power of two.
        integer, intent(in) :: length
        integer :: x, high
        x = length - 3
        if (length == MAX_MATCH) then
            code = 28
        else if (x < 8) then
            code = x
        else
            high = 31 - leadz(x)
            code = 4 * (high - 1) + iand(shiftr(x, high - 2), 3)
        end if
    end function length_code

    pure integer function distance_code(distance) result(code)
        !! Two codes for each power of two.
        integer(int32), intent(in) :: distance
        integer :: x, high
        x = distance - 1
        if (x < 2) then
            code = x
        else
            high = 31 - leadz(x)
            code = 2 * high + iand(shiftr(x, high - 1), 1)
        end if
    end function distance_code

    ! --- bit output ---------------------------------------------------------

    pure subroutine put(dst, w, value, n)
        !! The low n bits of value, lowest bit first.
        integer(int8), intent(inout) :: dst(0:*)
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: value, n
        w%bits = ior(w%bits, shiftl(int(value, int64), w%count))
        w%count = w%count + n
        call store64(dst, w%n, w%bits)
        w%n = w%n + shiftr(w%count, 3)
        w%bits = shiftr(w%bits, iand(w%count, 56))
        w%count = iand(w%count, 7)
    end subroutine put

    include "fortzip_memory.inc"

end module fortzip_deflate
