module fortzip_inflate
    !! DEFLATE decoding (RFC 1951). One table look-up gives a literal or the
    !! base, the extra bits and the length of a code. Codes longer than the
    !! table's index continue in a second table behind it.
    use iso_fortran_env, only: int8, int32, int64
    use iso_c_binding, only: c_ptr, c_null_ptr
    use fortzip_tables, only: LEN_BASE, LEN_EXTRA, DIST_BASE, DIST_EXTRA, CL_ORDER
    implicit none
    private
    public :: inflate_raw, inflate_into, inflate_progress, ZIP_OK, ZIP_ERR_DATA, ZIP_ERR_TRUNCATED, &
        ZIP_ERR_CHECKSUM, ZIP_ERR_HEADER, ZIP_ERR_SPACE

    integer, parameter :: ZIP_OK = 0, ZIP_ERR_DATA = 1, ZIP_ERR_TRUNCATED = 2, &
        ZIP_ERR_CHECKSUM = 3, ZIP_ERR_HEADER = 4, ZIP_ERR_SPACE = 7

    logical, parameter :: LITTLE_ENDIAN = transfer([1_int8, 0_int8, 0_int8, 0_int8], 0_int32) == 1_int32

    ! An entry holds in bits 0-7 the bits to consume, extra bits included, in
    ! bits 8-12 the length of the code, then its kind, and from bit 16 on the
    ! literal as int8, the base value or the start of the second table. The index of
    ! that one has as many bits as the "extra bits" of its entry say.
    integer, parameter :: LITERAL = 2**13, OTHER = 2**14, SECOND = 2**15
    integer, parameter :: INVALID = OTHER, END_OF_BLOCK = OTHER + 2**16
    integer, parameter :: LIT_BITS = 11, DIST_BITS = 8, CL_BITS = 7
    ! Largest tables of 288, 32 and 19 codes of at most 15 and 7 bits (zlib's
    ! examples/enough.c), rounded up
    integer, parameter :: LIT_SIZE = 2400, DIST_SIZE = 512, CL_SIZE = 128
    ! In the fast loop a match may write 15 bytes behind its end, after 3 literals.
    integer(int64), parameter :: OUT_MARGIN = 3 + 258 + 16, IN_MARGIN = 24

    integer :: i_
    integer(int32), parameter :: LIT_ENTRY(0:287) = [(LITERAL + 65536 * (i_ - 2 * iand(i_, 128)), i_ = 0, 255), END_OF_BLOCK, &
        (shiftl(LEN_BASE(i_), 16) + LEN_EXTRA(i_), i_ = 0, 28), INVALID, INVALID]
    integer(int32), parameter :: DIST_ENTRY(0:31) = [(shiftl(DIST_BASE(i_), 16) + DIST_EXTRA(i_), i_ = 0, 29), &
        INVALID, INVALID]
    integer(int32), parameter :: CL_ENTRY(0:18) = [(shiftl(i_, 16), i_ = 0, 18)]

    type :: state_t
        integer(int64) :: pos = 0      ! bytes taken from the input, zeros behind its end included
        integer(int64) :: bits = 0     ! not consumed yet, lowest first
        integer :: count = 0           ! how many of them are valid
        integer(int64) :: n = 0        ! bytes of output
        logical :: last = .false.
    end type state_t

    type :: tables_t
        integer(int32) :: lit(0:LIT_SIZE - 1), dist(0:DIST_SIZE - 1)
        logical :: fixed = .false.     ! they hold the fixed codes
    end type tables_t

    abstract interface
        subroutine inflate_progress(out, n, context)
            !! out(1:n) is final: called after each block, from the inflating
            !! thread, with the buffer that inflate_raw hands over at the end;
            !! context is the caller's, as given to inflate_raw.
            import :: int8, c_ptr
            integer(int8), intent(in), target :: out(:)
            integer, intent(in) :: n
            type(c_ptr), intent(in) :: context
        end subroutine inflate_progress
    end interface

contains

    subroutine inflate_into(src, dst, n, status, used)
        !! Raw DEFLATE data in src into the caller's dst, of which the first `n`
        !! bytes hold the result. ZIP_ERR_SPACE if it does not fit. Bytes of dst
        !! behind the result may change. Nothing is allocated. `used` is the
        !! number of input bytes the stream occupied.
        integer(int8), intent(in), contiguous :: src(:)
        integer(int8), intent(inout), contiguous :: dst(:)
        integer(int64), intent(out) :: n
        integer, intent(out) :: status
        integer(int64), intent(out), optional :: used
        type(state_t) :: s
        type(tables_t) :: t
        status = ZIP_OK
        do while (status == ZIP_OK .and. .not. s%last)
            call block(src, size(src, kind=int64), dst, size(dst, kind=int64), s, t, status)
        end do
        n = s%n
        if (present(used)) used = consumed(s)
    end subroutine inflate_into

    subroutine inflate_raw(src, out, status, used, expected, progress, context)
        !! Raw DEFLATE data in src into out (exactly sized). `used` is the number
        !! of input bytes the stream occupied, for the framing that follows it.
        !! `expected`, the size the caller knows, spares growing and copying.
        !! With `progress` (and `expected`) the output never moves, so the
        !! callback may hand it to a thread that reads what is final; more
        !! output than expected is then ZIP_ERR_DATA.
        integer(int8), intent(in), contiguous :: src(:)
        integer(int8), allocatable, intent(out) :: out(:)
        integer, intent(out) :: status
        integer, intent(out), optional :: used
        integer, intent(in), optional :: expected
        procedure(inflate_progress), optional :: progress
        type(c_ptr), intent(in), optional :: context
        type(state_t) :: s, before
        type(tables_t) :: t
        type(c_ptr) :: ctx
        integer(int8), allocatable, target :: buffer(:)
        integer(int8), allocatable :: grown(:)
        logical :: moves
        moves = .not. (present(progress) .and. present(expected))
        ctx = c_null_ptr
        if (present(context)) ctx = context
        if (present(expected)) then
            ! no more than DEFLATE can expand to (258 bytes from two bits)
            allocate (buffer(max(1_int64, min(int(expected, int64), 1032_int64 * size(src) + 64))))
        else
            allocate (buffer(max(4096_int64, 4 * size(src, kind=int64))))
        end if
        do
            before = s
            call block(src, size(src, kind=int64), buffer, size(buffer, kind=int64), s, t, status)
            if (status == ZIP_ERR_SPACE) then
                if (.not. moves) then
                    status = ZIP_ERR_DATA
                    exit
                end if
                ! the block once more, with more space
                s = before
                allocate (grown(2 * size(buffer, kind=int64)))
                grown(1:s%n) = buffer(1:s%n)
                call move_alloc(grown, buffer)
                cycle
            end if
            if (status /= ZIP_OK) exit
            if (present(progress)) call progress(buffer, int(s%n), ctx)
            if (s%last) exit
        end do
        if (present(used)) used = int(min(size(src, kind=int64), consumed(s)))
        if (s%n == size(buffer, kind=int64)) then
            call move_alloc(buffer, out)
        else
            allocate (out(s%n))
            out(:) = buffer(1:s%n)
        end if
    end subroutine inflate_raw

    pure integer(int64) function consumed(s)
        !! Input bytes whose bits were consumed, the last one only partly.
        type(state_t), intent(in) :: s
        consumed = s%pos - s%count / 8
    end function consumed

    subroutine block(src, n_src, dst, room, s, t, status)
        integer(int64), intent(in) :: n_src, room
        integer(int8), intent(in) :: src(0:n_src - 1)
        integer(int8), intent(inout) :: dst(0:room - 1)
        type(state_t), intent(inout) :: s
        type(tables_t), intent(inout) :: t
        integer, intent(out) :: status
        integer :: kind
        call refill(src, n_src, s)
        s%last = take(s, 1) == 1
        kind = take(s, 2)
        status = ZIP_OK
        select case (kind)
        case (0)
            call stored(src, n_src, dst, room, s, status)
        case (1)
            if (.not. t%fixed) call fixed_tables(t)
            call codes(src, n_src, dst, room, s, t%lit, t%dist, status)
        case (2)
            call dynamic_tables(src, n_src, s, t, status)
            if (status == ZIP_OK) call codes(src, n_src, dst, room, s, t%lit, t%dist, status)
        case default
            status = ZIP_ERR_DATA
        end select
        ! Zeros behind the end of the input were used: it was cut short.
        if (consumed(s) > n_src) status = ZIP_ERR_TRUNCATED
    end subroutine block

    ! --- bits ---------------------------------------------------------------

    pure subroutine refill(src, n_src, s)
        !! At least 56 bits, zeros behind the end of the input.
        integer(int64), intent(in) :: n_src
        integer(int8), intent(in) :: src(0:n_src - 1)
        type(state_t), intent(inout) :: s
        do while (s%count < 56)
            if (s%pos < n_src) s%bits = ior(s%bits, shiftl(iand(int(src(s%pos), int64), 255_int64), s%count))
            s%pos = s%pos + 1
            s%count = s%count + 8
        end do
    end subroutine refill

    integer function take(s, n) result(v)
        type(state_t), intent(inout) :: s
        integer, intent(in) :: n
        v = int(ibits(s%bits, 0, n))
        s%bits = shiftr(s%bits, n)
        s%count = s%count - n
    end function take

    ! --- blocks -------------------------------------------------------------

    subroutine stored(src, n_src, dst, room, s, status)
        integer(int64), intent(in) :: n_src, room
        integer(int8), intent(in) :: src(0:n_src - 1)
        integer(int8), intent(inout) :: dst(0:room - 1)
        type(state_t), intent(inout) :: s
        integer, intent(inout) :: status
        integer :: length, check
        length = take(s, iand(s%count, 7))      ! the rest of the byte
        call refill(src, n_src, s)
        length = take(s, 16)
        check = take(s, 16)
        ! whole bytes in the bit buffer go back
        s%pos = consumed(s)
        s%bits = 0
        s%count = 0
        if (s%pos + length > n_src) then
            status = ZIP_ERR_TRUNCATED
        else if (ieor(length, check) /= 65535) then
            status = ZIP_ERR_DATA
        else if (s%n + length > room) then
            status = ZIP_ERR_SPACE
        else
            dst(s%n:s%n + length - 1) = src(s%pos:s%pos + length - 1)
            s%pos = s%pos + length
            s%n = s%n + length
        end if
    end subroutine stored

    subroutine fixed_tables(t)
        type(tables_t), intent(inout) :: t
        integer(int8) :: lengths(0:287)
        logical :: ok
        lengths(0:143) = 8
        lengths(144:255) = 9
        lengths(256:279) = 7
        lengths(280:287) = 8
        call build(t%lit, LIT_BITS, lengths, LIT_ENTRY, ok)
        lengths(0:31) = 5
        call build(t%dist, DIST_BITS, lengths(0:31), DIST_ENTRY, ok)
        t%fixed = .true.
    end subroutine fixed_tables

    subroutine dynamic_tables(src, n_src, s, t, status)
        integer(int64), intent(in) :: n_src
        integer(int8), intent(in) :: src(0:n_src - 1)
        type(state_t), intent(inout) :: s
        type(tables_t), intent(inout) :: t
        integer, intent(inout) :: status
        integer(int32) :: table(0:CL_SIZE - 1), entry
        integer(int8) :: lengths(0:319), value
        integer :: n_lit, n_dist, n_code, k, rep, sym
        logical :: ok
        t%fixed = .false.
        status = ZIP_ERR_DATA
        call refill(src, n_src, s)
        n_lit = take(s, 5) + 257
        n_dist = take(s, 5) + 1
        n_code = take(s, 4) + 4
        if (n_lit > 286 .or. n_dist > 30) return
        lengths(0:18) = 0
        do k = 1, n_code
            if (s%count < 3) call refill(src, n_src, s)
            lengths(CL_ORDER(k)) = int(take(s, 3), int8)
        end do
        call build(table, CL_BITS, lengths(0:18), CL_ENTRY, ok)
        if (.not. ok) return
        k = 0
        do while (k < n_lit + n_dist)
            if (s%count < 14) call refill(src, n_src, s)
            entry = table(ibits(s%bits, 0, CL_BITS))
            if (iand(entry, OTHER) /= 0) return
            rep = take(s, iand(entry, 255))     ! drops the code
            sym = shiftr(entry, 16)
            if (sym < 16) then
                lengths(k) = int(sym, int8)
                k = k + 1
                cycle
            end if
            value = 0
            select case (sym)
            case (16)
                if (k == 0) return
                value = lengths(k - 1)
                rep = 3 + take(s, 2)
            case (17)
                rep = 3 + take(s, 3)
            case default
                rep = 11 + take(s, 7)
            end select
            if (k + rep > n_lit + n_dist) return
            lengths(k:k + rep - 1) = value
            k = k + rep
        end do
        if (lengths(256) == 0) return
        call build(t%lit, LIT_BITS, lengths(0:n_lit - 1), LIT_ENTRY, ok)
        if (.not. ok) return
        call build(t%dist, DIST_BITS, lengths(n_lit:n_lit + n_dist - 1), DIST_ENTRY, ok)
        if (ok) status = ZIP_OK
    end subroutine dynamic_tables

    subroutine codes(src, n_src, dst, room, s, lit, dist, status)
        !! The symbols of a block. The first loop needs no check of the input or
        !! the output, since it stops before their ends. The second one goes on
        !! with all checks.
        integer(int64), intent(in) :: n_src, room
        integer(int8), intent(in) :: src(0:n_src - 1)
        integer(int8), intent(inout) :: dst(0:room - 1)
        type(state_t), intent(inout) :: s
        integer(int32), intent(in) :: lit(0:LIT_SIZE - 1), dist(0:DIST_SIZE - 1)
        integer, intent(inout) :: status
        integer(int64), parameter :: LIT_MASK = 2**LIT_BITS - 1, DIST_MASK = 2**DIST_BITS - 1
        integer(int64) :: pos, bits, n, length, distance, k, word
        integer(int32) :: entry
        integer :: count
        logical :: done

        pos = s%pos
        bits = s%bits
        count = s%count
        n = s%n
        done = .false.
        fast: do while (pos <= n_src - IN_MARGIN .and. n <= room - OUT_MARGIN)
            bits = ior(bits, shiftl(load64(src, pos), iand(count, 63)))
            pos = pos + shiftr(63 - count, 3)
            count = ior(count, 56)
            entry = lit(iand(bits, LIT_MASK))
            if (iand(entry, LITERAL) /= 0) then
                ! three literals of the first table need 33 bits
                bits = shiftr(bits, iand(entry, 63))
                count = count - iand(entry, 255)
                dst(n) = int(shiftr(entry, 16), int8)
                n = n + 1
                entry = lit(iand(bits, LIT_MASK))
                if (iand(entry, LITERAL) /= 0) then
                    bits = shiftr(bits, iand(entry, 63))
                    count = count - iand(entry, 255)
                    dst(n) = int(shiftr(entry, 16), int8)
                    n = n + 1
                    entry = lit(iand(bits, LIT_MASK))
                    if (iand(entry, LITERAL) /= 0) then
                        bits = shiftr(bits, iand(entry, 63))
                        count = count - iand(entry, 255)
                        dst(n) = int(shiftr(entry, 16), int8)
                        n = n + 1
                        cycle fast
                    end if
                end if
                if (count < 48) then
                    bits = ior(bits, shiftl(load64(src, pos), iand(count, 63)))
                    pos = pos + shiftr(63 - count, 3)
                    count = ior(count, 56)
                end if
            end if
            if (iand(entry, OTHER + SECOND) /= 0) then
                if (iand(entry, SECOND) /= 0) entry = lit(shiftr(entry, 16) + ibits(bits, LIT_BITS, iand(entry, 15)))
                if (iand(entry, LITERAL) /= 0) then
                    bits = shiftr(bits, iand(entry, 63))
                    count = count - iand(entry, 255)
                    dst(n) = int(shiftr(entry, 16), int8)
                    n = n + 1
                    cycle fast
                end if
                if (iand(entry, OTHER) /= 0) then
                    if (entry < END_OF_BLOCK) then
                        status = ZIP_ERR_DATA
                    else
                        bits = shiftr(bits, iand(entry, 63))
                        count = count - iand(entry, 255)
                    end if
                    done = .true.
                    exit fast
                end if
            end if
            ! length and distance with their extra bits, at most 48
            word = shiftr(iand(bits, shiftl(1_int64, iand(entry, 63)) - 1), iand(shiftr(entry, 8), 31))
            length = shiftr(entry, 16) + word
            bits = shiftr(bits, iand(entry, 63))
            count = count - iand(entry, 255)
            entry = dist(iand(bits, DIST_MASK))
            if (iand(entry, SECOND) /= 0) entry = dist(shiftr(entry, 16) + ibits(bits, DIST_BITS, iand(entry, 15)))
            word = shiftr(iand(bits, shiftl(1_int64, iand(entry, 63)) - 1), iand(shiftr(entry, 8), 31))
            distance = shiftr(entry, 16) + word
            bits = shiftr(bits, iand(entry, 63))
            count = count - iand(entry, 255)
            if (distance > n .or. distance == 0) then
                status = ZIP_ERR_DATA
                done = .true.
                exit fast
            end if
            k = n
            n = n + length
            if (distance >= 16) then
                dst(k:k + 15) = transfer(dst(k - distance:k - distance + 15), 0_int8, 16)
                k = k + 16
                do while (k < n)
                    dst(k:k + 15) = transfer(dst(k - distance:k - distance + 15), 0_int8, 16)
                    k = k + 16
                end do
            else if (distance >= 8) then
                do
                    call store64(dst, k, load64(dst, k - distance))
                    k = k + 8
                    if (k >= n) exit
                end do
            else if (distance == 1) then
                word = iand(int(dst(k - 1), int64), 255_int64)
                word = ior(word, shiftl(word, 8))
                word = ior(word, shiftl(word, 16))
                word = ior(word, shiftl(word, 32))
                do
                    call store64(dst, k, word)
                    call store64(dst, k + 8, word)
                    k = k + 16
                    if (k >= n) exit
                end do
            else
                ! each step repeats the period once and writes beyond it
                do
                    call store64(dst, k, load64(dst, k - distance))
                    k = k + distance
                    if (k >= n) exit
                end do
            end if
        end do fast

        s%pos = pos
        s%bits = iand(bits, not(shiftl(-1_int64, iand(count, 63))))     ! the rest is loaded again
        s%count = count
        s%n = n
        if (done) return

        do
            call refill(src, n_src, s)
            entry = lit(iand(s%bits, LIT_MASK))
            if (iand(entry, SECOND) /= 0) entry = lit(shiftr(entry, 16) + ibits(s%bits, LIT_BITS, iand(entry, 15)))
            if (entry >= END_OF_BLOCK .and. iand(entry, OTHER) /= 0) then
                k = take(s, iand(entry, 255))
                return
            end if
            if (iand(entry, OTHER) /= 0) then
                status = ZIP_ERR_DATA
                return
            end if
            word = ibits(s%bits, 0, iand(entry, 255))
            k = take(s, iand(entry, 255))
            if (consumed(s) > n_src) return         ! truncated
            if (iand(entry, LITERAL) /= 0) then
                if (s%n == room) then
                    status = ZIP_ERR_SPACE
                    return
                end if
                dst(s%n) = int(shiftr(entry, 16), int8)
                s%n = s%n + 1
                cycle
            end if
            length = shiftr(entry, 16) + shiftr(word, iand(shiftr(entry, 8), 31))
            entry = dist(iand(s%bits, DIST_MASK))
            if (iand(entry, SECOND) /= 0) entry = dist(shiftr(entry, 16) + ibits(s%bits, DIST_BITS, iand(entry, 15)))
            word = ibits(s%bits, 0, iand(entry, 255))
            k = take(s, iand(entry, 255))
            if (consumed(s) > n_src) return
            distance = shiftr(entry, 16) + shiftr(word, iand(shiftr(entry, 8), 31))
            if (iand(entry, OTHER) /= 0 .or. distance > s%n) then
                status = ZIP_ERR_DATA
                return
            end if
            if (s%n + length > room) then
                status = ZIP_ERR_SPACE
                return
            end if
            do k = s%n, s%n + length - 1
                dst(k) = dst(k - distance)
            end do
            s%n = s%n + length
        end do
    end subroutine codes

    ! --- tables -------------------------------------------------------------

    subroutine build(table, index_bits, lengths, entries, ok)
        !! The table of the canonical code with these lengths. False for an
        !! over-subscribed set. Places without a code are INVALID, since a
        !! single code of length 1 is legal.
        integer(int32), intent(out) :: table(0:)
        integer, intent(in) :: index_bits
        integer(int8), intent(in) :: lengths(0:)
        integer(int32), intent(in) :: entries(0:)
        logical, intent(out) :: ok
        integer :: count(0:15), first(0:16), sorted(0:287), k, len, code, left, step, extra, start, &
            sub_bits, prefix, next, used
        integer(int32) :: entry
        count = 0
        do k = 0, size(lengths) - 1
            count(lengths(k)) = count(lengths(k)) + 1
        end do
        count(0) = 0
        left = 1
        first(1) = 0
        ok = .false.
        do len = 1, 15
            left = 2 * left - count(len)
            if (left < 0) return
            first(len + 1) = first(len) + count(len)
        end do
        ok = .true.
        do k = 0, size(lengths) - 1
            if (lengths(k) == 0) cycle
            sorted(first(lengths(k))) = k
            first(lengths(k)) = first(lengths(k)) + 1
        end do
        if (left > 0) table(0:2**index_bits - 1) = INVALID

        code = 0                                ! bit-reversed, as it arrives
        next = 2**index_bits                    ! end of the tables so far
        prefix = -1
        start = 0
        sub_bits = 0
        k = 0
        do len = 1, 15
            do used = 1, count(len)
                entry = entries(sorted(k))
                k = k + 1
                extra = iand(entry, 255)
                if (len <= index_bits) then
                    entry = entry + len + shiftl(len, 8)
                    do step = code, 2**index_bits - 1, 2**len
                        table(step) = entry
                    end do
                else
                    if (iand(code, 2**index_bits - 1) /= prefix) then
                        ! a second table for all longer codes with this beginning
                        prefix = iand(code, 2**index_bits - 1)
                        start = next
                        sub_bits = room_for(len, count(len) - used + 1)
                        next = start + 2**sub_bits
                        table(start:next - 1) = INVALID
                        table(prefix) = SECOND + shiftl(start, 16) + sub_bits
                    end if
                    entry = entry + len + shiftl(len, 8)
                    do step = shiftr(code, index_bits), 2**sub_bits - 1, 2**(len - index_bits)
                        table(start + step) = entry
                    end do
                end if
                ! the next code of this length: add one from the other end
                step = shiftl(1, len - 1)
                do while (iand(code, step) /= 0)
                    code = ieor(code, step)
                    step = shiftr(step, 1)
                end do
                code = ior(code, step)
            end do
        end do
    contains
        pure integer function room_for(len, here)
            !! Index bits of the second table that starts with codes of length
            !! `len`, of which `here` are left.
            integer, intent(in) :: len, here
            integer :: filled
            room_for = len - index_bits
            filled = here
            do while (filled < 2**room_for .and. index_bits + room_for < 15)
                room_for = room_for + 1
                filled = 2 * filled + count(index_bits + room_for)
            end do
        end function room_for
    end subroutine build

    include "fortzip_memory.inc"

end module fortzip_inflate
