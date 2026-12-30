module progress_watch
    ! What the progress callback of inflate saw.
    use iso_fortran_env, only: int8
    use iso_c_binding, only: c_ptr, c_loc, c_associated, c_null_ptr, c_f_pointer
    implicit none
    type(c_ptr) :: seen = c_null_ptr
    integer :: calls = 0, last = 0
    logical :: still = .true., grew = .true.
contains
    subroutine watch(out, n, context)
        integer(int8), intent(in), target :: out(:)
        integer, intent(in) :: n
        type(c_ptr), intent(in) :: context
        integer, pointer :: mark
        call c_f_pointer(context, mark)
        mark = mark + 1
        calls = calls + 1
        grew = grew .and. n >= last
        last = n
        if (c_associated(seen)) still = still .and. c_associated(seen, c_loc(out))
        seen = c_loc(out)
    end subroutine watch
end module progress_watch

program test_fortzip
    !! Against the system zlib on inputs generated here: zlib's streams of every
    !! level decode, ours of every level are decoded by zlib, checksums agree,
    !! gzip members (with every optional header field) decode, and damaged
    !! streams are refused.
    use iso_fortran_env, only: int8, int32, int64, real64
    use iso_c_binding, only: c_loc, c_associated, c_null_ptr
    use progress_watch, only: watch, seen, calls, last, still, grew
    use fortzip
    use zlib_reference, only: zlib_open, ref_compress, ref_uncompress, ref_crc32, ref_adler32
    implicit none
    integer :: failures, checked, k
    character(*), parameter :: NAMES(8) = [character(8) :: "empty", "byte", "text", &
        "random", "runs", "far", "field", "periods"]

    failures = 0
    checked = 0
    if (.not. zlib_open()) error stop "the reference zlib (libz.so.1) is missing"
    call check_known_checksums()
    do k = 1, size(NAMES)
        call check_input(trim(NAMES(k)), make_input(k))
    end do
    call check_gzip_members()
    call check_damage()
    call check_progress(make_input(4))
    call check_caller_memory()
    call check_altered_streams()
    write (*, '(a, i0, a, i0, a)') "fortzip: ", checked, " checks, ", failures, " failures"
    if (failures > 0) error stop 1

contains

    subroutine check_progress(data)
        ! The output as it is made: never less than before, always in the same
        ! place, which is the buffer handed over, and whole at the end.
        integer(int8), intent(in) :: data(:)
        integer(int8), allocatable, target :: theirs(:), back(:)
        integer, target :: marks
        integer :: status
        marks = 0
        theirs = ref_compress([data, data, data, data], 6)
        seen = c_null_ptr
        calls = 0
        last = 0
        still = .true.
        grew = .true.
        call zlib_decompress(theirs, back, status, expected=4 * size(data), progress=watch, &
            context=c_loc(marks))
        call check(status == ZIP_OK .and. same(back, [data, data, data, data]), "progress: decoded")
        call check(marks == calls, "progress: the caller's context comes with each call")
        call check(calls >= 1 .and. grew .and. last == 4 * size(data), "progress: grows to the whole")
        call check(still .and. c_associated(seen, c_loc(back)), "progress: the buffer never moves")
        call zlib_decompress(theirs, back, status, expected=size(data), progress=watch, &
            context=c_loc(marks))
        call check(status == ZIP_ERR_DATA, "progress: more than expected is an error, not a move")
    end subroutine check_progress

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        checked = checked + 1
        if (ok) return
        failures = failures + 1
        write (*, '(a)') "FAIL: " // what
    end subroutine check

    function make_input(which) result(data)
        !! Deterministic inputs: empty, one byte, word salad, random bytes, runs
        !! of few symbols, random bytes repeated at a distance over 16 KiB, a field
        !! of real numbers and short periods.
        integer, intent(in) :: which
        integer(int8), allocatable :: data(:)
        character(*), parameter :: WORDS = "plasma field line flux surface torus " // &
            "stellarator coil current pressure gradient drift orbit particle magnetic "
        real(real64), allocatable :: field(:)
        integer :: state, n, k, run, v
        state = 20261115
        select case (which)
        case (1)
            allocate (data(0))
        case (2)
            data = [int(65, int8)]
        case (3)
            allocate (data(40000))
            n = 0
            do while (n < size(data))
                k = 1 + mod(next(state), len(WORDS) - 12)
                do while (k > 1)
                    if (WORDS(k - 1:k - 1) == " ") exit
                    k = k - 1
                end do
                do while (k <= len(WORDS) .and. n < size(data))
                    n = n + 1
                    data(n) = int(iachar(WORDS(k:k)), int8)
                    if (WORDS(k:k) == " ") exit
                    k = k + 1
                end do
            end do
        case (4)
            allocate (data(8192))
            do k = 1, size(data)
                data(k) = to_byte(next(state))
            end do
        case (5)
            allocate (data(40000))
            n = 0
            do while (n < size(data))
                v = mod(next(state), 4)
                run = 1 + mod(next(state), 300)
                data(n + 1:min(size(data), n + run)) = int(v, int8)
                n = n + run
            end do
        case (7)
            ! doubles of a smooth field with their first, second ... bytes
            ! together, as netCDF writes them: from noise to constant bytes
            field = [(exp(sin(0.001_real64 * k)), k = 1, 60000)]
            data = reshape(transpose(reshape(transfer(field, data), [8, size(field)])), [8 * size(field)])
        case (8)
            ! copies from distances of 1 to 40, of all lengths up to 300
            allocate (data(300000))
            n = 0
            do while (n < size(data))
                v = 1 + mod(next(state), 40)
                run = v + mod(next(state), 300)
                do k = n + 1, min(size(data), n + run)
                    if (k <= n + v) then
                        data(k) = to_byte(next(state))
                    else
                        data(k) = data(k - v)
                    end if
                end do
                n = n + run
            end do
        case default
            allocate (data(2 * 20000))
            do k = 1, 20000
                data(k) = to_byte(next(state))
            end do
            data(20001:) = data(1:20000)
        end select
    end function make_input

    integer function next(state)
        !! A small linear congruential generator (Numerical Recipes constants).
        integer, intent(inout) :: state
        state = int(modulo(1664525_8 * state + 1013904223_8, 2_8**31))
        next = ishft(state, -8)
    end function next

    subroutine check_known_checksums()
        ! Check values of "123456789" from the CRC catalogue.
        integer(int8) :: digits(9)
        integer :: k
        digits = [(int(iachar("123456789"(k:k)), int8), k = 1, 9)]
        ! CRC-32 0xCBF43926 and Adler-32 0x091E01DE, as signed int32.
        call check(crc32(digits) == -873187034_int32, "crc32 check value")
        call check(adler32(digits) == 152961502_int32, "adler32 check value")
        call check(crc32(digits) == ref_crc32(digits), "crc32 of 123456789 as zlib")
        call check(adler32(digits) == ref_adler32(digits), "adler32 of 123456789 as zlib")
        call check(crc32(digits(5:), crc32(digits(:4))) == crc32(digits), "crc32 continued")
        call check(adler32(digits(5:), adler32(digits(:4))) == adler32(digits), &
            "adler32 continued")
    end subroutine check_known_checksums

    subroutine check_input(name, data)
        character(*), intent(in) :: name
        integer(int8), intent(in) :: data(:)
        integer(int8), allocatable :: theirs(:), ours(:), back(:), gz(:), as_zlib(:)
        integer :: level, status, size_theirs9, size_ours9
        call check(crc32(data) == ref_crc32(data), name // ": crc32 as zlib")
        call check(adler32(data) == ref_adler32(data), name // ": adler32 as zlib")
        do level = 0, 9
            theirs = ref_compress(data, level)
            call zlib_decompress(theirs, back, status)
            call check(status == ZIP_OK .and. same(back, data), name // &
                ": zlib's stream decodes, level " // str(level))
            call zlib_compress(data, ours, level)
            call check(ref_uncompress(ours, size(data), back) .and. same(back, data), &
                name // ": zlib decodes our stream, level " // str(level))
            call zlib_decompress(ours, back, status)
            call check(status == ZIP_OK .and. same(back, data), name // &
                ": our stream round trip, level " // str(level))
            ! a size given, right, too small or too large, changes nothing
            call zlib_decompress(theirs, back, status, expected=size(data))
            call check(status == ZIP_OK .and. same(back, data), name // &
                ": the expected size, level " // str(level))
            call zlib_decompress(theirs, back, status, expected=size(data) / 3)
            call check(status == ZIP_OK .and. same(back, data), name // &
                ": too small an expected size, level " // str(level))
            call zlib_decompress(theirs, back, status, expected=2 * size(data) + 7)
            call check(status == ZIP_OK .and. same(back, data), name // &
                ": too large an expected size, level " // str(level))
            if (level == 9) then
                size_theirs9 = size(theirs)
                size_ours9 = size(ours)
            end if
        end do
        ! Our gzip member: the DEFLATE body with a zlib frame is what zlib reads.
        call gzip_compress(data, gz)
        call gzip_decompress(gz, back, status)
        call check(status == ZIP_OK .and. same(back, data), name // ": gzip round trip")
        as_zlib = [int(120, int8), int(-100, int8), gz(11:size(gz) - 8), be32(adler32(data))]
        call check(ref_uncompress(as_zlib, size(data), back) .and. same(back, data), &
            name // ": zlib decodes our gzip body")
        write (*, '(a, t10, a, i7, a, i7, a, i7)') name, "original", size(data), &
            "  zlib -9", size_theirs9, "  fortzip -9", size_ours9
    end subroutine check_input

    subroutine check_gzip_members()
        ! Two members, the first with FEXTRA, FNAME, FCOMMENT and FHCRC.
        integer(int8), allocatable :: a(:), b(:), gz(:), out(:)
        integer :: status
        a = make_input(3)
        b = make_input(5)
        gz = [member(a, .true.), member(b, .false.)]
        call gzip_decompress(gz, out, status)
        call check(status == ZIP_OK .and. same(out, [a, b]), "gzip: two members, all fields")
        call check_gzip_into(gz, [a, b])
        call inflate_raw(raw_of(a), out, status)
        call check(status == ZIP_OK .and. same(out, a), "raw DEFLATE from zlib")
    end subroutine check_gzip_members

    subroutine check_gzip_into(gz, data)
        integer(int8), intent(in) :: gz(:), data(:)
        integer(int8), parameter :: MARK = 77
        integer(int8), allocatable :: room(:), bad(:)
        integer(int64) :: n
        integer :: status
        allocate (room(size(data) + 9), source=MARK)
        call gzip_decompress_into(gz, room(:size(data)), n, status)
        call check(status == ZIP_OK .and. n == size(data), "gzip: two members into exact room")
        call check(same(room(:size(data)), data) .and. all(room(size(data) + 1:) == MARK), &
            "gzip: content in the room of the caller")
        call gzip_decompress_into(gz, room(:size(data) - 1), n, status)
        call check(status == ZIP_ERR_SPACE, "gzip: one byte too little room")
        call gzip_decompress_into(gz(:size(gz) - 1), room, n, status)
        call check(status == ZIP_ERR_TRUNCATED, "gzip: cut in the last length")
        bad = gz
        bad(size(bad) - 5) = int(ieor(int(bad(size(bad) - 5)), 1), int8)
        call gzip_decompress_into(bad, room, n, status)
        call check(status == ZIP_ERR_CHECKSUM, "gzip: wrong CRC-32 of the second member")
    end subroutine check_gzip_into

    function member(data, fields) result(gz)
        integer(int8), intent(in) :: data(:)
        logical, intent(in) :: fields
        integer(int8), allocatable :: gz(:), header(:)
        if (fields) then
            ! FLG = FHCRC | FEXTRA | FNAME | FCOMMENT; the header CRC is not checked.
            header = [int([31, -117, 8, 30, 0, 0, 0, 0, 0, 3, 3, 0], int8), &
                int([1, 2, 3], int8), int([110, 97, 109, 101, 0], int8), &
                int([104, 105, 0], int8), int([0, 0], int8)]
        else
            header = int([31, -117, 8, 0, 0, 0, 0, 0, 0, 3], int8)
        end if
        gz = [header, raw_of(data), le32(crc32(data)), le32(int(size(data), int32))]
    end function member

    function raw_of(data) result(raw)
        !! zlib's level-6 DEFLATE data without the zlib frame.
        integer(int8), intent(in) :: data(:)
        integer(int8), allocatable :: raw(:), z(:)
        z = ref_compress(data, 6)
        raw = z(3:size(z) - 4)
    end function raw_of

    subroutine check_caller_memory()
        !! Compression and decompression between arrays of the caller, one work
        !! space for all, into just enough and into too little space.
        integer(int8), parameter :: MARK = 77
        type(deflate_work_t) :: work
        integer(int8), allocatable :: data(:), z(:), back(:)
        integer(int64) :: n, m
        integer :: which, level, status
        do which = 1, 8
            data = make_input(which)
            do level = 0, 9, 3
                m = zlib_bound(size(data, kind=int64))
                allocate (z(m), back(size(data) + 16))
                z = MARK
                back = MARK
                call zlib_compress_into(data, z(:m), n, status, work, level)
                call check(status == ZIP_OK .and. n <= m, "compressed into the caller's memory")
                call zlib_decompress_into(z(:n), back(9:8 + size(data)), m, status)
                call check(status == ZIP_OK .and. m == size(data), "decompressed into just enough memory")
                call check(same(back(9:8 + size(data)), data), "the same bytes")
                call check(all(back(:8) == MARK) .and. all(back(9 + size(data):) == MARK), "nothing around them")
                if (size(data) > 1) then
                    back = MARK
                    call zlib_decompress_into(z(:n), back(9:7 + size(data)), m, status)
                    call check(status == ZIP_ERR_SPACE, "decompression without space for the last byte")
                    call check(all(back(8 + size(data):) == MARK), "nothing behind too little memory")
                    m = n / 2
                    z = MARK
                    call zlib_compress_into(data, z(:m), n, status, work, level)
                    call check(status == ZIP_ERR_SPACE .and. all(z(m + 1:) == MARK), "compression without space")
                end if
                deallocate (z, back)
            end do
        end do
        ! every small size: the end of the input is not read in words
        data = [make_input(8), make_input(3)]
        do which = 0, 400
            level = 1 + mod(which, 9)
            allocate (z(zlib_bound(int(which, int64))))
            call zlib_compress_into(data(300000 - which / 2 + 1:300000 - which / 2 + which), z, n, status, work, level)
            call check(ref_uncompress(z(:n), which, back) .and. same(back, &
                data(300000 - which / 2 + 1:300000 - which / 2 + which)), "size " // str(which))
            deallocate (z)
        end do
    end subroutine check_caller_memory

    subroutine check_altered_streams()
        !! With one byte changed or some cut off at the end, zlib and fortzip
        !! accept the same streams, and nothing is written outside the output.
        integer(int8), parameter :: MARK = 77
        integer(int8), allocatable :: data(:), good(:), bad(:), back(:), theirs(:)
        integer(int64) :: n
        integer :: which, k, state, at, status, accepted, differ, outside
        logical :: ok
        state = 4711
        accepted = 0
        differ = 0
        outside = 0
        do which = 3, 8
            data = make_input(which)
            data = data(1:min(size(data), 20000))
            good = ref_compress(data, 1 + mod(which, 9))
            allocate (back(size(data) + 600))
            do k = 1, 400
                bad = good
                at = 3 + mod(next(state), size(good) - 2)
                if (k <= 200) at = 3 + mod(at, 90)      ! the header of the first block
                bad(at) = to_byte(next(state))
                if (mod(k, 8) == 0) bad = bad(:max(6, at))
                back = MARK
                call zlib_decompress_into(bad, back(301:300 + size(data)), n, status)
                ok = ref_uncompress(bad, size(data) - 1, theirs)     ! gets one byte more
                if (all(back(:300) == MARK) .and. all(back(301 + size(data):) == MARK)) then
                    if (ok .neqv. status == ZIP_OK) differ = differ + 1
                    if (ok .and. status == ZIP_OK) then
                        accepted = accepted + 1
                        if (.not. same(theirs, back(301:300 + n))) differ = differ + 1
                    end if
                else
                    outside = outside + 1
                end if
            end do
            deallocate (back)
        end do
        call check(outside == 0, "altered streams write only into the output")
        call check(differ == 0, "altered streams are accepted as by zlib, wrong: " // str(differ))
        call check(accepted > 0 .and. accepted < 200, "altered streams, accepted: " // str(accepted))
    end subroutine check_altered_streams

    subroutine check_damage()
        integer(int8), allocatable :: good(:), bad(:), out(:)
        integer :: status
        good = ref_compress(make_input(3), 6)
        bad = good
        bad(size(bad)) = int(ieor(int(bad(size(bad))), 1), int8)
        call zlib_decompress(bad, out, status)
        call check(status == ZIP_ERR_CHECKSUM, "zlib: wrong Adler-32 refused")
        call zlib_decompress(good(:size(good) / 2), out, status)
        call check(status == ZIP_ERR_TRUNCATED, "zlib: truncated stream refused")
        bad = good
        bad(2) = int(ieor(int(bad(2)), 1), int8)
        call zlib_decompress(bad, out, status)
        call check(status == ZIP_ERR_HEADER, "zlib: header check bits refused")
        call gzip_compress(make_input(3), good)
        bad = good
        bad(size(bad) - 5) = int(ieor(int(bad(size(bad) - 5)), 1), int8)
        call gzip_decompress(bad, out, status)
        call check(status == ZIP_ERR_CHECKSUM, "gzip: wrong CRC-32 refused")
        bad = good
        bad(1) = 0
        call gzip_decompress(bad, out, status)
        call check(status == ZIP_ERR_HEADER, "gzip: magic refused")
    end subroutine check_damage

    logical function same(a, b)
        integer(int8), intent(in) :: a(:), b(:)
        same = size(a) == size(b)
        if (same) same = all(a == b)
    end function same

    pure function be32(v) result(b)
        integer(int32), intent(in) :: v
        integer(int8) :: b(4)
        b = [to_byte(ibits(v, 24, 8)), to_byte(ibits(v, 16, 8)), to_byte(ibits(v, 8, 8)), &
            to_byte(ibits(v, 0, 8))]
    end function be32

    pure function le32(v) result(b)
        integer(int32), intent(in) :: v
        integer(int8) :: b(4)
        b = [to_byte(ibits(v, 0, 8)), to_byte(ibits(v, 8, 8)), to_byte(ibits(v, 16, 8)), &
            to_byte(ibits(v, 24, 8))]
    end function le32

    pure integer(int8) function to_byte(v)
        integer, intent(in) :: v
        to_byte = int(iand(v, 255) - 256 * (iand(v, 255) / 128), int8)
    end function to_byte

    function str(i) result(s)
        integer, intent(in) :: i
        character(:), allocatable :: s
        character(12) :: buf
        write (buf, '(i0)') i
        s = trim(buf)
    end function str

end program test_fortzip
