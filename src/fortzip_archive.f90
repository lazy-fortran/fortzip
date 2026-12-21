module fortzip_archive
    !! ZIP archives (PKWARE APPNOTE 6.3): reading entries through the central
    !! directory, with ZIP64 sizes and offsets, data descriptors, stored and
    !! deflated data and CRC-32 checks, and writing archives in which entries
    !! copied from another archive keep their bytes, so that only new or
    !! replaced entries and the directory differ.
    use iso_fortran_env, only: int8, int32, int64
    use fortzip_checksum, only: crc32
    use fortzip_inflate, only: inflate_raw, ZIP_OK, ZIP_ERR_DATA, ZIP_ERR_TRUNCATED, &
        ZIP_ERR_CHECKSUM, ZIP_ERR_HEADER
    use fortzip_deflate, only: deflate_raw
    implicit none
    private

    integer, parameter, public :: ZIP_ERR_UNSUPPORTED = 5, ZIP_ERR_NOT_FOUND = 6

    type, public :: zip_entry_t
        character(len=:), allocatable :: name
        integer :: method = 0, flags = 0
        integer(int64) :: crc = 0, csize = 0, usize = 0, offset = 0
        ! The entry's central directory record as read, for copying.
        integer(int64) :: cdir_at = 0, cdir_len = 0
    end type zip_entry_t

    type, public :: zip_archive_t
        integer(int8), allocatable :: bytes(:)
        type(zip_entry_t), allocatable :: entries(:)
        integer :: n = 0
        integer(int8), allocatable :: comment(:)
    contains
        procedure :: find => archive_find
    end type zip_archive_t

    type, public :: zip_writer_t
        integer(int8), allocatable :: out(:)
        integer(int64) :: used = 0
        integer(int8), allocatable :: cdir(:)
        integer(int64) :: cdir_used = 0
        integer :: count = 0
    end type zip_writer_t

    public :: zip_open, zip_read, zip_add, zip_copy, zip_finish

contains

    ! --- reading ------------------------------------------------------------

    subroutine zip_open(bytes, arc, status)
        !! The archive held in `bytes`; status ZIP_OK or the defect found.
        integer(int8), intent(in) :: bytes(:)
        type(zip_archive_t), intent(out) :: arc
        integer, intent(out) :: status
        integer(int64) :: eocd, count, cd_size, cd_off, p, loc
        integer :: k, nlen, xlen, clen
        allocate (arc%entries(0), arc%comment(0), arc%bytes(size(bytes)))
        arc%bytes = bytes
        status = ZIP_ERR_HEADER
        eocd = 0
        do p = size(bytes, kind=int64) - 21, max(1_int64, size(bytes, kind=int64) - 21 - 65535), -1
            if (sig(bytes, p) == 101010256_int64) then
                if (p + 21 + u16(bytes, p + 20) == size(bytes, kind=int64)) then
                    eocd = p
                    exit
                end if
            end if
        end do
        if (eocd == 0) return
        count = u16(bytes, eocd + 10)
        cd_size = u32(bytes, eocd + 12)
        cd_off = u32(bytes, eocd + 16)
        clen = int(u16(bytes, eocd + 20))
        deallocate (arc%comment)
        allocate (arc%comment(clen))
        arc%comment = bytes(eocd + 22:eocd + 21 + clen)
        if (count == 65535 .or. cd_off == 4294967295_int64 .or. cd_size == 4294967295_int64) then
            ! ZIP64 end of central directory locator, then the record it points to
            loc = eocd - 20
            if (loc < 1) return
            if (sig(bytes, loc) /= 117853008_int64) return
            p = u64(bytes, loc + 8) + 1
            if (p < 1 .or. p + 56 > size(bytes, kind=int64)) return
            if (sig(bytes, p) /= 101075792_int64) return
            count = u64(bytes, p + 32)
            cd_size = u64(bytes, p + 40)
            cd_off = u64(bytes, p + 48)
        end if
        if (cd_off + cd_size > size(bytes, kind=int64)) then
            status = ZIP_ERR_TRUNCATED
            return
        end if
        deallocate (arc%entries)
        allocate (arc%entries(count))
        p = cd_off + 1
        do k = 1, int(count)
            if (p + 46 > size(bytes, kind=int64)) then
                status = ZIP_ERR_TRUNCATED
                return
            end if
            if (sig(bytes, p) /= 33639248_int64) return
            associate (e => arc%entries(k))
                e%flags = int(u16(bytes, p + 8))
                e%method = int(u16(bytes, p + 10))
                e%crc = u32(bytes, p + 16)
                e%csize = u32(bytes, p + 20)
                e%usize = u32(bytes, p + 24)
                nlen = int(u16(bytes, p + 28))
                xlen = int(u16(bytes, p + 30))
                clen = int(u16(bytes, p + 32))
                e%offset = u32(bytes, p + 42)
                e%name = to_str(bytes(p + 46:p + 45 + nlen))
                call zip64_extra(bytes, p + 46 + nlen, xlen, e)
                e%cdir_at = p
                e%cdir_len = 46 + nlen + xlen + clen
                p = p + e%cdir_len
            end associate
        end do
        arc%n = int(count)
        status = ZIP_OK
    end subroutine zip_open

    subroutine zip64_extra(bytes, at, xlen, e)
        !! Sizes and offset from the ZIP64 extra field, where the record has
        !! 0xFFFFFFFF in their place.
        integer(int8), intent(in) :: bytes(:)
        integer(int64), intent(in) :: at
        integer, intent(in) :: xlen
        type(zip_entry_t), intent(inout) :: e
        integer(int64) :: p, q
        integer :: id, dlen
        p = at
        do while (p + 4 <= at + xlen)
            id = int(u16(bytes, p))
            dlen = int(u16(bytes, p + 2))
            if (id == 1) then
                q = p + 4
                if (e%usize == 4294967295_int64) then
                    e%usize = u64(bytes, q)
                    q = q + 8
                end if
                if (e%csize == 4294967295_int64) then
                    e%csize = u64(bytes, q)
                    q = q + 8
                end if
                if (e%offset == 4294967295_int64) e%offset = u64(bytes, q)
                return
            end if
            p = p + 4 + dlen
        end do
    end subroutine zip64_extra

    integer function archive_find(self, name) result(k)
        !! Index of the entry `name`, 0 if absent.
        class(zip_archive_t), intent(in) :: self
        character(*), intent(in) :: name
        do k = 1, self%n
            if (self%entries(k)%name == name) return
        end do
        k = 0
    end function archive_find

    integer(int64) function data_start(arc, k, status) result(p)
        !! First byte of entry k's data, after its local header.
        type(zip_archive_t), intent(in) :: arc
        integer, intent(in) :: k
        integer, intent(out) :: status
        integer(int64) :: h
        h = arc%entries(k)%offset + 1
        p = 0
        status = ZIP_ERR_TRUNCATED
        if (h + 30 > size(arc%bytes, kind=int64)) return
        status = ZIP_ERR_HEADER
        if (sig(arc%bytes, h) /= 67324752_int64) return
        p = h + 30 + u16(arc%bytes, h + 26) + u16(arc%bytes, h + 28)
        status = ZIP_OK
        if (p + arc%entries(k)%csize - 1 > size(arc%bytes, kind=int64)) status = ZIP_ERR_TRUNCATED
    end function data_start

    subroutine zip_read(arc, k, data, status)
        !! The uncompressed bytes of entry k, CRC-32 checked.
        type(zip_archive_t), intent(in) :: arc
        integer, intent(in) :: k
        integer(int8), allocatable, intent(out) :: data(:)
        integer, intent(out) :: status
        integer(int64) :: p, last
        integer :: used
        if (k < 1 .or. k > arc%n) then
            allocate (data(0))
            status = ZIP_ERR_NOT_FOUND
            return
        end if
        p = data_start(arc, k, status)
        if (status /= ZIP_OK) then
            allocate (data(0))
            return
        end if
        last = p + arc%entries(k)%csize - 1
        select case (arc%entries(k)%method)
        case (0)
            allocate (data(last - p + 1))
            data = arc%bytes(p:last)
        case (8)
            ! the size the entry records: inflate neither grows nor copies
            call inflate_raw(arc%bytes(p:last), data, status, used, &
                expected=int(min(arc%entries(k)%usize, int(huge(1), int64))))
            if (status /= ZIP_OK) return
        case default
            allocate (data(0))
            status = ZIP_ERR_UNSUPPORTED
            return
        end select
        if (size(data, kind=int64) /= arc%entries(k)%usize) then
            status = ZIP_ERR_DATA
        else if (as_u32(crc32(data)) /= arc%entries(k)%crc) then
            status = ZIP_ERR_CHECKSUM
        end if
    end subroutine zip_read

    ! --- writing ------------------------------------------------------------

    subroutine zip_add(w, name, data, level)
        !! A new entry: stored at level 0, else deflated (default level 6).
        type(zip_writer_t), intent(inout) :: w
        character(*), intent(in) :: name
        integer(int8), intent(in) :: data(:)
        integer, intent(in), optional :: level
        integer(int8), allocatable :: body(:), head(:)
        integer(int64) :: crc, offset
        integer :: lvl, method, flags
        lvl = 6
        if (present(level)) lvl = level
        if (lvl <= 0) then
            allocate (body(size(data)))
            body = data
            method = 0
        else
            call deflate_raw(data, body, lvl)
            method = 8
        end if
        flags = 0
        if (.not. is_ascii(name)) flags = 2048
        crc = as_u32(crc32(data))
        offset = w%used
        allocate (head(30))
        head = 0
        call put32(head, 1, 67324752_int64)
        call put16(head, 5, 20_int64)
        call put16(head, 7, int(flags, int64))
        call put16(head, 9, int(method, int64))
        call put16(head, 13, 33_int64)  ! 1980-01-01, a fixed time keeps output reproducible
        call put32(head, 15, crc)
        call put32(head, 19, size(body, kind=int64))
        call put32(head, 23, size(data, kind=int64))
        call put16(head, 27, int(len(name), int64))
        call append(w%out, w%used, head)
        call append(w%out, w%used, from_str(name))
        call append(w%out, w%used, body)
        deallocate (head)
        allocate (head(46))
        head = 0
        call put32(head, 1, 33639248_int64)
        call put16(head, 5, 20_int64)
        call put16(head, 7, 20_int64)
        call put16(head, 9, int(flags, int64))
        call put16(head, 11, int(method, int64))
        call put16(head, 15, 33_int64)
        call put32(head, 17, crc)
        call put32(head, 21, size(body, kind=int64))
        call put32(head, 25, size(data, kind=int64))
        call put16(head, 29, int(len(name), int64))
        call put32(head, 43, offset)
        call append(w%cdir, w%cdir_used, head)
        call append(w%cdir, w%cdir_used, from_str(name))
        w%count = w%count + 1
    end subroutine zip_add

    subroutine zip_copy(w, arc, k, status)
        !! Entry k of `arc` with its local header, data, data descriptor and
        !! central directory record unchanged except for its offset.
        type(zip_writer_t), intent(inout) :: w
        type(zip_archive_t), intent(in) :: arc
        integer, intent(in) :: k
        integer, intent(out) :: status
        integer(int8), allocatable :: rec(:)
        integer(int64) :: p, first, last, offset
        p = data_start(arc, k, status)
        if (status /= ZIP_OK) return
        associate (e => arc%entries(k))
            first = e%offset + 1
            last = p + e%csize - 1
            if (iand(e%flags, 8) /= 0) last = last + descriptor_len(arc, last + 1, e)
            if (last > size(arc%bytes, kind=int64)) then
                status = ZIP_ERR_TRUNCATED
                return
            end if
            offset = w%used
            call append(w%out, w%used, arc%bytes(first:last))
            allocate (rec(e%cdir_len))
            rec = arc%bytes(e%cdir_at:e%cdir_at + e%cdir_len - 1)
            call set_offset(rec, offset)
            call append(w%cdir, w%cdir_used, rec)
        end associate
        w%count = w%count + 1
    end subroutine zip_copy

    integer(int64) function descriptor_len(arc, at, e) result(n)
        !! Length of the data descriptor at `at`: optional signature, CRC and
        !! two sizes of 4 bytes, or 8 bytes with ZIP64.
        type(zip_archive_t), intent(in) :: arc
        integer(int64), intent(in) :: at
        type(zip_entry_t), intent(in) :: e
        integer(int64) :: q
        n = 0
        q = at
        if (q + 3 <= size(arc%bytes, kind=int64)) then
            if (sig(arc%bytes, q) == 134695760_int64) then
                n = 4
                q = q + 4
            end if
        end if
        if (e%csize >= 4294967295_int64 .or. e%usize >= 4294967295_int64) then
            n = n + 20
        else if (q + 11 <= size(arc%bytes, kind=int64)) then
            if (u32(arc%bytes, q + 4) == e%csize .and. u32(arc%bytes, q + 8) == e%usize) then
                n = n + 12
            else
                n = n + 20
            end if
        else
            n = n + 12
        end if
    end function descriptor_len

    subroutine set_offset(rec, offset)
        !! Local header offset of a central record, in its ZIP64 field where
        !! the record keeps it there.
        integer(int8), intent(inout) :: rec(:)
        integer(int64), intent(in) :: offset
        integer(int64) :: p, q
        integer :: nlen, xlen, id, dlen
        if (u32(rec, 43_int64) /= 4294967295_int64) then
            call put32(rec, 43, offset)
            return
        end if
        nlen = int(u16(rec, 29_int64))
        xlen = int(u16(rec, 31_int64))
        p = 47 + nlen
        do while (p + 4 <= 47 + nlen + xlen)
            id = int(u16(rec, p))
            dlen = int(u16(rec, p + 2))
            if (id == 1) then
                q = p + 4
                if (u32(rec, 25_int64) == 4294967295_int64) q = q + 8
                if (u32(rec, 21_int64) == 4294967295_int64) q = q + 8
                call put32(rec, int(q), iand(offset, 4294967295_int64))
                call put32(rec, int(q) + 4, ishft(offset, -32))
                return
            end if
            p = p + 4 + dlen
        end do
    end subroutine set_offset

    subroutine zip_finish(w, bytes, comment)
        !! The archive: entries, central directory and its end record.
        type(zip_writer_t), intent(inout) :: w
        integer(int8), allocatable, intent(out) :: bytes(:)
        integer(int8), intent(in), optional :: comment(:)
        integer(int8) :: eocd(22)
        integer(int64) :: cd_off
        integer :: clen
        clen = 0
        if (present(comment)) clen = size(comment)
        cd_off = w%used
        if (w%cdir_used > 0) call append(w%out, w%used, w%cdir(1:w%cdir_used))
        eocd = 0
        call put32(eocd, 1, 101010256_int64)
        call put16(eocd, 9, int(w%count, int64))
        call put16(eocd, 11, int(w%count, int64))
        call put32(eocd, 13, w%cdir_used)
        call put32(eocd, 17, cd_off)
        call put16(eocd, 21, int(clen, int64))
        call append(w%out, w%used, eocd)
        if (clen > 0) call append(w%out, w%used, comment)
        allocate (bytes(w%used))
        bytes = w%out(1:w%used)
    end subroutine zip_finish

    ! --- bytes --------------------------------------------------------------

    subroutine append(buf, used, d)
        integer(int8), allocatable, intent(inout) :: buf(:)
        integer(int64), intent(inout) :: used
        integer(int8), intent(in) :: d(:)
        integer(int8), allocatable :: grown(:)
        integer(int64) :: need
        need = used + size(d, kind=int64)
        if (.not. allocated(buf)) allocate (buf(max(4096_int64, need)))
        if (need > size(buf, kind=int64)) then
            allocate (grown(max(need, 2 * size(buf, kind=int64))))
            grown(1:used) = buf(1:used)
            call move_alloc(grown, buf)
        end if
        buf(used + 1:need) = d
        used = need
    end subroutine append

    pure integer(int64) function byte(d, k)
        integer(int8), intent(in) :: d(:)
        integer(int64), intent(in) :: k
        byte = iand(int(d(k), int64), 255_int64)
    end function byte

    pure integer(int64) function u16(d, k)
        integer(int8), intent(in) :: d(:)
        integer(int64), intent(in) :: k
        u16 = ior(byte(d, k), ishft(byte(d, k + 1), 8))
    end function u16

    pure integer(int64) function u32(d, k)
        integer(int8), intent(in) :: d(:)
        integer(int64), intent(in) :: k
        u32 = ior(u16(d, k), ishft(u16(d, k + 2), 16))
    end function u32

    pure integer(int64) function u64(d, k)
        integer(int8), intent(in) :: d(:)
        integer(int64), intent(in) :: k
        u64 = ior(u32(d, k), ishft(u32(d, k + 4), 32))
    end function u64

    pure integer(int64) function sig(d, k)
        integer(int8), intent(in) :: d(:)
        integer(int64), intent(in) :: k
        sig = u32(d, k)
    end function sig

    pure subroutine put16(d, k, v)
        integer(int8), intent(inout) :: d(:)
        integer, intent(in) :: k
        integer(int64), intent(in) :: v
        d(k) = to_i8(iand(v, 255_int64))
        d(k + 1) = to_i8(iand(ishft(v, -8), 255_int64))
    end subroutine put16

    pure subroutine put32(d, k, v)
        integer(int8), intent(inout) :: d(:)
        integer, intent(in) :: k
        integer(int64), intent(in) :: v
        call put16(d, k, iand(v, 65535_int64))
        call put16(d, k + 2, iand(ishft(v, -16), 65535_int64))
    end subroutine put32

    elemental integer(int8) function to_i8(v)
        integer(int64), intent(in) :: v
        to_i8 = int(merge(v - 256, v, v > 127), int8)
    end function to_i8

    pure integer(int64) function as_u32(c)
        integer(int32), intent(in) :: c
        as_u32 = iand(int(c, int64), 4294967295_int64)
    end function as_u32

    pure function to_str(d) result(s)
        integer(int8), intent(in) :: d(:)
        character(len=size(d)) :: s
        integer :: k
        do k = 1, size(d)
            s(k:k) = achar(iand(int(d(k)), 255))
        end do
    end function to_str

    pure function from_str(s) result(d)
        character(*), intent(in) :: s
        integer(int8) :: d(len(s))
        integer :: k
        do k = 1, len(s)
            d(k) = to_i8(int(iachar(s(k:k)), int64))
        end do
    end function from_str

    pure logical function is_ascii(s)
        character(*), intent(in) :: s
        integer :: k
        is_ascii = .true.
        do k = 1, len(s)
            if (iachar(s(k:k)) > 127) is_ascii = .false.
        end do
    end function is_ascii

end module fortzip_archive
