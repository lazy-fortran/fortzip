module fortzip
    !! DEFLATE (RFC 1951), zlib (RFC 1950) and gzip (RFC 1952) streams and their
    !! checksums, in Fortran only. Data are byte arrays (integer(int8)).
    use iso_fortran_env, only: int8, int32, int64
    use iso_c_binding, only: c_ptr
    use fortzip_checksum, only: crc32, adler32, xxh64
    use fortzip_inflate, only: inflate_raw, inflate_into, inflate_progress, ZIP_OK, ZIP_ERR_DATA, &
        ZIP_ERR_TRUNCATED, ZIP_ERR_CHECKSUM, ZIP_ERR_HEADER, ZIP_ERR_SPACE
    use fortzip_deflate, only: deflate_raw, deflate_into, deflate_bound, deflate_work_t
    use fortzip_archive, only: zip_archive_t, zip_entry_t, zip_writer_t, zip_open, zip_read, &
        zip_add, zip_copy, zip_finish, ZIP_ERR_UNSUPPORTED, ZIP_ERR_NOT_FOUND
    use fortzip_unzstd, only: zstd_decompress, zstd_decompress_into, zstd_content_size, zstd_read_work_t
    use fortzip_zstd, only: zstd_compress, zstd_compress_into, zstd_bound, zstd_write_work_t
    implicit none
    private
    public :: zstd_compress, zstd_compress_into, zstd_bound, zstd_write_work_t
    public :: zstd_decompress, zstd_decompress_into, zstd_content_size, zstd_read_work_t
    public :: crc32, adler32, xxh64, inflate_raw, inflate_progress, deflate_raw
    public :: inflate_into, deflate_into, deflate_bound, deflate_work_t
    public :: zlib_compress_into, zlib_decompress_into, zlib_bound
    public :: zlib_compress, zlib_decompress, gzip_compress, gzip_decompress, &
        gzip_decompress_into
    public :: ZIP_OK, ZIP_ERR_DATA, ZIP_ERR_TRUNCATED, ZIP_ERR_CHECKSUM, ZIP_ERR_HEADER, &
        ZIP_ERR_SPACE
    public :: zip_archive_t, zip_entry_t, zip_writer_t, zip_open, zip_read, zip_add, zip_copy
    public :: zip_finish, ZIP_ERR_UNSUPPORTED, ZIP_ERR_NOT_FOUND

contains

    pure integer(int64) function zlib_bound(n)
        !! No stream of zlib_compress_into for `n` bytes is longer.
        integer(int64), intent(in) :: n
        zlib_bound = deflate_bound(n) + 6
    end function zlib_bound

    subroutine zlib_compress_into(src, dst, n, status, work, level)
        !! A zlib stream of src in the first `n` bytes of the caller's dst:
        !! header, DEFLATE data, Adler-32 (big-endian). ZIP_ERR_SPACE if it does
        !! not fit, which size(dst) >= zlib_bound(size(src)) excludes. Only the
        !! first call with `work` allocates. Threads need a `work` each.
        integer(int8), intent(in), contiguous :: src(:)
        integer(int8), intent(inout), contiguous :: dst(:)
        integer(int64), intent(out) :: n
        integer, intent(out) :: status
        type(deflate_work_t), intent(inout) :: work
        integer, intent(in), optional :: level
        integer :: lvl, flevel, cmf, flg
        lvl = 6
        if (present(level)) lvl = max(0, min(9, level))
        ! FLEVEL is informative only; it follows zlib's convention.
        flevel = 2
        if (lvl <= 1) flevel = 0
        if (lvl >= 7) flevel = 3
        if (lvl > 1 .and. lvl < 6) flevel = 1
        cmf = 120
        flg = flevel * 64
        flg = flg + (31 - modulo(cmf * 256 + flg, 31))
        n = 0
        status = ZIP_ERR_SPACE
        if (size(dst, kind=int64) < 6) return
        dst(1) = to_byte(cmf)
        dst(2) = to_byte(flg)
        call deflate_into(src, dst(3:size(dst, kind=int64) - 4), n, status, work, lvl)
        if (status /= ZIP_OK) return
        dst(n + 3:n + 6) = be32(adler32(src))
        n = n + 6
    end subroutine zlib_compress_into

    subroutine zlib_decompress_into(src, dst, n, status)
        !! The content of a zlib stream in the first `n` bytes of the caller's
        !! dst, with its Adler-32 checked. ZIP_ERR_SPACE if it does not fit.
        !! Bytes of dst behind it may change. Nothing is allocated.
        integer(int8), intent(in), contiguous :: src(:)
        integer(int8), intent(inout), contiguous :: dst(:)
        integer(int64), intent(out) :: n
        integer, intent(out) :: status
        integer(int64) :: used
        n = 0
        status = header_status(src)
        if (status /= ZIP_OK) return
        call inflate_into(src(3:), dst, n, status, used)
        if (status /= ZIP_OK) return
        if (used + 6 > size(src, kind=int64)) then
            status = ZIP_ERR_TRUNCATED
        else if (any(src(used + 3:used + 6) /= be32(adler32(dst(1:n))))) then
            status = ZIP_ERR_CHECKSUM
        end if
    end subroutine zlib_decompress_into

    pure integer function header_status(src) result(status)
        !! Method 8 (deflate), window at most 32 KiB, check bits, no preset dictionary.
        integer(int8), intent(in) :: src(:)
        integer :: cmf, flg
        status = ZIP_ERR_TRUNCATED
        if (size(src, kind=int64) < 6) return
        cmf = byte(src(1))
        flg = byte(src(2))
        status = ZIP_ERR_HEADER
        if (iand(cmf, 15) /= 8 .or. ishft(cmf, -4) > 7 .or. modulo(cmf * 256 + flg, 31) /= 0 &
            .or. iand(flg, 32) /= 0) return
        status = ZIP_OK
    end function header_status

    subroutine zlib_compress(src, out, level)
        !! A zlib stream of src.
        integer(int8), intent(in), contiguous :: src(:)
        integer(int8), allocatable, intent(out) :: out(:)
        integer, intent(in), optional :: level
        integer(int8), allocatable :: buffer(:)
        type(deflate_work_t) :: work
        integer(int64) :: n
        integer :: status
        allocate (buffer(zlib_bound(size(src, kind=int64))))
        call zlib_compress_into(src, buffer, n, status, work, level)
        allocate (out(n))
        out(:) = buffer(1:n)
    end subroutine zlib_compress

    subroutine zlib_decompress(src, out, status, expected, progress, context)
        !! A zlib stream into out; status ZIP_OK or the first defect found.
        !! `expected`, the size the caller knows, spares growing and copying;
        !! `progress` sees the output as it is made (see inflate_raw).
        integer(int8), intent(in), contiguous :: src(:)
        integer(int8), allocatable, intent(out) :: out(:)
        integer, intent(out) :: status
        integer, intent(in), optional :: expected
        procedure(inflate_progress), optional :: progress
        type(c_ptr), intent(in), optional :: context
        integer :: used
        status = header_status(src)
        if (status /= ZIP_OK) then
            allocate (out(0))
            return
        end if
        call inflate_raw(src(3:), out, status, used, expected, progress, context)
        if (status /= ZIP_OK) return
        if (2 + used + 4 > size(src)) then
            status = ZIP_ERR_TRUNCATED
            return
        end if
        if (any(src(3 + used:6 + used) /= be32(adler32(out)))) status = ZIP_ERR_CHECKSUM
    end subroutine zlib_decompress

    subroutine gzip_compress(src, out, level)
        !! A single-member gzip file without name or time stamp.
        integer(int8), intent(in), contiguous :: src(:)
        integer(int8), allocatable, intent(out) :: out(:)
        integer, intent(in), optional :: level
        integer(int8), allocatable :: body(:)
        integer :: lvl, xfl
        lvl = 6
        if (present(level)) lvl = max(0, min(9, level))
        call deflate_raw(src, body, lvl)
        xfl = 0
        if (lvl == 9) xfl = 2
        if (lvl == 1) xfl = 4
        allocate (out(18 + size(body)))
        ! ID1 ID2 CM FLG MTIME(4) XFL OS (255: unknown)
        out(1:10) = [to_byte(31), to_byte(139), to_byte(8), 0_int8, 0_int8, 0_int8, 0_int8, &
            0_int8, to_byte(xfl), to_byte(255)]
        out(11:10 + size(body)) = body
        out(11 + size(body):14 + size(body)) = le32(crc32(src))
        out(15 + size(body):18 + size(body)) = le32(size_mod32(size(src)))
    end subroutine gzip_compress

    subroutine gzip_decompress(src, out, status)
        !! Every member of a gzip file, concatenated; checks CRC-32 and length.
        integer(int8), intent(in), contiguous :: src(:)
        integer(int8), allocatable, intent(out) :: out(:)
        integer, intent(out) :: status
        integer(int8), allocatable :: member(:), joined(:)
        integer(int64) :: pos
        integer :: n, used
        allocate (out(0))
        pos = 1
        do
            call skip_gzip_head(src, pos, status)
            if (status /= ZIP_OK) return
            call inflate_raw(src(pos:), member, status, used)
            if (status /= ZIP_OK) return
            pos = pos + used
            call check_gzip_end(src, member, pos, status)
            if (status /= ZIP_OK) return
            n = size(out)
            allocate (joined(n + size(member)))
            joined(1:n) = out
            joined(n + 1:) = member
            call move_alloc(joined, out)
            if (pos > size(src)) exit
        end do
    end subroutine gzip_decompress

    subroutine gzip_decompress_into(src, dst, n, status)
        !! The same in the first `n` bytes of the caller's dst. ZIP_ERR_SPACE if
        !! it does not fit, so that a small file cannot fill the memory. Bytes
        !! of dst behind it may change. Nothing is allocated.
        integer(int8), intent(in), contiguous :: src(:)
        integer(int8), intent(inout), contiguous :: dst(:)
        integer(int64), intent(out) :: n
        integer, intent(out) :: status
        integer(int64) :: pos, used, more
        n = 0
        pos = 1
        do
            call skip_gzip_head(src, pos, status)
            if (status /= ZIP_OK) return
            call inflate_into(src(pos:), dst(n + 1:), more, status, used)
            if (status /= ZIP_OK) return
            pos = pos + used
            call check_gzip_end(src, dst(n + 1:n + more), pos, status)
            if (status /= ZIP_OK) return
            n = n + more
            if (pos > size(src)) exit
        end do
    end subroutine gzip_decompress_into

    subroutine skip_gzip_head(src, pos, status)
        integer(int8), intent(in) :: src(:)
        integer(int64), intent(inout) :: pos
        integer, intent(out) :: status
        integer :: flg
        status = ZIP_ERR_TRUNCATED
        if (pos + 17 > size(src)) return
        status = ZIP_ERR_HEADER
        if (byte(src(pos)) /= 31 .or. byte(src(pos + 1)) /= 139 .or. byte(src(pos + 2)) /= 8) return
        flg = byte(src(pos + 3))
        if (iand(flg, 224) /= 0) return
        status = ZIP_ERR_TRUNCATED
        pos = pos + 10
        if (iand(flg, 4) /= 0) then     ! FEXTRA: two-byte length, then the field
            if (pos + 1 > size(src)) return
            pos = pos + 2 + byte(src(pos)) + 256 * byte(src(pos + 1))
        end if
        if (iand(flg, 8) /= 0) call skip_string()   ! FNAME
        if (iand(flg, 16) /= 0) call skip_string()  ! FCOMMENT
        if (iand(flg, 2) /= 0) pos = pos + 2        ! FHCRC
        if (pos <= size(src)) status = ZIP_OK
    contains
        subroutine skip_string()
            do while (pos <= size(src))
                if (src(pos) == 0) exit
                pos = pos + 1
            end do
            pos = pos + 1
        end subroutine skip_string
    end subroutine skip_gzip_head

    subroutine check_gzip_end(src, member, pos, status)
        !! CRC-32 and length of a member at src(pos:), which are skipped.
        integer(int8), intent(in) :: src(:)
        integer(int8), intent(in), contiguous :: member(:)
        integer(int64), intent(inout) :: pos
        integer, intent(out) :: status
        status = ZIP_ERR_TRUNCATED
        if (pos + 7 > size(src)) return
        status = ZIP_ERR_CHECKSUM
        if (any(src(pos:pos + 3) /= le32(crc32(member)))) return
        if (any(src(pos + 4:pos + 7) /= le32(size_mod32(size(member))))) return
        status = ZIP_OK
        pos = pos + 8
    end subroutine check_gzip_end

    pure integer(int32) function size_mod32(n)
        !! gzip's ISIZE: the length modulo 2**32, as a signed int32.
        integer, intent(in) :: n
        integer(int64) :: w
        w = modulo(int(n, int64), 2_int64**32)
        if (w >= 2_int64**31) w = w - 2_int64**32
        size_mod32 = int(w, int32)
    end function size_mod32

    pure function be32(v) result(b)
        integer(int32), intent(in) :: v
        integer(int8) :: b(4)
        b = [to_byte(int(ibits(v, 24, 8))), to_byte(int(ibits(v, 16, 8))), &
            to_byte(int(ibits(v, 8, 8))), to_byte(int(ibits(v, 0, 8)))]
    end function be32

    pure function le32(v) result(b)
        integer(int32), intent(in) :: v
        integer(int8) :: b(4)
        b = [to_byte(int(ibits(v, 0, 8))), to_byte(int(ibits(v, 8, 8))), &
            to_byte(int(ibits(v, 16, 8))), to_byte(int(ibits(v, 24, 8)))]
    end function le32

    pure integer function byte(b)
        integer(int8), intent(in) :: b
        byte = iand(int(b), 255)
    end function byte

    pure integer(int8) function to_byte(v)
        integer, intent(in) :: v
        to_byte = int(v - 256 * (v / 128), int8)
    end function to_byte

end module fortzip
