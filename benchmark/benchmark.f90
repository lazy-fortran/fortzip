program benchmark
    !! Speed and size against the zlib and the zstd of the system, for a field of real
    !! numbers as netCDF writes it (all first bytes, all second bytes ...) and
    !! for a file, by default this source again and again. Best of five.
    use iso_fortran_env, only: int8, int64, real64
    use fortzip
    use zlib_reference, only: zlib_open, ref_compress_into, ref_uncompress_into
    use zstd_reference
    implicit none
    integer, parameter :: LEVELS(4) = [1, 4, 6, 9], ZSTD_LEVELS(5) = [1, 3, 5, 7, 9]
    integer(int8), allocatable :: field(:), file(:)
    character(len=1000) :: name
    if (.not. zlib_open()) error stop "no zlib"
    if (.not. zstd_open()) error stop "no zstd"
    name = "benchmark/benchmark.f90"
    if (command_argument_count() > 0) call get_command_argument(1, name)
    call make_field(field)
    call read_file(trim(name), file)
    write (*, '(a)') "                     compression MB/s    decompression MB/s   size in %"
    write (*, '(a)') "data        level   fortzip     zlib   fortzip     zlib   fortzip   zlib"
    call measure("real64", field)
    call measure("file", file)
    write (*, '(/a)') "                     compression MB/s    decompression MB/s   size in %"
    write (*, '(a)') "data        level   fortzip     zstd   fortzip     zstd   fortzip   zstd"
    call measure_zstd("real64", field, size(field))
    call measure_zstd("file", file, size(file))
    call measure_zstd("file, 8 KB", file, 8192)
contains
    subroutine measure(what, data)
        character(*), intent(in) :: what
        integer(int8), intent(in) :: data(:)
        type(deflate_work_t) :: work
        integer(int8), allocatable :: ours(:), theirs(:), back(:)
        real(real64) :: best(4), t
        integer(int64) :: n, n_theirs, m
        integer :: k, r, status
        allocate (ours(zlib_bound(size(data, kind=int64))), theirs(2 * size(data) + 1000), back(size(data)))
        ours = 0        ! the memory is there before the first time is taken
        theirs = 0
        do k = 1, size(LEVELS)
            best = huge(t)
            do r = 1, 5
                t = seconds()
                call zlib_compress_into(data, ours, n, status, work, LEVELS(k))
                best(1) = min(best(1), seconds() - t)
                t = seconds()
                call ref_compress_into(data, LEVELS(k), theirs, n_theirs)
                best(2) = min(best(2), seconds() - t)
                t = seconds()
                call zlib_decompress_into(theirs(:n_theirs), back, m, status)
                best(3) = min(best(3), seconds() - t)
                if (status /= ZIP_OK .or. any(back /= data)) error stop "wrong bytes"
                t = seconds()
                if (.not. ref_uncompress_into(theirs(:n_theirs), back, m)) error stop "zlib refuses"
                best(4) = min(best(4), seconds() - t)
            end do
            write (*, '(a, t13, i5, 4f10.0, f10.2, f7.2)') what, LEVELS(k), 1e-6_real64 * size(data) / best, &
                100 * real(n) / size(data), 100 * real(n_theirs) / size(data)
        end do
    end subroutine measure

    subroutine measure_zstd(what, data, part)
        !! Each `part` bytes by themselves, as a store keeps small pages.
        character(*), intent(in) :: what
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: part
        type(zstd_write_work_t), allocatable :: writing
        type(zstd_read_work_t), allocatable :: reading
        integer(int8), allocatable :: ours(:, :), theirs(:, :), back(:)
        integer(int64), allocatable :: n(:), n_theirs(:)
        real(real64) :: best(4), t
        integer(int64) :: m
        integer :: k, r, i, parts, status
        parts = size(data) / part
        allocate (writing, reading, back(part + 64), n(parts), n_theirs(parts))
        allocate (ours(zstd_bound(int(part, int64)), parts), theirs(zstd_bound(int(part, int64)) + 1000, parts))
        ours = 0
        theirs = 0
        call ref_zstd_set(ZSTD_CHECKSUM_FLAG, 1)
        do k = 1, size(ZSTD_LEVELS)
            call ref_zstd_set(ZSTD_LEVEL, ZSTD_LEVELS(k))
            best = huge(t)
            do r = 1, 3
                t = seconds()
                do i = 1, parts
                    call zstd_compress_into(data((i - 1) * part + 1:i * part), ours(:, i), n(i), status, writing, ZSTD_LEVELS(k))
                end do
                best(1) = min(best(1), seconds() - t)
                t = seconds()
                do i = 1, parts
                    call ref_zstd_compress_into(data((i - 1) * part + 1:i * part), theirs(:, i), n_theirs(i))
                end do
                best(2) = min(best(2), seconds() - t)
                t = seconds()
                do i = 1, parts
                    call zstd_decompress_into(theirs(:n_theirs(i), i), back, m, status, reading)
                    if (status /= ZIP_OK .or. m /= part) error stop "zstd is not read"
                end do
                best(3) = min(best(3), seconds() - t)
                if (any(back(:part) /= data((parts - 1) * part + 1:parts * part))) error stop "wrong bytes"
                t = seconds()
                do i = 1, parts
                    if (.not. ref_zstd_decompress_into(ours(:n(i), i), back, m)) error stop "zstd refuses"
                end do
                best(4) = min(best(4), seconds() - t)
                if (any(back(:part) /= data((parts - 1) * part + 1:parts * part))) error stop "wrong bytes for zstd"
            end do
            write (*, '(a, t13, i5, 4f10.0, f10.2, f7.2)') what, ZSTD_LEVELS(k), 1e-6_real64 * part * parts / best, &
                100 * real(sum(n), real64) / part / parts, 100 * real(sum(n_theirs), real64) / part / parts
        end do
    end subroutine measure_zstd

    real(real64) function seconds()
        integer(int64) :: count, rate
        call system_clock(count, rate)
        seconds = real(count, real64) / rate
    end function seconds

    subroutine make_field(data)
        integer(int8), allocatable, intent(out) :: data(:)
        integer(int8) :: bytes(8)
        integer, parameter :: N = 1000000
        integer :: i, j
        allocate (data(8 * N))
        do i = 1, N
            bytes = transfer(sin(1e-3_real64 * i) * exp(cos(2.3e-4_real64 * i)), bytes)
            do j = 1, 8
                data((j - 1) * N + i) = bytes(j)
            end do
        end do
    end subroutine make_field

    subroutine read_file(name, data)
        character(*), intent(in) :: name
        integer(int8), allocatable, intent(out) :: data(:)
        integer(int8), allocatable :: one(:)
        integer :: unit, k, n
        open (newunit=unit, file=name, access="stream", form="unformatted", status="old", action="read")
        inquire (unit, size=n)
        allocate (one(n), data(max(n, 1000000 / n * n)))
        read (unit) one
        close (unit)
        do k = 0, size(data) / n - 1
            data(k * n + 1:(k + 1) * n) = one
        end do
    end subroutine read_file
end program benchmark
