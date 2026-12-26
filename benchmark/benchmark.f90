program benchmark
    !! Speed and size against the zlib of the system, for a field of real
    !! numbers as netCDF writes it (all first bytes, all second bytes ...) and
    !! for a file, by default this source again and again. Best of five.
    use iso_fortran_env, only: int8, int64, real64
    use fortzip
    use zlib_reference, only: zlib_open, ref_compress_into, ref_uncompress_into
    implicit none
    integer, parameter :: LEVELS(4) = [1, 4, 6, 9]
    integer(int8), allocatable :: field(:), file(:)
    character(len=1000) :: name
    if (.not. zlib_open()) error stop "no zlib"
    name = "benchmark/benchmark.f90"
    if (command_argument_count() > 0) call get_command_argument(1, name)
    call make_field(field)
    call read_file(trim(name), file)
    write (*, '(a)') "                     compression MB/s    decompression MB/s   size in %"
    write (*, '(a)') "data        level   fortzip     zlib   fortzip     zlib   fortzip   zlib"
    call measure("real64", field)
    call measure("file", file)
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
