module zstd_reference
    !! The zstd library of the system, opened at run time, as the independent
    !! reference of the tests.
    use iso_c_binding
    use iso_fortran_env, only: int8, int64
    implicit none
    private
    public :: zstd_open, ref_zstd_compress, ref_zstd_decompress, ref_zstd_compress_into, ref_zstd_decompress_into
    public :: ref_zstd_set, ZSTD_LEVEL, ZSTD_WINDOW_LOG, ZSTD_CONTENT_SIZE_FLAG, ZSTD_CHECKSUM_FLAG
    integer, parameter :: ZSTD_LEVEL = 100, ZSTD_WINDOW_LOG = 101, ZSTD_CONTENT_SIZE_FLAG = 200, ZSTD_CHECKSUM_FLAG = 201

    abstract interface
        type(c_ptr) function fn_create() bind(C)
            import :: c_ptr
        end function
        integer(c_size_t) function fn_set(context, parameter, value) bind(C)
            import :: c_ptr, c_int, c_size_t
            type(c_ptr), value :: context
            integer(c_int), value :: parameter, value
        end function
        integer(c_size_t) function fn_run(context, dst, room, src, n) bind(C)
            import :: c_ptr, c_size_t
            type(c_ptr), value :: context, dst, src
            integer(c_size_t), value :: room, n
        end function
        integer(c_int) function fn_is_error(code) bind(C)
            import :: c_int, c_size_t
            integer(c_size_t), value :: code
        end function
    end interface
    interface
        type(c_ptr) function dlopen(name, flags) bind(C)
            import :: c_ptr, c_char, c_int
            character(kind=c_char), intent(in) :: name(*)
            integer(c_int), value :: flags
        end function
        type(c_funptr) function dlsym(handle, name) bind(C)
            import :: c_ptr, c_funptr, c_char
            type(c_ptr), value :: handle
            character(kind=c_char), intent(in) :: name(*)
        end function
    end interface
    procedure(fn_set), pointer :: run_set => null()
    procedure(fn_run), pointer :: run_writer => null(), run_reader => null()
    procedure(fn_is_error), pointer :: is_error => null()
    type(c_ptr) :: writer = c_null_ptr, reader = c_null_ptr

contains

    logical function zstd_open()
        character(len=32) :: names(4) = [character(len=32) :: "libzstd.so.1", "libzstd.1.dylib", &
            "/opt/homebrew/lib/libzstd.dylib", "libzstd.dll"]
        procedure(fn_create), pointer :: create
        type(c_ptr) :: lib
        integer :: k
        lib = c_null_ptr
        do k = 1, size(names)
            if (.not. c_associated(lib)) lib = dlopen(trim(names(k))//c_null_char, 2_c_int)
        end do
        zstd_open = c_associated(lib)
        if (.not. zstd_open) return
        call c_f_procpointer(dlsym(lib, "ZSTD_CCtx_setParameter"//c_null_char), run_set)
        call c_f_procpointer(dlsym(lib, "ZSTD_compress2"//c_null_char), run_writer)
        call c_f_procpointer(dlsym(lib, "ZSTD_decompressDCtx"//c_null_char), run_reader)
        call c_f_procpointer(dlsym(lib, "ZSTD_isError"//c_null_char), is_error)
        call c_f_procpointer(dlsym(lib, "ZSTD_createCCtx"//c_null_char), create)
        writer = create()
        call c_f_procpointer(dlsym(lib, "ZSTD_createDCtx"//c_null_char), create)
        reader = create()
    end function zstd_open

    subroutine ref_zstd_set(parameter, value)
        integer, intent(in) :: parameter, value
        if (is_error(run_set(writer, int(parameter, c_int), int(value, c_int))) /= 0) error stop "zstd refuses a parameter"
    end subroutine ref_zstd_set

    subroutine ref_zstd_compress_into(src, dst, n)
        integer(int8), intent(in), target, contiguous :: src(:)
        integer(int8), intent(inout), target, contiguous :: dst(:)
        integer(int64), intent(out) :: n
        integer(int8), target :: none(1)
        type(c_ptr) :: from
        none = 0
        from = c_loc(none)
        if (size(src) > 0) from = c_loc(src)
        n = run_writer(writer, c_loc(dst), size(dst, kind=c_size_t), from, size(src, kind=c_size_t))
        if (is_error(n) /= 0) error stop "zstd cannot compress"
    end subroutine ref_zstd_compress_into

    function ref_zstd_compress(src, level) result(out)
        integer(int8), intent(in), contiguous :: src(:)
        integer, intent(in) :: level
        integer(int8), allocatable :: out(:), buffer(:)
        integer(int64) :: n
        call ref_zstd_set(ZSTD_LEVEL, level)
        allocate (buffer(size(src) + size(src) / 128 + 1024))
        call ref_zstd_compress_into(src, buffer, n)
        out = buffer(1:n)
    end function ref_zstd_compress

    logical function ref_zstd_decompress_into(src, dst, n) result(ok)
        integer(int8), intent(in), target, contiguous :: src(:)
        integer(int8), intent(inout), target, contiguous :: dst(:)
        integer(int64), intent(out) :: n
        integer(int8), target :: none(1)
        type(c_ptr) :: from
        none = 0
        from = c_loc(none)
        if (size(src) > 0) from = c_loc(src)
        n = run_reader(reader, c_loc(dst), size(dst, kind=c_size_t), from, size(src, kind=c_size_t))
        ok = is_error(n) == 0
        if (.not. ok) n = 0
    end function ref_zstd_decompress_into

    logical function ref_zstd_decompress(src, room, out) result(ok)
        integer(int8), intent(in), contiguous :: src(:)
        integer, intent(in) :: room
        integer(int8), allocatable, intent(out) :: out(:)
        integer(int8), allocatable :: buffer(:)
        integer(int64) :: n
        allocate (buffer(room + 1))
        ok = ref_zstd_decompress_into(src, buffer, n)
        out = buffer(1:n)
    end function ref_zstd_decompress

end module zstd_reference
