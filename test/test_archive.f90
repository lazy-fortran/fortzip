program test_archive
    !! ZIP archives against Info-ZIP, where `zip` and `unzip` are installed:
    !! its archives read back (plain, ZIP64 with -fz, streamed with data
    !! descriptors), ours pass `unzip -t`, an archive whose entries are all
    !! copied is byte-identical to the original, a replaced entry leaves the
    !! other entries' bytes alone, and a damaged entry fails its CRC check.
    use iso_fortran_env, only: int8, int64
    use fortzip
    implicit none
    integer :: failures, checked
    character(len=:), allocatable :: dir
    logical :: have_zip

    failures = 0
    checked = 0
    dir = scratch_dir()
    have_zip = run("command -v zip > /dev/null && command -v unzip > /dev/null")
    call check_own_archive()
    if (have_zip) then
        call make_inputs()
        call check_info_zip("plain.zip", "zip -q -X plain.zip a.txt b.bin c.txt")
        call check_info_zip("zip64.zip", "zip -q -X -fz zip64.zip a.txt b.bin c.txt")
        call check_info_zip("stream.zip", "zip -q -X - a.txt b.bin c.txt | cat > stream.zip")
        call check_identity("plain.zip")
        call check_identity("stream.zip")
        call check_replace("plain.zip")
    else
        write (*, '(a)') "zip/unzip missing: Info-ZIP checks skipped"
    end if
    call check_damage()
    write (*, '(a, i0, a, i0, a)') "archive: ", checked, " checks, ", failures, " failures"
    if (failures > 0) error stop 1

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        checked = checked + 1
        if (ok) return
        failures = failures + 1
        write (*, '(a)') "FAIL: " // what
    end subroutine check

    function text(n) result(d)
        !! Compressible words.
        integer, intent(in) :: n
        integer(int8), allocatable :: d(:)
        character(*), parameter :: W = "paragraph run style table cell section page "
        integer :: k
        allocate (d(n))
        do k = 1, n
            d(k) = int(iachar(W(mod(k * 7, len(W)) + 1:mod(k * 7, len(W)) + 1)), int8)
        end do
    end function text

    function noise(n) result(d)
        integer, intent(in) :: n
        integer(int8), allocatable :: d(:)
        integer :: k, state
        allocate (d(n))
        state = 12345
        do k = 1, n
            state = modulo(state * 1103515245 + 12345, 2147483647)
            d(k) = int(modulo(state / 65536, 256) - 128, int8)
        end do
    end function noise

    subroutine check_own_archive()
        type(zip_writer_t) :: w
        type(zip_archive_t) :: arc
        integer(int8), allocatable :: bytes(:), got(:)
        integer :: st
        call zip_add(w, "word/document.xml", text(20000))
        call zip_add(w, "media/image1.bin", noise(5000), level=0)
        call zip_add(w, "empty.txt", text(0))
        call zip_add(w, "Grüße.txt", text(100))
        call zip_finish(w, bytes)
        call zip_open(bytes, arc, st)
        call check(st == ZIP_OK .and. arc%n == 4, "own archive opens with four entries")
        call zip_read(arc, arc%find("word/document.xml"), got, st)
        call check(st == ZIP_OK .and. all(got == text(20000)), "deflated entry reads back")
        call zip_read(arc, arc%find("media/image1.bin"), got, st)
        call check(st == ZIP_OK .and. all(got == noise(5000)), "stored entry reads back")
        call zip_read(arc, arc%find("empty.txt"), got, st)
        call check(st == ZIP_OK .and. size(got) == 0, "empty entry reads back")
        call check(arc%find("Grüße.txt") > 0, "UTF-8 name")
        call check(arc%find("missing") == 0, "absent name")
        if (have_zip) then
            call write_bytes(dir // "/own.zip", bytes)
            call check(run("cd " // dir // " && unzip -tq own.zip > /dev/null"), "unzip -t accepts ours")
        end if
    end subroutine check_own_archive

    subroutine make_inputs()
        call write_bytes(dir // "/a.txt", text(30000))
        call write_bytes(dir // "/b.bin", noise(4000))
        call write_bytes(dir // "/c.txt", text(10))
    end subroutine make_inputs

    subroutine check_info_zip(name, command)
        character(*), intent(in) :: name, command
        type(zip_archive_t) :: arc
        integer(int8), allocatable :: got(:)
        integer :: st, sa, sb, sc
        call check(run("cd " // dir // " && " // command), "Info-ZIP writes " // name)
        call zip_open(read_bytes(dir // "/" // name), arc, st)
        call check(st == ZIP_OK .and. arc%n == 3, name // " opens with three entries")
        if (st /= ZIP_OK) return
        call zip_read(arc, arc%find("a.txt"), got, sa)
        if (sa == ZIP_OK) sa = merge(0, -1, all(got == text(30000)))
        call zip_read(arc, arc%find("b.bin"), got, sb)
        if (sb == ZIP_OK) sb = merge(0, -1, all(got == noise(4000)))
        call zip_read(arc, arc%find("c.txt"), got, sc)
        if (sc == ZIP_OK) sc = merge(0, -1, all(got == text(10)))
        call check(sa == 0 .and. sb == 0 .and. sc == 0, name // " entries read back")
    end subroutine check_info_zip

    subroutine check_identity(name)
        character(*), intent(in) :: name
        type(zip_archive_t) :: arc
        type(zip_writer_t) :: w
        integer(int8), allocatable :: orig(:), bytes(:)
        integer :: st, k
        orig = read_bytes(dir // "/" // name)
        call zip_open(orig, arc, st)
        do k = 1, arc%n
            call zip_copy(w, arc, k, st)
        end do
        call zip_finish(w, bytes, arc%comment)
        st = 1
        if (size(bytes) == size(orig)) st = merge(0, 1, all(bytes == orig))
        call check(st == 0, name // " with every entry copied is byte-identical")
    end subroutine check_identity

    subroutine check_replace(name)
        character(*), intent(in) :: name
        type(zip_archive_t) :: arc, back
        type(zip_writer_t) :: w
        integer(int8), allocatable :: bytes(:), got(:)
        integer :: st, k, same
        call zip_open(read_bytes(dir // "/" // name), arc, st)
        do k = 1, arc%n
            if (arc%entries(k)%name == "b.bin") then
                call zip_add(w, "b.bin", text(500))
            else
                call zip_copy(w, arc, k, st)
            end if
        end do
        call zip_finish(w, bytes)
        call zip_open(bytes, back, st)
        call zip_read(back, back%find("b.bin"), got, st)
        call check(st == ZIP_OK .and. all(got == text(500)), "replaced entry reads back")
        same = 0
        do k = 1, back%n
            if (back%entries(k)%name == "b.bin") cycle
            associate (a => arc%entries(k), b => back%entries(k))
                if (all(arc%bytes(a%offset + 1:a%offset + 30 + len(a%name) + a%csize) == &
                    back%bytes(b%offset + 1:b%offset + 30 + len(b%name) + b%csize))) same = same + 1
            end associate
        end do
        call check(same == 2, "untouched entries keep their bytes")
        call write_bytes(dir // "/replaced.zip", bytes)
        call check(run("cd " // dir // " && unzip -tq replaced.zip > /dev/null"), &
            "unzip -t accepts the rewritten archive")
    end subroutine check_replace

    subroutine check_damage()
        type(zip_writer_t) :: w
        type(zip_archive_t) :: arc
        integer(int8), allocatable :: bytes(:), got(:)
        integer :: st
        call zip_add(w, "x.bin", noise(300), level=0)
        call zip_finish(w, bytes)
        bytes(30 + 5 + 10) = not(bytes(30 + 5 + 10))
        call zip_open(bytes, arc, st)
        call zip_read(arc, 1, got, st)
        call check(st == ZIP_ERR_CHECKSUM, "a damaged entry fails its CRC")
        call zip_open(bytes(1:size(bytes) - 5), arc, st)
        call check(st /= ZIP_OK, "a cut archive is refused")
    end subroutine check_damage

    logical function run(command)
        character(*), intent(in) :: command
        integer :: stat, cstat
        call execute_command_line(command, exitstat=stat, cmdstat=cstat)
        run = stat == 0 .and. cstat == 0
    end function run

    function read_bytes(path) result(d)
        character(*), intent(in) :: path
        integer(int8), allocatable :: d(:)
        integer :: u, n
        open (newunit=u, file=path, access='stream', form='unformatted', status='old')
        inquire (unit=u, size=n)
        allocate (d(n))
        read (u) d
        close (u)
    end function read_bytes

    subroutine write_bytes(path, d)
        character(*), intent(in) :: path
        integer(int8), intent(in) :: d(:)
        integer :: u
        open (newunit=u, file=path, access='stream', form='unformatted', status='replace')
        write (u) d
        close (u)
    end subroutine write_bytes

    function scratch_dir() result(d)
        character(len=:), allocatable :: d
        character(len=256) :: base
        integer :: n
        call get_environment_variable("TMPDIR", base, n)
        if (n == 0) base = "/tmp"
        d = trim(base) // "/fortzip-archive-test"
        if (.not. run("rm -rf " // d // " && mkdir -p " // d)) error stop "no scratch folder"
    end function scratch_dir

end program test_archive
