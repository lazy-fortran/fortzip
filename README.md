# fortzip

DEFLATE (RFC 1951), zlib (RFC 1950), gzip (RFC 1952) and Zstandard (RFC 8878) compression and
decompression with their checksums, in Fortran only. It builds with
gfortran and LFortran, so the same code runs natively and in WebAssembly.

```fortran
use fortzip
integer(int8), allocatable :: packed(:), back(:)
integer :: status
call zlib_compress(data, packed, level=6)    ! level 0 stores, 1..9 as in zlib
call zlib_decompress(packed, back, status)   ! status == ZIP_OK, or the defect found
```

`gzip_compress`/`gzip_decompress` (all members, CRC-32 and length checked),
`gzip_decompress_into` (the same into an array of the caller, which bounds the
size of foreign input),
`deflate_raw`/`inflate_raw` and `crc32`/`adler32` (with an optional running
value) complete the interface.

Zstandard, levels 1 to 9:

```fortran
call zstd_compress(data, packed, level=3)
call zstd_decompress(packed, back, status)
```

`zstd_compress_into` and `zstd_decompress_into` work in the [memory of the caller](#memory-of-the-caller).
Frames that need a dictionary are refused. `zstd_decompress_into` with `least=n` ends soon behind `n` bytes, without
the checksum of the frame.

ZIP archives, as docx, xlsx and pptx files use them:

```fortran
type(zip_archive_t) :: arc
type(zip_writer_t) :: w
call zip_open(bytes, arc, status)                     ! central directory, ZIP64
call zip_read(arc, arc%find("word/document.xml"), xml, status)   ! CRC-32 checked
do k = 1, arc%n                                        ! rewrite with one entry replaced
    if (k == changed) then
        call zip_add(w, arc%entries(k)%name, new_xml)
    else
        call zip_copy(w, arc, k, status)               ! bytes unchanged
    end if
end do
call zip_finish(w, out, arc%comment)
```

Entries copied with `zip_copy` keep their local header, data and data
descriptor byte for byte, so an archive rewritten with every entry copied is
identical to the original.

The compressor matches with hash chains over the 32 KiB window and writes each
block as stored, fixed or dynamic Huffman, whichever is shortest.

## Memory of the caller

These work between arrays of the caller, one call per chunk of a file for
example. Only the first call with a `work` allocates, and each thread needs its own.

```fortran
type(deflate_work_t) :: work
integer(int64) :: n
allocate (packed(zlib_bound(size(data, kind=int64))))
call zlib_compress_into(data, packed, n, status, work, level=4)   ! packed(1:n)
call zlib_decompress_into(packed(1:n), back, n, status)           ! back(1:n), Adler-32 checked
```

`status` is `ZIP_ERR_SPACE` if the result does not fit. `deflate_into`,
`inflate_into` and `deflate_bound` do the same without the zlib frame.

## Speed

One core of a Ryzen 9 5950X, gfortran 16 `-O3`, against zlib-ng 2 behind the
zlib interface. The first data are 1,000,000 real64 numbers of a smooth field
with their bytes in netCDF's shuffled order, the second are Fortran sources.

| Data, level | Compression, MB/s (zlib-ng) | Decompression, MB/s (zlib-ng) | Size, % (zlib-ng) |
|---|---|---|---|
| real64, 1 | 524 (184) | 662 (618) | 73.4 (77.8) |
| real64, 4 | 194 (88) | 1572 (1669) | 71.7 (71.9) |
| real64, 6 | 191 (91) | 1691 (1706) | 71.6 (71.6) |
| text, 1 | 271 (494) | 1078 (1100) | 26.1 (32.1) |
| text, 4 | 167 (165) | 1298 (1375) | 21.4 (21.2) |
| text, 6 | 114 (106) | 1309 (1426) | 20.7 (20.4) |

Zstandard against version 1.6 of the zstd library, on 6 MB of documentation, whole and in parts of 8 KB:

| Data, level | Compression, MB/s (zstd) | Decompression, MB/s (zstd) | Size, % (zstd) |
|---|---|---|---|
| whole, 1 | 221 (454) | 1099 (1458) | 31.6 (34.1) |
| whole, 3 | 176 (244) | 1074 (1427) | 29.9 (29.9) |
| whole, 5 | 68 (136) | 995 (1176) | 28.1 (28.7) |
| whole, 7 | 20 (80) | 1084 (1510) | 26.9 (27.4) |
| whole, 9 | 4 (61) | 1122 (1527) | 26.4 (26.8) |
| 8 KB, 3 | 162 (220) | 639 (875) | 39.3 (39.2) |

`benchmark/run FILE` measures it. CRC-32
reaches about a fifth of zlib-ng's speed, which uses a special instruction of the processor.

## Tests

```sh
fo test        # or: fpm test
```

The tests generate their inputs and use the system zlib (`libz.so.1`, opened
at run time) as the reference: zlib's streams of every level decode, zlib
decodes ours, every input round-trips at every level and as gzip, and altered
streams are accepted or refused as by zlib. Zstandard is compared in the same way with `libzstd.so.1`.
`test_zstd N` changes each frame N times instead of 150, for a longer run. The library itself needs no C library.
