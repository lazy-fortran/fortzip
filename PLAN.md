# fortzip delivery plan

Deflate, zlib and gzip are done (see [README.md](README.md)). The next goal is
the ZIP container that docx, xlsx and pptx files use.

## Z1: ZIP archives

- [x] Read: end of central directory, central directory, local headers, data
      descriptors, ZIP64, stored and deflated entries, CRC-32 checked.
- [x] Write: new entries stored or deflated, and unchanged entries copied with
      their compressed bytes, so a rewritten archive keeps every untouched
      entry byte for byte.
- [x] Entry names as UTF-8 (general purpose bit 11) and as code page 437.

Acceptance: archives that Info-ZIP `zip` writes in the test, where it is
installed, read back to the same bytes, including ZIP64 (`zip -fz`) and data
descriptors (`zip` from standard input). Archives fortzip writes pass
`unzip -t`. An
archive rewritten with one replaced entry differs from the original only in
that entry and the directory records.

Open: the writer emits no ZIP64 records yet, so archives it writes stay below
65535 entries and 4 GiB. Code page 437 names are read as bytes, not converted.

## Role in the stack

By the [architecture](https://github.com/lazy-fortran/.github/blob/main/ARCHITECTURE.md) fortzip supplies compression for [fortstor](https://github.com/lazy-fortran/fortstor).

- [x] Zstandard beside DEFLATE, written from its published format, [RFC 8878](https://www.rfc-editor.org/rfc/rfc8878). The tests compare both directions with the zstd library.
- [ ] Zstandard within a factor of 1.5 of the zstd library. Today reading takes twice as long, and so does writing at levels 7 and 9.
- [ ] Shared dictionaries for many small texts, if they measurably beat compressing neighbours together.
- [ ] Incompressible data are recognised after a small sample and stay as they are.
