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

By the [architecture](https://github.com/lazy-fortran/.github/blob/main/ARCHITECTURE.md) fortzip supplies compression for the store of [dat](https://github.com/lazy-fortran/dat).

- [ ] A fast method for data in use, chosen by measured speed and size on real builds and simulation results, beside DEFLATE. Candidates are LZ4 and Zstandard, both from their published formats.
- [ ] Incompressible data are recognised after a small sample and stay as they are.
