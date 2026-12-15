# fortzip delivery plan

Deflate, zlib and gzip are done (see [README.md](README.md)). The next goal is
the ZIP container that docx, xlsx and pptx files use.

## Z1: ZIP archives

- [ ] Read: end of central directory, central directory, local headers, data
      descriptors, ZIP64, stored and deflated entries, CRC-32 checked.
- [ ] Write: new entries stored or deflated, and unchanged entries copied with
      their compressed bytes, so a rewritten archive keeps every untouched
      entry byte for byte.
- [ ] Entry names as UTF-8 (general purpose bit 11) and as code page 437.

Acceptance: archives that Info-ZIP `zip` writes in the test, where it is
installed, read back to the same bytes, including ZIP64 (`zip -fz`) and data
descriptors (`zip` from standard input). Archives fortzip writes pass
`unzip -t`. An
archive rewritten with one replaced entry differs from the original only in
that entry and the directory records.
