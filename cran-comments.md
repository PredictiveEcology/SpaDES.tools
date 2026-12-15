## Why this submission

This is a minor release.
`spread()` and `spread2()` now run on the faster C++ `spreadCpp()` by default, and `spreadCpp()` gains several features; see NEWS.md.
It also fixes several bugs in `spread()`, `spread2()` and `distanceFromEachPoint()`.

## Test environments

Checked with `R CMD check --as-cran`. All passed.

* Ubuntu 24.04.4, R 4.6.1 (local, `NOT_CRAN` unset, with the PDF manual)
* Ubuntu 26.04.1, R 4.6.2, R 4.5.3, R 4.3.3, R-devel (2026-12-13 r91077)
* Windows Server 2025, R 4.6.2, R 4.5.3, R 4.4.3, R-devel (2026-12-13 r91079)
* macOS, R 4.6.2
* win-builder, R 4.5.3 (oldrelease), R 4.6.2 (release), R-devel (2026-12-12 r91071)

Ubuntu and Windows with R 4.6.2 were also checked with only the required packages installed, not the suggested ones.

## R CMD check results

0 errors | 0 warnings | 0 notes

The local check gave one NOTE, "Skipping checking math rendering: package 'V8' unavailable", which is about that machine.
The win-builder copies listed a co-author as maintainer, so that the results went to him, and gave one NOTE, "New maintainer".
The submitted package keeps the maintainer unchanged.

## Memory and undefined-behaviour checks

This release changes the compiled code, so it was also checked in the r-hub containers with R-devel:

* gcc ASAN + UBSAN: clean
* valgrind: no invalid reads or writes, no uninitialised values,
  `definitely lost: 0 bytes`; the "possibly lost" records are all in other
  libraries (udunits2, expat, GDAL)
* rchk: no findings in this package's code

## Reverse dependencies

We checked 2 reverse dependencies (NetLogoR, SpaDES.core), comparing R CMD check results across the CRAN (2.2.0) and dev versions of this package.

 * We saw 0 new problems
 * We failed to check 0 packages
