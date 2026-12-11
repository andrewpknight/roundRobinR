## Test environments

* local macOS 27.2.1 (arm64), R 4.5.3
* Windows (win-builder), R 4.6.2 (release)
* Windows (win-builder), R Under development (unstable) (2026-12-10 r91053)
* Linux (aarch64), R 4.3.3

## R CMD check results

0 errors | 0 warnings | 0 notes

Both win-builder checks and the local macOS check
(`R CMD check --as-cran`) returned Status: OK. On the Linux machine the only
WARNINGs/NOTEs were environmental (no en_US.UTF-8 locale, no LaTeX
inconsolata.sty, no network for URL checks, no tidy/V8, unverifiable clock).

## Downstream dependencies

There are currently no reverse dependencies for this package.

## This submission

This is a patch release (2.0.0 -> 2.0.1). `cpsrm_run()` gains a `sparse`
argument (default TRUE) that uses sparse matrix algebra (a sparse Cholesky
factorization via the Matrix package) in the block-method REML fit. It gives
the same estimates as the dense code, up to numerical precision, and is much
faster for large designs. `methods` was added to Imports. See NEWS.md.

The release also updates `cpsrm()`: it now accepts prebuilt dummy columns
(`actor_dummies`, `partner_dummies`, `group_sizes`), uses reserved names for
its internal dummy columns, and drops rows with missing outcome, location or
fixed-effect values after partner sets are defined from all rows. These are
documented in NEWS.md and covered by the package tests.
