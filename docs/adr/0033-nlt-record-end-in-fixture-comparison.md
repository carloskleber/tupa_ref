# ADR 0033 — The end of an NLT record is left out of the fixture comparison

- **Status**: Accepted
- **Date**: 2026-12-29
- **Related**: [ADR 0015](0015-time-domain-signal-schema.md) (amendment: NLT),
  [ADR 0022](0022-rust-implementation.md) (conformance at 1e-6),
  [ADR 0032](0032-excitation-rise-time.md) (the artefact and its remedies),
  theory.md §8.6, engineering log M3, M4, L-05, L-10

## Context

The golden fixtures are compared at 1e-6, relative to
max(|expected|, 1e-3 · peak of the series). With `transform: "nlt"` the
response is multiplied by e^{ct}, which reaches N² at the last sample with the
default damping (4.2e6 for N = 2048). Round-off in the damped record grows by
the same factor, so the end of the record is not physical and depends on the
compiler.

In `channel_loaded` (2048 samples, T = 204.8 µs) the base voltage is about
17 MV over most of the record and 1.5e10 V at the last sample. The fixture was
written with gfortran 13.3. Largest scaled difference per section of the
record:

| Build | 0–75 % | 75–90 % | 90–95 % | 95–100 % | Rows over 1e-6 |
| --- | --- | --- | --- | --- | --- |
| Fortran, gfortran 16.2 `-O2 -fopenmp` | 2.4e-8 | 2.5e-7 | 5.3e-7 | 1.3e-6 | 9 of 20480 |
| Rust | 5.8e-8 | 3.4e-7 | 5.9e-7 | 1.7e-6 | 35 of 20480 |

All the rows over the tolerance lie after 95 % of the record. The test
therefore failed on amplified round-off, not on the solver.

## Decision

For fixtures of cases with `transform: "nlt"`, the values at
t > 0.9 · t_last are not compared (t_last is the last time in the fixture).
In that part of the record:

- the header, the number of rows and the time, quantity and id of each row
  must still be equal;
- every value must still be finite.

The first 90 % keeps the 1e-6 tolerance and the same scale. The peak in that
scale is still taken over the whole record. Cases with `transform: "fft"` are
compared over the whole record.

The rule applies to `portela1997_transient_nlt`, `channel_unloaded`,
`channel_loaded`, `channel_tower` and `channel_tower_gap` (transient fixture).
It is one rule for the transform, not an exception for one case.

The cut is 90 % for two reasons: the base voltage of `channel_loaded` leaves
its plateau there (20 MV just before 90 %, 24 MV just after), and the largest
difference before it is 3.4e-7, a margin of about 3. ADR 0032 uses the same
division of the record.

## Alternatives rejected

- **Regenerate the fixture with the newer compiler.** It moves the failure to
  the other compiler and leaves Rust failing.
- **A larger tolerance.** It weakens the check on the physical part to
  accommodate the part that has no meaning.
- **A cut at 95 %.** The rows of Rust over the tolerance start at 95.2 %,
  so there is no margin.
- **A smaller `nltDamping` in the case.** It changes the results, and the
  fixture should pin the default damping.

## Consequences

- `channel_loaded` passes in Fortran (gfortran 16.2) and in Rust. No solver
  code, result file or fixture changes.
- A regression that shows only in the last 10 % of an NLT record is no longer
  detected, unless it gives NaN or Inf.
- The rule is in `transientCsvMatches`
  (`fortran/test/test_common_cases.f90`) and `diff_transient_csv`
  (`rust/tests/conformance.rs`). A test on a ten-sample record pins it in
  both. The Julia port compares no NLT fixture; it adopts the rule when it
  does.
- **Open: the peak includes the artefact.** This makes the scale larger than
  intended for samples near zero. With the peak taken from the first 90 %
  only, Fortran still passes every NLT fixture, but Rust misses 1e-6 on
  `channel_tower` (10 rows, 2.6e-6) and `channel_tower_gap` (2 rows, 2.7e-6).
  Those rows have to be understood before the scale is changed (log L-10).
