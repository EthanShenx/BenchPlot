## Submission status

Not submitted. This is preparation for the first CRAN release of BenchPlot.
The maintainer-supplied receiving address is configured. Before submission,
resolve the artwork questions in `design/release/0.5.0.md`: Lua's modification
restriction and the unlisted Bash/Ruby licence versions. These questions are
not waived by passing automated checks.

## R CMD check results

Local macOS 26.0.1 arm64, R 4.4.0, `R CMD check --as-cran --no-manual`:
0 errors | 0 warnings | 2 notes.

* New submission.
* Unable to verify current time: the local network time check was unavailable.

All package code, documentation, examples, tests and vignette checks passed.
The complete local test suite passed 637 assertions across 49 cases, including
reviewed SVG baselines. URL checks reported no issues.

## Other test environments

Release CI passed on Linux, Intel macOS and Windows with R release, Linux with
oldrel-1 and devel, and core runtime checks with the declared minimum R 4.1.
API signatures/defaults and asset provenance/notice checks passed. Recheck the
final source after any licensing changes and refresh these results before CRAN.

## Reverse dependencies and package name

No case-insensitive name conflicts or reverse dependencies were found in the
current/archived CRAN and five current Bioconductor indexes on 2026-12-10.
Repeat the name/dependency check immediately before the first submission.
