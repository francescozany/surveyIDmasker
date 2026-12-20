## Update

This update fixes the test errors shown on the CRAN check page since haven
2.6.1 was released (2026-12-19). surveyIDmasker called haven's internal SPSS
writer, whose arguments changed in that release. It now uses haven's
exported `write_sav()` only, so it no longer depends on haven's internals.
Checked with haven 2.6.1 and 2.5.5.

## Test environments

* local macOS (aarch64), R 4.5.1, with haven 2.6.1
* GitHub Actions: Windows (release), macOS (release), Ubuntu (devel,
  release, oldrel-1)

## R CMD check results

0 errors | 0 warnings | 0 notes

## Notes for the reviewers

* Files are written only where the user points: next to the file being
  masked (the masked copy, a report and the key), or to `output =`. The
  original file is never changed. Examples and tests work in `tempdir()`.
* The guided mode (`mask_survey()` with no arguments) asks questions only in
  interactive sessions; all its choices can be given as arguments.
* With `timestamp = TRUE`, a request is sent to a timestamping service
  (Sectigo, or DigiCert if it does not answer), with time-outs. If no service
  answers, the masking is still saved and the user is told. Tests that need
  the internet are skipped on CRAN.
