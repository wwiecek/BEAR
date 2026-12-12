# Jerke et al. (2025)

The [PLOS ONE article](https://doi.org/10.1371/journal.pone.0305666) documents
the extraction. The [OSF project](https://doi.org/10.17605/OSF.IO/J58CF) lists
GPL-3.0 and provides `replication materials/data/master.csv` and
`replication materials/src/Analyses_PLOS_One.do`. The downloaded master is a
single table with bibliographic records and extracted tests. The OSF data
folder has no separate coefficient or article input table. The other CSV files
contain outputs from the discontinuity analyses.

Run from the BEAR project root.

```sh
mkdir -p data_raw/Jerke
curl -fL https://osf.io/download/y6xuh/ -o data_raw/Jerke/master.csv
Rscript --vanilla process/Jerke/prepare.R
Rscript --vanilla doc/datasets/build_Jerke_dictionary.R
Rscript --vanilla workflow/build_bear.R
```

The SHA-256 of the master CSV retrieved on 11 December 2026 matches OSF:
`51372243042bc478ba9df947818adefef0ce3aefe1f0d68e7d7f36c1ad2895c7`.
The processor saves `data/Jerke.rds` and `data_summary/Jerke.md`.

## Validation

| Selection | Tests | Articles |
|:--|--:|--:|
| Extracted tests in the master CSV and in the standalone file | 13,736 | 600 |
| Standalone tests with z-values | 13,555 | 597 |
| All two-sided tests, retained in BEAR | 13,451 | 580 |
| Two-sided tests with finite source z-values | 13,270 | 577 |
| Two-sided tests with z < 10 | 12,805 | 573 |
| Two-sided tests with z < 7 | 12,340 | 571 |

The master CSV has 16,044 rows, of which 2,308 lack both a test sidedness code
and a p-value. The extraction and two-sided counts match Table 1. The
published final counts match the `z_rekursiv_regular < 7 & tail == 2`
selection in parts of the Stata analysis. Table 1 and the paper's prose
specify 10, which gives the larger count shown here. We retain the 465
two-sided tests at or above 10 with usable z-values. The largest is 36.46.

All positive p-values agree with the supplied z-values to within
\(10^{-9}\) on the z scale after accounting for test sidedness. The 181
two-sided tests with p-values recorded as zero lack a source z. We preserve
this missingness in the standalone file. In combined BEAR we keep each such
row with `p = 0`, `z = Inf` and `z_operator = ">"`, as for Jager–Leek, Head
and Chavalarias. The two-sided data reproduce the paper's rounded 56%:
7,532 of 13,451 p-values are strictly below 0.05. Four p-values equal 0.05
with supplied z-values just above the exact normal cutoff.

Article identifiers use the title and year. Their grouping agrees with the
title and first-author groups in the Stata code among the extracted tests.
DOI matching is pending in the [DOI action plan](../../doi/doi_status.md).

The master CSV gives no coefficients, standard errors, signed statistics,
econometric methods or hypothesis IDs. Sample sizes
and degrees of freedom are retained as supplied. They describe source
tests and their units can differ across articles. The released fields
do not identify estimates uniquely within an article, so repeated records
with the same available fields are retained. We use the supplied z-values
without decimal imputation. BEAR's usual inverse-count weighting by study
applies when fitting mixtures.

The existing BEAR build and the build with Jerke used the same compatible
local inputs. All 507,826 existing rows were identical, in the same order,
after excluding Jerke from the new 521,277-row build. The mixture workflow applies
its usual numerical handling of exact zero and very large z-values. It treats
all 229 tests above 25, including the 181 infinite z-values, as right-censored
at 25, regardless of their stored operator.
