# Schuemie et al. (2014) inclusion review

The local candidate contains 12,467 estimates from 4,969 PubMed articles.
We can derive 11,427 provisional z-statistics. Of these, 9,810 have the same
ratio and confidence limits as an entry in the full Barnett–Wren file that
passes its error and interval-level checks. Only 239 usable estimates come
from articles absent from all four medical scrapes checked here.

## Source and processing checks

The source is the literature analysis in Section 3.4 and Appendix G of
Schuemie et al. (2014). The authors report 4,970 articles. The one-article
difference from the workbook remains unresolved. The local Appendix G copy
came from David Roodman's replication files at commit
`c66b86881b3d6b10195972b83fa1cf57788ca21c`. Its SHA-256 is
`94fc73b8870cda5c020c4eef1a4eefe4681f4ef9f4ed42849cd0121e49b9d2bd`.
[Paper DOI](https://doi.org/10.1002/sim.5925) · [Workbook copy](https://github.com/droodman/Model-filtration/blob/c66b86881b3d6b10195972b83fa1cf57788ca21c/data/Schuemie%20et%20al.%202013/appendix%20g%20revision.xlsx)

| Input used for z | Estimates | Disagree with the authors' significance flag |
| --- | ---: | ---: |
| Qualifying 95% confidence interval | 10,288 | 165 |
| Positive p-value treated as a point value | 1,139 | 63 |
| No provisional z | 1,040 | — |
| Total | 12,467 | 228 |

- The workbook flags 10,353 estimates (83.0%) as conventionally significant.
  The paper reports 82%. The workbook's calibrated significance proportions
  are 38.2%, 33.3% and 14.2%, close to the paper's 38%, 33% and 14%.
- The source SE agrees with the distance from the log estimate to its lower
  confidence limit divided by the normal critical value in all 11,336 rows
  where both quantities are finite. The source field contains 287 zeros,
  25 negative values and 10 infinities. The candidate uses the full interval
  width for sufficiently symmetric intervals.
- Of 327 zero p-values, 171 have a qualifying interval. Worksheet row 281
  (PMID 12055590) has a ratio of 1.44 and interval [1.26, 1.63], giving
  z = 5.55. Row 282 in the same article reports a p-value stored as zero
  and has no interval. Its z is missing.
- Some disagreements are near the significance threshold. In worksheet
  row 25 (PMID 12111686), the interval [1.0, 2.1] touches the null after
  rounding, while the interval-width calculation gives z = 2.14. The
  workbook marks it as non-significant.
- The p-value fallback has 358 entries stored as 0.001 and 65 stored as 0.05.
  The workbook omits their comparison operators. Seven p-derived statistics
  have an extracted ratio of exactly 1 and are unsigned. An interval-only
  sensitivity analysis would use 10,288 estimates.
- There are 35 repeated sets of PMID, ratio, p-value and interval limits
  (70 rows). Rows 272 and 274 are one example. They may refer to different
  outcomes or analyses in the same abstract. We retain both. Two unnamed
  columns have three URLs and 72 numeric entries. Their contents are in
  the local review table.

## Overlap with BEAR

| Medical scrape | Shared PMIDs in the full standalone file | Shared PMIDs in combined BEAR |
| --- | ---: | ---: |
| Barnett–Wren | 4,402 | 527 |
| Chavalarias | 2,282 | 88 |
| Head | 178 | 47 |
| Jager–Leek | 55 | 55 |
| Any of these sources | 4,856 | 688 |

For Barnett–Wren, matching the PMID, ratio and both interval limits yields
10,515 likely repeat estimates across 4,312 papers. These matches exclude
Barnett–Wren entries flagged as mistakes or carrying a known confidence
level other than 95%. A further 81 Schuemie estimates only match entries
with one of those qualifications. Some Schuemie estimates match multiple
Barnett–Wren entries, including repeated reporting within a paper.

There are 1,617 usable Schuemie estimates without a strong Barnett–Wren
match. Their status remains uncertain. Matching on PMID and numeric p-value gives
leads for 2,625 Schuemie estimates, including 1,069 without a strong
Barnett–Wren match. For example,
Head records a bound of p < 0.001 for a paper where Schuemie supplies
the number 0.001 twice (PMID 21500025). Assigning that bound to a
particular Schuemie result would require checking the source text.

The candidate's distinctive feature is the targeted observational search
and the authors' calibration fields. Its incremental article coverage is
small when compared with the full source datasets. A standalone comparison
would preserve that sampling frame. Pooling it with the medical scrapes would
require resolving shared results and checking the p-value bounds. The
workbook's redistribution terms remain unclear.

## Reproduce the review

From the project root:

```sh
Rscript --vanilla process/Schuemie.R
Rscript --vanilla doc/datasets/build_Schuemie_dictionary.R
Rscript --vanilla process/validate_Schuemie.R
```

The processor writes the local `data/Schuemie.rds` and its summary.
The validator writes CSVs under `data_raw/Schuemie2014/audit/` with source
rows for review, shared ratio intervals, shared numeric p-values and
coverage counts. Worksheet row numbers appear in the audit CSVs. The
standalone file uses `studyid` for the PubMed identifier. The counts above
are based on the full standalone files
and the saved combined BEAR file in this checkout.
