# MetaLab 2026.1

From the BEAR project root:

```sh
Rscript --vanilla process/MetaLab/download.R
Rscript --vanilla process/MetaLab/prepare.R
Rscript --vanilla doc/datasets/build_MetaLab_dictionary.R
Rscript --vanilla workflow/build_bear.R
Rscript --vanilla process/MetaLab/validate.R
```

The acquisition script pins MetaLab 2026.1 (Redivis v1.1). It retrieves
the public R export and field specifications from the MetaLab GitHub
repository and verifies their checksums. The export is the one served by
`metalabr::get_current_metalab_data()` for this release. It includes the
effect-size table and registry without requiring a Redivis account. The
release is dated 11 August 2026 and was accessed on 11 December 2026.
MetaLab states that its datasets are CC BY 4.0 unless otherwise indicated.
See the [release archive](https://stanford.redivis.com/datasets/81tq-8dp5ge6b9),
[release pipeline](https://github.com/langcog/metalab/blob/52626ac65c93436afe6a774615a24735e4c860d1/etl/write_site_data.R)
and [licence](https://metalab.stanford.edu/about.html#license).

## Identifiers and citations

Use `(metaid, unique_row)` for source rows. MetaLab's short names are meta-analysis
identifiers. The source reports 747 distinct `(metaid, study_ID)` pairs.
BEAR reuses primary report identifiers across meta-analyses where the cited
reports agree, qualifies numeric codes by meta-analysis, and applies the
reviewed splits and aliases in `study_id_overrides.csv`. For example,
`Thiessen2010` names different articles in `statSeg` and `switchTask`.
Similar identifiers or short citations can refer to different publications
(e.g. Fennell 2012). Some full citations also disagree with both the
identifier and short citation. In the unresolved Robertson/Trainor and
Mundy cases we retain the grouping supported by the identifier and short
citation. The resulting 702 report identifiers are an approximation.

`study_dois.csv` records DOIs found in the source citations and matched
against Crossref titles. Seven matches with abbreviated, misspelled or
slightly different source titles were checked individually against the
author or publication details. Some repeated citations list conflicting
DOIs, including DOIs of unrelated articles. The mapping retains a DOI only
where the publication match could be established. A blank can also mean
that no DOI appeared in the citation or that a candidate could not be
verified. The full source citations remain in the standalone file.

`meta_doi_overrides.csv` records corrections from registry DOI to the
published article for five datasets and removes an OSF project DOI for
an unpublished analysis. The original registry DOIs and citations are
available in the pinned export. The replacement article DOIs were checked in [Cognition](https://doi.org/10.1016/j.cognition.2017.09.016),
[Infancy](https://pubmed.ncbi.nlm.nih.gov/33620781/),
[Infancy](https://pubmed.ncbi.nlm.nih.gov/36738193/) and
[Cognition](https://pubmed.ncbi.nlm.nih.gov/34045072/).

## Validation of this release

| Check | Result |
| --- | ---: |
| Source, standalone and combined estimates | 2,967 each |
| Finite Wald z-values | 2,967 |
| Meta-analyses | 32 |
| Primary report IDs in BEAR | 702 |
| Independent-group / one-sample / paired estimates | 172 / 1,212 / 1,583 |
| Estimates using an imputed paired correlation | 494 |
| Estimates with no integral sample size | 10 |
| Estimates with missing years | 65 |
| Estimates with a verified primary paper DOI | 858 |
| Estimates with a meta-analysis publication DOI | 2,349 |

The counts, row keys, Hedges' g and sampling variances agree with the 32
CSV downloads in the pinned MetaLab repository. The validation script checks
the retained source columns against the export and reproduces the paired
sampling variance for rows with a value in `imputed_corr`. The source field
`corr_imputed` also contains values that were unused or already coded.
The 92 one-sample rows with two coded group sizes have identical group sizes.
Each uses `n_1`. The six fractional one-sample rows and four independent-group
rows with fractional input counts retain the coded values and have missing
`ss`. BEAR's mixture workflow weights within each meta-analysis and primary
report, as for other meta-analytic datasets.

Using the same local BEAR inputs for both builds, the combined table grew
from 504,588 to 507,555 estimates. The pre-existing rows matched exactly by
column. The published submodule pin at review time lacks DOI columns already
required by the BEAR build, including those for Brodeur and Arel-Bundock. The test
used the current working data for both builds. Before merging a release
that advertises MetaLab, publish the reviewed standalone file via
[the BEAR release workflow](../../workflow/release.md) and pin a compatible
`BEAR_data` commit.
