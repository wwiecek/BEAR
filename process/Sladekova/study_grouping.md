# Study grouping in Sladekova

BEAR gives each `(metaid, studyid)` group a total weight of one in the
mixture fit. Several estimates from the same primary study in the same
meta-analysis should share that weight. The current processor builds IDs
from a descriptive label and year where available. Otherwise it assigns
a row-specific ID, which gives that estimate a full unit of weight.

Each source CSV has its own `metaid`. A study linked across two files
still receives a unit of weight in each file. Such links are useful for
identifying overlap. They would affect the fit only if BEAR later changed
the level at which it weights studies.

The standalone file has 11,634 rows, including 1,843 with row-specific
IDs. BEAR includes 2,758 Fisher-scale estimates. All 578 fallbacks in that
subset come from four source reviews. The processor applies the three A11
citation aliases below. The other reviews require further source checks.

| Review | Fisher rows | Fallback rows | First action |
|---|---:|---:|---|
| A11, Payne and Marcus | 27 | 1 | Three citation aliases resolved. |
| A54, Chida and Hamer | 633 | 470 | Check the extraction and source tables before assigning clusters. |
| B180, Benner et al. | 490 | 67 | Use the outcome-specific supplementary tables to recover citations. |
| A35, Levy et al. | 40 | 40 | Match the three source files to the comparison tables. |

## A11. Citation aliases applied

In `A11_3.csv`, the following pairs have the same source cluster, year and
sample size. Each pair uses a full and abbreviated form of the same citation.
Row numbers below start at one and exclude the CSV header.

| Source rows | Cluster | Citation | Sample size | Existing ID to use for both rows |
|---|---:|---|---:|---|
| 10 and 11 | 10 | Goldwasser, Auerbach and Harkins (1987) | 18 | `goldwasser auerbach harkins_1987` |
| 19 and 20 | 17 | Rokke, Tomhave and Jocic (2000) | 25 | `rokke tomhave jocic_2000` |
| 21 and 22 | 18 | Sallis, Lichstein, Clarkson, Stalgaitis and Campbell (1983) | 16 | `sallis lichstein clarkson stalgaitis campbell_1983` |

The processor checks the source rows, expected IDs, cluster, year and sample
size before applying the aliases. The correction changes three IDs and
reduces the number of groups from 26 to 23. Koffman already shares an ID.
The unlabelled source row 4 is alone in its cluster. [Payne and Marcus](https://aquila.usm.edu/fac_pubs/1559/)

## A54. Establish what the cluster fields encode

The authors' `A54.Rmd` reads `workspace_ms/a54_chida2008_primary.csv` and
exports files labelled `needs_clusters`. Seek that extraction or use the
source tables to link effects to study samples. Many final exports have
two columns named `cluster`, which R reads as `cluster` and `cluster.1`.
In `A54_22.csv`, the first column assigns Gannon (45 participants) and
Jorgensen (112) to cluster 36, while the second distinguishes them. In
`A54_25.csv`, both columns group Smith (1987, 60 participants) with
Anderson (1986, 41). A numeric match alone therefore cannot support a
study assignment. [Preparation script](https://osf.io/download/5fc50646ab651803e0b11a87/) · [Chida and Hamer](https://pubmed.ncbi.nlm.nih.gov/18954159/)

The pilot grouped rows within a file only when both cluster columns and
sample size agreed, available author and year values did not conflict, and
all affected rows were singletons under the current IDs. This grouped 148
rows, including 128 fallbacks, into 74 candidate groups. Total group
weight for A54 fell from 625 to 551, and the weighted share with
`abs(z) >= qnorm(.975)` rose from 17.1% to 17.8%. Of the 74 candidates,
54 had no author label. Start source checking with the candidates that have
citations and the two known collisions. Accept links in production only
where the source evidence supports a shared study or sample.

## B180 and A35. Recover labels from source tables if useful

- **B180.** Both `cluster` and `X1` count rows within each outcome file.
  Use Tables S2–S4 to match individual estimates by outcome, sample size
  and effect. Check how the review handled multiple samples or effects
  from the same publication before grouping them. [Benner et al. supplement](https://supp.apa.org/psycarticles/supplemental/amp0000204/amp0000204_supp.html)
- **A35.** The `study` field counts rows from one in each file. Match by
  outcome, both arm sizes and effect size in the corresponding source
  tables. Record repeated samples across outcomes if the tables support
  that link. [Levy et al.](https://pmc.ncbi.nlm.nih.gov/articles/PMC2587517/)

## Implementation and checks

1. Use a small, reviewable crosswalk for verified corrections. Key it by
   source filename and original row position, and check the expected
   source label or effect and variance before applying it. Share a stable
   ID where the documented evidence supports a group. Retain the supplied
   `study_label` and keep row-specific IDs for unresolved cases.
2. Apply the crosswalk in [the existing processor](Sladekova.R)
   after constructing the default IDs. Keep the source investigation and
   any sensitivity scripts outside the production workflow.
3. Build a candidate alongside the saved data. Verify identical row order,
   effect sizes, standard errors, z-values, sample sizes, scale labels and
   inclusion. Reconcile every changed ID and compare numbers of study
   groups, fallback rows and weights by meta-analysis. The standalone and
   BEAR counts should remain 11,634 and 2,758. After integration, run
   [the inclusion check](check_bear.R).
4. Record adopted rules in the dataset and construction notes. Carry any
   accepted changes into the planned v3 mixture refit and refresh its
   downstream summaries.
