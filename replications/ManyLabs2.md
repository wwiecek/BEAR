## Many Labs 2 (psychology)

::: {.dataset-download-summary}

**Standalone dataset**  
`ManyLabs2.rds`  
1,592 replication estimates for 28 psychology effects tested across 128 sites or samples, with original estimates where available.

**Included in the replication archive**  
All 1,592 replication estimates, with the original estimates where available.

:::

**Reference:**
[Klein et al. (2018)](https://doi.org/10.1177/2515245918810225).

**Snapshot date:**
January 2026

**Research question:**
replications of 28 classic and contemporary effects in psychology, with the
same effects tested across many samples and research sites.

**Data availability:**
The authors make their replication package available through OSF
(<https://osf.io/fanre/>). We use the Many Labs 2 analyses included in the
paper's key table and the replication results aggregated by site from the public
data package.

**Data processing:**
We use the 28 preregistered analyses included in the paper. Each row is a
site-level replication estimate for one analysis, so the dataset has many more
rows than analyses. We use the Many Labs 2 analysis identifier as `metaid`.
Thus, a single finding such as `Kay.1` contributes one archive row for each
sample/site estimate, rather than one row for each alternative statistical
scale reported for the same sample.
The additional grouping variable distinguishes analyses designated as primary
or secondary by the original authors.

The effect-size measure is the correlation scale. We used the reported
`r` estimate as `b`, its reported variance to compute `se` where available, and
then computed `z = b / se`. For two analyses where the variance of `r` was not
available but a signed equivalent test statistic was available, we used that
statistic as `z` and derived the implied standard error. Original-study effects
were matched by analysis where available and stored separately from the
replication estimates.

**Study characteristics:**

- **Study ID:** we combine `study.source` and `source.Filename` to identify a replication site/sample.
- `doi_replication` identifies the Many Labs 2 paper reporting these
  replication results; it is shared across sites and analyses.
- **Meta-analysis ID:** we use `analysis.name`.
- `subset` records the authors’ primary or secondary analysis classification.

- The source contains multi-site replications of psychology experiments; BEAR does not classify randomisation for individual rows.
- The effect measure is the correlation scale.
