## Open Science Collaboration 2015 (psychology)

**Reference:**
[Open Science Collaboration (2015)](https://doi.org/10.1126/science.aac4716).

**Research question:**
replications of a quasi-random sample of 100 experiments in psychology.

**Data collection:**
The authors make a comprehensive dataset of results available with their paper.
The combined archive has replication rows, with the original results attached.
Of the 97 retained rows, 90 have an original p-value below 0.05.

**Data availability:**
The data file `rpp_data.csv` is available in the paper's repository, <https://osf.io/ytpuq/overview>, under a CC0 1.0 Universal licence.

**Data processing:**
We derived z-values from the replication p-values assuming two-sided p-values
(we use the p-value column for the replication, not the p-value for the original study). We
applied the sign of the replication correlation, so z-values are signed where
that correlation is available. We treated p-values recorded as exactly 0 as
truncated and recorded this as a lower bound on z (z-operator `>`); otherwise
we treated p-values as exact (z-operator `=`). We retained the replication
sample size as `ss`.

`doi_replication` identifies the Open Science Collaboration paper reporting
these replication results; it is shared across studies.

In `BEAR_replications.rds`, the measure is recorded as "correlation", based on the fact that
is the column from original dataset that we use.

**Study characteristics:**

- BEAR treats the replication studies as RCTs.
- The retained effect measure is the replication correlation.
