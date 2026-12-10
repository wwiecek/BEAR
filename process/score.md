# SCORE all claims

From the BEAR project root, run `source("process/score_all_claims.R")`.
The script reads `data_raw/SCORE/replication/analyst data.RData` from the
[SCORE source package](https://osf.io/g5sny/) and saves
`data/SCORE_all_claims.rds`. There are 3,066 rows, one selected claim-text
statistic per `claim4_id`. The source paper DOI is retained as `doi_study`.
The matched replication workflow is described in [the archive](../replications/SCORE.md).

## All-Claims Dataset

`process/score_all_claims.R` starts from the 3,066-row
`claims_non_significant_bushels` table. It splits `coded_stat_evidence` on
semicolons, parses each statistical fragment, and selects one fragment per
`claim4_id`.

Each fragment is parsed with this statistic priority:

1. Reported `z`.
2. Reported `t` converted to a normal-equivalent z-value when degrees of
   freedom are available; otherwise the reported `t` is used directly.
3. Coefficient or effect divided by `SE`.
4. `F(1, df)` transformed to `sqrt(F)`, using the best available sign hint.
5. 95% confidence interval plus a point estimate.
6. Two-sided p-value transformed as `qnorm(1 - p / 2)`.

The parser keeps provenance fields in the in-memory working table, including
`z_source`, `effect_source`, `se_source`, `sign_source`, and `parse_status`.
Reported effects are heterogeneous and are not harmonized to a common
effect-size scale.

For claim-level selection, each parsed fragment receives a
`fragment_significant` flag. P-values are used first: exact `p` values are
significant when `p <= 0.05`; `p < x` is significant only when `x <= 0.05`;
`p > x` is non-significant only when `x >= 0.05`; other p-value inequalities
are ambiguous. If no p-value is available, exact `z` is significant when
`abs(z) >= 1.96`; lower and upper bounds are used only when the bound itself
settles the decision.

The SCORE claim coding is represented as:

```r
selected_significant = nonsig != "T"
```

Within each claim, fragments are ranked as follows:

1. Prefer fragments whose significance decision agrees with
   `selected_significant`.
2. Prefer stronger statistic provenance: `reported_z`, `reported_t`,
   `coef_over_se`, `sqrt_f_df1_eq_1`, `ci_95`, `two_sided_p`, then
   `unparsed`.
3. Prefer exact statistics over bounded inequalities.
4. Prefer fragments with an extracted effect size `b`.
5. Prefer fragments with an extracted standard error `se`.
6. Use the earliest fragment as the final tie-breaker.

The selected row receives one of three `claim_selection_status` values:

- `aligned_with_score_code`: the selected fragment has a significance decision
  and agrees with the SCORE claim-level coding.
- `parsed_mismatch`: the selected fragment has a significance decision but no
  parsed fragment in the claim agrees with the SCORE coding.
- `unparsed`: no fragment in the claim has a non-ambiguous significance
  decision.

Expected validation checks include 3,066 raw claim rows, more fragment rows
than raw claim rows, 3,066 claim-level output rows, unique `claim4_id` values,
no missing `discipline`, `z_operator` limited to `=`, `<`, `>`, or missing, and
a selected-statistic significance rate within 2 percentage points of the SCORE
`nonsig != "T"` rate.

The reported effects include coefficients, correlations, standardised effects,
beta coefficients and partial eta-squared values. The `b` and `se` columns
preserve the reported information on its source scale.
