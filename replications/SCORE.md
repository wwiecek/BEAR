# SCORE matched replications

The [SCORE source package](https://osf.io/g5sny/) supplies
`data_raw/SCORE/replication/analyst data.RData`. The processed file in
`replications/data/SCORE_replications.rds` contains 274 originals and 274
matched replications. In the combined archive, the original results are
joined by claim ID, and 267 replication rows have usable z-values.

## Matched Replication Dataset

`replications/process_score_replications.R` reads `orig_outcomes`, `repli_outcomes`, and
`paper_metadata`. It keeps only non-COVID version-of-record replication reports
and their matched original claims.

For both original and replication rows, `z` is derived with this hierarchy:

1. If a coefficient and standard error are available, use `coef / se`.
2. Else if a reported `z` statistic is available, use it directly; if a
   reported `t` statistic and degrees of freedom are available, convert it to a
   normal-equivalent z-value.
3. Else if an `F` statistic is available with numerator df equal to 1, use
   `sign_hint * sqrt(F)`.
4. Else if a p-value and sign hint are available, derive `z` from a two-sided
   p-value.

The sign hint is taken from the best available direction information:
coefficient sign, effect-size sign, converted-`r` sign, or reported-statistic
sign. SCORE retains untruncated BEAR-level z-values, including infinite values
when a source p-value is recorded as zero; mixture fitting may truncate extreme
z-values later.

The canonical replication output uses the replication package's converted
correlation scale where available:

- `b` is `orig_conv_r` or `repli_conv_r`.
- `se` is implied from converted-`r` confidence bounds when possible, otherwise
  from `abs(b / z)`.
- `measure = "r"`.

Expected validation checks include 825 raw original rows, 427 raw replication
rows, 274 non-COVID version-of-record replication rows, 274 matched original
rows, 548 canonical long rows, SCORE success rate equal to `151 / 274`,
replication p-value significance rate matching the raw package, no missing
`discipline`, and weights summing to the number of distinct papers represented.

In the standalone file, `doi_study` identifies the source paper on both rows.
`doi_replication` identifies the SCORE publication reporting the replications.
