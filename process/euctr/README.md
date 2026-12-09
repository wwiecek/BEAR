# EUCTR pipeline

From the BEAR project root, run the following with the `ctrdata` SQLite
snapshot at `data_raw/eutrials/data/euctr_trials.sqlite`. Set `EUCTR_SNAPSHOT`
to use a different file.

```sh
Rscript --vanilla process/euctr/euctr_process_data.R
Rscript --vanilla tests/test_euctr.R
Rscript --vanilla doc/datasets/build_EUCTR_dictionary.R
```

The processor writes `data/euctr.rds` and its summary. Set `EUCTR_OUTPUT` for
the processor and tests to check a candidate before replacing the public
file. The processor writes extraction audits to
`data_raw/eutrials/derived/primary_analyses/` in either case.

The Python extractor uses the standard library and SQLite 3.45 or later
to read JSONB. It keeps each primary-endpoint analysis and its linked groups
together. The R processor derives z-values via
[`derive_trial_z()`](../../R/z_derivation_helpers.R). The
[legacy download script](legacy/euctr_download_data.r) records how the
snapshot was acquired. See the [dataset notes](../../doc/datasets/EUCTR.Rmd)
for inclusion rules and variable definitions.
