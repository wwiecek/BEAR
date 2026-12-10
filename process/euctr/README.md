# EUCTR pipeline

From the BEAR project root, run the following with the `ctrdata` SQLite
snapshot at `data_raw/eutrials/data/euctr_trials.sqlite`. Set `EUCTR_SNAPSHOT`
to use a different file.

```sh
Rscript --vanilla process/euctr/euctr_process_data.R
Rscript --vanilla doc/datasets/build_EUCTR_dictionary.R
```

Run both steps after changing the snapshot or processing. The processor
checks selected source analyses, the derived fields and the BEAR inclusion
cutoff before saving `data/euctr.rds` and its summary. Set `EUCTR_OUTPUT` to
save a checked candidate at a different path. The processor writes extraction
audits to `data_raw/eutrials/derived/primary_analyses/` in either case.
The dictionary script reads the canonical `data/euctr.rds`. Run it once
the candidate has been accepted and saved there.
If a new snapshot changes an audited trial, review the source record before
updating the expected values in `validate_euctr.R`.

The Python extractor uses the standard library and SQLite 3.45 or later
to read JSONB. It keeps each primary-endpoint analysis and its linked groups
together. The R processor derives z-values via
[`derive_trial_z()`](../../R/z_derivation_helpers.R). The
[legacy download script](legacy/euctr_download_data.r) records how the
snapshot was acquired. See the [dataset notes](../../doc/datasets/EUCTR.Rmd)
for inclusion rules and variable definitions.
