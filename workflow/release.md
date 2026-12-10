# BEAR release workflow

Run from the BEAR project root on a release branch with the reviewed inputs
in `data/`. Complete any dataset reprocessing and its checks before starting.

| Change | Version and publication |
| --- | --- |
| Updated underlying data | Tag the reviewed BEAR commit with a minor version, for example `v3.1`. Publish changed standalone files through `BEAR_data`. |
| Major release | Date the version heading in `NEWS.md` and update versioned links in `README.Rmd` and `site/reproduce.qmd` before rebuilding. Publish a GitHub Release with the rebuilt `BEAR.rds`. |

1. Run the offline checks and rebuild from the candidate inputs.

   ```sh
   bash tests/run.sh && Rscript --vanilla main.R
   ```

   Compare the rebuilt `BEAR.rds` column names with the previously
   approved schema. Check diffs to `R/validate_bear_schema.R` and the
   [combined dictionary](../doc/bear_data_dictionary.md). Release a build
   with additional columns only if the user explicitly requested them.

   Compare the combined row counts by dataset with the previous build,
   review the refreshed website outputs, and record the checksum of
   `BEAR.rds` for the reviewed build.
2. If the standalone inputs changed, publish the reviewed files to
   `BEAR_data` before merging the BEAR update. In `data/`, stage only those
   files and commit them. Push that commit to `BEAR_data/main` and pin it in BEAR.

   ```sh
   git -C data diff --cached --name-only
   git -C data commit -m "Update processed datasets for BEAR <version>"
   git -C data push origin HEAD:refs/heads/main
   git -C data fetch origin main &&
     git -C data merge-base --is-ancestor HEAD FETCH_HEAD && git add -- data
   git diff --cached --submodule=short -- data
   ```

   If the data commit is already published, check out its exact SHA in the
   clean submodule and run the verification and staging commands above.
   Check that the published commit contains the same files used for the
   build. Commit the pointer with the reviewed BEAR changes and merge.
3. Tag the merged BEAR commit and push the tag. For a major release, attach
   the validated `BEAR.rds` and use the dated `NEWS.md` section as the release
   notes. Check the public download against the recorded checksum and verify
   the website links after deployment.

## GitHub Actions checks

The [BEAR regression checks](../.github/workflows/data-checks.yml) run on
pull requests that change the `data` submodule pointer, the tested helpers,
the tests or the check configuration. For a release candidate, select
**BEAR regression checks** in the Actions tab and choose **Run workflow**.
This runs the six offline tests. Publication follows the steps in this checklist.
