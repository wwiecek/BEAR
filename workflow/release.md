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

## Proposed GitHub Actions check

The [draft YAML](data-checks.yml) runs the six offline tests on pull requests
that change the `data` submodule pointer, the tested helpers or the tests
themselves. The path `data` matches the pointer recorded by BEAR. A commit to
`BEAR_data` alone does not change that pointer. Keep manual dispatch for
release candidates. The job needs neither local source data nor publication
credentials. To enable it after review, place it under `.github/workflows/`.
[GitHub Actions path filters](https://docs.github.com/en/actions/reference/workflows-and-actions/workflow-syntax#onpushpull_requestpull_request_targetpathspaths-ignore)
