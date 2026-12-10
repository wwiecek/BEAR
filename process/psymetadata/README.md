# psymetadata processing

Run from the BEAR project root with `psymetadata` 1.0.1 installed.

```sh
Rscript --vanilla process/psymetadata.R
```

The processor checks that effects, variances and z-values agree with the
package data and that selected subsets retain their documented scales before
saving `data/psymetadata.rds`. Review the expected counts against the source
if updating the package or changing the inclusion rules.

After rebuilding `BEAR.rds`, check the psymetadata and Nuijten subsets.

```sh
Rscript --vanilla process/psymetadata/check_bear.R
```
