# BEAR v3 — December 2026


## Website and documentation

BEAR now has a website and much more comprehensive documentation of both individual
datasets and `BEAR.rds`. Documentation files are longer and I gradually am adding
data dictionaries.


## Additions to BEAR columns

- Standardised `measure` and `method` columns; added `effect_scale` (for example, raw and log).
- Added `topic` for dataset-specific subject classifications and removed the incomplete common `field` column.
- Added DOI identifiers to many datasets, differentiating between DOIs of papers
  and DOIs of meta-analyses. The replication archive also records
  `doi_replication`.

Note that some DOI assignments and `topic` classifications may be guesses; 
please refer to dataset documentation.



## New datasets

- Jerke et al.: 13,451 hypothesis tests from economics papers (QJE) since 1959
- MetaLab: 2,967 estimates (grouped into meta-analyses) on language acquisition and cognitive development.
- Schuemie et al. 11,427 results from observational healthcare studies.
- Lortie-Forgues and Inglis: small dataset of large scale RCTs in education.

Meanwhile, I moved replication projects to `replications/`. These can still be used
but are no longer part of the default BEAR table, because there are better resources
online that people should use to work with replications.



## Updates to existing datasets

There are dozens of small updates. I list the major changes here.

- **ClinicalTrials.gov**
    - updated to 20 Nov 2026; 
    - data is now much larger by combining author-reported results with effects derived from outcome data
    - many fixes to derivation and additional processing of various columns; note in particular non-inferiority and equivalence testing
- **EU CTR**
    - previously a lot of data was accidentally omitted, this is now fixed
    - a lot of new processing was done (and also harmonised against the process we use for Ct.gov)
- **Cochrane**
    - removed binary rows with zero or 100% event rates in both arms from BEAR.rds; these rows remain in the standalone dataset
    - withdrawn reviews are no longer used; other small changes to choice of data
- **Sladekova et al**
    - attempted to make some fixes around measured correlations.
    - BEAR.rds now includes only the 17% of rows that were clearly Fisher-transformed correlations; the individual file has all estimates with extra detail about scale.
- **WWC**: 
    - excluded subgroup results from the main dataset; 
    - fixed study IDs, now findings from the same source citation share an identifier.


# BEAR v2 — 5 June 2026

Second BEAR release, with 26 datasets.
