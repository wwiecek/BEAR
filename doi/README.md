# DOI lookup workspace

Use DOI and PMID enrichment only when publication identifiers are relevant
and the source provides enough information to match them. Keep source DOIs
that identify the right publication. Looking up missing identifiers is
optional. Leave uncertain matches blank.

Each dataset directory contains committed lookup or adjudication scripts and
Markdown review notes. Local results are divided into `derived/` (API caches,
candidates, reviews and validation artefacts) and `final/` (accepted identifier
mappings). Both are ignored: the committed `data/*.rds` files are the canonical
record of attached DOI values.

Run DOI scripts explicitly. Canonical processors and `main.R` do not make
network requests. For a new lookup, place its script in
`doi/<dataset>/`, write disposable lookup material to `derived/`, and write a
mapping used by the processor to `final/`.

## Find and review matches

1. Process the source first and make a table with one row per paper. Load
   `tidyverse` and `httr2`, then source [the lookup helper](../R/doi_lookup.R).
   `lookup_identifiers(papers, cache_path, provider)` uses Crossref to find
   article DOIs or Europe PMC to match DOIs and PMIDs.
2. Supply one unique `query` per paper. For Crossref, also pass the available
   title, journal, year, author and DOI pattern in the corresponding
   `source_*` fields. Document when only a title or full reference is available.
   Use `normalise_journal()` for journal comparisons and set `CROSSREF_MAILTO`
   for the polite pool. Use a new cache path when refreshing results or
   when metadata, ranking or journal normalisation changes.
3. Check matches against the title, journal, year, authors and article
   type. For flagged candidates, prepare a short review with the source and
   candidate references, proposed identifiers and reasons for the flags.
   Obtain human review before accepting ambiguous matches. Keep rejected and
   unresolved candidates in the local review material.

## Attach reviewed identifiers

Use `doi_collection` for a publication containing several meta-analyses,
`doi_meta` for a review or meta-analysis, and `doi_study` for a primary paper.
Carry `doi_meta` and `doi_study` into `BEAR.rds` where established.
Keep existing study IDs, PMIDs, registration IDs and data-package DOIs in
their own fields. State in the dataset documentation which identifiers BEAR
added.

Join the accepted mapping in the dataset processor using stable keys.
`join_identifiers()` checks that the mapping keys are unique and rejects
conflicts with existing identifiers. The processor can leave optional fields
missing when the mapping is absent. Document any mapping the dataset requires
to reproduce accepted corrections.

Regenerate the standalone `.rds` before rebuilding `BEAR.rds`. Check the row
count, order and existing column values before and after the join. For a
material update, save the previous dataset and mapping under
`doi/validation/` and record any intended corrections. Run
`Rscript --vanilla tests/test_doi_lookup.R` for the shared offline checks.
See the [Bartoš and Metapsy review](validation/bartos_metapsy_doi_review.md)
for examples.
