# Adding New Datasets To BEAR

This is a maintainer workflow for adding durable BEAR datasets. It is based
on the SCORE addition, but the same checks apply to smaller source packages
and large scraped datasets.

## Workflow for agents

1. Check the working tree and create a dataset branch in a separate worktree.
   Preserve other ongoing work.
2. Read the source paper PDF and its supplement, where available, and check
   the data documentation. Pin the source version and keep downloaded files
   under the dataset's ignored `data_raw/` directory.
3. Build the processor and update the documentation using this guide.
   Reconcile source, standalone and combined row counts. Check the z-value
   derivation and report availability and exclusions. Compare the rest of the
   combined build against a baseline made with the same inputs.
4. Run the relevant checks and prepare the PR for review. Open it on GitHub
   when authorised. Summarise the validation results and any steps needed before
   merge. Keep standalone data local until publication is authorised.

## 1. Inventory The Source

Before writing processing code, record the basic shape of the source:

- source location and whether it is public, private, or manually obtained
- licence, terms of use, and any redistribution constraints
- citation key and full reference needed for `doc/references.bib`
- source universe, search dates, snapshot date, and access date
- study/record selection rule, including paper-level and result-level filters
- source extraction method, such as manual extraction, text mining, registry
  fields, package data, author-provided files, or a mix
- any source validation evidence, such as manual spot checks, parser accuracy,
  row-count checks, or source-package tests
- row unit in the source data, such as claim, estimate, study, outcome, or
  replication pair
- expected BEAR output, including whether one source produces multiple durable
  datasets
- available metadata, especially paper IDs, years, disciplines, study IDs,
  meta-analysis IDs, sample sizes, and original significance coding
- statistical inputs available for z-values, such as effect sizes, standard
  errors, confidence intervals, p-values, t, z, F, or source-specific
  converted scales

If the source mixes row units, decide which row unit each BEAR output will
represent before coding. The SCORE all-claims output has one row per claim.

## 2. Choose The Durable Outputs

Use one canonical `process/` script per durable dataset or output. A source
package can therefore have more than one processing script when it produces
materially different BEAR datasets. Keep scripts runnable from the project
root and use simple project-root relative paths.

Use `data_raw/` locally for downloaded source files, untracked READMEs
explaining how to obtain or refresh those files, partial processing artifacts,
validation/audit artifacts, and occasional pre-processing when raw files are
too large or awkward to read directly. Do not track `data_raw/` contents in the
repository; keep essential acquisition details in tracked `process/` scripts or
maintainer documentation. The main pipeline from raw source material to a
canonical `.rds` dataset in `data/` should be self-contained under `process/`.

Write canonical analysis outputs to `data/`. When audits are useful, write
them to a dataset-specific documentation or audit folder with clear names.
Audit files should make validation and later review easier; they are not a
replacement for a clean canonical `.rds` output.

Source `R/write_summary.R` near the top of each processing script. Save each
public dataset with `save_rds_summary(df, "data/Example.rds")` in place of
`saveRDS()`. This also writes `data_summary/Example.md`, with row and column
counts, missingness and variable distributions. Track the summary and review
its diff whenever the dataset changes. Check unexpected count, type or
distribution changes before rebuilding `BEAR.rds`.

Use `write_summary(df, "data_summary/Example.md")` to write a summary alone.
Run `Rscript --vanilla workflow/write_data_summaries.R` to refresh summaries
from all saved datasets without rerunning processing or changing the RDS
files. See [Dataset summaries](../data_summary/README.md) for interpretation
and examples. Raw acquisition files and intermediate checkpoints retain
ordinary `saveRDS()` calls.

## 3. Keep Helper Scope Narrow

Put reusable shared helpers in `R/` only when they are genuinely reused or
when they isolate tricky parsing, numerical, or validation details. Avoid
generalising source-specific logic too early. SCORE's statistical-fragment
parser is deliberately SCORE-specific because it encodes source-text quirks
and SCORE significance coding.

Prefer existing package functions to custom helpers when the package function
is clearer. For low-level numerical code, base R is fine if it is direct.

## 4. Process Linearly

Use script-first organisation:

- one to three opening lines describing the script's purpose
- `library()` calls
- `source()` calls for local helpers
- path and configuration variables used throughout the script
- a linear workflow that reads raw inputs, cleans them, validates them, and
  saves concrete artifacts

For longer scripts, use lightweight section headers such as `# Helpers -----`
or `# Validate -----`. Use comments for non-obvious domain assumptions,
compatibility repairs, parsing rules, and validation invariants. Do not
narrate obvious code line by line.

## 5. Enrich Article Identifiers and Lock The Schema

Article DOI and PMID enrichment is optional metadata work. It must not replace
an existing `studyid`, trial-registration DOI, review DOI, or data-package DOI.
Preserve source-supplied identifiers, name BEAR-obtained identifiers in the
dataset prose, and use a distinct column where identifier types would otherwise
be confused.

Name DOI columns by publication level: `doi_collection` for a publication
containing several meta-analyses, `doi_meta` for a meta-analysis or systematic
review, and `doi_study` for an individual paper. Include only levels established
for that dataset. Retain `doi_meta` and `doi_study` where
available in `BEAR.rds`; do not substitute a collection or review DOI for a
study-paper DOI.
Keep PMID, NCT ID and other identifiers in their own fields.

The reusable functions are in `R/doi_lookup.R`. Load `tidyverse` and `httr2`,
then source that file. `lookup_identifiers(papers, cache_path, provider)` takes
one row per `query` and optional title, journal, year, author and DOI-pattern
metadata. It supports Crossref title/citation-to-DOI searches and Europe PMC
DOI-to-PMID or PMID-to-DOI searches. Deduplicate to one article per query
before looking anything up.

For Crossref article searches with a source journal, pass every separately
available field as `source_title`, `source_journal`, `source_year`,
`source_author` and, where it is known, `source_doi_pattern`. The source journal
activates journal-aware retrieval and ranking; the query is a search string, not
a substitute for these fields. A full-reference or title-only search is a
fallback when those fields cannot be recovered; describe it as such in the
audit.

For every feasible DOI or PMID enrichment, follow this sequence:

1. Process the source data first, producing the article metadata needed for a
   lookup.
2. Run the lookup separately. Keep its durable script under `doi/<dataset>/`,
   its checkpoint and candidate/review table under `doi/<dataset>/derived/`,
   and any accepted mapping under `doi/<dataset>/final/`. The latter two
   directories are ignored. Normal processing and `main.R` must not make
   network requests. Canonical processors may read these files if present, but
   must create a missing level-specific DOI or `pmid` column rather than
   require one.
3. Produce a one-off Markdown review report from the flagged candidates and
   hand it over with the relevant source data and processed `.rds` file. It
   should state the review task and flag meanings, then list source metadata,
   candidate metadata, proposed identifier and reasons for review. This is a
   handover artefact, not a durable reporting workflow or script.
4. Obtain human adjudications. Treat a candidate as unverified until this step.
5. Keep a durable adjudication script under `doi/<dataset>/` when one is
   needed, and save its accepted mapping under `doi/<dataset>/final/`. Preserve
   rejected and unresolved candidates in the local review material. Add a concise
   dataset-specific Markdown note under `process/` when the decisions or their
   rationale need to be retained, as for Lang.

The canonical processor may attach a dataset-specific accepted mapping with
`join_identifiers()`, which rejects duplicate keys and conflicting
identifiers while preserving the original rows. Do not make canonical outputs
depend on ignored DOI material when a committed `data/*.rds` already records
the attached identifiers. A missing optional cache or mapping should leave the
enrichment column absent or missing, unless a dataset has a separately
documented reason to require an established mapping.

Do not overwrite a checkpoint to refresh API results. Use a new cache path,
compare the results, and review any disagreement. Crossref candidates should be
checked against title, journal, year, author and article type; a resolvable DOI
alone does not establish a correct match. Review weak or ambiguous candidates
before attaching them. The helper records these checks and marks inconsistent
Crossref candidates for review. It retries transient failures, but failed
requests remain retryable rather than becoming permanent non-matches. Set
`CROSSREF_MAILTO` to identify requests to Crossref's polite pool.

Use `normalise_journal()` for journal comparisons in dataset-specific audits,
not `normalise_text()`. The former handles the aliases used by the helper,
including leading "The" and American Economic Journal abbreviations. A change
to lookup metadata, ranking or journal normalisation requires a new cache path:
never reuse a title-ranked cache as evidence for a metadata-aware lookup.

For existing workflows, Lang's lookup includes accepted manual corrections and
is not merely optional metadata; Head's source DOIs are retained and its lookup
adds PMIDs. Run `Rscript --vanilla tests/test_doi_lookup.R` for the shared
offline checks. Before a material enrichment, snapshot the dataset and mapping
under `doi/validation/` and verify that all pre-existing columns,
their types, order and missingness are unchanged after reprocessing, apart from
explicitly adjudicated corrections.

Add columns to the combined `BEAR.rds` only when the user explicitly
requests a schema expansion. This rule applies to dataset additions and
updates, including metadata enrichment. Map source fields to existing
BEAR columns where their meanings match and keep additional dataset-specific
fields in the standalone dataset. Treat `bear_schema_columns` in
`R/validate_bear_schema.R` as the approved column list. Review changes to
that list and the combined dictionary against the user's request.

Before saving, use `transmute()` or a narrow `select()` so the output schema
is explicit. Include standard BEAR fields where they apply, such as dataset,
estimate ID, paper or study ID, year, z, z operator, effect, standard error,
sample size, weights, and useful grouping variables. Preserve source-specific
provenance fields only when they are needed for interpretation or audit.

If an effect-size scale is heterogeneous, say so in the dataset documentation.
Do not imply that raw `b` and `se` fields are directly comparable when they
come from mixed source statistics.

Explicitly decide and document the row unit, `studyid`, its uniqueness scope,
`metaid` where applicable, `topic`, `subset`, `measure`, `effect_scale`, `method`,
z derivation, `z_operator`, `ss` and `year`. State when metadata are unavailable.
Check these mappings against `doc/bear_data_dictionary.md`. Use `ss` for
the number of subjects or other observational units contributing to an
estimate, not the number of estimates in a meta-analysis. Check zero,
negative, fractional and unusually large values against their source
units; round counts where appropriate, and leave `ss` missing
when a valid size cannot be established. If a source-specific output
retains a derived z-value, name it `z`.
Use `topic` for what the research is about; use `subset` for sampling, provenance,
reporting or analysis strata. Do not label an effect/row ID `studyid` when a
genuine study-level identifier exists. Under **Study characteristics**, include
**Study ID** and, where applicable, **Meta-analysis ID**, **Topic** and **Subset**
bullets explaining construction and limitations.

## 6. Validate The Output

Add validation checks that fail loudly when core assumptions are broken. Common
checks include:

- expected row counts for each canonical output
- unique estimate, claim, study, or pair IDs
- expected subsets, such as original versus replication rows
- no missing values in required metadata
- allowed operator values for z or p-value truncation fields
- known parsing examples for text-derived statistics
- missingness rates for important statistical fields
- agreement with source-coded significance or source summary counts when
  available

Save concise validation output when it will help future maintainers understand
the run. For SCORE, row counts and agreement checks are part of the durable
audit trail.

## 7. Document The Dataset

Write the dataset section in `doc/datasets/<dataset>.Rmd` and include it in
`doc/datasets.Rmd`. Add its citation to `doc/references.bib`. Explain the
source, row unit, z-value construction and filtering as you would in a paper
appendix.

Start the section with a `::: {.dataset-download-summary}` block. Use the
bold labels **Standalone dataset** and **Included in combined BEAR data**,
and close the block with `:::`. The PDF prints this text and the site renders
it as download cards.

- **Standalone dataset** starts with what the file contains, how many
  results and studies there are, and where they come from. Mention distinctive
  detail or substantial processing by us. Use the filename in backticks on
  its own line, or one bullet per file if the page has several downloads.
  The site supplies links and sizes from `site/dataset_downloads.csv`.
- **Included in combined BEAR data** gives the retained count and the main
  inclusion rules or changes. If all results carry over, say so. Mention
  important changes to the estimates or study detail. Leave technical
  qualifications to the description and dictionary.

Check counts and sizes against the files readers can download. Keep both
summaries short and use terms a first-time reader can understand.

For each dataset section, make clear whether row counts refer to the source
data or to the transformed BEAR dataset. It is fine to cite both, but label
them explicitly. State the final BEAR row unit, such as one estimate, one
claim, one replication, one site/sample estimate, or one selected statistic per
claim. When multiple source statistics are collapsed to one BEAR row, document
the selection rule at the level needed for a reader to understand the data.

Describe effect-size and z-value construction in enough detail for readers to
understand the scale of `b`, `se`, and `z`. If original-study statistics,
replication statistics, or multiple analysis subsets are represented
separately, describe how they are distinguished. Mention important grouping
variables and whether they come from source metadata or BEAR processing.

If the public `.rds` file has many columns, or preserves substantial
source-specific information beyond the fields selected into `BEAR.rds`, add a
dataset dictionary. Follow the ClinicalTrials.gov pattern:

- Inspect the saved `.rds` and write a short definition of what each column
  means. Reuse the common definitions in `doc/bear_data_dictionary.md` where
  they fit. Avoid repeating the source, provenance dot or section heading
  in the definition. For example, use “PubMed ID” for an article identifier
  and “Study design or identification strategy” for `method`.
- Use the other CSV columns for source, allowed values, missingness and
  notes. Explain processing decisions and limitations in the dataset page
  when readers need them.
- check source documentation, package docs, replication files, papers, online
  appendices, and existing data dictionaries; replace guesses with sourced
  definitions and record unresolved ambiguity
- reconsider the public `data/` schema before finalising the dictionary:
  decide which extra columns should remain in the full public dataset, which
  should be renamed or collapsed, and which internal audit fields should stay
  outside `data/`
- keep the reader-facing prose in `doc/datasets/<dataset>.Rmd`
- Keep the definitions in `doc/datasets/<dataset>_dictionary.csv` and use
  the ClinicalTrials.gov or EUCTR CSV columns. Supply a group, variable name,
  type, definition, applicability, source, provenance, allowed values or units,
  missingness and notes as applicable.
- Set `provenance` to `Original` for fields carried over from the source with
  minimal changes, `Derived` for calculated quantities, and `Constructed` for
  fields built by cleaning or recoding the source. The site uses these values
  to add a coloured dot to each variable and a legend before the first table.
- Add `doc/datasets/build_<dataset>_dictionary.R` to read the CSV and saved
  `.rds`, validate that every dataset column has one definition, and write
  `doc/datasets/<dataset>_dictionary.md` with
  `write_dataset_dictionary()` from `R/dataset_dictionary.R`.
  Edit the CSV and regenerate the Markdown when definitions change.
- Follow ClinicalTrials.gov and EUCTR in the Summary column. Use
  `compact_categories()` for selected categorical fields, `logical_summary()`
  for flags, and `compact_numeric()` for selected numeric fields such as years
  and counts. These give counts and percentages for categories, the true count
  and percentage for flags, and the median, quartiles and range for numeric
  fields. Leave cells blank where a summary adds little, such as identifiers,
  free text, or individual effect, p-value and interval columns. In the
  introduction, state the unit counted and identify any exceptions.
- Let `site/build_dataset_pages.R` add the dictionary and its styling. Check
  the rendered page for the group links, legend, dots and summary columns.

Good dictionary candidates are datasets with many provenance, source, subgroup,
or audit fields. In the current repo, likely candidates include
ClinicalTrials.gov, Brodeur, Askarov, SCORE all claims, WWC, Cochrane, Lang, EUCTR,
and Bartos. Small narrow datasets usually do not need a separate dictionary.

Keep `doc/datasets.Rmd` reader-facing. Raw source file names may be named when
they identify what was obtained from the source. Do not refer to internal
staging notes, processing-script paths, or repository-level artifacts such as
processed files under `data/`. If implementation details are useful for
maintainers, keep them in the relevant workflow script, audit output,
folder-level `README.md`, folder-level `changelog.md`, or this workflow note.

Update `doc/dataset_construction_reference.md` at the same time. That table is
maintainer-facing and should record how the source selected studies or records,
how source data were extracted, and the construction details that should remain
aligned with `doc/datasets.Rmd`. If no direct source citation is available, say
which local documentation or processing evidence the summary is based on.

Review the root `README.md` when a new dataset changes the public description
of the project. Update relevant README and changelog files when a folder's
purpose, workflow, or interpretation changes. For major user-visible updates, add a concise entry to the current development
section of `NEWS.md`; omit routine maintenance.

## 8. Run And Preserve Evidence

Run processing scripts when feasible. If a model or full extraction would take
too long, explain why it was not rerun and run the narrower checks that are
practical. Preserve validation output so later maintainers can see the expected
row counts, selected subsets, parsing behaviour, and open assumptions.

After documentation edits, render `doc/datasets.Rmd` when feasible, or at
least run a syntax/citation check that confirms cited keys exist in
`doc/references.bib`.
