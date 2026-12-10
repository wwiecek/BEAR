# Remaining DOI work

## Release check

- **Costello–Fox.** Check that the website download has the 232 reviewed
  meta-analysis DOIs. The fetched BEAR main contains the mapping, but the
  fetched `BEAR_data/main` still has the older file. If that is still the
  public version, publish the enriched file and refresh the website download
  metadata. [BEAR PR #14](https://github.com/wwiecek/BEAR/pull/14)

## Bartoš and Metapsy

- **Bartoš.** Attach the four verified meta-analysis DOIs. The fifth
  reference is identified by PMID and stays without a DOI.
- **Metapsy.** Attach the DOIs found for 410 reference records. Of the
  103 still lacking a DOI, one still needs a citation.
  Keep the database, study label and exact reference together when applying
  the decisions.
- [Review results and evidence](validation/bartos_metapsy_doi_review.md)

## Find references for primary papers

- **Arel-Bundock.** Recover included-study references for the 934 unmatched
  Briggs study keys. Start with the 36 ambiguous keys and the `MunRam2021`
  appendix. Check the 11 possible non-journal publications separately.
  For Doucouliagos, link the numeric study IDs to citations within each
  source before searching for DOIs. [Study review](ArelBundock/study_review.md)
- **Costello–Fox and Yang.** Use the source meta-analyses and their supplements
  to link study labels to primary-paper citations.
- **Askarov.** Check the source workbook and replication files for a table
  linking numeric study IDs to articles.
- **psymetadata.** Check each package dataset for original citations and link
  them using the dataset name and local study ID.
- **Szucs.** Look for an article list in the source materials that links the
  journal and article indices to citations.
- **Cochrane.** Use Duncan Webb's study-to-publication links as the starting
  point. Keep the review DOI and allow for multiple papers per study.
  [Cochrane tasks](../todo/todo_revision.md#c-cochrane-and-pubmed)
