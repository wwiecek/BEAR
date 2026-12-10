# DOI matches for Bartoš and Metapsy

BEAR had missing DOI links in two datasets. For Bartoš, the DOI should
identify the published meta-analysis. For Metapsy, it should identify the
paper reporting the individual study. On 10 December 2026, I found DOIs
for four Bartoš papers and 410 Metapsy reference records. The accepted
matches are recorded in the [Bartoš mapping](../Bartos/reviewed_dois.csv)
and the [Metapsy mapping](../Metapsy/reviewed_dois.csv). In the regenerated
individual datasets, 70 Bartoš estimates and 1,119 Metapsy estimates gained
a DOI.

## What to check

Start with the five Bartoš decisions below. For a Metapsy spot check, compare
the citation in the table with the paper at the evidence link. The three
examples show where an apparent mismatch came from and when I left a DOI
blank.

- **Feigenbaum (2012).** The year looked wrong because the paper appeared
  online in 2011 and in the journal issue in 2012. The authors, title, journal
  and pages agree. Use the DOI. [PubMed record](https://pubmed.ncbi.nlm.nih.gov/22574799/)
- **Ludman (2007).** The DOI was missing from the original data. Crossref
  lists two forms, so I used the one the journal gives for the article.
  [Journal record](https://psychiatryonline.org/doi/abs/10.1176/ps.2007.58.8.1065)
- **Brown (2019), study 2.** The bibliography lists a prolonged-exposure
  trial. The study record describes two different treatments. I left the
  DOI blank until the right paper can be identified.
  [Metapsy bibliography](https://raw.githubusercontent.com/metapsy-project/data-suicide-psyctr/master/metadata/references.json)

## Bartoš

| Reference | Online year | Issue year | Decision |
|---|---:|---:|---|
| Sexton and Taylor | 2018 | 2019 | [Use 10.1111/ajag.12603](https://doi.org/10.1111/ajag.12603) |
| Wu et al. | 2018 | 2019 | [Use 10.1111/jgs.15714](https://doi.org/10.1111/jgs.15714) |
| Khattab et al. | 2020 | 2021 | [Use 10.1080/09638288.2020.1744199](https://doi.org/10.1080/09638288.2020.1744199) |
| Landrigan et al. | 2019 | 2020 | [Use 10.1007/s00426-019-01145-x](https://doi.org/10.1007/s00426-019-01145-x) |
| Liu, Wang and Huang | | 2023 | Leave missing. [The cited paper is PMID 35839111](https://pubmed.ncbi.nlm.nih.gov/35839111/). |

The first four candidates agree with the issue citation, including volume
and pages. The proposed DOI for Liu, Wang and Huang belongs to a different
review. The PubMed record for the cited paper lists no DOI.
[Rejected Crossref candidate](https://doi.org/10.1016/j.ctim.2022.102833)

## Metapsy

| What was available before the review | Reference records | DOI found | DOI still missing |
|---|---:|---:|---:|
| Possible match that needed checking | 179 | 108 | 71 |
| Citation with no match in the last search | 50 | 37 | 13 |
| Study label with no citation | 284 | 265 | 19 |
| Total | 513 | 410 | 103 |

I found citations for 283 of the 284 records that lacked one. Metapsy’s
public bibliographies supplied 153 DOIs directly. For the other matches I
compared the author and title, plus details such as the year, journal and
pages. I used the dataset name as well as the study label to find the
citation, since the same author and year can refer to more than one paper.
[Metapsy database documentation](https://docs.metapsy.org/databases/)

I checked 358 registered DOI records and ran 175 searches using the public
bibliographies. When a title differed slightly, I also required agreement on
the journal, volume and first page.
[Crossref records](https://www.crossref.org/documentation/retrieve-metadata/rest-api/)

## Full evidence tables

- [Bartoš, all five references](derived/bartos_doi_review_2026-12-10.csv)
- [Metapsy, all 513 reference records](derived/metapsy_doi_review_2026-12-10.csv)

Each row is one reference record. Start with these columns.

| Column | What it tells you |
|---|---|
| `reference` | The original citation. If blank, look at `recovered_reference`. |
| `candidate_doi` | The DOI suggested by the earlier lookup, if any. |
| `manual_doi` | The DOI I propose adding. A blank means there is no DOI to add from this pass. |
| `manual_notes` | Why I accepted a match, rejected it, or left it open. |
| `evidence_url` | The record used to check the match. `reference_url` links to the source of a recovered citation. |

To see the Metapsy cases where I replaced a flagged suggestion with a
different DOI, filter `queue` to `flagged` and `decision` to
`verified_other`. There are 21. The tables are saved locally in this
checkout.
