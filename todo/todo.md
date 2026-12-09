---
editor_options: 
  markdown: 
    wrap: 72
---

# To-do items for BEAR

## First step towards building consistent schema and data dictionaries --- separate BEAR from individual datasets

Instead of study characteristics have two fields, included in the individual dataset and
included in BEAR.rds

## What are the effect size measures in WWC

DO we not have labels for it? Can't we figure that from documentation and data?
Is there additional information that we should add to WWC.rds?


## Create a default workflow for creating and editing data dictionaries for individual datasets

I do not like the current one, we should have one good helper function that
builds it from .md files (or some other documentation files) that works 
across all datasets.

Data dictionary should just contain descriptions of each column, supplied by the user,
but kept up to date by the LLM agents. Creating/updating this would be part of 
the default workflow.
This should be done alongside checking that the column naming conventions and
deffinitions follow the general BEAR workflow.

Then, for each dataset when it's created, let's have a summary of variables written 
into .md file which
gives readable, plain text summaries of counts and distributions of different columns.
This will be useful for version control of all datasets. They could be written into
a version controlled folder. This creation of .md file should be done by an elegant
concise helper function. It is updated every time that processing script is ran 
for a given dataset.

The website would take this summary and render it nicely, the way it currently
does for e.g. clinicaltrials.gov, Sladekova, Cochrane. 

When we work on individual datasets in the future, we should gradually create data
dictionaries for them, but you don't have to automatically do it for all of them
right now.
You should document this workflow within the repo so that it is adhered to in the future.

When the workflow is prepared, you should apply it to existing data dictionaries 
and then identify the most complicated dataset which does not have a data dictionary
yet. Then test it on that dataset.


## Add roadmap and additions on the website

People should be able to see what's coming next This to-do should partly
be turned into description of issues for the website People should be
able to submit their own data and flag issues

## Remove replications datasets from the main release

I'd keep them on the website, but not merge into BEAR.rds We should
include pointers to FORTT and Replications Database

## Bartos studyid

In Bartos.Rmd we say

> -   **Study ID:** we use `id` from original data, which is unique to
>     each row and cannot group estimates within studies.

Could this not be fixed? I assume there will be multiple estimates per
paper. Or are we positive this is genuinely one paper, one effect?

## Continue DOI enrichment

Follow the [DOI action plan](doi_action_plan.md) for the current
inventory, priorities, identifier distinctions and remaining work.

## Arel-Bundock subsets

In Arel-Bundock et al we say

> `subset` column is the source `meta_id`

but these labels are not informative.

```         
> ArelBundock$meta_id %>% table
.
            Ahm2014          ArcNic2009       AskDouPal2021       AwaBelEst2020 
                246                  11                1645                 284 
            Bal2010  BalTybWuAntVan2018       BarTraSau2020          BelCan2017 
                 45                   5                  13                 146 
      BhaDahHan2019       BlaChrRud2020             Bro2018       BurKosLan2013 
                 58                  88                 492                  49 
      ColRosMag2020          deWBek2017        DinLuRic2021       DinSchSon2020 
               2047                 115                  79                1001 
         DouUlu2006       EfePugAdn2011         EshEtAl2021             Ger2016 
                158                 224                  21                  44 
         GreGer2019       GreMicRob2006             Hei2020             Hei2021 
                236                 315                1182                 604 
      HeiMoeYet2018    HolRanMooCro2021       HomMcCTab2015          HouCon2019 
                759                  13                  43                  34 
            Inc2020          KalBro2017       LauSigBro2007        LiOweMit2018 
                 30                  48                 306                 279 
             Lu2016              Lu2018        LuLinWan2019 MatKnoValHopSik2019 
                 60                  38                  23                  70 
         MerPhi2018          MunRam2021             OBr2019           OweLi2020 
                 19                  51                 516                 229 
            Phi2016          SchCop2021          TriWen2020         WalEtAl2020 
               1083                  67                3445                  30 
         YesYes2019         ZhaEtAl2021 
                235                 163 
```

Would we be able to code them as topics or article titles by looking up
each article?

## Review remaining `source` uses

Review the remaining uses of `source`: could they be renamed or moved to
more specific fields? Assess the other common columns at the same time.

## Documentation should also include description of the model

## Lang fixes

REview data_raw/Lang/ in detail. Is there a trace to the authors picking
one hypothesis per study systematically (focal hypothesis) or we cannot
distinguish them? When they do one-observation-per-paper does it look
like they grabbed it at random or systematically? YOu may need to read
the original paper for context. Should BEAR.rds be picking one estimate
per each MHT group? Read their documentatioin and code and give your
opinion. Would our results change if we did that?

In Lang.rds all `source_` variables, save for MHT, do not feel useful to
the consumers of BEAR. Do you agree? If yes, remove.

Some checking and validation code seems pointless here given that we
only do this data processing once, like you shouldn't check for required
columns. See if this script can be simplified while still producing
exactly the same results we had to date

Use journal as `topic`? Could use JEL as a topic variable, but maybe
there is an easier classification here?

## Small dataset-specific checks

### Sladekova: remaining work after scale and DOI fixes

Completed 14 October 2026: BEAR includes only the 2,758 clearly
Fisher-transformed estimates. The individual file retains all 11,634 rows
with explicit scale classifications. The old `abs(yi) > 1` brief is resolved:
those values include legitimate transformed effects, and the blanket
correlation transformation has been removed. Evidence and source links are
in [the processing note](../process/Sladekova/README.md); the processor is
`process/Sladekova/Sladekova.R`.

Meta-analysis DOIs are complete for the selected BEAR rows: all 2,758 rows
have `doi_meta`, representing 12 papers. The individual file covers 87/88
papers; A191 remains deliberately unassigned and is outside the Fisher-only
subset. Primary-study DOI matching remains deferred; see
[the DOI action plan](doi_action_plan.md).

Remaining work:

- Refresh the Sladekova mixture fit and derived plots/summaries after the
  Fisher-only restriction.
- Improve study grouping where source evidence permits: 1,843 individual-file
  rows have fallback IDs, including 578 rows retained in BEAR. Numeric counters
  should not be treated as study identifiers without checking their meaning.
- Further sample-size recovery concerns 940 rows in the individual file;
  none of the selected BEAR rows has a missing sample size.
- Review excluded source scales if we later want to include more estimates:
  3,380 raw correlations with Fisher variances, 230 possible mismatches and
  253 unclear effects. The 5,013 correctly paired raw correlations also need
  appropriate z derivation before inclusion; no automatic repair is planned.
- B281 is outside Fisher-only BEAR; its topic remains missing in the full
  file because source coders disagree. Resolving this
  is optional and would require additional evidence, rather than a majority
  rule.

## Data dictionaries for richer public datasets

Short spec:

1.  Prioritise datasets with many columns or substantial metadata beyond
    `BEAR.rds`: Brodeur, Askarov, OSC, SCORE, WWC, Cochrane, Lang,
    and Bartos. The [EUCTR dictionary](../doc/datasets/EUCTR_dictionary.md)
    is complete.
2.  For each dataset, inspect the saved public `.rds` and make a
    best-guess definition for every column: row unit, source, meaning,
    allowed values or units, missingness, and notes needed for
    interpretation.
3.  Check source documentation, package docs, replication files, papers,
    and online data dictionaries where available. Replace guesses with
    sourced definitions and record unresolved ambiguity.
4.  Reconsider the public `data/` schema before finalising the
    dictionary: decide which extra columns should remain in the full
    public dataset, which should be renamed or collapsed, and which are
    internal audit fields that should stay out of `data/`.
5.  Store each dictionary beside the dataset docs as
    `doc/datasets/<dataset>_dictionary.csv`, with a reproducible
    `doc/datasets/build_<dataset>_dictionary.R` script that validates
    one dictionary row per public column and writes
    `doc/datasets/<dataset>_dictionary.md` for the website.
6.  As this workflow matures, keep generalising the rules in
    `doc/adding_new_datasets.md` so future datasets follow the same
    pattern.



## PubMed downloads

Can we get:

-   Number of citations
-   Article title
-   Journal
-   Journal grouping into disciplines (a la Head 2015 grouping of
    journals)
-   Classification codes (like JEL)
-   Type of experiment, prospective vs retrospective, randomised,
    controlled,

Borrow Barnett and Wren approaches

Quantify in what % of articles we have odds ratios, risk ratios,
p-values reported

Do publication bias assessment only on articles that have 1 p-value in
the abstract then compare it to an assessment where we have multiple
p-values in abstract, maybe strictly more than 3, 4, 5...

Example of many p-values: RESULTS: Mean follow-up duration was 23.1 ±
14.6 months. Postoperatively, visual acuity (LogMAR) improved
significantly from 1.34 ± 0.82 to 0.65 ± 0.79 (P \< 0.0001).
Postoperative complications included persistent vitreous hemorrhage
(15%) and neovascular glaucoma (4%). Final retinal reattachment rate was
97%. Preoperatively, macular detachment (P \< 0.0001) and Grade IV TRD
(P \< 0.0001) severity were significantly associated with poor final
best corrected visual acuity (P \< 0.0001). Preoperative macular
detachment (P \< 0.0001), Grade IV TRD (P \< 0.0001), intraoperative
iatrogenic breaks (P = 0.031), and postoperative neovascular glaucoma (P
\< 0.0001) were identified as significant predictors of poor
postoperative visual outcomes through multivariate analysis. CONCLUSION:
This study highlights the efficacy of 27 g PPV in improving visual
acuity in patients with diabetic TRD. Despite favorable outcomes,
attention to preoperative risk factors and meticulous surgical
techniques remain crucial for optimizing long-term visual prognosis in
these patients.

## Flowchart of studies in PubMed

-   What fraction of studies reports a p-value?

If something reports significant p-value, - is it a prospective or
retrospective study? - is it confirmatory of hypothesis generation? -
are the results in fact positive? (p-value can be difference between two
groups)

There should be a bit about men's height on dating app. Look, everyone
is at least 6ft!

## Refitting of meta-analyses in all possible datasets

Would be fun to measure heterogeneity

### Making BEAR more data rich

What can we do? Can we add some columns? Subset columns? Can I Identify
overlapping sets in Arel-Bundock and Askarov
