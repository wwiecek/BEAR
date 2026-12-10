Yes. I went through the local `todo.md`, the current `work to-do.md`, other Obsidian material, the current `main` branch, and the recent BEAR conversations. The main thing I would change is to stop treating all these notes as equally live. Quite a few are completed investigations, duplicates, or questions that now have an answer.

For the scores below, **10 = I would do this now / it blocks the next phase; 8–9 = important next work; 6–7 = worthwhile; 4–5 = opportunistic; ≤3 = archive/remove unless circumstances change.** “REMOVE” means remove it from the active to-do list, not necessarily erase the historical note.

### A. Release, schema and documentation

| # | Score | Status | Item | Where it came from | Assessment |
|---|---:|---|---|---|---|
| **1** | **10** | **KEEP** | **Define the minimal v3 release checklist and actually release v3** | Recent chats + repo state | This is the biggest missing umbrella task. `NEWS.md` says “v3 — in development”; last release is v2 from 5 June, and direct downloads still fetch v2. Avoid letting another twenty enhancements become implicit prerequisites. |
| **2** | **9** | **KEEP** | **Add roadmap + contribution route to website** | **Local `.md`** | Still live. Explain what is coming next, how to contribute a dataset, and how to report a problem. Particularly valuable now that several people are offering data. |
| **3** | **9** | **KEEP** | **Turn suitable roadmap items into GitHub Issues** | **Local `.md`** | Current repo has no GitHub Issues. This is becoming awkward now that Johann/Tomas/etc. could work independently. Closely related to #2 but worth its own implementation task. |
| **4** | **3** | **REMOVE — essentially done** | Make download links prominent | **Obsidian `work to-do.md`** | Homepage now has an early callout to GitHub Releases plus “Get data” links. I would visually inspect once, then delete this todo. |
| **5** | **8** | **KEEP** | **State BEAR version clearly on website** | **Obsidian** | Still live. Website says “latest”, but not prominently “v2 release / v3 development”. This matters while `main` and the downloadable release differ. |
| **6** | **5** | **KEEP** | Improve shallow-clone instructions | Recent chat, 21 Sep | Submodule already uses `--depth 1`; main clone still says ordinary `git clone`. Tiny documentation task: `git clone --depth 1` plus shallow submodule. |
| **8** | **6** | **KEEP, narrower** | **Self-contained documentation of the mixture model** | **Local `.md`** | There is now a good selection page and README summary, but the full model still points users to the optimism paper. Add one concise model page: latent SNR mixture, selection, weighting, assurance, replication/sign quantities. |
| **9** | **6** | **MERGE/REFRAME** | Audit common schema, especially `source` | **Local `.md`** | The old “remove `source`” question has mostly been answered: it survives only for a few source-specific provenance cases. Replace with: “Can the remaining `source` uses be renamed/moved to better-specific fields?” |
| **10** | **5** | **KEEP** | Data dictionaries for richer public datasets | **Local `.md`** | CT.gov, EUCTR and Sladekova dictionaries are done. The other proposed dictionaries remain follow-up work. Prioritise Cochrane/SCORE/Lang/WWC only when somebody actually needs them; don't mechanically create all ten. |
| **12** | **8** | **KEEP** | **Finish remaining DOI/article-ID enrichment** | **Local `.md` + recent DOI chats** | See [remaining DOI work](../doi/doi_status.md). |
| **13** | **7** | **KEEP** | Tighten `studyid`/`metaid` semantics and documentation | Recent v3 chats | Generic documentation exists, but some IDs remain approximations. Especially useful before accepting outside PRs. |

### B. Existing datasets: unresolved things

| # | Score | Status | Item | Source | Assessment |
|---|---:|---|---|---|---|
| **19** | **5** | **KEEP** | Identify overlaps between Arel-Bundock and Askarov | **Local `.md`** | Useful mainly for understanding corpus overlap, less for core processing. DOI/citation enrichment will make this much easier. |
| **20** | **6** | **KEEP** | Investigate Bartos primary-study IDs | **Local `.md`** | Current `studyid=id` remains row-unique because the supplied source doesn't give an obvious primary-RCT identifier. Worth one serious investigation; if unrecoverable, document and close it permanently. |
| **21** | **8** | **KEEP** | **Resolve Lang hypothesis-selection/MHT question** | **Local `.md`** | Much has been clarified: 3,885 tests/736 articles, multiple principal hypotheses per article, one preferred specification per hypothesis; separate 736-value vector cannot currently be linked. Remaining useful question is whether `MHT` or other fields allow a principled reduced sample and whether results change. |
| **22** | **8** | **KEEP as action** | **Ask Kevin Lang the remaining selection questions** | **Obsidian + local `.md`** | A short author query could settle #21 much more cheaply than prolonged reverse engineering. Also ask whether there are newer/related economics datasets worth importing. |
| **23** | **4** | **MERGE** | Remove unnecessary Lang `source_*` variables | **Local `.md`** | Do as part of public-schema review, not as an independent project. Rich provenance is useful in the source `.rds`; just distinguish reader-facing metadata from audit fields. |
| **25** | **5** | **KEEP** | Give Lang a useful `topic` | **Local `.md`** | Still absent from common BEAR. JEL classifications would be better than journal if readily available; otherwise a coarse economics-topic mapping could suffice. Not urgent. |

### C. Cochrane and PubMed

| # | Score | Status | Item | Source | Assessment |
|---|---:|---|---|---|---|
| **33** | **10** | **KEEP** | **Modernise Cochrane ingestion: new data packages + legacy RM5** | **Obsidian + recent chat, 24 Sep** | One of the clearest major engineering tasks. Current repo still documents an RM5-only pipeline. Support newer Cochrane data-package ZIPs, retain RM5 for old reviews, validate equivalence. |
| **34** | **9** | **KEEP** | **Use Duncan Webb's Cochrane work rather than independently reconstructing it** | **Obsidian + recent email/chat** | He already has study→paper links, DOI/PMID, eligibility status, additional effect/SE rows, study metadata, RoB/PICO material. Decide what BEAR should import and what should remain linked externally. |
| **35** | **9** | **KEEP** | **Represent multiple publications per Cochrane study** | **Obsidian** | Explicitly marked in your notes and now central to article DOI enrichment. Requires separating review DOI, study ID and possibly multiple primary-publication IDs. |
| **36** | **8** | **KEEP** | Confirm current Cochrane redistribution/licensing route | Recent chat | Older Schwab/van Zwet correspondence was reassuring, but if you ingest newer Cochrane packages and redistribute richer row-level metadata, document exactly what is permitted. |
| **37** | **6** | **KEEP** | Enrich PubMed-derived data with article metadata | **Local `.md`** | Titles, journal/discipline, citation counts, article/study design, classification codes where possible, and prevalence of extractable effect types. Useful, but potentially a large rabbit hole. |
| **38** | **7** | **KEEP** | **100k-PubMed-abstract extraction/classification pilot** | **Obsidian** | Keep, but I would no longer start by blindly doing 100k. Use a bounded corpus/pilot first, then scale. |
| **39** | **7** | **KEEP** | PubMed selection as a function of number of reported p-values | **Local `.md`** | Nice, concrete question: one p-value versus many p-values per abstract and how apparent selection changes. More informative than another aggregate p-curve. |
| **40** | **6** | **KEEP** | PubMed “flowchart of studies” classification | **Local `.md`** | Fraction reporting p-values → prospective/retrospective → confirmatory/exploratory → whether significant statistic corresponds to a substantively positive result. Ambitious, likely needs LLM validation. |

### D. New data sources and linkage

| # | Score | Status | Item | Source | Assessment |
|---|---:|---|---|---|---|
| **42** | **9** | **KEEP** | **Accept Tomas Havranek's economics dataset PR** | **Obsidian** | Very high benefit/cost: 49,845 estimates, 2,972 studies, 42 literatures, CC BY 4.0, and Tomas offered to map it himself. |
| **43** | **8** | **KEEP** | **Use TrialScout/Gustav Nilsson for CT.gov ↔ publication linkage** | **Obsidian** | Avoid building your own fuzzy matcher if their crosswalk is good. Establish accuracy/coverage and import durable NCT↔DOI links. |
| **44** | **8** | **KEEP** | **Use Jamie Cummins's ~4,000 depression-paper corpus as extraction testbed** | **Obsidian / conference** | Better first test of richer PubMed/statistical extraction than immediately doing arbitrary 100k abstracts. Could connect naturally to RegCheck. |
| **45** | **7** | **KEEP** | Review Ryan Briggs's new extraction work | **Obsidian / conference** | Specifically to avoid duplicating extraction infrastructure and see whether parts can become reusable BEAR pipeline components. |
| **46** | **6** | **KEEP** | Investigate MetaCheck data extraction | **Obsidian** | Ask Daniel Lakens what structured study/statistic data are exposed and whether it supplies genuinely new fields/corpus coverage. |
| **47** | **7** | **KEEP** | Add Retraction Watch/correction status by DOI/PMID | **Obsidian** | Simple, interpretable enrichment if licence/API terms permit. Could later support forensic analyses. |
| **48** | **7** | **KEEP** | Gilad Feldman's quantitative-metascience data contribution | Conference/recent conversation | Obtain corpus, provenance, extraction code and licence first; then see whether it belongs inside BEAR or interoperates externally. |
| **49** | **7** | **KEEP** | FORRT replication data integration | Conference/recent conversation | Potentially enlarges BEAR's small replication corpus and gives another validation set for replication prediction. |
| **50** | **7** | **KEEP, batch project** | Add Roodman-derived candidate datasets: Vivalt; Gerber–Malhotra political science and sociology; Schuemie | Recent chat, 15 Sep | These were concrete downloadable candidates. Check duplicate coverage before processing, especially Schuemie versus current medical scrapes and G–M versus Arel-Bundock. |
| **51** | **6** | **KEEP as backlog** | Other strong dataset candidates: Jerke 2025, Brodeur 2026, MetaLab, Turner FDA, van den Akker preregistration pairs, Kühberger, Camerer | Recent chat | Good queue after v3. I would not process all at once. Jerke/Brodeur/MetaLab look particularly natural for BEAR. |
| **52** | **3** | **ARCHIVE separately** | Many-analyst datasets: Breznau, Menkveld, Gould etc. | Recent chat | Interesting metascience, but fundamentally different observation structure. Don't distort BEAR merely to include them. |
| **53** | **8** | **KEEP** | Reconcile/update SCORE with final/current release | Recent dataset conversation | Important because SCORE is especially useful for the replication/reproducibility agenda and the proposed calibration project. |
| **54** | **7** | **KEEP** | Ask Abel Brodeur whether current BEAR treatment is right + what newer data exist | **Obsidian** | Combine source validation with identifying Brodeur 2016/2020/2026 datasets worth incorporating. |

### E. Actual research using BEAR

| # | Score | Status | Item | Source | Assessment |
|---|---:|---|---|---|---|
| **55** | **9** | **KEEP** | **Replication-prediction baseline/calibration using OSC, Many Labs and SCORE** | **Obsidian** | Probably the cleanest new quantitative-metascience project. Hide replication results; predict from originals using BEAR model; compare realised calibration to simple baselines and existing human forecasts where commensurable. |
| **56** | **8** | **KEEP** | **Measure power against scientifically relevant effects** | **Obsidian** | Stronger than simply reporting conventional power. Potential data via Daniel Lakens/psychology and Pavlos Msaouel/oncology. Directly relevant to replication-funding policy. |
| **57** | **8** | **KEEP** | Refit meta-analyses wherever possible and characterise heterogeneity | **Local `.md`** | Very good BEAR-wide analysis. Heterogeneity is directly relevant to what “replication” should mean and to the choice between another study and synthesis. |
| **58** | **8** | **KEEP, after dependencies** | PubMed vs CT.gov vs Cochrane with Nick DeVito | **Obsidian** | Strong paper idea once Cochrane refresh/linkage and CT.gov v3 are stable. Compare how evidence changes across registry, publication and synthesis layers. |
| **59** | **7** | **KEEP** | Cross-dataset analysis of which standard metascience claims generalise | Other Obsidian material + recent BEAR talk | This is arguably BEAR's main scientific raison d'être: publication selection, apparent power, replication etc. across qualitatively different sampling frames. Could absorb parts of the “Myths of metascience” work. |
| **60** | **6** | **KEEP** | Re-use Roodman/filtration datasets in your modelling work | **Obsidian `work to-do.md`** | Research-project rather than BEAR-maintenance task. Keep linked to the Gelman/optimism work rather than cluttering the BEAR engineering queue. |
| **61** | **5** | **KEEP as exploratory** | Inspect Anne Scheel's project for BEAR-relevant data/questions | **Obsidian** | Worth an hour; not yet a project. |

### F. Outputs, interoperability and longer-term ambitions

| # | Score | Status | Item | Source | Assessment |
|---|---:|---|---|---|---|
| **63** | **6** | **KEEP, longer-term** | **Define BEAR-compatible schema/benchmark for AI extraction and integrity tools** | AI-for-Research-Integrity notes + recent chat | Useful conference-derived ambition: same corpus can benchmark extraction, reproducibility and integrity tools. Don't let this block v3. |
| **64** | **6** | **KEEP** | Coordinate with Dan Elton's combined replication database | Conference notes/recent chat | Compare schemas and divide labour rather than maintaining overlapping replication databases independently. |
| **65** | **5** | **KEEP, exploratory** | Registration→paper→code/data→effect/check pipeline / RegCheck interoperability | Conference discussions | Potentially powerful, but this is really another infrastructure programme. Start with Jamie's bounded corpus before generalising. |
