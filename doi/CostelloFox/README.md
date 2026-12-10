# Costello–Fox meta-analysis DOIs

`paper_dois.csv` records one DOI and its bibliographic evidence for each of the
232 source paper labels. The join uses `meta.analysis.paper`. Each analysis ID
belongs to one label. Numeric `paper.id` is shared across different labels
for two Eziz rows, which both belong to analysis 81.

The review used the [Costello–Fox article and its references][article],
Crossref publication records, and the source response names and study
references preserved in the [published reanalysis data][mirror]. The map
records the publisher metadata and explains decisions where a label was
ambiguous or differed from the publication. The DOI identifies the paper
containing the meta-analysis.

Run `Rscript --vanilla doi/CostelloFox/lookup.R` from the project root to
refresh candidate records. The script stores them in `derived/` for review.
After editing the reviewed map, run `Rscript --vanilla process/CostelloFox.R`
and rebuild BEAR. The processor uses the map offline.

[article]: https://doi.org/10.1002/ecy.3680
[mirror]: https://github.com/Yefeng0920/decline_effect_Ecology/blob/87105836f7c31643d3b2c8/data/all%20effect%20size%20data%20edited%2024-08.csv
