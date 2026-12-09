# Replication projects

`BEAR_replications.rds` combines replication estimates from Many Labs 2,
Open Science Collaboration and SCORE, with original-study statistics where
available. The fuller processed tables are in [data](data). The main BEAR
release documents [SCORE](../doc/datasets/SCORE.Rmd), which contains
claim-text statistics.

| Project | Processed rows | Combined rows | Source notes |
| --- | ---: | ---: | --- |
| Many Labs 2 | 1,592 | 1,592 | [Many Labs 2](ManyLabs2.md) |
| Open Science Collaboration | 168 | 97 | [Open Science Collaboration](OSC.md) |
| SCORE matched replications | 548 | 267 | [SCORE](SCORE.md) |

The combined file has one row per retained replication estimate. The
`orig.z`, `orig.z_operator`, `orig.p`, `orig.b`, `orig.se` and `orig.ss`
fields hold the corresponding original results where available.
`orig.z_operator` applies to the magnitude of the original z-value.
Many Labs 2 has one original result per analysis, which can appear on
multiple site rows. `doi_replication` identifies the publication reporting
the replications, and `doi_study` identifies the original publication
where available. See the [common field definitions](../doc/bear_data_dictionary.md)
for the remaining shared columns.

## Rebuild

Run these commands from the BEAR project root using the saved processed files.

```sh
Rscript --vanilla replications/build_replications.R
Rscript --vanilla replications/fit_mixtures.R
```

To reproduce the processed inputs first, obtain the raw packages from the
links in the source notes and run the corresponding processors from the root.

| Processor under `replications/` | Raw input relative to the project root |
| --- | --- |
| `process_ManyLabs2.R` | `data_raw/ManyLabs/reproducibility_package/OSFdata.zip` |
| `process_OSC.R` | `data_raw/OSC/reproducibility_package/rpp_data.csv` |
| `process_score_replications.R` | `data_raw/SCORE/replication/analyst data.RData` |

`data/psymetadata_manylabs2018.rds` is the historical Many Labs 2 subset used
to check the processor. It is a validation input. The six fitted distributions
and their performance summaries are saved in this folder.
The `figures/` folder preserves the previous standalone mixture plots. To reproduce the optimism
paper figures after fitting the main and archive mixtures, run
`Rscript --vanilla paper/plot_figure_mixtures_collection_groups.R`.

## Related databases

- [FORRT Replication Database](https://forrt.org/fred-apps/)
- [Metascience Observatory Replications Database](https://metascienceobservatory.org/replications-database)
