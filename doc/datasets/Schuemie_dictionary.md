## Data dictionary

Each row is one ratio estimate extracted from the abstract of a PubMed article. Summaries use estimates in `Schuemie.rds`.

### Identifiers and article

| Variable | Definition | Summary |
|:--|:--|:--|
| `studyid` | PubMed ID |  |
| `authors` | Article authors |  |
| `title` | Article title |  |
| `journal` | Journal name or abbreviation |  |
| `source_url` | PubMed article URL |  |
| `year` | Publication year | median 2,008 [2,006, 2,010]; range 2,002-2,012 |

### Estimate and test

| Variable | Definition | Summary |
|:--|:--|:--|
| `method` | Study design or identification strategy | observational 12,467 (100.0%) |
| `measure` | Type of effect or estimand | ratio 12,467 (100.0%) |
| `effect_scale` | Scale of the effect estimate and standard error | log 12,467 (100.0%) |
| `ratio` | Ratio estimate |  |
| `p` | p-value |  |
| `ci_lower` | Lower limit of the 95% confidence interval |  |
| `ci_upper` | Upper limit of the 95% confidence interval |  |
| `b` | Log ratio |  |
| `se` | Standard error of the log ratio |  |
| `z` | Normal-equivalent test statistic |  |
| `z_source` | Input for z (ci = confidence interval, p = p-value) | ci 10,288 (82.5%); p 1,139 (9.1%); missing 1,040 (8.3%) |
| `z_operator` | Relation for the magnitude of z | = 11,427 (91.7%); missing 1,040 (8.3%) |

### Authors' calculations

| Variable | Definition | Summary |
|:--|:--|:--|
| `source_se` | Standard error of the log ratio |  |
| `source_significant` | Statistical significance before calibration | TRUE 10,353 (83.0%) |
| `p_small_bias` | Calibrated p-value under the small-bias assumption |  |
| `significant_small_bias` | Statistical significance under the small-bias assumption | TRUE 4,761 (38.2%) |
| `p_medium_bias` | Calibrated p-value under the medium-bias assumption |  |
| `significant_medium_bias` | Statistical significance under the medium-bias assumption | TRUE 4,157 (33.3%) |
| `p_large_bias` | Calibrated p-value under the large-bias assumption |  |
| `significant_large_bias` | Statistical significance under the large-bias assumption | TRUE 1,775 (14.2%) |
