## Data dictionary

Each row is one ratio estimate extracted from the abstract of a PubMed article.

### Identifiers and article

| Variable | Definition | Summary |
|:--|:--|:--|
| `estimate_id` | Row number in the Appendix G worksheet, including the two header rows. | Missing 0 |
| `studyid` | PubMed ID used to group estimates by article. | Missing 0 |
| `pmid` | PubMed identifier supplied in the workbook. | Missing 0 |
| `authors` | Author citation as extracted by Schuemie et al. | Missing 0 |
| `title` | Article title as extracted by Schuemie et al. | Missing 0 |
| `journal` | Journal name or abbreviation as extracted by Schuemie et al. | Missing 0 |
| `source_url` | Article's PubMed URL from the main labelled column. | Missing 0 |
| `year` | Publication year. | median 2,008 [2,006, 2,010]; range 2,002-2,012 |

### Estimate and test

| Variable | Definition | Summary |
|:--|:--|:--|
| `method` | Observational, based on the source search. The individual study design is unavailable. | observational 12,467 (100.0%) |
| `measure` | Ratio. The workbook gives no row-level ratio subtype. | ratio 12,467 (100.0%) |
| `effect_scale` | Natural log of the source ratio. | log 12,467 (100.0%) |
| `ratio` | Source ratio on its original scale. | Missing 0 |
| `p` | Extracted p-value on the scale from 0 to 1. Operators are unavailable and values recorded as zero are retained here. | Missing 9,424 |
| `ci_lower` | Lower confidence limit as stored in the workbook, on the ratio scale. | Missing 1,122 |
| `ci_upper` | Upper confidence limit as stored in the workbook, on the ratio scale. | Missing 1,122 |
| `b` | Natural logarithm of the extracted ratio. | Missing 0 |
| `se` | Standard error on the log scale, derived from the full interval width. Missing when the interval is unusable. | Missing 2,179 |
| `z` | Normal-equivalent test statistic from the interval or positive extracted p-value. The ratio supplies the sign where possible. | Missing 1,040 |
| `z_source` | Input used for z. ci denotes a confidence interval and p denotes a positive numeric p-value. | ci 10,288 (82.5%); p 1,139 (9.1%); missing 1,040 (8.3%) |
| `z_operator` | Equals denotes a provisional point statistic. Missing when z is missing. The workbook lacks p-value bounds. | Missing 1,040 |

### Authors' calculations

| Variable | Definition | Summary |
|:--|:--|:--|
| `source_se` | Authors' derived standard error. Retains zero, negative and infinite entries as supplied. | Missing 0 |
| `source_significant` | Authors' significance flag under their conventional test. | TRUE 10,353 (83.0%) |
| `p_small_bias` | Authors' calibrated p-value under the small-bias assumption. | Missing 0 |
| `significant_small_bias` | Authors' significance flag under the small-bias assumption. | TRUE 4,761 (38.2%) |
| `p_medium_bias` | Authors' calibrated p-value under the medium-bias assumption. | Missing 0 |
| `significant_medium_bias` | Authors' significance flag under the medium-bias assumption. | TRUE 4,157 (33.3%) |
| `p_large_bias` | Authors' calibrated p-value under the large-bias assumption. | Missing 0 |
| `significant_large_bias` | Authors' significance flag under the large-bias assumption. | TRUE 1,775 (14.2%) |
