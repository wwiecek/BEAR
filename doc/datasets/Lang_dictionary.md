## Data dictionary

Each row is one hypothesis test extracted from an economics article. Summaries count tests in `Lang.rds`.

### Article and sample

| Variable | Definition | Summary |
|:--|:--|:--|
| `studyid` | Identifier for the article |  |
| `doi_study` | DOI of the article |  |
| `source_title` | Article title |  |
| `citation` | Article citation |  |
| `journal` | Journal name or abbreviation |  |
| `year` | Publication year | median 2,018 [2,015, 2,018]; range 2,015-2,021 |
| `method` | Study design, identification strategy or estimator | RCT 1,455 (37.5%); DID 886 (22.8%); IV 869 (22.4%); RD 413 (10.6%); OLS 200 (5.1%); remaining 62 (1.6%) |
| `method_merged` | Study design or identification strategy used in BEAR | RCT 1,470 (37.8%); DID 900 (23.2%); IV 869 (22.4%); RD 443 (11.4%); missing 203 (5.2%) |
| `lang_source` | Group of articles from which the estimate was drawn | Brodeur Cook, and Heyes list of studies 3,493 (89.9%); Lang (2021 top-5 journals) 392 (10.1%) |

### Estimate and test

| Variable | Definition | Summary |
|:--|:--|:--|
| `z` | Signed test statistic used as an approximate z-score |  |
| `p` | Two-sided p-value using the normal approximation |  |
| `b` | Derounded coefficient |  |
| `se` | Standard error of the derounded coefficient |  |

### Additional details for extracted hypotheses

| Variable | Definition | Summary |
|:--|:--|:--|
| `source_mht` | Group label for multiple hypothesis testing |  |
| `source_table` | Table number for the estimate |  |
| `source_report` | Form in which the article reports the result | s 3,222 (82.9%); missing 392 (10.1%); t 147 (3.8%); p 124 (3.2%) |
| `source_note` | Notes made during extraction |  |
| `source_coef` | Coefficient before derounding |  |
| `source_se2` | Second standard error recorded for the estimate |  |
| `source_se3` | Third standard error recorded for the estimate |  |
| `source_p_value2` | Second p-value recorded for the estimate |  |
| `source_t_stat` | t-statistic recorded before derounding |  |
