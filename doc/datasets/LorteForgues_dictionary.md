## Data dictionary

Each row represents one primary academic outcome estimate. Summaries use estimates in `LorteForgues.rds`.

### Identifiers

| Variable | Definition | Summary |
|:--|:--|:--|
| `dataset` | BEAR dataset identifier |  |
| `estimate_id` | Estimate identifier |  |
| `studyid` | Trial group identifier |  |
| `intervention` | Intervention name |  |
| `report_id` | Trial report identifier |  |
| `outcome_label` | Outcome or comparison label |  |
| `supplement_page` | Page in the manuscript and supplement |  |

### Study characteristics

| Variable | Definition | Summary |
|:--|:--|:--|
| `year` | Publication year of the trial report | median 2,014 [2,010, 2,016]; range 2,008-2,018 |
| `topic` | Academic subject | Language: Reading 124 (45.8%); Mathematics 74 (27.3%); Language: General 37 (13.7%); Combination 16 (5.9%); Language: Writing 9 (3.3%); remaining 11 (4.1%) |
| `subset` | Funding body | EEF 140 (51.7%); NCEE 131 (48.3%) |
| `school_level` | School level | Elementary 159 (58.7%); Secondary 60 (22.1%); Elem & Sec 35 (12.9%); Kindergarten 15 (5.5%); Kinder & Elem 2 (0.7%) |
| `trial_type` | Efficacy or effectiveness designation | missing 131 (48.3%); Efficacy 117 (43.2%); Effectiveness 23 (8.5%) |
| `method` | Study design or identification strategy |  |
| `measure` | Type of effect or estimand |  |
| `effect_scale` | Scale of the effect estimate and standard error |  |
| `ss` | Outcome-specific analysis sample size | median 2,291 [2,174, 2,386]; range 2,080-2,474; missing 262 |
| `trial_n` | Sample size reported for the trial group | median 2,600 [1,280, 6,493]; range 124-125,968; missing 9 |
| `reported_n` | Sample size reported in the supplement | median 2,474 [1,296, 6,168]; range 124-125,968 |

### Estimates

| Variable | Definition | Summary |
|:--|:--|:--|
| `b` | Standardised mean difference |  |
| `se` | Standard error of the effect estimate |  |
| `z` | Signed Wald statistic |  |
| `z_operator` | Relation for the magnitude of z |  |
| `p` | Two-sided Wald p-value |  |
| `p_source` | Source p-value |  |
| `significant_source` | Source significance indicator | TRUE 68 (25.1%) |
| `ci_low_source` | Lower limit of the 95% confidence interval |  |
| `ci_up_source` | Upper limit of the 95% confidence interval |  |

### Outcome selection

| Variable | Definition | Summary |
|:--|:--|:--|
| `author_selected` | Outcome selected for the main analysis | TRUE 141 (52.0%) |
| `largest_effect` | Outcome selected for the largest-effect analysis | TRUE 141 (52.0%) |
| `outcome_rank` | Order in which the outcome was reported | median 1 [1, 2]; range 1-14 |
