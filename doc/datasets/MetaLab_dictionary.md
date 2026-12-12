## Data dictionary

Each row is one effect-size estimate. Summaries use all estimates in `MetaLab.rds`. Mean participant age is given in months.

### BEAR variables

| Variable | Definition | Summary |
|:--|:--|:--|
| `estimate_id` | Estimate identifier within MetaLab |  |
| `metaid` | Meta-analysis identifier |  |
| `studyid` | Identifier for the primary report or unpublished source |  |
| `doi_meta` | DOI of the meta-analysis publication |  |
| `doi_study` | DOI of the primary publication |  |
| `topic` | Research domain | early language acquisition 2,269 (76.5%); cognitive development 698 (23.5%) |
| `measure` | Effect measure |  |
| `effect_scale` | Effect-size scale |  |
| `b` | Effect estimate (Hedges' g) |  |
| `se` | Standard error of the effect estimate |  |
| `z` | Signed Wald z-statistic |  |
| `z_operator` | Relation of the z-value to the recorded value |  |
| `year` | Year of the primary report | median 2,010 [2,002, 2,015]; range 1,973-2,021; missing 65 |
| `ss` | Number of participants contributing to the estimate | median 22 [16, 31]; range 4-5,070; missing 10 |

### Meta-analysis provenance

| Variable | Definition | Summary |
|:--|:--|:--|
| `metalab_dataset` | Full dataset name (join to datasets.name) |  |

### Reports, experiments and participant groups

| Variable | Definition | Summary |
|:--|:--|:--|
| `long_cite` | Long citation |  |
| `peer_reviewed` | Indicates whether study is from a peer-reviewed publication | yes 2,659 (89.6%); no 289 (9.7%); missing 19 (0.6%) |
| `expt_num` | Experiment/study number in study (for later identification of corresponding effect size in study) |  |
| `same_infant` | Identifier of group of infants within a study (for determining if effect sizes in multiple rows are statistically independent) |  |

### Participants

| Variable | Definition | Summary |
|:--|:--|:--|
| `participant_design` | Indicates the groups that are the comparison of interest for effect size | within_two 1,583 (53.4%); within_one 1,212 (40.8%); between 172 (5.8%) |
| `native_lang` | Participants' native language(s) |  |
| `infant_type` | Development characteristic of experiment participants |  |
| `group_name_1` | Name of participant group |  |
| `group_name_2` | Name of participant group |  |
| `n_1` | Number of participants in group | median 20 [15, 30]; range 4-5,070 |
| `n_2` | Number of participants in group | median 16 [12, 24]; range 4-96; missing 2,703 |
| `n_excluded_1` | Number participants excluded for any reason |  |
| `n_excluded_2` | Number participants excluded for any reason |  |
| `mean_age_months` | Mean_age converted from days to months (/30.44) | median 10 [6, 18]; range 0-336; missing 4 |

### Effect-size calculations

| Variable | Definition | Summary |
|:--|:--|:--|
| `corr_imputed` | Coded or imputed within-participant correlation |  |
| `es_method` | Which branch of the effect-size decision tree produced this row's estimates | group_means_two 941 (31.7%); group_means_one 755 (25.4%); d_two 374 (12.6%); r_one 226 (7.6%); between 172 (5.8%); remaining 499 (16.8%) |
| `used_imputed_corr` | Whether the estimate uses an imputed paired correlation | TRUE 494 (16.6%) |

### Reported statistics and measurements

| Variable | Definition | Summary |
|:--|:--|:--|
| `response_mode` | Way of measuring reponse in experiment |  |
| `dependent_measure` | Type of dependent measure used in experiment |  |
| `x_1` | Mean of dependent variable for group |  |
| `x_2` | Mean of dependent variable for group |  |
| `SD_1` | Standard deviation of dependent variable for group |  |
| `SD_2` | Standard deviation of dependent variable for group |  |
| `t` | T-statistic for the comparison of interest as specified in participant_design |  |
| `F` | F-statistic for the comparison of interest as specified in participant_design (main effect comparing two measures) |  |
| `r` | Pearson's correlation coeffecient used to calculate effect size. |  |
| `d` | Cohen's d effect size measure |  |
| `d_var` | Cohen's d effect size variance |  |
| `corr` | Correlation between measures for participant_design within_two |  |
| `x_dif` | Mean paired difference |  |
