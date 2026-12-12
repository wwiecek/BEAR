## Data dictionary

Each row is one effect-size estimate. Summaries use all estimates in `MetaLab.rds`. Mean participant age is given in months.

### Identifiers and article

| Variable | Definition | Summary |
|:--|:--|:--|
| `estimate_id` | Estimate identifier within MetaLab |  |
| `metaid` | Meta-analysis identifier (MetaLab short name) |  |
| `metalab_dataset` | Full name of the meta-analysis |  |
| `studyid` | Identifier for the primary report or unpublished source |  |
| `doi_meta` | DOI of the meta-analysis publication |  |
| `doi_study` | DOI of the primary publication |  |
| `long_cite` | Citation for the primary report |  |
| `peer_reviewed` | Whether the primary report was peer reviewed | yes 2,659 (89.6%); no 289 (9.7%); missing 19 (0.6%) |
| `year` | Year of the primary report | median 2,010 [2,002, 2,015]; range 1,973-2,021; missing 65 |

### Study characteristics

| Variable | Definition | Summary |
|:--|:--|:--|
| `topic` | Research domain | early language acquisition 2,269 (76.5%); cognitive development 698 (23.5%) |
| `expt_num` | Experiment number within the report |  |
| `participant_design` | Paired, one-sample or independent-group comparison | within_two 1,583 (53.4%); within_one 1,212 (40.8%); between 172 (5.8%) |
| `response_mode` | How participants responded | behavior 1,534 (51.7%); eye-tracking 1,133 (38.2%); other 233 (7.9%); NIRS 38 (1.3%); EEG 29 (1.0%) |
| `dependent_measure` | Outcome measured in the experiment | looking_time 1,271 (42.8%); target_selection 465 (15.7%); actions_produced 402 (13.5%); vocabulary_size 226 (7.6%); looking_time_change_pc 197 (6.6%); Other (21 categories) 406 (13.7%) |

### Participants

| Variable | Definition | Summary |
|:--|:--|:--|
| `same_infant` | Identifier for children shared across estimates |  |
| `group_name_1` | Label for the first group or measurement | experimental 388 (13.1%); test_lang1 55 (1.9%); live 53 (1.8%); 1 47 (1.6%); test_lang2 45 (1.5%); Other (486 categories) 700 (23.6%); missing 1,679 (56.6%) |
| `group_name_2` | Label for the second group or measurement | test_lang2 53 (1.8%); video 47 (1.6%); test_lang1 45 (1.5%); novel 23 (0.8%); familiarized 14 (0.5%); Other (66 categories) 120 (4.0%); missing 2,665 (89.8%) |
| `n_1` | Number of participants in the first or only sample | median 20 [15, 30]; range 4-5,070 |
| `n_2` | Coded size of the second sample, where available | median 16 [12, 24]; range 4-96; missing 2,703 |
| `ss` | Number of participants contributing to the estimate | median 22 [16, 31]; range 4-5,070; missing 10 |
| `n_excluded_1` | Number participants excluded for any reason |  |
| `n_excluded_2` | Number participants excluded for any reason |  |
| `mean_age_months` | Mean participant age in months | median 10 [6, 18]; range 0-336; missing 4 |
| `native_lang` | Participants' native language(s) | American English 1,010 (34.0%); not reported 336 (11.3%); Canadian English 124 (4.2%); Dutch 119 (4.0%); British English 114 (3.8%); Other (57 categories) 862 (29.1%); missing 402 (13.5%) |
| `infant_type` | Development characteristic of experiment participants | typical 2,788 (94.0%); bilingual 93 (3.1%); NT 15 (0.5%); multi_dialect 14 (0.5%); multilingual 12 (0.4%); Other (13 categories) 27 (0.9%); missing 18 (0.6%) |

### Estimate and test

| Variable | Definition | Summary |
|:--|:--|:--|
| `measure` | Type of effect measure | smd 2,967 (100.0%) |
| `effect_scale` | Scale of the estimate and standard error | smd 2,967 (100.0%) |
| `b` | Effect estimate (Hedges' g) |  |
| `se` | Standard error of the effect estimate |  |
| `z` | Signed Wald z-statistic |  |
| `z_operator` | Relation of the z-value to the recorded value | = 2,967 (100.0%) |
| `es_method` | Statistics and calculation used to obtain the effect size | group_means_two 941 (31.7%); group_means_one 755 (25.4%); d_two 374 (12.6%); r_one 226 (7.6%); between 172 (5.8%); Other (7 categories) 499 (16.8%) |
| `x_1` | Mean for the first group or measurement |  |
| `x_2` | Mean for the second group or measurement, or benchmark value |  |
| `SD_1` | Standard deviation for the first group or measurement |  |
| `SD_2` | Standard deviation for the second group or measurement |  |
| `x_dif` | Mean paired difference |  |
| `t` | T-statistic for the comparison of interest as specified in participant_design |  |
| `F` | F-statistic for the comparison of interest as specified in participant_design (main effect comparing two measures) |  |
| `r` | Reported Pearson correlation used to calculate the effect |  |
| `d` | Cohen's d effect size measure |  |
| `d_var` | Cohen's d effect size variance |  |
| `corr` | Coded correlation between paired measurements |  |
| `imputed_corr` | Imputed paired correlation used in the calculation | Used in 494 (16.6%) |
