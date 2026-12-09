## Data dictionary

Each row represents a reported statistical analysis of a primary endpoint. Summaries use analysis rows from `euctr.rds`. The distribution of `n_effect_rows_per_study` uses one row per trial.

### Row and source identifiers

| Variable | Definition | Summary |
|:--|:--|:--|
| `effect_id` | Identifier for one reported analysis. It combines the EudraCT number with the endpoint and analysis identifiers or their positions in the record. |  |
| `trial_id` | EudraCT trial number without a country suffix. |  |
| `id` | Registry record used for the extracted results, including its original country suffix where present. |  |

### Study characteristics

| Variable | Definition | Summary |
|:--|:--|:--|
| `official_title` | Full trial title reported in the selected protocol. |  |
| `study_type` | EUCTR covers interventional trials of medicinal products. | INTERVENTIONAL 24,163 (100.0%) |
| `phase` | Trial phase recoded to use the same labels as ClinicalTrials.gov. | PHASE3 10,339 (42.8%); PHASE2 8,526 (35.3%); PHASE4 3,495 (14.5%); PHASE1 940 (3.9%); PHASE2/PHASE3 494 (2.0%); remaining 369 (1.5%) |
| `date` | Date the trial record was first entered in EudraCT. |  |
| `completion_date` | Date of global trial completion reported in the results. |  |
| `year` | Year of global completion or, when unavailable, year of entry. | median 2,017 [2,014, 2,020]; range 2,002-2,025 |
| `enrollment` | Trial enrolment, summed across the countries listed in the results. | median 269 [87, 646]; range 1-87,165; missing 8 |
| `efficacy` | Did the trial evaluate efficacy? | Yes 19,008 (78.7%); No 5,128 (21.2%); Information not present in EudraCT 27 (0.1%) |
| `n_effect_rows_per_study` | Number of rows (primary endpoint analyses) included for this study in the standalone file. | median 1 [1, 2]; range 1-435 |
| `randomisation_raw` | Randomisation field reported in the selected country protocol. | Yes 21,639 (89.6%); No 2,309 (9.6%); Information not present in EudraCT 215 (0.9%) |
| `allocation` | Allocation to trial arms, coded as in ClinicalTrials.gov using the EUCTR protocol and initial assignment. | RANDOMIZED 21,556 (89.2%); NON_RANDOMIZED 1,915 (7.9%); missing 692 (2.9%) |
| `randomisation` | Trial-level assessment of randomisation. BEAR.rds includes only trials with confirmed randomisation. | randomised 21,556 (89.2%); non_randomised 1,915 (7.9%); conflicting 578 (2.4%); unknown 114 (0.5%) |
| `controlled` | Whether the trial was controlled. | Yes 21,739 (90.0%); No 2,420 (10.0%); missing 4 (0.0%) |
| `open_label` | Whether the trial was open-label. | No 17,654 (73.1%); Yes 6,204 (25.7%); missing 305 (1.3%) |
| `single_blind` | Whether the trial was single-blind. | No 22,999 (95.2%); Yes 786 (3.3%); missing 378 (1.6%) |
| `double_blind` | Whether the trial was double-blind. | Yes 15,017 (62.1%); No 8,809 (36.5%); missing 337 (1.4%) |
| `parallel_group` | Whether the trial used a parallel-group design. | Yes 14,944 (61.8%); No 8,905 (36.9%); missing 314 (1.3%) |
| `cross_over` | Whether the trial used a crossover design. | No 21,785 (90.2%); Yes 2,055 (8.5%); missing 323 (1.3%) |
| `comparator_medicinal_product` | Whether the trial included another medicinal product as a comparator. | No 14,636 (60.6%); Yes 9,128 (37.8%); missing 399 (1.7%) |
| `comparator_placebo` | Whether the trial included a placebo comparator. | Yes 12,180 (50.4%); No 11,595 (48.0%); missing 388 (1.6%) |
| `comparator_other` | Whether the trial included another type of comparator. | No 20,255 (83.8%); Yes 3,486 (14.4%); missing 422 (1.7%) |

### Trial categories

| Variable | Definition | Summary |
|:--|:--|:--|
| `therapeutic_area` | Therapeutic area reported in the selected protocol. | missing 3,172 (13.1%); Diseases C - Cancer C04 2,188 (9.1%); Diseases C - Bacterial Infections and Mycoses C01 2,118 (8.8%); Diseases C - Virus Diseases C02 1,862 (7.7%); Diseases C - Respiratory Tract Diseases C08 1,764 (7.3%); remaining 13,059 (54.0%) |
| `medical_condition` | Medical conditions under investigation as described in the selected protocol. |  |
| `meddra_classification` | JSON array of reported MedDRA entries with a term. |  |
| `intervention_types_all` | Inferred intervention types across test products, separated by semicolons. | drug 12,436 (51.5%); biological 9,303 (38.5%); combination_product 865 (3.6%); biological;drug 691 (2.9%); missing 689 (2.9%); remaining 179 (0.7%) |
| `intervention_type_n` | Number of distinct intervention types inferred across test products. | median 1 [1, 1]; range 0-3 |
| `intervention_type_primary` | The first inferred type present in this order: drug, biological, genetic, combination product. | drug 13,151 (54.4%); biological 9,401 (38.9%); combination_product 865 (3.6%); missing 689 (2.9%); genetic 57 (0.2%) |
| `sponsor_names` | JSON array of distinct sponsor names reported in the selected protocol. |  |
| `sponsor_status` | JSON array of distinct commercial or non-commercial sponsor statuses. | ["Commercial"] 18,742 (77.6%); ["Non-Commercial"] 5,329 (22.1%); missing 84 (0.3%); ["Non-Commercial", "Commercial"] 7 (0.0%); ["Commercial", "Non-Commercial"] 1 (0.0%) |

### Outcome descriptors

| Variable | Definition | Summary |
|:--|:--|:--|
| `endpoint` | BEAR only includes primary endpoints. | primary 24,163 (100.0%) |
| `endpoint_title` | Title of the reported endpoint, called an outcome measure in ClinicalTrials.gov. |  |
| `endpoint_time_frame` | Reported time frame for the endpoint. |  |
| `endpoint_description` | Reported endpoint description. |  |
| `analysis_population` | Population classified from linked analysis sets and the reported analysis or endpoint description. | unresolved 19,497 (80.7%); overall 3,391 (14.0%); subgroup 1,275 (5.3%) |

### BEAR effect fields

| Variable | Definition | Summary |
|:--|:--|:--|
| `measure_class` | Effect measure classified from the reported estimate type or description. | Mean Difference 6,348 (26.3%); missing 5,362 (22.2%); Other 2,621 (10.8%); Geometric Ratio 2,249 (9.3%); Hazard Ratio 2,183 (9.0%); remaining 5,400 (22.3%) |
| `scale` | Scale of the effect size used for BEAR. | raw 17,001 (70.4%); log 7,162 (29.6%) |
| `n` | We derive the sample size of the comparison by adding the participant counts for the arms used in the comparison. We add counts only across mutually exclusive arms in one period. For one arm or analysis set, we use its reported count. | median 194 [79, 478]; range 2-84,496; missing 7,218 |
| `n_t` | Number of participants analysed in the experimental arm. | median 100 [42, 249]; range 1-42,240; missing 12,013 |
| `n_c` | Number of participants analysed in the comparator arm. | median 93 [39, 226]; range 1-42,256; missing 12,013 |
| `b` | Effect estimate on the analysis scale. |  |
| `se` | Standard error of the effect estimate calculated from a confidence interval accepted as a Wald interval. Missing for p-derived z-values. |  |
| `z` | Normal-equivalent test statistic derived from the reported confidence interval or p-value. |  |
| `z_operator` | Equality or inequality for the absolute z-value. A reported upper bound on the p-value gives a lower bound on its magnitude, and vice versa. | = 21,206 (87.8%); > 2,552 (10.6%); < 405 (1.7%) |
| `z_source` | Input used for the saved z-value. | ci 16,653 (68.9%); p 7,510 (31.1%) |

### Author-reported analysis inputs

| Variable | Definition | Summary |
|:--|:--|:--|
| `analysis_title` | Reported analysis title. |  |
| `analysis_description` | Reported analysis description. |  |
| `analysis_comment` | Comment attached to the analysis. |  |
| `analysis_type` | Registry code for the reported analysis type, including superiority, non-inferiority and equivalence. | ANALYSIS_TYPE.superiority 11,208 (46.4%); ANALYSIS_TYPE.other 5,565 (23.0%); ANALYSIS_TYPE.nonInferiority 3,640 (15.1%); missing 1,963 (8.1%); ANALYSIS_TYPE.equivalence 1,787 (7.4%) |
| `analysis_specification` | Registry code for whether the analysis was pre-specified or post hoc. | ANALYSIS_SPEC.preSpecified 23,701 (98.1%); ANALYSIS_SPEC.postHoc 459 (1.9%); missing 3 (0.0%) |
| `test_method` | Registry code for the statistical test. | HYPOTHESIS_METHOD.other 5,714 (23.6%); missing 4,379 (18.1%); HYPOTHESIS_METHOD.ancova 2,794 (11.6%); HYPOTHESIS_METHOD.mixedModel 1,825 (7.6%); HYPOTHESIS_METHOD.anova 1,609 (6.7%); remaining 7,842 (32.5%) |
| `test_method_other` | Free-text test method when provided. |  |
| `groups` | JSON array of linked groups with reporting-group ID, arm or analysis-set ID, title, description, type and endpoint participant count. |  |
| `pval_raw` | Reported p-value field before parsing. |  |
| `pval` | Numeric value parsed from the reported p-value field. |  |
| `trunc` | Reported p-value relation. | = 13,132 (54.3%); < 5,586 (23.1%); missing 4,552 (18.8%); > 465 (1.9%); ≤ 386 (1.6%); remaining 42 (0.2%) |
| `estimate` | Numeric point estimate from the reported analysis, before transformation. |  |
| `estimand` | Reported estimate type with its registry prefix removed. | other 11,032 (45.7%); missing 5,365 (22.2%); meanDiffFinal 2,653 (11.0%); hr 1,924 (8.0%); or 1,057 (4.4%); remaining 2,132 (8.8%) |
| `estimand_other` | Free-text estimate type when provided. |  |
| `lower` | Reported lower confidence limit, before transformation. |  |
| `upper` | Reported upper confidence limit, before transformation. |  |
| `level` | Reported confidence level before conversion to percent or defaulting to 95%. | 95 15,784 (65.3%); missing 5,620 (23.3%); 90 1,600 (6.6%); 97.5 421 (1.7%); 80 234 (1.0%); 60 95 (0.4%); 0.95 48 (0.2%); 99 47 (0.2%); remaining 314 (1.3%) |
| `side` | Reported confidence interval sidedness with its registry prefix removed. | twoSided 18,316 (75.8%); missing 5,606 (23.2%); oneSided 241 (1.0%) |
| `p_operator_raw` | Reported p-value relation, taken from the relation field or the value itself. Equality is assumed when neither supplies a relation. |  |
