# euctr

- Rows: 24,163
- Columns: 66

## Variable type: character

|Variable                     | Missing| Unique| Empty|Common                                                                                       |
|:----------------------------|-------:|------:|-----:|:--------------------------------------------------------------------------------------------|
|trial_id                     |       0|   8775|     0|                                                                                             |
|id                           |       0|   8775|     0|                                                                                             |
|effect_id                    |       0|  24163|     0|                                                                                             |
|endpoint_title               |       0|  11702|     0|                                                                                             |
|endpoint_time_frame          |       0|   7747|     0|                                                                                             |
|endpoint_description         |    3333|   9774|     0|                                                                                             |
|analysis_title               |       0|  13725|     0|                                                                                             |
|analysis_description         |    9319|   9767|     0|                                                                                             |
|analysis_comment             |   15580|   4254|     0|                                                                                             |
|analysis_type                |    1963|      4|     0|ANALYSIS_TYPE.superiorit…: 11208; ANALYSIS_TYPE.other: 5565; ANALYSIS_TYPE.nonInferio…: 3640 |
|analysis_specification       |       3|      2|     0|ANALYSIS_SPEC.preSpecifi…: 23701; ANALYSIS_SPEC.postHoc: 459                                 |
|test_method                  |    4379|     19|     0|                                                                                             |
|test_method_other            |   18449|   1288|     0|                                                                                             |
|trunc                        |    4552|      5|     0|=: 13132; &lt;: 5586; &gt;: 465                                                              |
|estimand                     |    5365|     14|     0|                                                                                             |
|estimand_other               |   13128|   1463|     0|                                                                                             |
|side                         |    5606|      2|     0|twoSided: 18316; oneSided: 241                                                               |
|groups                       |       4|  19036|     0|                                                                                             |
|pval_raw                     |    5443|   3987|     0|                                                                                             |
|p_operator_raw               |       0|      5|     0|=: 17684; &lt;: 5586; &gt;: 465                                                              |
|analysis_population          |       0|      3|     0|unresolved: 19497; overall: 3391; subgroup: 1275                                             |
|measure_class                |    5362|     12|     0|                                                                                             |
|scale                        |       0|      2|     0|raw: 17001; log: 7162                                                                        |
|z_source                     |       0|      2|     0|ci: 16653; p: 7510                                                                           |
|z_operator                   |       0|      3|     0|=: 21206; &gt;: 2552; &lt;: 405                                                              |
|randomisation_raw            |       0|      3|     0|Yes: 21639; No: 2309; Information not present …: 215                                         |
|efficacy                     |       0|      3|     0|Yes: 19008; No: 5128; Information not present …: 27                                          |
|official_title               |      36|   8664|     0|                                                                                             |
|sponsor_names                |      57|   3532|     0|                                                                                             |
|sponsor_status               |      84|      4|     0|["Commercial"]: 18742; ["Non-Commercial"]: 5329; ["Non-Commercial", "Comm…: 7                |
|therapeutic_area             |    3172|     53|     0|                                                                                             |
|medical_condition            |     141|   6395|     0|                                                                                             |
|meddra_classification        |    5025|   4896|     0|                                                                                             |
|controlled                   |       4|      2|     0|Yes: 21739; No: 2420                                                                         |
|open_label                   |     305|      2|     0|                                                                                             |
|single_blind                 |     378|      2|     0|No: 22999; Yes: 786                                                                          |
|double_blind                 |     337|      2|     0|Yes: 15017; No: 8809                                                                         |
|parallel_group               |     314|      2|     0|Yes: 14944; No: 8905                                                                         |
|cross_over                   |     323|      2|     0|No: 21785; Yes: 2055                                                                         |
|comparator_medicinal_product |     399|      2|     0|No: 14636; Yes: 9128                                                                         |
|comparator_placebo           |     388|      2|     0|Yes: 12180; No: 11595                                                                        |
|comparator_other             |     422|      2|     0|No: 20255; Yes: 3486                                                                         |
|intervention_types_all       |     689|     11|     0|                                                                                             |
|intervention_type_primary    |     689|      4|     0|drug: 13151; biological: 9401; combination_product: 865                                      |
|randomisation                |       0|      4|     0|randomised: 21556; non_randomised: 1915; conflicting: 578                                    |
|study_type                   |       0|      1|     0|INTERVENTIONAL: 24163                                                                        |
|allocation                   |     692|      2|     0|RANDOMIZED: 21556; NON_RANDOMIZED: 1915                                                      |
|phase                        |      63|      6|     0|PHASE3: 10339; PHASE2: 8526; PHASE4: 3495                                                    |
|endpoint                     |       0|      1|     0|primary: 24163                                                                               |

## Variable type: numeric

|Variable                | Missing|   Mean|     SD|       Min|    Max| +Inf|Hist  |
|:-----------------------|-------:|------:|------:|---------:|------:|----:|:-----|
|pval                    |    5443|  5.574|  730.9|         0|  1e+05|    0|▇▁▁▁▁ |
|estimate                |    6227|  34.78|   3623|    -63420| 473600|    0|▇▁▁▁▁ |
|lower                   |    5991| -244.7|  15340|    -1e+06| 467000|    0|▁▁▁▇▁ |
|upper                   |    6006|    397|  17150|     -2716|  1e+06|    0|▇▁▁▁▁ |
|level                   |    5620|  93.96|   6.45|         0|   99.9|    0|▁▁▁▁▇ |
|n                       |    7218|  546.8|   1691|         2|  84500|    0|▇▁▁▁▁ |
|n_t                     |   12013|  304.8|  980.3|         1|  42240|    0|▇▁▁▁▁ |
|n_c                     |   12013|  276.4|    903|         1|  42260|    0|▇▁▁▁▁ |
|b                       |    6312|  31.23|   3632|    -63420| 473600|    0|▇▁▁▁▁ |
|se                      |    7510|  30.03|  901.2| 0.0001108|  65740|    0|▇▁▁▁▁ |
|z                       |       0|  2.401|  89.94|    -61.95|  13770|   70|▇▁▁▁▁ |
|enrollment              |       8|  816.7|   2500|         1|  87160|    0|▇▁▁▁▁ |
|intervention_type_n     |       0|  1.005| 0.2498|         0|      3|    0|▁▇▁▁▁ |
|year                    |       0|   2017|  4.216|      2002|   2025|    0|▁▂▅▇▅ |
|n_effect_rows_per_study |       0|  22.48|  62.38|         1|    435|    0|▇▁▁▁▁ |

## Variable type: date

|Variable        | Missing|        Min|        Max|
|:---------------|-------:|----------:|----------:|
|date            |       0| 2004-06-18| 2025-07-18|
|completion_date |     225| 2002-05-15| 2025-11-12|

