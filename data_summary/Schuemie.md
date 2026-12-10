# Schuemie

- Rows: 12,467
- Columns: 28

## Variable type: character

|Variable     | Missing| Unique| Empty|Common               |
|:------------|-------:|------:|-----:|:--------------------|
|studyid      |       0|   4969|     0|                     |
|pmid         |       0|   4969|     0|                     |
|authors      |       0|   4887|     0|                     |
|title        |       0|   4968|     0|                     |
|journal      |       0|    912|     0|                     |
|source_url   |       0|   4969|     0|                     |
|method       |       0|      1|     0|observational: 12467 |
|measure      |       0|      1|     0|ratio: 12467         |
|effect_scale |       0|      1|     0|log: 12467           |
|z_source     |    1040|      2|     0|ci: 10288; p: 1139   |
|z_operator   |    1040|      1|     0|=: 11427             |

## Variable type: logical

|Variable                | Missing|  TRUE| FALSE|
|:-----------------------|-------:|-----:|-----:|
|source_significant      |       0| 10353|  2114|
|significant_small_bias  |       0|  4761|  7706|
|significant_medium_bias |       0|  4157|  8310|
|significant_large_bias  |       0|  1775| 10692|

## Variable type: numeric

|Variable      | Missing|    Mean|     SD|       Min|   Max| +Inf|Hist  |
|:-------------|-------:|-------:|------:|---------:|-----:|----:|:-----|
|estimate_id   |       0|    6236|   3599|         3| 12470|    0|▇▇▇▇▇ |
|year          |       0|    2008|  2.797|      2002|  2012|    0|▅▅▇▇▇ |
|ratio         |       0|   2.603|  5.656|     0.001| 249.2|    0|▇▁▁▁▁ |
|p             |    9424| 0.05539| 0.1555|         0|  0.99|    0|▇▁▁▁▁ |
|ci_lower      |    1122|   1.401|  2.607|         0| 107.3|    0|▇▁▁▁▁ |
|ci_upper      |    1122|   7.026|   31.7|      0.02| 983.1|    0|▇▁▁▁▁ |
|b             |       0|  0.4409| 0.9156|    -6.908| 5.518|    0|▁▁▇▅▁ |
|se            |    2179|  0.2389| 0.2181| 0.0005042| 1.689|    0|▇▂▁▁▁ |
|z             |    1040|   2.843|  14.08|    -72.08| 963.7|    0|▇▁▁▁▁ |
|source_se     |       0|  0.2419|  0.294|    -2.082| 13.42|   10|▇▁▁▁▁ |
|p_small_bias  |       0|  0.2275| 0.2765| 7.503e-79|     1|    0|▇▂▁▁▁ |
|p_medium_bias |       0|  0.2726| 0.2956| 6.089e-71|     1|    0|▇▂▂▁▁ |
|p_large_bias  |       0|  0.4089| 0.3087| 5.742e-20|     1|    0|▇▅▃▃▃ |

