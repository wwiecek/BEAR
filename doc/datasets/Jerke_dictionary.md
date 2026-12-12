## Data dictionary

Each row is one extracted test. Summaries count tests.

### Article

| Variable | Definition | Summary |
|:--|:--|:--|
| `studyid` | Article identifier |  |
| `title` | Article title |  |
| `authors` | Article authors |  |
| `year` | Publication year | median 2,007 [1,998, 2,014]; range 1,961-2,018 |

### Test

| Variable | Definition | Summary |
|:--|:--|:--|
| `ss` | Sample size | median 1,558 [247, 10,444]; range 4-36,234,249; missing 336 |
| `df` | Degrees of freedom | median 1,516 [218, 10,128]; range 2-36,234,249; missing 140 |
| `test_sides` | Number of sides in the test | 2 13,451 (97.9%); 1 285 (2.1%) |
| `p` | P-value |  |
| `z` | Absolute z-value supplied by the authors |  |
| `z_operator` | Comparison operator for the absolute z-value |  |
