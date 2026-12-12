
# Benchmarks of Empirical Accuracy in Research

> **BEAR v3 is available**
>
> Four new datasets, updated clinical trial data, standardised fields
> for effect measures, methods and scales, and more detailed
> documentation.
>
> [Download
> `BEAR.rds`](https://github.com/wwiecek/BEAR/releases/download/v3/BEAR.rds)
> · [Release notes](NEWS.md)

BEAR is a meta-database containing z values, effect sizes and standard
errors from existing databases in various scientific disciplines. It
doesn’t contribute any new data, but repackages and merges what’s
publicly available in a manner which we hope is maximally user-friendly.
Our intention is to help researchers interested in issues of
replication, exchangeability, meta-analysis etc. etc. The combined
dataset uses a subset of the estimates available in the individual
files.

This package includes our entire workflow (in R), documentation,
results, and optional modelling of empirical research.

- **Website:** <https://witold.xyz/BEAR/>
- If you want to do more data work with individual datasets, see
  *Downloading BEAR data* below.
- To re-run code in this repo, including (optional) models, see
  `main.R`.

![](doc/img/bear_banner.png)

# Datasets included in BEAR

References, details of data availability and processing, links to raw
data, and short descriptions of each dataset are in [the dataset
documentation](https://witold.xyz/BEAR/datasets.html).

Here is a short summary of what’s included in BEAR:

### Databases

| Dataset | Domain | Values | Meta-analyses | Studies | Values/study | Significant |
|:---|:---|---:|---:|---:|---:|---:|
| Cochrane\* | medicine & health | 33,507 | 5,529 | 26,095 | 1.3 | 33.2% |
| EUDRA | clinical trials | 17,393 | \- | 7,844 | 2.2 | 42.0% |
| MetaLab | developmental psychology | 2,967 | 32 | 702 | 4.2 | 47.1% |
| Metapsy | psychotherapy | 4,395 | 20 | 1,494 | 2.9 | 48.4% |
| Nuijten et al | intelligence | 2,439 | \- | 1,913 | 1.3 | 52.9% |
| What Works Clearing. | education | 7,080 | \- | 1,402 | 5.0 | 34.2% |
| clinicaltrials.gov | clinical trials | 66,639 | \- | 25,206 | 2.6 | 39.1% |
| psymetadata | psychology | 8,514 | \- | 721 | 11.8 | 35.8% |

### Metascience datasets

| Dataset | Domain | Values | Meta-analyses | Studies | Values/study | Significant |
|:---|:---|---:|---:|---:|---:|---:|
| Arel-Bundock et al | political science | 16,649 | 351 | 2,252 | 7.4 | 46.7% |
| Askarov et al | economics | 21,408 | 352 | 1,913 | 11.2 | 52.0% |
| Bartos et al | exercise | 2,239 | 215 | 2,239 | 1.0 | 26.3% |
| Brodeur et al | economics | 15,917 | \- | 328 | 48.5 | 35.7% |
| Costello and Fox | ecology & evolution | 88,218 | 466 | 12,927 | 6.8 | 41.9% |
| Jerke et al | economics | 13,451 | \- | 580 | 23.2 | 56.0% |
| Lang | economics | 3,885 | \- | 730 | 5.3 | 57.6% |
| Lortie-Forgues and Inglis | education | 271 | \- | 141 | 1.9 | 24.0% |
| SCORE | social & behavioural sciences | 1,942 | \- | 159 | 12.2 | 74.9% |
| Sladekova et al | psychology | 2,758 | 70 | 1,072 | 2.6 | 53.0% |
| Szucs and Ioannidis | cognitive neuroscience | 16,887 | \- | 2,261 | 7.5 | 62.0% |
| Yang et al | ecology & evolution | 17,638 | 87 | 3,796 | 4.6 | 41.7% |

### PubMed/Medline scraped data

| Dataset | Domain | Values | Meta-analyses | Studies | Values/study | Significant |
|:---|:---|---:|---:|---:|---:|---:|
| Barnett and Wren\* | biomedicine | 50,000 | \- | 50,000 | 1.0 | 82.8% |
| Chavalarias et al\* | biomedicine | 50,000 | \- | 50,000 | 1.0 | 63.1% |
| Head et al\* | biomedicine | 50,000 | \- | 50,000 | 1.0 | 59.8% |
| Jager and Leek | biomedicine | 15,653 | \- | 5,322 | 2.9 | 77.7% |
| Schuemie et al | biomedicine | 11,427 | \- | 4,776 | 2.4 | 83.4% |

*Main file `BEAR.rds` makes available a smaller analysis subset.
Additional data are available in the `data/` folder: 416k studies for
Barnett and Wren, 1.9mln studies for Chavalarias et al, 90k studies in
6.6k reviews for Cochrane, and 219k studies for Head et al.*

The table groups datasets by broad source family. A separate workflow
classification used below distinguishes curated datasets of single
studies, curated sets of meta-analyses (i.e. with additional `metaid`
grouping column), and large-scale scraped datasets from PubMed/Medline.
Additional groupings such as trial phase are available within some
datasets.

The [replication archive](replications/) contains the matched datasets,
processing scripts and fitted mixtures for OSC, Many Labs 2 and SCORE.

| Category | Datasets | Studies | Meta-analyses |  Values | Significant |
|:---------|---------:|--------:|--------------:|--------:|------------:|
| curated  |       10 |  39,372 |               | 151,979 |       43.6% |
| meta     |       10 |  54,403 |         7,122 | 192,218 |       42.2% |
| scrape   |        5 | 160,098 |               | 177,080 |       70.3% |

# Downloading BEAR data

\*\* (1) If you only want to grab data\*\*, head to the GitHub Releases
page and grab `BEAR.rds` [at this
link](https://github.com/wwiecek/BEAR/releases). Alternatively, in
command line do

    curl -L -o BEAR.rds https://github.com/wwiecek/BEAR/releases/download/v3/BEAR.rds

\*\* (2) I want to re-generate BEAR.rds or work with inidivual
datasets\*\*

You can also re-generate that file yourself. To work with individual
datasets or to do more manipulation of inputs, you need to take an
additional step. After cloning this repo (which only includes code and
outputs), you need to grab a “submodule” repo that has contents of
`data/` folder. In command line you will need:

    git clone https://github.com/wwiecek/BEAR
    cd BEAR
    curl -L -o BEAR.rds https://github.com/wwiecek/BEAR/releases/download/v3/BEAR.rds
    git submodule update --init --recursive --depth 1

That will download about 100 MB of latest versions of individual
datasets. In other words, downloading all of the input data files is
opt-in rather than part of this repo, to keep the repo size minimal.

\*\* (3) If you want to look at version control for BEAR datasets\*\* in
the last line do

    git submodule update --init --recursive

instead. This will download full version control of BEAR datasets.

\*\* (4) If you want to re-derive each of the datasets yourself\*\*, you
can see all of data processing done for individual datasets in
`process/`. For many datasets there is nil processing done by us, but
for some there are extensive scripts to download and clean up data.

Once datasets are present in `data/`, `BEAR.rds` is stiched together in
script `workflow/build_bear.R` which does some of the processing
described in [the dataset
documentation](https://witold.xyz/BEAR/datasets.html).

# Modelling datasets using mixture models

Once `BEAR.rds` exists, you may choose to fit our preferred mixture
models to the sets of z-values. These models are described in the
accompanying paper: [A Statistical Case for Qualified Scientific
Optimism](https://sites.stat.columbia.edu/gelman/research/unpublished/A_statistical_case_for_qualified_scientific_optimism.pdf).

Before fitting models, we first do minimal postprocess
(`workflow/postprocess.R`):

- Add number of observations in each study and number of studies in each
  meta-analysis
- Add study weights as 1 / (N values reported in that study)
- For large datasets, thin out the dataset to 50,000 rows, preferring
  one z-value per paper
- Truncate very large z values (z \> 20) and replace “z = 0” statements
  with “z \< 0.5” (z=0 would not work when fitting mixtures)

In `workflow/fit_mixtures.R` we create a fit for each of the datasets,
saved in `mixtures/`. This can take a few minutes per dataset. We
include the up-to-date results in the repo.

We calculate summaries for each dataset (e.g. probablity of
significance, replication, correct sign) in `workflow/calculate_psr.R`

# Results of mixture modelling

| dataset                     | omega |  PoS | PoS_80 | replication | sign |
|:----------------------------|------:|-----:|-------:|------------:|-----:|
| Sladekova et al             |  0.82 | 0.54 |   0.40 |        0.52 | 0.86 |
| Nuijten et al               |  0.85 | 0.48 |   0.29 |        0.47 | 0.88 |
| Askarov et al               |  0.70 | 0.48 |   0.29 |        0.46 | 0.88 |
| SCORE                       |  0.12 | 0.47 |   0.27 |        0.45 | 0.88 |
| Jerke et al                 |  0.43 | 0.46 |   0.27 |        0.45 | 0.87 |
| Metapsy                     |  0.73 | 0.43 |   0.22 |        0.41 | 0.87 |
| Lang                        |  0.24 | 0.42 |   0.23 |        0.41 | 0.86 |
| Arel-Bundock et al          |  0.64 | 0.40 |   0.20 |        0.38 | 0.85 |
| Costello and Fox            |  0.74 | 0.39 |   0.24 |        0.37 | 0.79 |
| Yang et al                  |  0.73 | 0.37 |   0.22 |        0.35 | 0.78 |
| Szucs and Ioannidis         |  0.35 | 0.35 |   0.14 |        0.33 | 0.84 |
| MetaLab                     |  0.48 | 0.34 |   0.13 |        0.32 | 0.83 |
| What Works Clearing.        |  0.92 | 0.34 |   0.18 |        0.32 | 0.77 |
| psymetadata                 |  0.66 | 0.32 |   0.20 |        0.30 | 0.72 |
| Brodeur et al               |  0.67 | 0.32 |   0.14 |        0.30 | 0.82 |
| clinicaltrials.gov + EU CTR |  0.51 | 0.30 |   0.18 |        0.28 | 0.78 |
| Cochrane                    |  0.82 | 0.28 |   0.12 |        0.26 | 0.77 |
| Bartos et al                |  0.81 | 0.23 |   0.08 |        0.20 | 0.74 |
| Lortie-Forgues and Inglis   |  0.42 | 0.12 |   0.02 |        0.09 | 0.67 |
| Chavalarias et al           |  0.15 | 0.52 |   0.32 |        0.50 | 0.89 |
| Head et al                  |  0.24 | 0.46 |   0.26 |        0.44 | 0.87 |
| Jager and Leek              |  0.18 | 0.45 |   0.25 |        0.44 | 0.87 |
| Schuemie et al              |  0.12 | 0.36 |   0.17 |        0.35 | 0.84 |
| Barnett and Wren            |  0.08 | 0.30 |   0.11 |        0.28 | 0.81 |

`omega` is relative publication probability based on crossing of the
\|z\|=1.96 threshold; `PoS` is probability of significance (assurance)
and `PoS_80` is proportion of studies that reach 80% power;
`replication` and `sign` probabilities are described in accompanying
paper.
