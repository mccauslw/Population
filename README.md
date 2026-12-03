# Population

This repository contains the current version of the research **paper** “A population choice experiment for testing axioms of stochastic discrete choice”, by William McCausland, A. A. J. Marley and Clintin Davis-Stober.

It also contains supplemenary material for the paper, including
- Data, documentation and other research materials related to the experiment described in the paper.
- **Additional reports** in PDF form describing the 32 different choice domains featured in the experiment.
- **R scripts** (`.R`) and **R Markdown files** (`.Rmd`) used to
  generate figures and tables in the paper and to build the additional reports. These use routines and data in the R package `RanCh` and simulations run in C but are otherwise self contained.

The repository includes the following key components:

### `paper/`

This folder contains source files for the paper, and graphics files for all figures.

### `experiment/`

This folder and its sub-folders contain sample screenshots for each domain, miscellaneous documents related to the experimental design and graphics used in the experiment.

### `domains/`

This folder contains, for each choice domain, a document describing the domain, a sample screenshot from the domain, a table of count and proportions data from the experiment, and a data visualization device for displaying choice proportions from menus of size two and three.

### `documents/`

This folder contains ethics approval and participant consent documents, a document describing recruitment and compensation procedures, and a document providing a complete list of comments left by participants in the experiment.

### `R/`

This folder contains R code necessary to create the figures and tables used in the paper and to generate other documents in this repository.

### `Rmarkdown/`

This folder contains R markdown code used to create some documents in this repository.

### `data/`

This folder contains raw data from the experiment.

## Downloading and using the project

To use this project locally, either clone the GitHub repository:

git clone https://github.com/mccauslw/Population.git

or download it as a ZIP archive by selecting Code → Download ZIP on the GitHub repository page and extracting its contents.

Open Population.Rproj in RStudio. All paths in the R code are specified relative to the project root using the here package.

Running the code may require the RanCh R package and other R packages or projects. These dependencies must be installed or downloaded separately, as appropriate.

The R package RanCh can be installed as follows.

``` r
install.packages("pak")
pak::pak("mccauslw/RanCh")
```

### Document with preliminary tables and graphics

- Files population_tables_preliminary.\[Rmd, pdf\] are source and pdf
  for this document.

Title of this document is “Tables for my own interest, population
experiment”. Prior specification 0 is an umbrella prior suitable for
importance sampling.

Tables are

    - Prior specifications, with a0, b0, aA, bA and moments of alpha and lambda.
    - Figures showing implied densities of al0, alA and alpha and lambda.
    - B1, Be1, B2, Be2, B3, Be3
    - wstuP, wstuPe, similar for mst, sst, ti (post probs (with nse) for “uniform” model)
    - wstsP, wstsPe, etc. Same probabilities for “simple” model
    - regsP, regsPe, similar for ru, mul (post probs, multi-choice axioms, simple model)
    - wstub, wstube, similar for mst, sst, ti (log BFs and errors, uniform model)
    - wstsb, wstsbe, similar for mst, sst, ti (same, simple model)
    - Mean and numerical standard error of alpha for models 1, 2, 3, simple and uniform model
    - Same for lambda
    - Quantiles for alpha, simple model
    - Quantiles for lambda, simple model
    - wstb1, wstb2, wstb3, wstub, wstube, wstsb, wstsbe (BF for various models)
    - similar tables for other axioms
    - wstP1, wstP2, wstP3, wstuP, wstuPe, wstsP, wstsPe (Post probs for various models)
    - similar tables for other axioms

### Other R Code

- `population.R` takes as input raw simulation files in
  ~/Results/RCM_population Writes in
  ~/Dropbox/\_Population/Tables/population.txt\`

- `dma_tables.RData` contains R data with simulation summaries

- `make_tibbles.R` uses ~/Results/RCM_population tables to create tibble
  dma_array for dma_tables.RData

- `Simplex.R` has functions for barycentric plots

### Population_study_data folder

- Original data, feedback files, `RCM_population.c`, simplex figures

### Reproducibility Notes

To reproduce results in the paper and supplementary materials

1.  Install and load the devtools package if necessary, then install and
    load the RanCh package and this (\`SMCRandomPref’) repository. This
    needs to be done only once.

``` r
install.packages("devtools")
library(devtools)
install_github("mccauslw/RanCh")
install_github("mccauslw/SMCRandomPref")
```

2.  Load the RanCh package.

``` r
library(RanCh)
```

3.  Run the …script `/R/create_docs_figures_tables.R` in this
    repository. This performs sequential Marlo Carlo simulation for all
    choice domains, generates the figures and tables of the paper and
    generates the additional reports.

Notes:

- All documents are **prebuilt** and tracked via GitHub. Following these
  steps is only necessary to reproduce the results.
- The simulation seed is set in `/R/create_docs_figures_tables.R` so
  that results can be reproduced exactly. Change the seed to another
  value for fresh simulations.
- File paths are relative to the project root, and the
  [`here`](https://CRAN.R-project.org/package=here) package is used when
  applicable.

------------------------------------------------------------------------

### ✉ Contact

For questions or suggestions, feel free to reach out via [GitHub
Issues](https://github.com/mccauslw/SMCRandomPref/issues) or email me
directly at <william.j.mccausland@umontreal.ca>

------------------------------------------------------------------------

*Last updated: November 13, 2026*
