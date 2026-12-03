# Population

This repository contains the current version of the **research paper** “A choice experiment for testing stochastic discrete choice conditions”, by William J. McCausland, A. A. J. Marley and Clintin P. Davis-Stober.

It also contains **supplementary material** for the paper, including
- Data, documentation and other research materials related to the experiment described in the paper.
- **Additional reports** in PDF form describing the 32 different choice domains featured in the experiment.
- **R scripts** (`.R`) and **R Markdown files** (`.Rmd`) used to
  generate figures and tables in the paper and to build the additional reports. These use routines and data in the R package [`RanCh`](https://github.com/mccauslw/RanCh), other publicly available R packages, and Markov chain Monte Carlo simulations produced by C code, but are otherwise self contained.

All documents are **prebuilt** and tracked via GitHub. There is no need to run any code unless one wants to reproduce the results.
File paths are relative to the project root, and the
[`here`](https://CRAN.R-project.org/package=here) package is used for portability.

The repository includes the following key components:

### `paper/`

This folder contains LaTeX source files for generating the paper, and graphics files for all figures.

### `experiment/`

This folder and its subfolders contain sample screenshots for each domain, miscellaneous documents related to the experimental design and graphics presented to participants in the experiment.

### `domains/`

This folder contains, for each choice domain, a document describing the domain, a sample screenshot from the domain, a table of choice counts and proportions from the experiment, and a figure displaying choice proportions from menus of size two and three.

### `documents/`

This folder contains ethics approval and participant consent documents, a document describing recruitment and compensation procedures, and a document providing a complete list of comments left by participants in the experiment.

### `R/`

This folder contains R code necessary to create the figures and tables used in the paper and to generate many of the other documents in this repository.

### `Rmarkdown/`

This folder contains R Markdown code used to generate many of the documents in this repository. This code is not self contained. Rather, it is used by code in the `R/` folder.

### `data/`

This folder contains an excel file with raw data from the experiment and a data dictionary explaining variable names.
It also contains some miscellaneous data-related files.

### `simulations/`

This folder contains Markov chain Monte Carlo simulation files generated using C code, and two files with intermediate results used to create figures and tables.

### `misc/`

This folder contains obsolete files that may or may not be useful in the future.

## Downloading and using the project

To use this project locally, either clone the GitHub repository:

```bash
git clone https://github.com/mccauslw/Population.git
```

or download it as a ZIP archive by selecting Code → Download ZIP on the GitHub repository page and extracting its contents.

Open `Population.Rproj` in RStudio.

Running some of the code requires the `RanCh` R package and other R packages or projects. These dependencies must be installed or downloaded separately, as appropriate.

The R package RanCh can be installed as follows.

``` r
install.packages("pak")
pak::pak("mccauslw/RanCh")
```

Then it can be loaded as follows.

``` r
library(RanCh)
```

------------------------------------------------------------------------

### ✉ Contact

For questions or suggestions, feel free to reach out via [GitHub
Issues](https://github.com/mccauslw/SMCRandomPref/issues) or email me
directly at <william.j.mccausland@umontreal.ca>

------------------------------------------------------------------------

*Last updated: December 3, 2026*
