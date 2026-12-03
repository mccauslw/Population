# R

This folder contains the following R code source files

- `asy_dom.R` creates the Latex code `paper/tables/asy_dom_table.tex` for Table 3 of the paper. This table gives tests for asymmetric dominance effects in the Latitude domain of the experiment.
- `design_patterns.R` creates the figure `paper/figures/design_patterns.pdf` for Figure 4 of the paper. The figure illustrates how some configurations of items are designed to be conducive to context effects.
- `make_figures.R` creates figures `paper/figures/binary_BF.pdf` and `paper/figures/multiple_BF.pdf`. The latter is Figure 2 of the paper and the former is no longer included in the paper. The code uses simulation summary data in `data/dma_tables.RData`.
- `make_documents.R` creates the domain-specific files in the `domains/` folder and the `Participant_feedback.pdf` file in the `documents/` folder,
- `make_tables.R` creates tables `paper/tables/alpha_q_table.tex`, `paper/tables/lambda_q_table.tex` and `paper/tables/bin_table.tex`, three tables that are not longer in the paper. It creates `paper/tables/latitude_table.tex`, which is Table 1 in the paper. The paper gives choice count and proportions data for the Latitude domain.
- `make_tibbles.R` creates an intermediate R table `data/dma_tables.RData`, in the form of a tibble. This table is used in `make_figures.R`.

The following R code source files are present and obsolete

- `population_read.R`
- `population_robust.R`
- `population.R` creates simulation/poplulation.txt
