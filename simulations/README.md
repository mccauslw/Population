# Simulations

This folder contains Monte Carlo simulation files generated using C code, and two files containing intermediate results that are used to create figures and tables.
The two intermediate files allow most of the computation involved in figure and table creation to be done infrequently.
Code for generating figures and tables can then quickly do so using the intermediate files directly.
This facilitates a convenient workflow for generating figures and tables.

- `dma_tables.RData`, created by `R/make_tibbles.R`. Code, in `R/make_figures.R` creates figures using the intermediate results in `dma_tables.RData`.
- `population.txt`, created by `R/population.R`. Code in `R/make_tables.R` creates tables using the intermediate results in `population.txt`.
