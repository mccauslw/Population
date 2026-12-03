# Data

This folder contains data from the experiment.
The files are

- `Experimental_Data_Final_n1042.xlsx`, the raw experimental data provided by the Centre for the Study of Choice, who ran the experiment,
- `Experimental_Data_Final_n1042.csv`, the same raw data in human readable CSV (Comma Separated Values) format,
- `feedback.txt`, a text file containing all participant comments fitting on a single line,
- `feedback2.txt`, a text file containing all multi-line participant comments.
- `experiment_data_read.R`, an obsolete R source code file that was used to generate the C source code file 'RCM_population.c` directly from the raw data. Included as a matter of record. Running it is not recommended as it has side effects.
- `RCM_population.c`, a C source code file that hardwires the experimental count data into a C object.

The excel data file includes a table of raw data, a data dictionary explaining the variable name at the head of each column, and a table of codes and values.

The raw data can be loaded into R using one of the following commands
```r
data_csv <- read.csv("Experimental_Data_Final_n1042.csv") # returns a data frame
data_xlxs <- read_excel("Experimental_Data_Final_n1042.xlsx")  # returns a tibble
```
