# CST4351 coursework: knowledge discovery in the UK electric vehicle market

R code for my CST4351 (Middlesex University) report on the EV Database dataset of 198 electric car models on sale in the UK.

## Files

| File | Report section | What it does |
| --- | --- | --- |
| `section1_data_preparation.R` | 1 | Data checks and cleaning (198 rows down to 197 models), Tables 1 to 3 and the observations |
| `section2_visualisation.R` | 2 | Figures 1 to 5: distributions, PCA market map, k-means segments, range against battery, price drivers |
| `section4_knowledge_structures.R` | 4 and 5 | Equal-frequency bands, mutual information and value of information, formal concept analysis (fcaR), the concept sub-lattice, exact implications and association rules (arules) |

## How to run

1. Put `ev-data.csv` (the module dataset) in the same folder as the scripts.
2. Change the `setwd()` line at the top of each script to that folder.
3. Run the scripts in order: section 1, then section 2, then section 4. Each one reads the `.rds` file saved by the one before.

Section 2 uses the `cluster` package. Section 4 uses `infotheo`, `arules` and `fcaR`.

Each script writes its numbers to a `results_section*.txt` file and its charts to a `figures` folder.
