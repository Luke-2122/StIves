# StIves
Mann-Whitney U tests and box plot creation for soil data taken from St Ives Estate, Bradford.

This script reads data from Excel and compares soil properties between two sites at St Ives using Mann-Whitney U tests. The two sites used were the forested site at Betty's Wood and the felled site at Lady Blantyre's Rock. Box plots are then created from the results. Significance level of α=0.05 was used.

## How to run
1. Put `soil_analysis.R` and `Soil_Lab_data.xlsx` in the same folder.
2. Install the packages once:
   `install.packages(c("readxl", "dplyr", "tidyr", "ggplot2", "readr"))`
3. In RStudio: Session → Set Working Directory → To Source File Location, then click Source.
