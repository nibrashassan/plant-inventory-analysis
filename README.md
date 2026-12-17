# Plant Growth Analysis
#Nibras Hassan

R is used on this project to look at wheather the `trt2` treatment leads to heavier dried plant weight compared to the control group (`ctrl`).

## Data Source
I used the built-in `PlantGrowth` dataset in R. It comes from a published experiment by A. J. Dobson (*An Introduction to Statistical Modelling*, Chapman and Hall, 1983). The official documentation is available here:
https://stat.ethz.ch/R-manual/R-patched/library/datasets/html/PlantGrowth.html

An exported copy of the dataset is saved in `data/PlantGrowth.csv`.

## What's Inside
- `data/PlantGrowth.csv` - exported copy of the dataset
- `scripts/analysis.R` - the R code for data checks, summary stats, assumption tests, the one-tailed t-test, and charts
- `outputs/` - the saved boxplot, Q-Q plot, confidence interval chart, and t-distribution chart

## How to Run It
Open the project folder in RStudio, open `scripts/analysis.R`, and run the script. It uses `dplyr`, `ggplot2`, and `car`, and installs any missing packages automatically. Results print in the console and charts save to `outputs/`.

## Summary
After checking the data, there were no missing values, duplicates, or outliers. Both groups passed the normality and equal-variance checks, so ran a standard one-tailed t-test. 
The result showed that plants given `trt2` had a significantly greater avg. dried weight than the control group, so the null hypothesis was rejected.