# Vehicle Weight and City Fuel Economy

**STAT 378 data analysis project · Shubh Jha**

How does vehicle weight relate to city-cycle fuel economy after accounting for other vehicle characteristics? This project uses the UCI Auto MPG dataset and ordinary least squares in R to estimate that relationship.

[Read the full report (PDF)](Shubh_Jha_STAT378_DataReport.pdf)

## Key finding

An additional **1,000 lb** was associated with **14.6% lower geometric mean city MPG**, holding horsepower, model year, origin, cylinder group, and acceleration time fixed. The 95% confidence interval ranged from **10.9% to 18.1% lower MPG**. The estimate was **15.2% lower MPG** in a sensitivity refit that omitted six flagged observations. These estimates describe an adjusted association in the historical sample.

## Data and methods

- The dataset contains 398 vehicle records from model years 1970–1982. Six records lack horsepower, leaving 392 complete cases.
- The analysis uses scatterplots and correlations, then compares candidate regressions using partial F-tests, AIC, and BIC. The final model uses log MPG and includes squared terms for horsepower and model year.
- Residual plots compare the raw and log response scales. Studentized residuals, leverage, and Cook’s distance guide the sensitivity check.

## Files

| File | Contents |
| --- | --- |
| [STAT_378_AUTOMPG_RCode.R](STAT_378_AUTOMPG_RCode.R) | R analysis script |
| [Shubh_Jha_STAT378_DataReport.pdf](Shubh_Jha_STAT378_DataReport.pdf) | Report with model results and diagnostic plots |
| [auto-mpg.data](auto-mpg.data) | UCI Auto MPG observations |
| [auto-mpg.names](auto-mpg.names) | Dataset documentation and variable descriptions |

## Run the analysis

Keep the script, dataset, and data dictionary in the same folder. In RStudio, set the working directory to that folder, open the script, and click **Source**. The analysis uses base R.

From a terminal already open in the repository folder, you can also run:

```bash
Rscript STAT_378_AUTOMPG_RCode.R
```

## Dataset attribution

Quinlan, R. (1993). [*Auto MPG*](https://doi.org/10.24432/C5859H). UCI Machine Learning Repository. The dataset is distributed under the [Creative Commons Attribution 4.0 International license](https://creativecommons.org/licenses/by/4.0/).
