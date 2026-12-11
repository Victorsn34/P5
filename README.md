# Gaussian Linear Models and House Prices in Horsens

This project explores the theory and practice of Gaussian linear models, with a focus on statistical inference and multiple linear regression. The empirical analysis applies these methods to house-sale data for villas in Horsens, Denmark.

## Project overview

The project introduces maximum likelihood estimation, confidence intervals, hypothesis testing, and the assumptions of Gaussian linear models. It also covers model assessment using residual analysis, leverage, and Cook's distance.

The analysis code prepares the supplied housing data, fits and assesses multiple linear regression models, and progressively compares alternative explanatory variables and functional forms. It also joins annual macroeconomic indicators to the housing observations to examine whether they add explanatory value. The repository contains analysis code and input files; it does not prescribe a single final model or report numerical conclusions.

## Repository contents

| File | Description |
| --- | --- |
| `Application.R` | Main analysis: prepares the Horsens villa data, explores sale prices, fits log-price models, checks assumptions and influential observations, compares model specifications, and incorporates macroeconomic indicators. |
| `test.R` | Compares level and logarithmic functional forms for house age and plot area using AIC and R-squared measures. Run after the objects from `Application.R` have been created. |
| `F_test.py` | Creates a 3D illustration of orthogonal projection onto a linear-model space. It is a visualization script, not an implementation of a statistical F-test. |
| `Homedata.Rda` | R data file loaded by `Application.R`; the script expects it to contain the `homedata` object. |
| `indikatorer.xlsx` | Annual macroeconomic indicators used by the main analysis. |
| `LektionVIII.pdf`, `nferential Statistics for Linear Models; 2026. Course notes.pdf` | Supplementary course material. |

## Requirements

- **R** and the R packages `tidyverse`, `ggrepel`, `broom`, `ggcorrplot`, `car`, and `readxl`.
- **Python** and the packages `numpy` and `matplotlib` for `F_test.py`.

Install the R packages from an R console with:

```r
install.packages(c("tidyverse", "ggrepel", "broom", "ggcorrplot", "car", "readxl"))
```

Install the Python packages with:

```bash
python -m pip install numpy matplotlib
```

## Running the analysis

Run the R scripts from the repository root so their relative paths to the input files resolve. In R or RStudio:

```r
library(readxl)
source("Application.R")
```

`Application.R` creates the cleaned data and model objects, diagnostic plots, confidence-interval and model-comparison tables, and the macroeconomic model. To run the functional-form comparison after the main script:

```r
source("test.R")
```

To display the projection illustration:

```bash
python F_test.py
```

The R plots are displayed in the active graphics device; the scripts do not automatically save plots or tables to files.

## Data and interpretation notes

The main script filters the supplied data to villa sales in Horsens Municipality and contains explicit data cleaning, missing-value handling, and a number of row-specific corrections. Review those steps in `Application.R` when reproducing or interpreting the results. The macroeconomic workbook is joined to the housing data by sale year. Regression diagnostics and model comparisons should be considered alongside the assumptions of the Gaussian linear model; the code alone does not establish that those assumptions hold.
