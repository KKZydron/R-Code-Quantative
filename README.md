# Financial Data Analysis in R

An R workflow for examining how annual share returns relate to the previous year's price-to-earnings ratio, dividend yield and return on assets. It was developed for a University of Hull Quantitative Methods in Accounting and Finance group assignment.

**Methods:** descriptive statistics, frequency tables, Pearson and Spearman correlations, pooled OLS, residual diagnostics, and heteroskedasticity- and company-cluster-robust inference.

## Run the synthetic demo

Open R once and install the required packages:

~~~r
install.packages(c("readxl", "lmtest", "car", "sandwich", "tseries",
                   "ggplot2", "patchwork", "scales"))
~~~

Then run from the repository root:

~~~sh
Rscript QMAF_R_analysis.R --demo
Rscript tests/check_outputs.R R_output_demo 210
~~~

The demo generates 210 observations for 35 fictitious companies using a fixed seed. It needs no spreadsheet or external data. These figures illustrate the workflow, not real market results.

![Four cumulative-frequency charts generated using synthetic data](docs/demo-frequency.png)

## Analyse a workbook

~~~sh
Rscript QMAF_R_analysis.R "path/to/workbook.xlsx" "path/to/output"
~~~

In RStudio, open [the script](QMAF_R_analysis.R), click **Source**, and choose the workbook. If you omit the output path, workbook results go to an **R_output** folder next to the workbook.

The Excel workbook needs a sheet named **Pooled Data**. It reads columns A–F:

| Column | Field | Meaning |
| --- | --- | --- |
| A | Company | Company identifier |
| B | Period | Return year / predictor year, e.g. **2025/2024** |
| C | Y | Annual share return, in the workbook's original units |
| D | PE | Previous-year price-to-earnings ratio |
| E | DY | Previous-year dividend yield (%) |
| F | ROA | Previous-year return on total assets (%) |

Include a header row, one observation per company and year, and no missing numeric values in the observation rows. Excel summary rows below the observations are ignored. The original group workbook is not included.

## Outputs

- **Tables:** descriptive statistics, four five-column frequency tables, correlation matrices, coefficients and diagnostic results (CSV).
- **Charts:** cumulative count by class midpoint, scatterplots, yearly averages, boxplots, heatmaps and regression diagnostics (PNGs plus a PDF gallery).
- **Run log:** printed results and R/package versions.

The frequency curves use class midpoints and cumulative counts, as requested in the coursework. Pooled OLS measures associations and does not establish causation. The pooled Durbin–Watson, Breusch–Godfrey and ACF calculations cross firm boundaries and are not panel-specific serial correlation tests; the company-clustered intervals allow within-company dependence.
