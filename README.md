# Consumer Confidence and Retail Sales

Ian Wardle | Statistics final project

**Research question:** When people feel more confident about the economy, do stores tend to sell more?

The project analyzes 131 US monthly observations (January 2016–November 2026), matching the University of Michigan consumer sentiment index and Census Bureau retail-trade sales by observation month. Sales are nominal, seasonally adjusted dollars.

## Before submitting

1. Confirm the author field in `Final_Project_Report.qmd` contains your correct name and student ID.
2. Install R and Quarto if needed. The analysis code uses base R; Quarto's R rendering also needs the knitr and rmarkdown packages and a working LaTeX installation.
3. In RStudio, open the project folder and set the working directory to the folder containing this README. Run the R script, check the printed audit and model results, and render the report. Alternatively, from the project root in a terminal:

   ```sh
   Rscript -e 'install.packages(c("knitr","rmarkdown"), repos="https://cloud.r-project.org")'
   Rscript Final_Project_Code.R
   quarto render Final_Project_Report.qmd --to pdf
   ```

   If a LaTeX installation is missing, run `quarto install tinytex` before rendering.

4. Open the newly rendered PDF and confirm that the figures, tables, author/student ID and page breaks look right.
5. Create a GitHub repository, upload the contents of this folder (not merely the ZIP), and submit its URL. Consider a private repository with instructor access because UMCSENT is copyrighted; check source terms before public redistribution.

## Execution status

The FRED CSV endpoint returned HTTP 403. Both source tables were successfully accessed via FRED's table pages and their values were exported unchanged to project-period CSV files. Each contains 131 unique, nonmissing months; both join one-to-one. Endpoint values and the five most recent values were cross-checked against the series pages.

The preparation environment lacked R, Quarto and usable LaTeX formats. No R execution or Quarto render is claimed. The independently executed `verify_analysis.py` implements the same OLS and Newey–West equations using NumPy/SciPy, checks the data, and produces the included CSV results and equivalent figures. The PDF was rendered from the report text with ReportLab. A successful local R/Quarto run is still required to satisfy the assignment's rendered-report requirement. The QMD contains the complete R analysis code and the same fixed-snapshot narrative; if changing the data or model, update the numerical statements and tables too.

## Repository contents

- `Final_Project_Report.qmd`: Quarto source with the complete executable R analysis and report.
- `Final_Project_Report.pdf`: six-page fallback PDF using the verified results.
- `Final_Project_Code.R`: complete base-R analysis and figure generation.
- `data/raw/UMCSENT.csv` and `data/raw/RSXFS.csv`: unmodified source values for the selected dates, transcribed programmatically from the published tables.
- `data/data_sources.csv`: source metadata, date range, extraction method, and access date.
- `data/raw/SHA256SUMS.txt`: checksums for the frozen input snapshots.
- `results/`: data audit, joined data, descriptive statistics, regression output, sensitivity check, model diagnostics and figures.
- `verify_analysis.py`: independent numerical verification and fallback plot generation (optional; not needed for R).

The Python verifier requires numpy, pandas, scipy and matplotlib: `python verify_analysis.py`. It was executed successfully. Running either analysis overwrites derived outputs, not raw inputs.

## Source attribution

Surveys of Consumers, University of Michigan, *University of Michigan: Consumer Sentiment* © [UMCSENT], retrieved from FRED, Federal Reserve Bank of St. Louis, December 20, 2026. Copyright 2016, Surveys of Consumers, University of Michigan; FRED identifies citation as required. See [series notes](https://fred.stlouisfed.org/series/UMCSENT).

U.S. Census Bureau, *Advance Retail Sales: Retail Trade* [RSXFS], retrieved from FRED, Federal Reserve Bank of St. Louis, December 20, 2026. See [series notes](https://fred.stlouisfed.org/series/RSXFS). FRED identifies this series as public domain with citation requested.

The provided inputs freeze the observations accessed on December 20, 2026. Future FRED revisions can change historical values. No data have been imputed or simulated.
