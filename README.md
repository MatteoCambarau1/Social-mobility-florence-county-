# Opportunity Atlas: Social Mobility Analysis of Florence County, SC

**Empirical Project 1 — Economics of Information Technology (ETI)**
University of Cagliari (UniCA) · DSBAI Program · A.Y. 2024–2025

> An empirical analysis of intergenerational economic mobility in Florence County, South Carolina, using the Opportunity Atlas dataset. The project applies descriptive statistics, linear regression, non-parametric methods, and correlation analysis to quantify inequality of opportunity at the Census-tract level across the United States, with a focused case study on a specific geographic area.

---

## Project Overview

This project follows the *Stories from the Atlas* assignment framework, which asks students to pick a U.S. city that corresponds to a European or Italian toponym and use the [Opportunity Atlas](https://www.opportunityatlas.org/) data to analyze the childhood roots of social mobility in that location.

The chosen area is **Florence, South Carolina** (named after Florence, Italy), specifically Census Tract **45041001000** in Florence County (FIPS: state `45`, county `41`, tract `1000`).

The complete written report is contained in `Report Atlas.docx`. The analysis was conducted entirely in R using the script `Scrip_analisi.R`.

---

## Research Questions Addressed

The analysis covers thirteen structured questions from the assignment brief:

| # | Topic |
|---|-------|
| 1 | Visual inspection of Census tract mobility maps from the Opportunity Atlas |
| 2 | Comparison with the Social Capital Atlas (Economic Connectedness, Friending Bias, Civic Engagement) |
| 3 | Temporal validity of the Atlas data (cohort 1978–1983) and neighborhood change |
| 4 | Upward mobility (`kfr_pooled_p25`) for the selected tract vs. state and national weighted averages |
| 5 | Standard deviation of mobility at tract, county, state, and national level |
| 6 | Downward mobility for children from high-income families (`kfr_pooled_p100`) — gap analysis |
| 7 | OLS regression: relationship between p25 and p75 outcomes within Florence County |
| 8 | Heterogeneity analysis by neighborhood poverty level (`poor_share2010`) — two regression lines |
| 9 | National-level non-parametric (LOESS) vs. linear (OLS) comparison of the p25–p75 relationship |
| 10 | Correlation analysis of three covariates with upward mobility in Florence County |
| 11 | Multiple regression: hypothesis testing for determinants of upward mobility |
| 12 | Policy takeaways and causality caveats |
| 13 | Discussion of the "movers" quasi-experimental strategy in Chetty et al. (2018) |

---

## Key Findings

- **Census Tract 45041001000** (Florence, SC) shows a predicted adult income of **$22,913** for children raised in low-income families (p25), which is **33% below the national average** ($34,310) and below the South Carolina average ($27,823).
- The **standard deviation of upward mobility** within Florence County ($4,692) is lower than both the state ($5,019) and national ($7,900) figures, indicating that low mobility is a pervasive, structural problem across the entire county rather than an isolated phenomenon.
- Children from high-income families (p100) in this tract reach an expected adult income of **$49,341**, versus $69,224 nationally — a gap of nearly $20,000, larger in absolute terms than the gap for low-income children.
- A **linear regression** of p75 on p25 outcomes across Florence County tracts yields a slope coefficient of **1.21** (R² reported in `regressione_classica.png`), confirming that areas favorable to poor children are generally also favorable to richer children.
- Splitting South Carolina tracts by the **median poverty rate** (15.3%) reveals that high-poverty neighborhoods have a steeper regression slope (1.112 vs. 0.508), meaning family background is a stronger predictor of outcomes in deprived areas.
- The **national LOESS curve** reveals a concave, non-linear relationship between p25 and p75 outcomes — not well captured by a simple OLS line.
- In Florence County, **poverty share** (r = −0.771) and **single-parent share** (r = −0.652) are the strongest negative correlates of upward mobility; **job density within 5 miles** shows a near-zero, statistically insignificant correlation (r = 0.130, p = 0.477).
- A **multiple regression model** (poverty share, single-parent share, two-bedroom rent) explains 62.3% of the variance in `kfr_pooled_p25` across Florence County tracts (R² = 0.623), with the poverty coefficient at β = −20,602.

---

## Repository Structure

```
Progetto1- Atlas/
├── Scrip_analisi.R              # Main R analysis script (all 11 analysis sections)
├── atlas_for R.csv              # Opportunity Atlas dataset (73,278 U.S. Census tracts)
├── atlas.dta                    # Same dataset in Stata format
├── Report Atlas.docx            # Full written report (Italian, ~9 pages)
├── project1-ETI_2025.docx       # Original assignment brief from the course
├── analisi_finale_mobilita.png  # Bar chart: mobility comparison tract/county/state/nation
├── confronto_p25_p100.png       # Bar chart: opportunity gap p25 vs p100
├── confronto_gruppi_poverta.png # Scatter with dual regression: high vs low poverty tracts
└── regressione_classica.png     # Scatter + OLS regression line for Florence County (p25 vs p75)
```

---

## Data

**Source:** Chetty, R., Friedman, J., Hendren, N., Jones, M. R., & Porter, S. R. (2018). *The Opportunity Atlas: Mapping the Childhood Roots of Social Mobility.* NBER Working Paper No. 25147.

**File:** `atlas_for R.csv` (tab-separated, n = 73,278 U.S. Census tracts)

The dataset contains mobility outcomes for children born between **1978 and 1983**, measured as household income in adulthood (ages 31–37, using 2014–2015 tax records). Key variables used in this analysis:

| Variable | Description |
|---|---|
| `kfr_pooled_p25` | Expected adult income (pooled race/gender) for children with parents at the 25th income percentile |
| `kfr_pooled_p75` | Expected adult income for children with parents at the 75th percentile |
| `kfr_pooled_p100` | Expected adult income for children with parents at the 100th percentile |
| `count_pooled` | Population count used as weight for aggregations |
| `poor_share2010` | Share of residents below the poverty line in 2010 |
| `singleparent_share2010` | Share of children raised in single-parent households in 2010 |
| `jobs_total_5mi_2015` | Total jobs within 5 miles of the tract centroid in 2015 |
| `rent_twobed2015` | Median two-bedroom rent in 2015 |
| `state`, `county`, `tract` | FIPS geographic identifiers |

The dataset also includes race-stratified mobility estimates (`kfr_black_p25`, `kfr_white_p25`, etc.) and over 60 socioeconomic covariates covering demographics, education, employment, and housing.

---

## Methods

All analysis is implemented in R (`Scrip_analisi.R`) and is organized into the following sections:

### 1. Descriptive Statistics and Weighted Averages (Questions 4–5)
Population-weighted means and standard deviations of `kfr_pooled_p25` are computed at four geographic levels (tract, county, state, nation) using a custom `weighted_sd()` function.

```r
weighted_sd <- function(v, w) {
  mu <- weighted.mean(v, w, na.rm = TRUE)
  sqrt(weighted.mean((v - mu)^2, w, na.rm = TRUE))
}
```

### 2. p25 vs p100 Gap Analysis (Question 6)
A side-by-side bar chart compares the expected adult income for children from low-income (p25) and top-income (p100) families across all geographic levels, visualizing the "opportunity gap."

### 3. Linear Regression: p25 vs p75 (Question 7)
OLS regression of `kfr_pooled_p75 ~ kfr_pooled_p25` within Florence County tracts. The selected Census Tract (1000) is highlighted in red on the scatter plot.

### 4. Heterogeneity by Poverty Level (Question 8)
Tracts in South Carolina are split into "high poverty" and "low poverty" groups based on the **median** of `poor_share2010`. Separate OLS lines are estimated and plotted for each group to compare slopes and intercepts.

### 5. National Non-Parametric Analysis (Question 9)
A 2D density plot (`geom_bin2d`) of all 73,278 national tracts overlays both an OLS line (red, dashed) and a LOESS curve (orange) to assess linearity of the p25–p75 relationship at national scale.

### 6. Correlation Analysis (Question 10)
Pearson correlation coefficients with 95% confidence intervals are computed using `cor.test()` for three covariates against `kfr_pooled_p25` in Florence County.

### 7. Multiple Regression (Question 11)
An OLS model regresses `kfr_pooled_p25` on `poor_share2010`, `singleparent_share2010`, and `rent_twobed2015` across Florence County tracts. Results are extracted using `broom::tidy()` with confidence intervals.

---

## Prerequisites

- **R** (>= 4.0.0 recommended)
- The following R packages:

| Package | Purpose |
|---|---|
| `dplyr` | Data manipulation and aggregation |
| `ggplot2` | All data visualizations |
| `tidyr` | Data reshaping (`pivot_longer`) |
| `broom` | Tidy regression output (`tidy()`) |

Install all dependencies at once:

```r
install.packages(c("dplyr", "ggplot2", "tidyr", "broom"))
```

---

## How to Reproduce the Analysis

1. Clone or download this repository.
2. Open R or RStudio and set the working directory to the project folder:

```r
setwd("path/to/Progetto1- Atlas")
```

3. Run the full analysis script:

```r
source("Scrip_analisi.R")
```

The script will generate (or overwrite) the following output files in the working directory:
- `analisi_finale_mobilita.png`
- `confronto_p25_p100.png`
- `confronto_gruppi_poverta.png`
- `regressione_classica.png`

> **Note:** The script uses `rm(list = ls())` at the start of each major analysis block to clear the environment. Each section is self-contained and can also be run independently by selecting and executing the relevant block.

---

## Output Visualizations

| File | Description |
|---|---|
| `analisi_finale_mobilita.png` | Bar chart comparing mean mobility and dispersion (SD) at tract, county, state, and national level |
| `confronto_p25_p100.png` | Grouped bar chart showing the opportunity gap between children of poor (p25) and rich (p100) parents |
| `regressione_classica.png` | OLS scatter plot of p25 vs p75 for Florence County, with the selected tract highlighted in red |
| `confronto_gruppi_poverta.png` | Dual regression scatter: high-poverty vs low-poverty tracts in South Carolina (p25 vs p75) |

---

## Academic Context

- **Course:** Economia delle Tecnologie dell'Informazione (Economics of Information Technology)
- **Program:** Data Science for Business and Artificial Intelligence (DSBAI)
- **University:** Università degli Studi di Cagliari (UniCA)
- **Academic Year:** 2024–2025
- **Author:** Matteo Cambarau (Matricola 11/92/00028)

---

## References

Chetty, R., Friedman, J., Hendren, N., Jones, M. R., & Porter, S. R. (2018). *The Opportunity Atlas: Mapping the Childhood Roots of Social Mobility.* NBER Working Paper No. 25147. Available at: https://www.nber.org/papers/w25147

Opportunity Atlas interactive tool: https://www.opportunityatlas.org/

Social Capital Atlas: https://www.socialcapital.org/

---

## License

This project was produced for academic purposes as part of a university course assignment. The Opportunity Atlas dataset is made publicly available by the authors of Chetty et al. (2018) and the U.S. Census Bureau.
