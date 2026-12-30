# Configurational-Fit-Index
# Modelling Necessity and Equifinality in Passenger Satisfaction: A Configurational Fuzzy Index Framework

## Overview

This repository contains the computational materials supporting the research study titled:

**"Modelling Necessity and Equifinality in Passenger Satisfaction: A Configurational Fuzzy Index Framework"**

The study develops a Configurational Fit Index (CFI) to assess passenger satisfaction through a structured fuzzy-set aggregation framework. The approach combines conjunctive, compensatory, and weakly conjunctive aggregation mechanisms to represent the multidimensional and configurational nature of passenger satisfaction.

The repository is intended to support methodological transparency and computational reproducibility.

## Research Objectives

The study aims to:

1. Develop a configurational fuzzy index for assessing passenger satisfaction.
2. Represent necessity-oriented and compensatory relationships among service-quality indicators.
3. Examine alternative pathways through which different service domains contribute to overall configurational fit.
4. Compare the proposed CFI with conventional aggregation approaches.
5. Assess the robustness of the index through calibration, quantile, weighting, and bootstrap sensitivity analyses.

## Methodological Framework

The CFI is constructed through the following analytical sequence:

1. **Fuzzy-set calibration:** Raw Likert-scale indicators are transformed into fuzzy membership scores using direct calibration.
2. **Construct-level aggregation:** Indicators are aggregated using minimum, arithmetic mean, or empirical quantile operators, depending on the theoretical role of each construct.
3. **Domain-level aggregation:** Constituent constructs are combined using the minimum operator to represent conjunctive requirements within each domain.
4. **System-level aggregation:** The four domain scores are combined using the maximum operator to represent alternative pathways to configurational fit.
5. **Robustness and validation:** The resulting index is examined using benchmark comparisons, sensitivity analyses, bootstrap uncertainty estimation, and computational axiomatic checks.

The baseline calibration anchors are 1.5, 3.0, and 4.5. The baseline weak-conjunction parameter is q = 0.30.

## Repository Structure

The repository is organised as follows:

```text
CFI-Replication-Materials/
│
├── README.md
│
├── CFI_Analysis.R
│
├── Data/
│   └── Clean_KSRTC.csv
│
└── Output/
    ├── Fuzzy calibration results
    ├── Construct-level scores
    ├── Domain-level scores
    ├── Final CFI and benchmark indices
    ├── Sensitivity analysis results
    ├── Correlation and rank-change results
    ├── Reclassification results
    ├── Bottleneck analysis results
    ├── Bootstrap confidence intervals
    ├── Axiomatic validation results
    └── Graphical outputs
```

The actual repository contents may differ depending on the materials made available.

## Software and Packages

The analysis was conducted in R.

The master analysis script uses the following R packages:

- `QCA`
- `dplyr`
- `ggplot2`
- `tidyr`
- `fmsb`
- `readr`

The script records the R session information and package versions to support computational reproducibility.

## Running the Analysis

1. Install R and, preferably, RStudio or Posit Cloud.
2. Download or clone this repository.
3. Open the project directory in RStudio or Posit Cloud.
4. Ensure that the input dataset is placed in the appropriate working directory.
5. Open `CFI_Analysis.R`.
6. Run the script.

The script automatically installs required packages when they are not already available.

The input dataset is expected to be named:

`Clean_KSRTC.csv`

The script creates an `Output` directory, if one does not already exist, and saves the analytical results and figures in that directory.

## Analytical Components

The master script includes the following analyses:

- Fuzzy-set calibration
- Construct-level and domain-level aggregation
- Baseline CFI computation
- Arithmetic mean, ordered weighted averaging (OWA), and geometric mean benchmarks
- Quantile sensitivity analysis
- Calibration-anchor sensitivity analysis
- Equal-weight and entropy-weight sensitivity analysis
- Spearman and Kendall correlation analysis
- RMSE and MAE benchmark comparisons
- Respondent rank-change analysis
- Tertile-based reclassification analysis
- Configuration-specific discrepancy analysis
- Domain and item-level bottleneck analysis
- Bootstrap uncertainty estimation with 2,000 replications
- Bootstrap confidence intervals
- Computational axiomatic validation
- Pareto-dominance checks
- Bland–Altman comparisons
- Necessity and sufficiency analyses
- Incremental ordinal regression analysis

## Reproducibility Settings

The baseline analysis uses the following settings:

| Parameter | Specification |
|---|---|
| Baseline calibration anchors | 1.5, 3.0, 4.5 |
| Baseline quantile parameter | 0.30 |
| Quantile sensitivity values | 0.20, 0.25, 0.30, 0.35, 0.40, 0.45 |
| Bootstrap replications | 2,000 |
| Random seed | 20261007 |
| Domain aggregation | Minimum |
| System aggregation | Maximum |

## Data Availability

The respondent-level dataset is not included in this public-facing repository unless its release has been specifically authorised.

The raw data supporting the findings of this study are available from the corresponding author upon reasonable request, subject to approval from the funding agency.

## Code Availability

The master R analysis script and associated computational outputs are provided in this repository, subject to the repository's access settings and applicable institutional requirements.

## Citation

If you use or refer to the methods or computational materials in this repository, please cite the associated research article:

**[Insert the final published article citation here, once available.]**

## Contact

For questions regarding the research methodology or computational implementation, please contact the corresponding author of the associated research article.
