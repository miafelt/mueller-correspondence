# Cohesive Messages or Persuasive Demands?

Replication and extension of Lisa Mueller's (2024) “Crowd Cohesion and Protest Outcomes,” *American Journal of Political Science*, 68(1), 42–57.

Mia Felt  
Northwestern University  
POLI SCI 403: Probability and Statistics, Fall 2026

## Overview

This correspondence reproduces Figures 1 and 4 in Mueller (2024) and extends the analysis through:

- Diagnosis of separation and bias-reduced logistic regression.
- Sensitivity analysis excluding promised concessions.
- Disaggregation of experimental referendum responses and comparison of treatment contrasts across outcomes.

## Repository contents

- `MuellerCorrespondence-final.qmd`: Correspondence manuscript and figure-generation chunks.
- `analysis.R`: Data preparation, replication, and extension analyses.
- `audit-checks.R`: Separation diagnostic, AME decomposition, and verification of experimental coefficient identities.
- `references-reviewed.bib`: Bibliography.
- `sessionInfo.txt`: R environment and package versions.
- `Mueller_replication/`: Directory for the original replication datasets.

## Data

The original replication materials are available through the AJPS Dataverse:

https://doi.org/10.7910/DVN/10VFQX

The analysis requires the following files in the `Mueller_replication/` directory:

- `cohesion_crossnat_replication_data.csv`
- `cohesion_experiment_replication_data.csv`

## Reproduction instructions

Open R or RStudio and set the working directory to the repository root.

Install the required R packages if necessary:

```r
install.packages(c(
  "tidyverse", "margins", "broom", "brglm2",
  "sandwich", "lmtest", "lpSolve", "knitr", "quarto"
))
```

Run the analyses and supplementary checks:

```r
source("analysis.R")
source("audit-checks.R")
```

To render the manuscript, use Quarto with a working LaTeX installation:

```r
quarto::quarto_render(
  "MuellerCorrespondence-final.qmd",
  output_format = "pdf"
)
```

Warnings about fitted probabilities of zero or one in the original observational logistic regressions are expected and are discussed in Section 4.1 of the correspondence.

## Original article

Mueller, Lisa. 2024. “Crowd Cohesion and Protest Outcomes.” *American Journal of Political Science* 68(1): 42–57. https://doi.org/10.1111/ajps.12725.
