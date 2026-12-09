# Cohesive Messages or Persuasive Demands?

Replication and extension of Lisa Mueller's (2024) “Crowd Cohesion and Protest Outcomes,” *American Journal of Political Science*, 68(1), 42–57.

Mia Felt  
Northwestern University  
POLI SCI 403: Probability and Statistics, Fall 2026

## Overview

This correspondence reproduces Figures 1 and 4 in Mueller (2024) and extends the analysis through:

- Diagnosis of separation and bias-reduced logistic regression.
- Sensitivity analysis excluding promised concessions.
- Assessment of whether the experimental message manipulation isolates semantic cohesion and identifies comprehension as the mechanism.
- Disaggregation of experimental referendum responses and comparison of treatment contrasts across outcomes.

## Repository contents

- `MuellerCorrespondence-final.qmd`: Correspondence manuscript and figure-generation chunks.
- `analysis.R`: Data preparation, replication, and extension analyses.
- `audit-checks.R`: Separation diagnostic, AME decomposition, verification of experimental coefficient identities, and numerical summaries supporting the manuscript.
- `references-reviewed.bib`: Bibliography.
- `sessionInfo.txt`: R environment and package versions.
- `Mueller_replication/`: Directory for the original replication datasets.

## Data

The original replication materials are available through the AJPS Dataverse:

https://doi.org/10.7910/DVN/10VFQX

The original data are not redistributed in this source-only repository. Download the original CSV files from the Dataverse archive (use the original file downloads rather than re-exporting them), create a `Mueller_replication/` directory in the repository root if needed, and place the following files there without renaming or modifying them:

- `cohesion_crossnat_replication_data.csv`
- `cohesion_experiment_replication_data.csv`

## Reproduction instructions

The original run used R 4.5.1 on macOS; see `sessionInfo.txt` for the package versions. Open R or RStudio and set the working directory to the repository root. Install the Quarto CLI (https://quarto.org/docs/get-started/) separately if it is not already installed, along with a working LaTeX distribution (e.g., `quarto install tinytex` in a terminal).

Install the required R packages if necessary:

```r
install.packages(c(
  "tidyverse", "margins", "broom", "brglm2",
  "sandwich", "lmtest", "lpSolve", "knitr", "rmarkdown", "quarto"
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

Warnings about fitted probabilities of zero or one in the original observational logistic regressions are expected and are discussed in Section 4.1 of the correspondence. The first script creates the fitted models and all five plot objects; the QMD applies final presentation labels. The supplementary script prints the diagnostics and numerical summaries supporting the text. Run both scripts in the same R session. The manuscript starts from Mueller's supplied analysis datasets; it does not reconstruct the original Word2Vec embeddings or V-Dem merge.

The two main observational estimates in the fully specified model are the original numerical AME (0.474) and the bias-reduced AME (0.456); the bias-reduced model without promised concessions yields 0.285. The adjusted experimental logit coefficients are 0.379141 (funding) and 0.036880 (recall). The issue-adjusted difference between endorsement and funding contrasts is approximately −8.53 percentage points (Holm-adjusted p = 0.021). Small numerical differences across software versions are possible.

## Original article

Mueller, Lisa. 2024. “Crowd Cohesion and Protest Outcomes.” *American Journal of Political Science* 68(1): 42–57. https://doi.org/10.1111/ajps.12725.
