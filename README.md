# CA-SB159
# SB159 PrEP Access and HIV Incidence in California

## Overview

This repository contains analysis code for a study examining the effect of 
California Senate Bill 159 (SB159) on PrEP access and HIV incidence across 
California (2015–2024). SB159, enacted in October 2019, authorized pharmacists 
to prescribe pre-exposure prophylaxis (PrEP) without a physician order and 
prohibited prior authorization requirements for PrEP. This study evaluates 
whether SB159 changed pharmacist prescribing, reduced prior authorization 
barriers, increased overall PrEP uptake, and was associated with changes in 
new HIV diagnoses at the county level.

## Repository Structure
```
SB159_claims.R   # Primary analysis script
README.md
```

## Data Sources

This study uses restricted-access data that are not publicly available and 
are therefore not included in this repository. Researchers interested in 
accessing these data should contact the relevant data providers directly.

| Dataset | Source | Years | Access |
|---|---|---|---|
| PrEP prescription claims | IQVIA Longitudinal Access and Adjudication Dataset (LAAD) | 2015–2024 | Restricted; contact IQVIA |
| HIV incidence | California Office of AIDS | 2018–2021 | Available via data request to CDPH |
| County poverty estimates | California Poverty Measure (CPM) | 2018–2021 | Available via data request to ppic.org |
| ZIP-to-county crosswalk | HUD-USPS Crosswalk Files | December 2020 | Publicly available at huduser.gov |
| County population density | zipcodeR R package | — | Publicly available |

## Requirements

R (≥ 4.3.0) with the following packages:
```r
install.packages(c(
  "MASS",        # glm.nb()
  "tidyverse",   # data wrangling, ggplot2
  "patchwork",   # multi-panel plots
  "kableExtra",  # formatted tables
  "readxl",      # read Excel files
  "rvg",         # PowerPoint vector graphics
  "officer",     # write to PowerPoint
  "table1",      # Table 1 descriptives
  "emmeans",     # marginal means and contrasts
  "zipcodeR",    # ZIP code metadata
  "tidycensus",  # FIPS codes
  "glmmTMB",     # negative binomial mixed models
  "gtsummary",   # regression tables
  "scales",      # axis formatting
  "broom",       # tidy model output
  "broom.mixed", # tidy mixed model output
  "janitor"      # clean_names()
))
```

## Analysis Overview

### PrEP Prescribing
Interrupted time series (ITS) analysis examining changes in the number of 
pharmacists prescribing PrEP per quarter, using a Poisson generalized linear 
model with pre/post SB159 interruption. Geographic analyses compare urban 
versus rural pharmacist prescribing growth using the Wilcoxon rank-sum test.

### Prior Authorization Rejections
Zero-inflated negative binomial mixed-effects ITS examining the proportion of 
PrEP claims rejected due to prior authorization per quarter, stratified by 
PrEP product (F/TDF, F/TAF, cabotegravir) and payer type.

### PrEP Prescription Volume
Negative binomial GLMM with AR(1) autocorrelation structure examining quarterly 
county-level PrEP prescription counts, with 3-way interactions between time, 
interruption (SB159 or COVID-19 SIP), and patient sex and age. PrEP 
prescriptions are weighted to the county level using the HUD-USPS residential 
ZIP-to-county crosswalk.

### PrEP Retention
Negative binomial regression comparing total days of PrEP coverage and total 
prescription fills among patients initiating PrEP post-SB159, by initiating 
provider specialty.

### HIV Incidence
Negative binomial GLMM with county random intercept and population offset, 
examining monthly county-level HIV diagnoses as a function of 12-month lagged 
PrEP use (within-county centered and between-county grand-mean centered), 
time trend, and COVID-19 SIP interruption. An extended model adds county 
random slopes and structural covariates (population density, California 
Poverty Measure). Separate models are fit for sex and age stratifications.

## Citation




## Contact

MJ Heise, PhD  mj.heise@ucsf.edu
