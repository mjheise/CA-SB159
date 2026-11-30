## ---------------------------
##
## Project: Effect of California Senate Bill 159 on PrEP Access and HIV Diagnoses
##
## Author: MJ Heise
##
## Date Created: 2025-08-06
## Last Run: 2026-11-10
##
## ---------------------------
## CODE DESCRIPTION:
##   Reproduces the analyses, tables, and figures in the manuscript "Evaluation of
##   the Impact of California Legislation Expanding PrEP Access." The script analyzes
##   California Senate Bill 159 (SB159), which authorized pharmacists to furnish PrEP
##   without a physician order and limited insurer prior authorization (effective
##   October 7, 2019), and the COVID-19 shelter-in-place (SIP) order, using IQVIA LAAD
##   claims (January 2015 to June 2024) and California Office of AIDS HIV surveillance
##   data (2018 to 2021).
##
## STUDY QUESTIONS AND MODELS:
##   1. Did more pharmacists prescribe PrEP after SB159? Poisson interrupted time series (ITS)
##      of the number of pharmacists writing first-time PrEP prescriptions per quarter (Section 3).
##   2. Did prior authorization rejections change? Zero-inflated negative binomial ITS
##      of prior authorization rejections, with total rejected claims as the offset (so
##      the outcome is the share of rejections due to prior authorization) and a
##      3-digit ZIP random intercept. Zero inflation is used because most ZIP-quarter
##      cells have no prior authorization rejections. F/TDF is the only product sold
##      both before and after SB159, so a sensitivity model uses F/TDF alone (Section 4).
##   3. Did PrEP fills change? Negative binomial ITS of county PrEP fills by sex and
##      age, with an AR(1) term for correlation between consecutive quarters within a
##      county. Overall changes average the sex-specific slopes, weighted by each
##      sex's share of fills (Sections 5 and 6).
##   4. Was PrEP use related to new HIV diagnoses? Negative binomial ITS of monthly
##      county HIV diagnoses with a population offset, using county PrEP fills 12
##      months earlier, split into a between-county part (county average) and a
##      within-county part (monthly deviation from that average) (Sections 7 to 10).
##   In each ITS model, time is centered at the first post-interruption period, so the
##   interruption term is the pre/post change at that date (except the PrEP fill
##   models, which count quarters from January 2015 and report slopes).
##
## DATA:
##   PrEP prescription data (2015–2024) were obtained from the IQVIA Longitudinal 
##   Access and Adjudication Dataset and are not publicly available; researchers 
##   may contact IQVIA directly to inquire about data access. HIV diagnosis data 
##   (2018–2021) were obtained via a data request to the California Office of AIDS
##   and are not publicly available; researchers may contact the California Office of 
##   AIDS to request access. 
##
##
## SECTIONS:
##     0.   Read in data, restrict to January 2015 to June 2024
##     1.   Table 1: people receiving PrEP
##     2.   Table 2: filled and rejected claims; product share of filled claims by year
##     3.   Pharmacists prescribing PrEP (Results; Figure 1)
##     3B.  Urban vs. rural and county change in pharmacists (Results; Figure S2 data)
##     3C.  PrEP retention by first prescriber type (Table 3)
##     4.   Prior authorization rejections (Results; Figure 2, Figure S3)
##     5.   PrEP fills before and after SB159 (Results; Figure 3)
##     6.   PrEP fills before and after the COVID-19 SIP order (Supplemental Materials S2)
##     7.   HIV diagnoses by sex: build the county-month dataset
##     8.   Add county population density and poverty
##     9A.  HIV diagnoses, main model with SIP as the interruption (Results)
##     9B.  HIV diagnoses, extended model with county slopes, density, poverty (Results)
##     9C.  HIV diagnoses with SB159 as the interruption; AIC/BIC comparison (Table S1)
##     9D.  Figure 4
##     10.  HIV diagnoses by age group (Tables S2 and S3)
##     11.  Format Supplemental Tables S1 to S3
##     12.  Share of rejected prescription attempts later filled (Table 2 note)
##     13.  Bonferroni check for pairwise contrasts (Methods)
##     14.  Figures S1 and S3, and model-only versions of Figures 3, 4, and S3
## ---------------------------


# ---- Libraries ----
library(MASS)         # v. 7.3-64 glm.nb() negative binomial regression
library(tidyverse)    # v. 2.0.0  data wrangling, ggplot2, stringr, lubridate, purrr
library(patchwork)    # v. 1.3.2  multi-panel plot layout
library(kableExtra)   # v. 1.4.0  formatted HTML/LaTeX tables
library(readxl)       # v. 1.4.5  read Excel files
library(sf)           # v. 1.0.20 county map (Figure S2)
library(table1)       # v. 1.4.3  Table 1 descriptive summaries
library(emmeans)      # v. 1.11.0 estimated marginal means and contrasts
library(zipcodeR)     # v. 0.3.5  ZIP code metadata (zip_code_db, search_state)
library(tidycensus)   # v. 1.7.1  fips_codes reference table
library(glmmTMB)      # v. 1.1.11 negative binomial mixed-effects models
library(scales)       # v. 1.4.0  axis formatting (comma, percent_format, pretty_breaks)
library(broom)        # v. 1.0.12 tidy() for base R models
library(broom.mixed)  # v. 0.2.9.6tidy() for mixed-effects models
library(janitor)      # v. 2.2.1  clean_names() for column standardization
# R version 4.4.3


# ---- Functions ----

# Refit a slow model only when no saved copy exists
fit_or_load <- function(name, expr, dir = cache_dir) {
  path <- file.path(dir, paste0(name, ".rds"))
  if (file.exists(path)) return(readRDS(path))
  fit <- expr
  saveRDS(fit, path)
  fit
}

# Rate ratio, 95% CI, and p-value for a linear combination of model coefficients.
# weights is a named vector of coefficient weights.
rr_lincom <- function(model, weights, label = "") {
  b <- if (inherits(model, "glmmTMB")) fixef(model)$cond else coef(model)
  V <- if (inherits(model, "glmmTMB")) vcov(model)$cond else vcov(model)
  stopifnot(all(names(weights) %in% names(b)))
  a <- setNames(rep(0, length(b)), names(b))
  a[names(weights)] <- weights
  est <- sum(a * b)
  se  <- sqrt(drop(t(a) %*% V[names(b), names(b)] %*% a))
  tibble(label = label, RR = exp(est), lower = exp(est - 1.96 * se), upper = exp(est + 1.96 * se),
         p = 2 * pnorm(-abs(est / se)))
}

# Convert a quarter time index (0-indexed from Q1 2015) to a readable date label
# (e.g., time_index = 0 → "Jan-2015", time_index = 4 → "Jan-2016")
time_to_date <- function(time_index, start_year = 2015, start_quarter = 1) {
  total_quarters <- time_index + start_quarter
  year    <- start_year + (total_quarters - 1) %/% 4
  quarter <- ((total_quarters - 1) %% 4) + 1
  month   <- c("Jan", "Apr", "Jul", "Oct")[quarter]
  paste0(month, "-", year)
}

# Render continuous variables in table1 as median [Q1, Q3]
render_cont_iqr <- function(x) {
  med <- median(x, na.rm = TRUE)
  q   <- quantile(x, probs = c(0.25, 0.75), na.rm = TRUE)
  paste0(med, " [", q[1], ", ", q[2], "]")
}

# Collapse a specialty vector so that categories comprising < 5% of observations
# are grouped into "OTHER". Applied at the observation level.
collapse_specialty <- function(spec_vec) {
  freq     <- table(spec_vec)
  pct      <- freq / sum(freq) * 100
  large    <- names(pct[pct >= 5])
  ifelse(spec_vec %in% large, spec_vec, "OTHER")
}


# ---- Shared reference objects ----

# Project paths
project_dir <- Sys.getenv("SB159_DIR", unset = "path/to/SB159_Gilead")
output_dir  <- file.path(project_dir, "output")
cache_dir   <- file.path(output_dir, "model_cache")
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

# Last date analyzed; July 2024 is an incomplete quarter
STUDY_END <- as.Date("2024-06-30")

# First post-interruption month in the HIV models (January 2018 = 0)
SB159_MONTH <- 22L
SIP_MONTH   <- 27L

# SB159 effective date and quarter index (Q1 2015 = 0)
SB159_DATE  <- as.Date("2019-10-07")
SB159_TIME  <- 19L   # quarter index

# California shelter-in-place date and quarter index
SIP_DATE <- as.Date("2020-03-19")
SIP_TIME <- 21L

# NDC-to-product type lookup (used across obs and rej pipelines)
# Values: TDF = F/TDF, TAF = F/TAF, CAB = cabotegravir long-acting injectable
ndc_product_map <- c(
  "00093760756" = "TDF", "00093770456" = "TDF", "00378193093" = "TDF",
  "00904717207" = "TDF", "16714053401" = "TDF", "31722056030" = "TDF",
  "35356007003" = "TDF", "35356007030" = "TDF", "42291043930" = "TDF",
  "42385095330" = "TDF", "42543071904" = "TDF", "50090087000" = "TDF",
  "50090087002" = "TDF", "50090087003" = "TDF", "50090595701" = "TDF",
  "50436070101" = "TDF", "52959096903" = "TDF", "54569558800" = "TDF",
  "54569558802" = "TDF", "54569558803" = "TDF", "60505420203" = "TDF",
  "60687071925" = "TDF", "61919066902" = "TDF", "61958070101" = "TDF",
  "61958070301" = "TDF", "64380071904" = "TDF", "68180028706" = "TDF",
  "69097020902" = "TDF", "69097074102" = "TDF", "69238209203" = "TDF",
  "69238209303" = "TDF", "69238209403" = "TDF", "69238209503" = "TDF",
  "70710136403" = "TDF", "70710136503" = "TDF", "70710136603" = "TDF",
  "70710136703" = "TDF", "72189022702" = "TDF", "76282067730" = "TDF",
  "82009010930" = "TDF", "35356007006" = "TDF", "51407011230" = "TDF",
  "54868514100" = "TDF", "67263026030" = "TDF", "68071211203" = "TDF",
  "68258198303" = "TDF", "55513071001" = "TAF", "61958200201" = "TAF",
  "61958200202" = "TAF", "61958200501" = "TAF", "70518023000" = "TAF",
  "49702023801" = "CAB", "49702023803" = "CAB", "49702026423" = "CAB"
)

# NDC-to-brand/generic lookup
ndc_brand_map <- c(
  "00093760756" = "Generic", "00093770456" = "Generic", "00378193093" = "Generic",
  "00904717207" = "Generic", "16714053401" = "Generic", "31722056030" = "Generic",
  "35356007003" = "Brand",   "35356007030" = "Brand",   "42291043930" = "Generic",
  "42385095330" = "Generic", "42543071904" = "Generic", "49702023801" = "Brand",
  "49702023803" = "Brand",   "49702026423" = "Brand",   "50090087000" = "Brand",
  "50090087002" = "Brand",   "50090087003" = "Brand",   "50090595701" = "Generic",
  "50436070101" = "Brand",   "52959096903" = "Brand",   "54569558800" = "Brand",
  "54569558802" = "Brand",   "54569558803" = "Brand",   "60505420203" = "Generic",
  "60687071925" = "Generic", "61919066902" = "Brand",   "61958070101" = "Brand",
  "61958070301" = "Brand",   "61958200201" = "Brand",   "61958200202" = "Brand",
  "61958200501" = "Brand",   "64380071904" = "Generic", "68180028706" = "Generic",
  "69097020902" = "Generic", "69097074102" = "Generic", "69238209203" = "Generic",
  "69238209303" = "Generic", "69238209403" = "Generic", "69238209503" = "Generic",
  "70710136403" = "Generic", "70710136503" = "Generic", "70710136603" = "Generic",
  "70710136703" = "Generic", "72189022702" = "Generic", "76282067730" = "Generic",
  "82009010930" = "Generic", "35356007006" = "Generic", "51407011230" = "Generic",
  "54868514100" = "Brand",   "67263026030" = "Brand",   "68071211203" = "Brand",
  "68258198303" = "Brand",   "70518023000" = "Brand"
)

# Payer group labels (shared across Tables 1 and 2, Section 4)
payer_group_labels <- c(
  "MEDICARE"   = "Medicare",
  "FFS MEDICAID" = "Medicaid", "MGD MEDICAID" = "Medicaid",
  "ASSISTANCE" = "Assistance Programs",
  "CASH"       = "Cash",
  "COMMERCIAL" = "Commercial"
)

# Specialty string → category lookup (applied via case_when across sections)
# Stored as a named function to avoid copy-pasting the full case_when block
recode_specialty <- function(spec_desc) {
  spec_desc <- na_if(spec_desc, "NOT APPLICABLE")
  case_when(
    str_detect(spec_desc, "ADDICTION")                                               ~ "ADDICTION MEDICINE",
    str_detect(spec_desc, "ADOLESCENT MEDICINE|PEDIATRIC|CHILD")                     ~ "PEDIATRICS/ADOLESCENT MEDICINE",
    str_detect(spec_desc, "ANESTHESIOLOGY")                                          ~ "ANESTHESIOLOGY",
    str_detect(spec_desc, "ORTHOPEDIC|ORTHOPEDICS")                                  ~ "ORTHOPEDICS",
    str_detect(spec_desc, "CARDIAC|CARDIOLOGY|CARDIOVASCULAR")                       ~ "CARDIOVASCULAR DISEASE",
    str_detect(spec_desc, "ALLERGY")                                                  ~ "ALLERGY & IMMUNOLOGY",
    str_detect(spec_desc, "PATHOLOGY")                                                ~ "PATHOLOGY",
    str_detect(spec_desc, "TRANSFUSION")                                              ~ "TRANSFUSION MEDICINE",
    str_detect(spec_desc, "CASE MANAGER")                                             ~ "CASE MANAGER",
    str_detect(spec_desc, "CLINICAL INFORMATICS")                                     ~ "CLINICAL INFORMATICS",
    str_detect(spec_desc, "FAMILY PLANNING|GYNECOLOGICAL|GYNECOLOGY|MATERNAL|NEONATAL|OBSTETRICS|FERTILITY|MIDWIFE") ~ "GYNECOLOGY/OBSTETRICS",
    str_detect(spec_desc, "SURGERY") & str_detect(spec_desc, "HAND")                 ~ "HAND SURGERY",
    str_detect(spec_desc, "CRITICAL CARE")                                            ~ "CRITICAL CARE",
    str_detect(spec_desc, "DENTIST|DENTAL")                                           ~ "DENTISTRY",
    str_detect(spec_desc, "EMERGENCY")                                                ~ "EMERGENCY MEDICINE",
    str_detect(spec_desc, "GERIATRIC")                                                ~ "GERIATRIC MEDICINE",
    str_detect(spec_desc, "HEMATOLOGY|ONCOLOGY")                                      ~ "HEMATOLOGY",
    str_detect(spec_desc, "HOSPICE & PALLIATIVE")                                     ~ "HOSPICE & PALLIATIVE MEDICINE",
    str_detect(spec_desc, "MEDICAL TOXICOLOGY")                                       ~ "MEDICAL TOXICOLOGY",
    str_detect(spec_desc, "NEUROLOGICAL|NEUROLOGY")                                   ~ "NEUROLOGY",
    str_detect(spec_desc, "PAIN MEDICINE|PALLIATIVE")                                 ~ "PAIN MEDICINE",
    str_detect(spec_desc, "PHARMAC")                                                   ~ "PHARMACY",
    str_detect(spec_desc, "DERMATOLOGY")                                              ~ "DERMATOLOGY",
    str_detect(spec_desc, "PSYCHIATRY|PSYCHOLOGY")                                    ~ "PSYCHIATRY",
    str_detect(spec_desc, "PULMONARY")                                                ~ "PULMONARY MEDICINE",
    str_detect(spec_desc, "SPORTS MEDICINE")                                          ~ "SPORTS MEDICINE",
    str_detect(spec_desc, "STUDENT|TRANSITIONAL YEAR")                                ~ "STUDENT",
    str_detect(spec_desc, "SURGERY|SURGICAL")                                         ~ "SURGERY",
    str_detect(spec_desc, "VASCULAR")                                                  ~ "VASCULAR MEDICINE",
    str_detect(spec_desc, "PREVENTIVE")                                               ~ "PREVENTIVE MEDICINE",
    str_detect(spec_desc, "INTERNAL MEDICINE")                                        ~ "INTERNAL MEDICINE",
    str_detect(spec_desc, "RADIOLOGY")                                                ~ "RADIOLOGY",
    str_detect(spec_desc, "NURSE")                                                    ~ "NP",
    str_detect(spec_desc, "OSTEOPATHIC")                                              ~ "OSTEOPATHIC MEDICINE",
    spec_desc %in% c("UNSPECIFIED", "OTHER SPECIALTY")                                ~ NA_character_,
    TRUE                                                                               ~ spec_desc
  )
}

# Collapse the detailed specialty categories into 6 named groups plus "OTHER"
# (used in Sections 3C, 3D, and 5)
recode_specialty_pharm <- function(spec_category) {
  case_when(
    spec_category == "INFECTIOUS DISEASE" ~ "INFECTIOUS DISEASE",
    spec_category == "NP"                 ~ "NP",
    spec_category == "FAMILY MEDICINE"    ~ "FAMILY MEDICINE",
    spec_category == "INTERNAL MEDICINE"  ~ "INTERNAL MEDICINE",
    spec_category == "PHARMACY"           ~ "PHARMACY",
    spec_category == "PHYSICIAN ASSISTANT" ~ "PHYSICIAN ASSISTANT",
    TRUE                                  ~ "OTHER"
  )
}

# 3-digit ZIP → California region lookup table
zip3_to_region <- tribble(
  ~ptnt_zip3, ~ca_region,
  940, "Bay Area", 941, "Bay Area", 943, "Bay Area", 944, "Bay Area",
  945, "Bay Area", 946, "Bay Area", 947, "Bay Area", 948, "Bay Area",
  949, "Bay Area", 950, "Bay Area", 951, "Bay Area", 954, "Bay Area",
  955, "Non-Bay Northern California (Humboldt, Shasta)",
  956, "Non-Bay Northern California (Humboldt, Shasta)",
  959, "Non-Bay Northern California (Humboldt, Shasta)",
  960, "Non-Bay Northern California (Humboldt, Shasta)",
  942, "Central Valley (Sacramento, Stockton)",
  952, "Central Valley (Sacramento, Stockton)",
  953, "Central Valley (Sacramento, Stockton)",
  957, "Central Valley (Sacramento, Stockton)",
  958, "Central Valley (Sacramento, Stockton)",
  961, "Central Valley (Sacramento, Stockton)",
  932, "San Joaquin Valley", 933, "San Joaquin Valley",
  936, "San Joaquin Valley", 937, "San Joaquin Valley",
  900, "Greater Los Angeles Area", 902, "Greater Los Angeles Area",
  903, "Greater Los Angeles Area", 904, "Greater Los Angeles Area",
  905, "Greater Los Angeles Area", 906, "Greater Los Angeles Area",
  907, "Greater Los Angeles Area", 908, "Greater Los Angeles Area",
  910, "Greater Los Angeles Area", 911, "Greater Los Angeles Area",
  912, "Greater Los Angeles Area", 913, "Greater Los Angeles Area",
  914, "Greater Los Angeles Area", 915, "Greater Los Angeles Area",
  916, "Greater Los Angeles Area", 917, "Greater Los Angeles Area",
  918, "Greater Los Angeles Area", 926, "Greater Los Angeles Area",
  927, "Greater Los Angeles Area", 928, "Greater Los Angeles Area",
  930, "Greater Los Angeles Area", 931, "Greater Los Angeles Area",
  919, "San Diego", 920, "San Diego", 921, "San Diego", 922, "San Diego",
  923, "Inland Empire (San Bernardino/Riverside)",
  924, "Inland Empire (San Bernardino/Riverside)",
  925, "Inland Empire (San Bernardino/Riverside)",
  934, "Central Coast (San Luis Obispo, Monterey, Santa Cruz)",
  935, "Central Coast (San Luis Obispo, Monterey, Santa Cruz)",
  939, "Central Coast (San Luis Obispo, Monterey, Santa Cruz)"
)

# Shared plot colors
product_levels <- c("Brand F/TDF", "Generic F/TDF", "Brand F/TAF", "CAB")
product_colors <- c(
  "Brand F/TDF"   = "#156937",
  "Generic F/TDF" = "#23AF5B",
  "Brand F/TAF"   = "#F79F00",
  "CAB"           = "#AE82C4"
)
payer_colors <- c(
  "FFS MEDICAID" = "#E41A1C",
  "COMMERCIAL"   = "#377EB8",
  "MEDICARE"     = "#984EA3",
  "MGD MEDICAID" = "#FF7F00",
  "ASSISTANCE"   = "#999999"
)


#### 0. READ IN DATA ####
# Description: Load raw IQVIA/Gilead claims data, patient demographics, provider
#   information, plan information, and rejected PrEP claims. Apply NDC-to-product
#   and NDC-to-brand lookups, parse dates, and remove an excluded NDC.

# Patient demographics
ptnt <- read_csv(
  file.path(project_dir, "GileadData/rstudio-export/STG_IQVIA_LAAD_PTNT_HIV.csv"),
  col_types = cols()
)

# Insurance plan information
plan <- read_csv(
  file.path(project_dir, "GileadData/rstudio-export/STG_IQVIA_LAAD_PLAN_HIV.csv"),
  col_types = cols()
)

# Provider information (specialty, NPI, ZIP)
prvdr <- read_csv(
  file.path(project_dir, "GileadData/rstudio-export/PrEPProviders_20250818.csv"),
  col_types = cols(prvdr_id = col_double())
)

# Dispensed PrEP claims (previously merged with plan info)
obs <- read_csv(
  file.path(project_dir, "GileadData/rstudio-export/GileadFilteredPrEP_20250818.csv"),
  col_types = cols(ndc11 = col_character())   # preserve leading zeroes
) %>%
  mutate(
    prep_dt      = as.Date(prep_dt),
    fhiv_dt      = as.Date(fhiv_dt),
    fhiv_dt_2    = as.Date(fhiv_dt_2),
    year         = year(prep_dt),
    product      = ndc_product_map[ndc11],
    brand_generic = case_when(
      is.na(ndc11) ~ "CAB",
      TRUE          ~ ndc_brand_map[ndc11]
    )
  ) %>%
  filter(ndc11 != "00024065401")   # exclude flagged NDC

# Rejected PrEP claims
rej <- read_csv(
  file.path(project_dir, "GileadData/rstudio-export/IQVIA_RejectedPrEPClaims_filtered20251013.csv"),
  col_types = cols()
) %>%
  mutate(
    product      = ndc_product_map[ndc11],
    product      = factor(product),
    brand_generic = case_when(
      is.na(ndc11) ~ "CAB",
      TRUE          ~ ndc_brand_map[ndc11]
    ),
    prep_dt = as.Date(prep_dt),
    month   = floor_date(prep_dt, "month")
  ) %>%
  filter(ndc11 != "00024065401") %>%
  left_join(ptnt, by = "ptnt_id") %>%
  mutate(ptnt_age = year(prep_dt) - ptnt_brth_yr) %>%
  filter(ptnt_age >= 13, ptnt_age <= 100)


# Restrict all analyses to complete quarters
obs <- obs %>% filter(prep_dt <= STUDY_END)
rej <- rej %>% filter(prep_dt <= STUDY_END)
cat("Filled claims:", nrow(obs), " Rejected claims:", nrow(rej), "\n")


#### 1. TABLE 1: PATIENT-LEVEL DEMOGRAPHICS ####
# Description: Combine dispensed and rejected claims into a patient-level dataset
#   (one row per patient, based on first PrEP fill). Summarize age, sex, payer,
#   provider specialty, number of fills, and California region. Restrict to patients
#   who had at least one dispensed claim.

# Shared provider variable renaming applied after joining prvdr
rename_prvdr_vars <- function(df) {
  df %>%
    rename(
      prvdr_addr           = addr,
      prvdr_city           = city,
      prvdr_dea            = dea_num,
      prvdr_firstname      = frst_nm,
      prvdr_lastname       = lst_nm,
      prvdr_me             = me_num,
      prvdr_npi            = npi_num,
      prvdr_org            = org_nm,
      prvdr_phone          = phn_num,
      prvdr_prescription_id = pres_id,
      prvdr_state          = st_cd,
      prvdr_zip            = zip_cd
    )
}

# Combine dispensed and rejected claims; join plan and provider info
demo <- bind_rows(
  obs %>% mutate(filled = 1, rej_grp = NA) %>%
    select(ptnt_id, plantrak_id, prep_dt, prvdr_id, ptnt_age, ptnt_gndr,
           ptnt_zip3, filled, product, brand_generic, ndc11, rej_grp),
  rej %>% mutate(filled = 0) %>%
    select(ptnt_id, plantrak_id, prep_dt, prvdr_id, ptnt_age, ptnt_gndr,
           ptnt_zip3, filled, product, brand_generic, ndc11, rej_grp)
) %>%
  left_join(plan,  by = "plantrak_id") %>%
  left_join(prvdr, by = "prvdr_id") %>%
  rename_prvdr_vars() %>%
  mutate(
    spec_category = recode_specialty(spec_desc),
    spec_pharmacy = case_when(
      spec_category == "PHARMACY" ~ "PHARMACY",
      is.na(spec_category)        ~ NA_character_,
      TRUE                        ~ "OTHER"
    )
  )

# Collapse to one row per patient using first fill for demographics;
# mode for ZIP, payer, and provider specialty
ptnt_level <- demo %>%
  mutate(prvdr_zip5 = str_sub(prvdr_zip, 1, 5)) %>%
  arrange(ptnt_id, prep_dt) %>%
  group_by(ptnt_id) %>%
  summarise(
    first_prep_dt     = first(prep_dt),
    ptnt_age          = first(ptnt_age),
    ptnt_gndr         = first(ptnt_gndr),
    # Most-frequent patient ZIP
    ptnt_zip3         = ptnt_zip3[which.max(tabulate(match(ptnt_zip3, unique(ptnt_zip3))))],
    # Most-frequent payer
    mthd_of_pmnt_summary = {
      freq_tbl <- table(mthd_of_pmnt)
      names(freq_tbl)[which.max(freq_tbl)]
    },
    # Most-frequent provider ZIP
    prvdr_zip5        = prvdr_zip5[which.max(tabulate(match(prvdr_zip5, unique(prvdr_zip5))))],
    # Most-frequent provider specialty
    prvdr_specialty_mode = spec_category[which.max(tabulate(match(spec_category, unique(spec_category))))],
    # Flag: did this patient ever use a pharmacy prescriber?
    ever_pharmacy     = as.integer(any(spec_pharmacy == "PHARMACY", na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  mutate(
    payer_group = recode(mthd_of_pmnt_summary, !!!payer_group_labels)
  ) %>%
  left_join(obs %>% count(ptnt_id, name = "n_dispensed"), by = "ptnt_id") %>%
  left_join(rej %>% count(ptnt_id, name = "n_rejected"),  by = "ptnt_id") %>%
  mutate(
    n_dispensed    = coalesce(n_dispensed, 0L),
    n_rejected     = coalesce(n_rejected,  0L),
    ever_dispensed = case_when(
      n_dispensed >= 1                     ~ "Dispensed",
      n_rejected  >= 1 & n_dispensed == 0 ~ "Rejected",
      TRUE                                 ~ NA_character_
    ),
    ptnt_age_cat = cut(
      ptnt_age,
      breaks = c(13, 18, 25, 35, 45, 55, 65, Inf),
      labels = c("13-18 years", "19-25 years", "26-35 years", "36-45 years",
                 "46-55 years", "56-65 years", "65 years or older"),
      right = TRUE, include.lowest = TRUE
    )
  ) %>%
  filter(ever_dispensed == "Dispensed") %>%
  left_join(zip3_to_region, by = "ptnt_zip3") %>%
  # Join provider city/county from ZIP code database
  left_join(
    zip_code_db %>% filter(state == "CA") %>% select(zipcode, major_city, county),
    by = c("prvdr_zip5" = "zipcode")
  ) %>%
  mutate(
    prvdr_specialty_short = collapse_specialty(prvdr_specialty_mode),
    ptnt_gndr             = fct_infreq(factor(ptnt_gndr)),
    payer_group           = fct_infreq(factor(payer_group)),
    ca_region             = fct_infreq(factor(ca_region)),
    prvdr_specialty_short = fct_infreq(factor(prvdr_specialty_short)) %>%
      fct_relevel("INFECTIOUS DISEASE", after = 0) %>%
      fct_relevel("OTHER", after = Inf),
    ever_pharmacy         = factor(ever_pharmacy, levels = c(1, 0), labels = c("Yes", "No"))
  )

# Table 1
table1(
  ~ ptnt_age + ptnt_age_cat + ptnt_gndr + payer_group +
    prvdr_specialty_short + n_dispensed + ever_pharmacy + ca_region,
  data = ptnt_level,
  render.continuous = render_cont_iqr
)


#### 2. TABLE 2: CLAIM-LEVEL DESCRIPTIVES ####
# Description: Observation-level (one row per claim) summary of PrEP product,
#   payer, provider specialty, and California region, stratified by whether the
#   claim was dispensed or rejected.

prep_level <- demo %>%
  left_join(zip3_to_region, by = "ptnt_zip3") %>%  # join first so ca_region exists
  mutate(
    payer_group = case_when(
      mthd_of_pmnt == "MEDICARE"                ~ "Medicare",
      grepl("MEDICAID", mthd_of_pmnt)           ~ "Medicaid",
      mthd_of_pmnt == "ASSISTANCE"              ~ "Assistance Programs",
      mthd_of_pmnt == "CASH"                    ~ "Cash",
      mthd_of_pmnt == "COMMERCIAL"              ~ "Commercial",
      TRUE                                       ~ NA_character_
    ),
    product_brand = case_when(
      product == "CAB" | brand_generic == "CAB"               ~ "Cabotegravir",
      product == "TAF"                                         ~ "F/TAF",
      product == "TDF" & brand_generic == "Generic"           ~ "Generic F/TDF (gF/TDF)",
      product == "TDF" & brand_generic == "Brand"             ~ "F/TDF",
      TRUE                                                     ~ NA_character_
    ),
    spec_category         = recode_specialty(spec_desc),
    spec_pharmacy         = case_when(
      spec_category == "PHARMACY" ~ "PHARMACY",
      is.na(spec_category)        ~ NA_character_,
      TRUE                        ~ "OTHER"
    ),
    prvdr_specialty_short = collapse_specialty(spec_category),
    ca_region             = fct_infreq(factor(ca_region)),
    rej_grp               = fct_infreq(factor(rej_grp)),
    product_brand         = fct_infreq(factor(product_brand)),
    payer_group           = fct_infreq(factor(payer_group)),
    prvdr_specialty_short = fct_infreq(factor(prvdr_specialty_short)) %>%
      fct_relevel("INFECTIOUS DISEASE", after = 0) %>%
      fct_relevel("OTHER", after = Inf),
    spec_pharmacy         = factor(spec_pharmacy),
    filled                = factor(filled, levels = c(1, 0))
  )

# Table 2 (stratified by dispensed vs. rejected)
table1(
  ~ product_brand + payer_group + prvdr_specialty_short + spec_pharmacy + rej_grp + ca_region | filled,
  data = prep_level,
  render.continuous = render_cont_iqr
)

# Market share: each product's share of filled claims by year, and in Q4 2019
# (first quarter after SB159), reported in Results and Discussion
fill_share <- prep_level %>%
  filter(filled == 1) %>%
  mutate(year = year(prep_dt))
fill_share %>%
  count(year, product_brand) %>%
  group_by(year) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup() %>%
  print(n = Inf)
fill_share %>%
  filter(prep_dt >= as.Date("2019-10-01"), prep_dt <= as.Date("2019-12-31")) %>%
  count(product_brand) %>%
  mutate(pct = n / sum(n) * 100)


#### 3. PHARMACIST PREP PRESCRIBING: INTERRUPTED TIME SERIES ####
# Description: Restrict to first fill per patient; join provider specialty; count
#   unique pharmacy prescribers per quarter. Fit a Poisson ITS model to estimate
#   whether SB159 changed the rate of unique pharmacist prescribers over time.
#   Plot observed data alongside model-predicted pre/post trends and counterfactual.

# First fill per patient with provider specialty
obs_pharm <- obs %>%
  group_by(ptnt_id) %>%
  slice_min(prep_dt, n = 1) %>%
  ungroup() %>%
  left_join(prvdr, by = "prvdr_id") %>%
  rename_prvdr_vars() %>%
  mutate(
    spec_category = recode_specialty(spec_desc),
    spec_pharmacy = case_when(
      spec_category == "PHARMACY" ~ "PHARMACY",
      is.na(spec_category)        ~ NA_character_,
      TRUE                        ~ "OTHER"
    )
  )

# Unique pharmacy prescribers per quarter (ITS design)
provider_data <- obs_pharm %>%
  filter(spec_pharmacy == "PHARMACY") %>%
  mutate(
    year         = year(prep_dt),
    quarter      = quarter(prep_dt),
    year_quarter = paste0(year, " Q", quarter)
  ) %>%
  group_by(year, quarter, year_quarter) %>%
  summarise(n_pharmacists = n_distinct(prvdr_npi), .groups = "drop") %>%
  arrange(year, quarter) %>%
  mutate(
    time_index         = row_number() - 1,
    # SB159 took effect October 7, 2019 (quarter 19). The post period starts with the
    # first full quarter after it took effect (Q1 2020, index 20), allowing time for
    # pharmacists to complete training and begin prescribing.
    interruption_SB159 = as.integer(time_index >= 20)
  )

# Median [IQR] prescribing pharmacists per quarter, before and after SB159
provider_data %>%
  group_by(interruption_SB159) %>%
  summarise(median = median(n_pharmacists),
            q1     = quantile(n_pharmacists, 0.25),
            q3     = quantile(n_pharmacists, 0.75))

# Poisson ITS model: time trend × SB159 interruption, with time centered at the
# first post-SB159 quarter (index 20)
fit_pharm <- glm(
  n_pharmacists ~ I(time_index - 20) * interruption_SB159,
  family = poisson,
  data   = provider_data
)
summary(fit_pharm)

# Incidence rate ratios with 95% CIs
exp(cbind(IRR = coef(fit_pharm), confint(fit_pharm)))

# Pearson dispersion check (values >> 1 suggest overdispersion)
sum(residuals(fit_pharm, type = "pearson")^2) / fit_pharm$df.residual

# Counterfactual vs. actual at last observed time point
last_time <- max(provider_data$time_index)

counterfactual_count <- predict(
  fit_pharm,
  newdata = data.frame(time_index = last_time, interruption_SB159 = 0),
  type = "response"
)
actual_count <- predict(
  fit_pharm,
  newdata = data.frame(time_index = last_time, interruption_SB159 = 1),
  type = "response"
)

cat("Counterfactual (pre-trend continued):", round(counterfactual_count, 1), "pharmacists\n")
cat("Actual (with SB159):",                  round(actual_count, 1),         "pharmacists\n")
cat("Difference:",                           round(actual_count - counterfactual_count, 1), "\n")

# Build prediction grid for plotting (both pre and post trajectories)
pred_data <- expand.grid(
  time_index         = seq(min(provider_data$time_index), max(provider_data$time_index)),
  interruption_SB159 = c(0, 1)
) %>%
  mutate(
    predicted  = predict(fit_pharm, newdata = ., type = "response"),
    link_fit   = predict(fit_pharm, newdata = ., type = "link", se.fit = TRUE)$fit,
    link_se    = predict(fit_pharm, newdata = ., type = "link", se.fit = TRUE)$se.fit,
    lower      = exp(link_fit - 1.96 * link_se),
    upper      = exp(link_fit + 1.96 * link_se)
  )

interruption_point <- max(provider_data$time_index[provider_data$interruption_SB159 == 0])

pred_pre_actual        <- pred_data %>% filter(interruption_SB159 == 0, time_index <= interruption_point)
pred_pre_counterfactual <- pred_data %>% filter(interruption_SB159 == 0, time_index > interruption_point + 1)
pred_post              <- pred_data %>% filter(interruption_SB159 == 1, time_index > interruption_point + 1)

x_breaks <- seq(min(provider_data$time_index), max(provider_data$time_index), by = 2)

p1 <- ggplot() +
  geom_point(
    data = provider_data,
    aes(x = time_index, y = n_pharmacists, color = factor(interruption_SB159)),
    alpha = 0.6, size = 3
  ) +
  # Pre-SB159 actual trend (solid blue)
  geom_ribbon(data = pred_pre_actual, aes(x = time_index, ymin = lower, ymax = upper),
              fill = "#2494BD", alpha = 0.2) +
  geom_line(data = pred_pre_actual, aes(x = time_index, y = predicted),
            color = "#2494BD", linewidth = 1) +
  # Pre-SB159 counterfactual (dashed blue)
  geom_ribbon(data = pred_pre_counterfactual, aes(x = time_index, ymin = lower, ymax = upper),
              fill = "#2494BD", alpha = 0.2) +
  geom_line(data = pred_pre_counterfactual, aes(x = time_index, y = predicted),
            color = "#2494BD", linewidth = 1, linetype = "dashed") +
  # Post-SB159 actual trend (solid red)
  geom_ribbon(data = pred_post, aes(x = time_index, ymin = lower, ymax = upper),
              fill = "#BD4D24", alpha = 0.2) +
  geom_line(data = pred_post, aes(x = time_index, y = predicted),
            color = "#BD4D24", linewidth = 1) +
  geom_vline(xintercept = interruption_point, linetype = "dashed", color = "grey50") +
  scale_color_manual(values = c("0" = "#2494BD", "1" = "#BD4D24"),
                     labels = c("Pre-SB159", "Post-SB159")) +
  scale_x_continuous(breaks = x_breaks, labels = time_to_date(x_breaks)) +
  labs(
    x = "Time (quarters)", y = "Number of Pharmacists",
    color  = "California Senate Bill (SB) 159"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

p1


#### 3B. GEOGRAPHIC ANALYSIS OF PHARMACIST PRESCRIBING ####
# Description: Change in the number of prescribing pharmacists from pre- to post-SB159
#   in each provider ZIP code. ZIPs are classified as urban (> 1,000 residents per
#   square mile) or rural, and urban and rural changes are compared with a Wilcoxon
#   rank sum test. The Results statement that growth was proportional across urban and
#   rural areas (p > .4) uses changes per 10,000 residents (second test below); the
#   test of absolute changes is also shown. County totals feed Figure S2.

# Join provider ZIP and flag pre vs. post SB159
obs_pharm_geo <- obs_pharm %>%
  mutate(interruption_SB159 = as.integer(prep_dt > SB159_DATE))

# Change in prescribers per provider ZIP, pre vs. post SB159
geo_analysis <- obs_pharm_geo %>%
  group_by(prvdr_zip, interruption_SB159) %>%
  summarise(
    n_pharmacists    = n_distinct(prvdr_npi),
    n_prescriptions  = n(),
    .groups = "drop"
  ) %>%
  pivot_wider(
    id_cols     = prvdr_zip,
    names_from  = interruption_SB159,
    values_from = c(n_pharmacists, n_prescriptions),
    names_prefix = "period_",
    values_fill  = list(n_pharmacists = 0, n_prescriptions = 0)
  ) %>%
  mutate(
    change_pharmacists    = n_pharmacists_period_1   - n_pharmacists_period_0,
    change_prescriptions  = n_prescriptions_period_1 - n_prescriptions_period_0,
    fold_change_pharmacists = if_else(
      n_pharmacists_period_0 == 0, NA_real_,
      n_pharmacists_period_1 / n_pharmacists_period_0
    )
  ) %>%
  filter(prvdr_zip %in% (zip_code_db %>% filter(state == "CA") %>% pull(zipcode)))

# Urban vs. rural classification (threshold: > 1,000 residents/sq mi)
zip_urban <- geo_analysis %>%
  left_join(
    zip_code_db %>% select(zipcode, major_city, population_density),
    by = c("prvdr_zip" = "zipcode")
  ) %>%
  mutate(urban = if_else(population_density > 1000, "Urban", "Rural"))

zip_urban %>%
  group_by(urban) %>%
  summarise(
    mean_change   = mean(change_pharmacists, na.rm = TRUE),
    median_change = median(change_pharmacists, na.rm = TRUE),
    n_zips        = n()
  )

wilcox.test(change_pharmacists ~ urban, data = zip_urban)

# County-level aggregation
zip_coords <- geo_analysis %>%
  left_join(
    zip_code_db %>% select(zipcode, county, state, population, population_density),
    by = c("prvdr_zip" = "zipcode")
  )

county_analysis <- zip_coords %>%
  group_by(county) %>%
  summarise(
    total_change     = sum(change_pharmacists, na.rm = TRUE),
    mean_change      = mean(change_pharmacists, na.rm = TRUE),
    total_population = sum(population, na.rm = TRUE),
    n_zips           = n(),
    .groups = "drop"
  ) %>%
  mutate(change_per_100k = (total_change / total_population) * 100000) %>%
  arrange(desc(total_change))

# Counties with the largest increases (absolute and per 100,000 residents)
head(select(county_analysis, county, total_change, change_per_100k, total_population), 10)
head(select(arrange(county_analysis, desc(change_per_100k)), county, total_change, change_per_100k, total_population), 10)

# County-level data for Figure S2
write_csv(county_analysis, file.path(output_dir, "FigureS2_county_change_in_pharmacists.csv"))

# Urban vs. rural comparison using changes per 10,000 residents
zip_urban_adjusted <- geo_analysis %>%
  left_join(
    zip_code_db %>% filter(state == "CA") %>% select(zipcode, population, population_density),
    by = c("prvdr_zip" = "zipcode")
  ) %>%
  filter(!is.na(population), population > 0) %>%
  mutate(
    rate_pharmacists_pre   = (n_pharmacists_period_0   / population) * 10000,
    rate_pharmacists_post  = (n_pharmacists_period_1   / population) * 10000,
    rate_prescriptions_pre = (n_prescriptions_period_0 / population) * 10000,
    rate_prescriptions_post = (n_prescriptions_period_1 / population) * 10000,
    change_rate_pharmacists    = rate_pharmacists_post  - rate_pharmacists_pre,
    change_rate_prescriptions  = rate_prescriptions_post - rate_prescriptions_pre,
    urban = if_else(population_density > 1000, "Urban", "Rural")
  )

zip_urban_adjusted %>%
  group_by(urban) %>%
  summarise(
    mean_change_rate     = mean(change_rate_pharmacists, na.rm = TRUE),
    median_change_rate   = median(change_rate_pharmacists, na.rm = TRUE),
    mean_change_absolute = mean(change_pharmacists, na.rm = TRUE),
    n_zips               = n()
  )

wilcox.test(change_rate_pharmacists ~ urban, data = zip_urban_adjusted)

#### 3C. RETENTION AND PREP DURATION BY PROVIDER TYPE (TABLE 3) ####
# Description: Among patients initiating PrEP after SB159 (≥ 2019-10-07), compare
#   total days on PrEP and total prescription count by initiating provider specialty.
#   Use negative binomial regression adjusting for age and sex.

# Patient-level retention: days of coverage and prescription count
build_retention_data <- function(obs_data) {
  obs_data %>%
    left_join(prvdr, by = "prvdr_id") %>%
    mutate(days_protection = if_else(product == "CAB", 56, as.numeric(qty))) %>%
    group_by(ptnt_id) %>%
    summarise(
      total_days_prep    = sum(days_protection, na.rm = TRUE),
      total_prescriptions = n(),
      .groups = "drop"
    ) %>%
    left_join(
      obs_pharm %>% select(ptnt_id, spec_category, ptnt_age, ptnt_gndr, first_prep_dt = prep_dt),
      by = "ptnt_id"
    ) %>%
    mutate(
      spec_category_pharm = recode_specialty_pharm(spec_category),
      spec_category_pharm = relevel(factor(spec_category_pharm), ref = "PHARMACY"),
      ptnt_gndr           = relevel(factor(ptnt_gndr), ref = "M")
    ) %>%
    filter(first_prep_dt >= SB159_DATE)
}

# All products
prep_retention <- build_retention_data(obs)

# Descriptive summary: median [IQR] prescriptions by specialty
prep_retention %>%
  group_by(spec_category_pharm) %>%
  summarise(
    median = median(total_prescriptions, na.rm = TRUE),
    iqr25  = quantile(total_prescriptions, 0.25, na.rm = TRUE),
    iqr75  = quantile(total_prescriptions, 0.75, na.rm = TRUE),
    mean   = mean(total_prescriptions, na.rm = TRUE)
  )

# Function: fit NB model and return tidy coefficient table with IRRs
fit_nb_table <- function(data, outcome_var) {
  formula_str <- paste(outcome_var, "~ ptnt_age + ptnt_gndr + spec_category_pharm")
  model       <- glm.nb(as.formula(formula_str), data = data)
  
  tidy(model, conf.int = TRUE, exp = TRUE) %>%
    mutate(
      pct_change = (estimate - 1) * 100,
      term = recode(term,
                    "(Intercept)"                          = "Intercept",
                    "ptnt_age"                             = "Age (years)",
                    "ptnt_gndrF"                           = "Gender: Female",
                    "ptnt_gndrU"                           = "Gender: Unknown",
                    "spec_category_pharmFAMILY MEDICINE"   = "Specialty: Family Medicine",
                    "spec_category_pharmINFECTIOUS DISEASE" = "Specialty: Infectious Disease",
                    "spec_category_pharmINTERNAL MEDICINE" = "Specialty: Internal Medicine",
                    "spec_category_pharmNP"                = "Specialty: Nurse Practitioner",
                    "spec_category_pharmOTHER"             = "Specialty: Other",
                    "spec_category_pharmPHYSICIAN ASSISTANT" = "Specialty: Physician Assistant"
      )
    ) %>%
    select(term, estimate, pct_change, p.value, conf.low, conf.high)
}

# All-products models: Days on PrEP
fit_nb_table(prep_retention, "total_days_prep") %>%
  kable(digits = 3, col.names = c("Term", "Rate Ratio", "% Change", "P-value", "95% CI Lower", "95% CI Upper"),
        caption = "NB Regression: Total Days on PrEP (all products)") %>%
  kable_styling(bootstrap_options = c("striped", "hover", "condensed"), full_width = FALSE)

#### 4. PRIOR AUTHORIZATION REJECTION RATES ####
# Description: Rejected claims are counted per quarter within cells of age, sex,
#   3-digit ZIP, payer, and product. The outcome is the number of rejections due to
#   prior authorization (PA), with log(total rejected claims) as the offset, so the
#   models estimate the share of rejections due to PA. Models:
#     - Primary (fit_product_no_ffs): product, payer x period, and time x period, with a
#       ZIP3 random intercept and constant zero inflation. Excludes FFS Medicaid generic
#       F/TDF claims, which spiked because of a formulary delay (Oct 2020 to Dec 2021).
#     - With FFS Medicaid generic F/TDF included (fit_product), sensitivity.
#     - F/TDF only (fit_pa_ftdf): branded and generic F/TDF combined (no product term),
#       the only product sold both before and after SB159. Its commercial pre/post change
#       is the 48% decline reported in the abstract and Results (model described in Supplement S1).
#   Product comparisons (including generic vs branded F/TDF) and payer comparisons in
#   the Results come from the primary model.
#     - Payer as a main effect only (fit_pa_overall_no_ffs): overall pre/post change.
#   Time is centered at the SB159 quarter, so sb159_interruption is the change at SB159.

# Function: prepare rejection summary for PA rate models
prep_rej_summary <- function(df, exclude_ffs_generic = FALSE) {
  df %>%
    left_join(plan, by = "plantrak_id") %>%
    filter(mthd_of_pmnt != "CASH") %>%
    mutate(
      sb159_interruption = as.integer(prep_dt > SB159_DATE),
      quarter            = floor_date(prep_dt, "quarter"),
      time_quarter       = interval(min(quarter, na.rm = TRUE), quarter) %/% months(3),
      product_brand      = case_when(
        brand_generic == "CAB" | product == "CAB"     ~ "CAB",
        brand_generic == "Generic" & product == "TDF" ~ "Generic F/TDF",
        brand_generic == "Brand"   & product == "TDF" ~ "Brand F/TDF",
        product == "TAF"                              ~ "Brand F/TAF"
      ),
      ptnt_gndr     = relevel(factor(ptnt_gndr),     ref = "M"),
      mthd_of_pmnt  = relevel(factor(mthd_of_pmnt),  ref = "COMMERCIAL"),
      product_brand = relevel(factor(product_brand), ref = "Brand F/TDF")
    ) %>%
    # Exclude pre-generic period (generic F/TDF not available before Jan 2017)
    filter(!(product_brand == "Generic F/TDF" & prep_dt <= as.Date("2017-01-01"))) %>%
    { if (exclude_ffs_generic)
      filter(., !(product_brand == "Generic F/TDF" & mthd_of_pmnt == "FFS MEDICAID"))
      else . } %>%
    group_by(time_quarter, sb159_interruption, ptnt_age, ptnt_gndr,
             ptnt_zip3, mthd_of_pmnt, product_brand) %>%
    summarise(
      total_rej_claims = n(),
      n_quarter_pa     = sum(rej_grp == "Prior Authorization Required", na.rm = TRUE),
      .groups = "drop"
    )
}

# Function: fit zero-inflated NB model for PA rejection rate. Time is centered at the
# SB159 quarter, so sb159_interruption is the pre/post change at SB159.
fit_pa_model <- function(data) {
  data <- mutate(data, time_centered = time_quarter - SB159_TIME)
  fit <- glmmTMB(
    n_quarter_pa ~ ptnt_age + ptnt_gndr + product_brand +
      mthd_of_pmnt * sb159_interruption +
      time_centered * sb159_interruption +
      (1 | ptnt_zip3),
    ziformula = ~1,
    family    = nbinom2,
    offset    = log(total_rej_claims),
    data      = data
  )
  print(summary(fit))
  print(exp(confint(fit, parm = "beta_", level = 0.95)))
  invisible(fit)
}

# Function: overall pre/post change, with payer as a main effect only
fit_pa_overall <- function(data) {
  data <- mutate(data, time_centered = time_quarter - SB159_TIME)
  glmmTMB(
    n_quarter_pa ~ ptnt_age + ptnt_gndr + product_brand + mthd_of_pmnt +
      time_centered * sb159_interruption +
      (1 | ptnt_zip3),
    ziformula = ~1,
    family    = nbinom2,
    offset    = log(total_rej_claims),
    data      = data
  )
}

# Quarter-to-date mapping for x-axis labels
quarter_date_map <- rej %>%
  mutate(time_quarter = interval(
    floor_date(min(prep_dt, na.rm = TRUE), "quarter"),
    floor_date(prep_dt, "quarter")
  ) %/% months(3)) %>%
  group_by(time_quarter) %>%
  summarise(quarter_start = floor_date(min(prep_dt, na.rm = TRUE), "quarter"), .groups = "drop")

# Primary analysis (excluding FFS Medicaid generic F/TDF)
rej_summary_no_ffs <- prep_rej_summary(rej, exclude_ffs_generic = TRUE)
fit_product_no_ffs <- fit_or_load("pa_no_ffs", fit_pa_model(rej_summary_no_ffs))
fit_pa_overall_no_ffs <- fit_or_load("pa_overall_no_ffs", fit_pa_overall(rej_summary_no_ffs))

# Sensitivity: include FFS Medicaid generic F/TDF
rej_summary <- prep_rej_summary(rej, exclude_ffs_generic = FALSE)
fit_product <- fit_or_load("pa_with_ffs", fit_pa_model(rej_summary))

# Overall pre/post change at SB159 (reported in Results)
rr_lincom(fit_pa_overall_no_ffs, c(sb159_interruption = 1), "Overall pre/post change")

# Pre/post change for commercial insurance, the reference payer
rr_lincom(fit_product_no_ffs, c(sb159_interruption = 1), "Commercial pre/post change")

# F/TDF only (branded and generic combined), the only product with both a pre and a
# post period. Same specification as the primary model without the product term, so
# commercial insurance is the reference. The commercial pre/post change is reported in
# the abstract and Results (model described in Supplement S1); slopes and payer
# interactions are printed here for reference and are not reported in the manuscript.
rej_summary_ftdf <- rej_summary_no_ffs %>%
  filter(product_brand %in% c("Brand F/TDF", "Generic F/TDF")) %>%
  droplevels() %>%
  mutate(time_centered = time_quarter - SB159_TIME)
fit_pa_ftdf <- fit_or_load("pa_ftdf_combined", glmmTMB(
  n_quarter_pa ~ ptnt_age + ptnt_gndr +
    mthd_of_pmnt * sb159_interruption +
    time_centered * sb159_interruption +
    (1 | ptnt_zip3),
  ziformula = ~1, family = nbinom2, offset = log(total_rej_claims),
  data = rej_summary_ftdf
))
rr_lincom(fit_pa_ftdf, c(sb159_interruption = 1), "F/TDF: commercial pre/post change")
rr_lincom(fit_pa_ftdf, c(time_centered = 1), "F/TDF: commercial pre-SB159 slope per quarter")
rr_lincom(fit_pa_ftdf, c(time_centered = 1, "sb159_interruption:time_centered" = 1),
          "F/TDF: commercial post-SB159 slope per quarter")
rr_lincom(fit_pa_ftdf, c("sb159_interruption:time_centered" = 1), "F/TDF: change in slope")
for (py in c("ASSISTANCE", "FFS MEDICAID", "MEDICARE", "MGD MEDICAID")) {
  print(rr_lincom(fit_pa_ftdf, setNames(1, paste0("mthd_of_pmnt", py, ":sb159_interruption")),
                  paste("F/TDF:", py, "x SB159, relative to commercial")))
}

# Observed share of F/TDF rejections due to PA, before vs after SB159 (commercial)
rej_summary_ftdf %>%
  filter(mthd_of_pmnt == "COMMERCIAL") %>%
  group_by(sb159_interruption) %>%
  summarise(rejected = sum(total_rej_claims), pa = sum(n_quarter_pa), .groups = "drop") %>%
  mutate(pct_pa = pa / rejected * 100)

# Each product's share of rejected claims by calendar year after SB159
rej_summary_no_ffs %>%
  filter(sb159_interruption == 1) %>%
  mutate(year = year(min(quarter_date_map$quarter_start)) + time_quarter %/% 4) %>%
  group_by(year, product_brand) %>%
  summarise(rejected = sum(total_rej_claims), pa = sum(n_quarter_pa), .groups = "drop_last") %>%
  mutate(pct_pa = pa / rejected * 100, share_of_rejected = rejected / sum(rejected) * 100) %>%
  ungroup()

# Observed share of rejected claims due to prior authorization, by period
pa_share <- function(data) {
  data %>%
    group_by(sb159_interruption) %>%
    summarise(rejected = sum(total_rej_claims), pa = sum(n_quarter_pa), pct_pa = pa / rejected * 100)
}
pa_share(rej_summary_no_ffs)
pa_share(filter(rej_summary_no_ffs, product_brand %in% c("Brand F/TDF", "Generic F/TDF")))

# Observed share by product after SB159, and each product's share of PA rejections
rej_summary_no_ffs %>%
  filter(sb159_interruption == 1) %>%
  group_by(product_brand) %>%
  summarise(rejected = sum(total_rej_claims), pa = sum(n_quarter_pa), pct_pa = pa / rejected * 100) %>%
  mutate(share_of_pa_rejections = pa / sum(pa) * 100)

# Figure 2: share of rejections due to PA by product (Panel A) and number of PA
# rejections (Panel B), excluding FFS Medicaid generic F/TDF
pa_obs <- rej_summary_no_ffs %>%
  group_by(time_quarter, product_brand) %>%
  summarise(
    total_rej  = sum(total_rej_claims,  na.rm = TRUE),
    pa_rej     = sum(n_quarter_pa,      na.rm = TRUE),
    prop_pa    = pa_rej / total_rej,
    post_sb159 = max(sb159_interruption, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(quarter_date_map, by = "time_quarter") %>%
  mutate(product_brand = factor(product_brand, levels = product_levels))

sb159_start_date <- pa_obs %>% filter(post_sb159 == 1) %>% pull(quarter_start) %>% min()
date_limits      <- range(pa_obs$quarter_start, na.rm = TRUE)

x_scale <- scale_x_date(limits = date_limits, date_breaks = "3 months",
                        date_labels = "%b-%Y", expand = c(0.01, 0))
vline   <- geom_vline(xintercept = as.numeric(sb159_start_date),
                      linetype = "dashed", color = "gray50", linewidth = 0.8)

p_rate <- ggplot(pa_obs, aes(x = quarter_start, y = prop_pa, color = product_brand)) +
  geom_line(linewidth = 1) + geom_point(size = 2, alpha = 0.6) + vline +
  scale_color_manual(values = product_colors, name = "PrEP Product") +
  scale_y_continuous(limits = c(0, .12), labels = percent_format(accuracy = 1)) +
  x_scale +
  labs(y = "Proportion of Rejections Due to PA") +
  theme_minimal(base_size = 14) +
  theme(axis.title.x = element_blank(), axis.text.x = element_blank(),
        panel.grid.minor = element_blank())

p_vol <- ggplot(pa_obs, aes(x = quarter_start, y = pa_rej, fill = product_brand)) +
  geom_col(position = "stack", alpha = 0.7) + vline +
  scale_fill_manual(values = product_colors) +
  scale_y_continuous(limits = c(0, 1000), labels = comma) +
  x_scale +
  labs(x = "Quarter", y = "PA Rejections (n)") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none", panel.grid.minor = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1))

p5 <- (p_rate / p_vol) + plot_annotation(tag_levels = "A")   # Panels A and B, as in the Figure 2 caption
p5

# Figure S3: generic F/TDF PA rejections by payer, showing the FFS Medicaid spike
rej_summary_quarter <- rej_summary %>%
  filter(!(product_brand == "Generic F/TDF" & time_quarter <= 5)) %>%
  group_by(time_quarter, mthd_of_pmnt, product_brand) %>%
  summarise(
    n_quarter_pa     = sum(n_quarter_pa,     na.rm = TRUE),
    total_rej_claims = sum(total_rej_claims, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(product_brand = factor(product_brand, levels = product_levels)) %>%
  left_join(quarter_date_map, by = "time_quarter")

generic_pct <- rej_summary_quarter %>%
  filter(product_brand == "Generic F/TDF") %>%
  group_by(time_quarter, quarter_start) %>%
  mutate(pct_of_total = n_quarter_pa / sum(n_quarter_pa) * 100) %>%
  ungroup()

p_option2 <- ggplot(generic_pct,
                    aes(x = quarter_start, y = pct_of_total, color = mthd_of_pmnt, group = mthd_of_pmnt)) +
  geom_line(linewidth = 1.5) + geom_point(size = 3) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b-%Y", expand = c(0.02, 0)) +
  scale_color_manual(values = payer_colors) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20),
                     labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.05))) +
  labs(
    title    = "Generic F/TDF Rejections by Insurance Type",
    subtitle = "Percentage of total Generic F/TDF rejections per quarter",
    x = "Quarter", y = "% of Total Rejections", color = "Insurance Type"
  ) +
  theme_minimal(base_size = 14) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom", panel.grid.minor = element_blank())

p_option2


#### 5. TOTAL PREP PRESCRIPTIONS FOLLOWING SB159 (GLMMTMB ITS) ####
# Description: Claims record only the patient's 3-digit ZIP, so each filled claim is
#   allocated to counties in two steps: across the ZIP3's 5-digit ZIPs in proportion
#   to ZIP5 population (zipcodeR), then from each ZIP5 to counties using the HUD
#   ZIP-to-county residential ratio. Each ZIP3's weights sum to 1, so each fill is
#   counted once. Weighted fills are summed into county x
#   quarter x sex x age cells. A negative binomial GLMM estimates the pre- and
#   post-SB159 slopes and the change in slope, with:
#     - time x period x sex and time x period x age interactions, so trends can
#       differ by sex and age;
#     - a county random intercept;
#     - AR(1) correlation across quarters within each county.
#   Results are reported by sex and overall (sex-specific slopes averaged, weighted
#   by each sex's share of fills). Slopes are evaluated at the average age in the data.
#   The model was fit once and saved; fit_or_load() reuses the saved fit.

# Load HUD ZIP-to-county residential crosswalk
hud <- read_excel(file.path(project_dir, "GileadData/ZIP_COUNTY_122020.xlsx"))

# Build weighted ZIP3 → county lookup. A ZIP3's fills are split across its ZIP5s by
# ZIP5 population (equal split when no ZIP5 in the ZIP3 has a population, e.g. PO box
# only), then each ZIP5's share is split across counties by its HUD residential ratio.
zip5_share <- hud %>%
  distinct(ZIP) %>%
  mutate(ZIP3 = substr(ZIP, 1, 3)) %>%
  left_join(select(zip_code_db, zipcode, population), by = c("ZIP" = "zipcode")) %>%
  mutate(population = coalesce(population, 0)) %>%
  group_by(ZIP3) %>%
  mutate(zip5_share = if (sum(population) > 0) population / sum(population) else 1 / n()) %>%
  ungroup() %>%
  select(ZIP, zip5_share)

zip3_county_weights <- hud %>%
  mutate(ZIP3 = substr(ZIP, 1, 3)) %>%
  left_join(zip5_share, by = "ZIP") %>%
  group_by(ZIP3, COUNTY) %>%
  summarise(weight = sum(zip5_share * RES_RATIO, na.rm = TRUE), .groups = "drop") %>%
  # Attach human-readable county names from tidycensus fips_codes
  left_join(
    fips_codes %>%
      mutate(county_fips = paste0(state_code, county_code)) %>%
      select(county_fips, county) %>%
      distinct(),
    by = c("COUNTY" = "county_fips")
  ) %>%
  rename(county_name = county)

# Join weights to dispensed claims; compute quarter index and interruption flags
obs_weighted <- obs %>%
  mutate(
    ptnt_zip3           = as.character(ptnt_zip3),
    ptnt_age_scaled10yrs = ptnt_age / 10,
    ptnt_gndr           = relevel(factor(ptnt_gndr), ref = "M"),
    time_quarter        = as.numeric(difftime(prep_dt, min(prep_dt, na.rm = TRUE), units = "days")) / 91.25,
    sb159_interruption  = as.integer(floor(time_quarter) > SB159_TIME),
    sip_interruption    = as.integer(floor(time_quarter) > SIP_TIME)
  ) %>%
  left_join(zip3_county_weights, by = c("ptnt_zip3" = "ZIP3")) %>%
  # Assign CA geographic region by county
  mutate(ca_region = case_when(
    county_name %in% c("Alameda County", "Contra Costa County", "Marin County", "Napa County",
                       "San Francisco County", "San Mateo County", "Santa Clara County",
                       "Solano County", "Sonoma County")                             ~ "Bay Area",
    county_name %in% c("Butte County", "Colusa County", "Del Norte County", "Glenn County",
                       "Humboldt County", "Lake County", "Lassen County", "Mendocino County",
                       "Modoc County", "Plumas County", "Shasta County", "Sierra County",
                       "Siskiyou County", "Tehama County", "Trinity County")         ~ "Northern CA- non-Bay",
    county_name %in% c("Sacramento County", "San Joaquin County", "Stanislaus County",
                       "Yolo County", "Sutter County", "Yuba County")               ~ "Central Valley",
    county_name %in% c("Fresno County", "Kern County", "Kings County", "Madera County",
                       "Merced County", "Tulare County")                             ~ "San Joaquin Valley",
    county_name %in% c("Los Angeles County", "Orange County", "San Diego County",
                       "Santa Barbara County", "Ventura County")                     ~ "Southern CA",
    county_name %in% c("Riverside County", "San Bernardino")                        ~ "Inland Empire",
    county_name %in% c("Monterey County", "San Benito County", "Santa Cruz County") ~ "Central Coast"
  ))

# Aggregate to county-quarter-demographic cell counts (weighted)
obs_summary <- obs_weighted %>%
  rename(county = county_name) %>%
  mutate(
    time_quarter_floor   = floor(time_quarter),
    time_quarter_floor_f = factor(time_quarter_floor)
  ) %>%
  group_by(time_quarter_floor, time_quarter_floor_f, sb159_interruption, sip_interruption,
           ptnt_age, ptnt_age_scaled10yrs, ptnt_gndr, county) %>%
  summarise(n_quarter = round(sum(weight)), .groups = "drop") %>%
  # Exclude unknown sex and the one-day bin at the end of the study period
  filter(ptnt_gndr != "U", time_quarter_floor != 38)

# SB159 model (AR(1) correlation across quarters within county)
model_sb159_prep <- fit_or_load("model_sb159_prep_20261112", dir = file.path(project_dir, "GileadData"), expr = glmmTMB(
  n_quarter ~ time_quarter_floor * sb159_interruption * ptnt_gndr +
    time_quarter_floor * sb159_interruption * ptnt_age_scaled10yrs +
    (1 | county) +
    ar1(time_quarter_floor_f + 0 | county),
  data   = obs_summary,
  family = nbinom2(link = "log")
))
summary(model_sb159_prep)

# Post-SB159 time slopes by sex (as rate ratios per quarter)
emm_slopes <- emtrends(model_sb159_prep,
                       ~ ptnt_gndr | sb159_interruption,
                       var = "time_quarter_floor",
                       at  = list(sb159_interruption = 1))
summary(emm_slopes, infer = TRUE) %>%
  mutate(RR       = exp(time_quarter_floor.trend),
         RR_lower = exp(asymp.LCL),
         RR_upper = exp(asymp.UCL))

emm_age_sb <- emtrends(model_sb159_prep,
                       ~ sb159_interruption + ptnt_gndr,
                       var = "ptnt_age_scaled10yrs")

summary(emm_age_sb, infer = TRUE) %>%
  mutate(RR_per_10yrs = exp(ptnt_age_scaled10yrs.trend),
         RR_lower     = exp(asymp.LCL),
         RR_upper     = exp(asymp.UCL))

# Pre-SB159 time slopes by sex (as rate ratios per quarter)
summary(emtrends(model_sb159_prep,
                 ~ ptnt_gndr | sb159_interruption,
                 var = "time_quarter_floor",
                 at  = list(sb159_interruption = 0)), infer = TRUE) %>%
  mutate(RR       = exp(time_quarter_floor.trend),
         RR_lower = exp(asymp.LCL),
         RR_upper = exp(asymp.UCL))

# Change in slope at SB159 by sex, at the average age in the model data
slope_change <- function(model, period, time_var) {
  at_list <- setNames(list(c(0, 1)), period)
  emtrends(model, as.formula(paste0("~", period, " | ptnt_gndr")),
           var = time_var, at = at_list) %>%
    contrast("revpairwise") %>%
    summary(infer = TRUE) %>%
    mutate(RR = exp(estimate), RR_lower = exp(asymp.LCL), RR_upper = exp(asymp.UCL))
}
slope_change(model_sb159_prep, "sb159_interruption", "time_quarter_floor")

# Overall (both sexes) pre slope, post slope, and change in slope: sex-specific
# estimates averaged with weights equal to each sex's share of PrEP fills
# (reported in Results and Supplemental Materials S2)
overall_slopes <- function(model, period) {
  d  <- model.frame(model)
  sh <- d %>% group_by(ptnt_gndr) %>% summarise(n = sum(n_quarter), .groups = "drop") %>% mutate(w = n / sum(n))
  emt <- emtrends(model, as.formula(paste0("~ ", period, " + ptnt_gndr")),
                  var = "time_quarter_floor", at = setNames(list(c(0, 1)), period), data = d)
  g  <- as.data.frame(summary(emt))
  wt <- sh$w[match(as.character(g$ptnt_gndr), as.character(sh$ptnt_gndr))]
  pre  <- ifelse(g[[period]] == 0, wt, 0)
  post <- ifelse(g[[period]] == 1, wt, 0)
  contrast(emt, method = list("Overall pre slope" = pre, "Overall post slope" = post,
                              "Overall change in slope" = post - pre)) %>%
    summary(infer = TRUE) %>%
    mutate(RR = exp(estimate), RR_lower = exp(asymp.LCL), RR_upper = exp(asymp.UCL))
}
overall_slopes(model_sb159_prep, "sb159_interruption")

# Function: fit linear trends
# Fit linear pre and post trends on observed mean data; extend pre-period
# trend into post period as counterfactual. Expects a column named by y_var
# and a column named sb159_interruption (0 = pre, 1 = post).
fit_linear_trends <- function(data, y_var = "mean_count") {
  base <- data %>%
    group_by(ptnt_gndr, sb159_interruption) %>%
    group_modify(~ {
      mod <- lm(as.formula(paste(y_var, "~ time_quarter_floor")), data = .x)
      newdata <- data.frame(time_quarter_floor = seq(min(.x$time_quarter_floor),
                                                     max(.x$time_quarter_floor),
                                                     length.out = 100))
      pred <- predict(mod, newdata = newdata, interval = "confidence")
      data.frame(time_quarter_floor = newdata$time_quarter_floor,
                 fitted = pred[, "fit"], lower = pred[, "lwr"], upper = pred[, "upr"])
    }) %>%
    ungroup() %>%
    mutate(extended = FALSE)
  
  counterfactual <- data %>%
    filter(sb159_interruption == 0) %>%
    group_by(ptnt_gndr) %>%
    group_modify(~ {
      mod <- lm(as.formula(paste(y_var, "~ time_quarter_floor")), data = .x)
      max_t   <- max(data$time_quarter_floor)
      newdata <- data.frame(time_quarter_floor = seq(max(.x$time_quarter_floor),
                                                     max_t, length.out = 100))
      pred <- predict(mod, newdata = newdata, interval = "confidence")
      data.frame(time_quarter_floor = newdata$time_quarter_floor,
                 fitted = pred[, "fit"], lower = pred[, "lwr"], upper = pred[, "upr"],
                 sb159_interruption = 0, extended = TRUE)
    }) %>%
    ungroup()
  
  bind_rows(base, counterfactual) %>%
    mutate(
      period_color = if_else(sb159_interruption == 0, "#2494BD", "#BD4D24"),
      linetype     = if_else(sb159_interruption == 0 & extended, "dashed", "solid"),
      ptnt_gndr    = factor(ptnt_gndr, levels = c("M", "F"))
    )
}

x_breaks <- seq(0, max(obs_summary$time_quarter_floor), by = 2)
x_labels <- time_to_date(x_breaks)


#### 5C. FIGURE 3: OBSERVED COUNTY-LEVEL PREP PRESCRIPTIONS (WITH CENSORING) ####
# Description: Plot individual county prescription counts per quarter alongside
#   the cross-county mean. Values exceeding sex-specific thresholds are censored
#   and marked with triangles (M > CAP_M; F > CAP_F); county points are no longer drawn,
#   so only the cross-county means and trends appear. Linear pre/post trends
#   with counterfactual extension are overlaid.

# Display caps: only the largest counties (e.g., Los Angeles, San Francisco) exceed them
CAP_M <- 2500
CAP_F <- 75

# Sum across age groups to get county-quarter totals per sex
county_quarter_totals_cens <- obs_summary %>%
  filter(ptnt_gndr %in% c("M", "F")) %>%
  group_by(county, time_quarter_floor, sb159_interruption, ptnt_gndr) %>%
  summarise(n_quarter_total = sum(n_quarter, na.rm = TRUE), .groups = "drop") %>%
  mutate(ptnt_gndr = factor(ptnt_gndr, levels = c("M", "F")))

# Individual county data with censoring flags
obs_data_counties <- county_quarter_totals_cens %>%
  mutate(
    censor_threshold = if_else(ptnt_gndr == "M", CAP_M, CAP_F),
    n_quarter_capped = case_when(
      ptnt_gndr == "M" & n_quarter_total > CAP_M ~ CAP_M,
      ptnt_gndr == "F" & n_quarter_total > CAP_F ~ CAP_F,
      TRUE                                          ~ n_quarter_total
    ),
    censored     = n_quarter_total > censor_threshold,
    period_color = if_else(sb159_interruption == 0, "#A7D1DB", "#EDB39D")
  )

# Cross-county mean with censoring flags
obs_data_mean_cens <- county_quarter_totals_cens %>%
  group_by(time_quarter_floor, sb159_interruption, ptnt_gndr) %>%
  summarise(mean_count = mean(n_quarter_total, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    censor_threshold  = if_else(ptnt_gndr == "M", CAP_M, CAP_F),
    mean_count_capped = case_when(
      ptnt_gndr == "M" & mean_count > CAP_M ~ CAP_M,
      ptnt_gndr == "F" & mean_count > CAP_F ~ CAP_F,
      TRUE                                    ~ mean_count
    ),
    censored     = mean_count > censor_threshold,
    period_color = if_else(sb159_interruption == 0, "#2494BD", "#BD4D24"),
    ptnt_gndr    = factor(ptnt_gndr, levels = c("M", "F"))
  )

# Fit linear trends on uncapped mean data
trend_data_cens <- fit_linear_trends(
  obs_data_mean_cens %>%
    mutate(mean_count = if_else(censored, censor_threshold, mean_count)),
  y_var = "mean_count"
) %>%
  mutate(
    fitted_capped = case_when(
      ptnt_gndr == "M" & fitted > CAP_M ~ CAP_M,
      ptnt_gndr == "F" & fitted > CAP_F ~ CAP_F,
      TRUE                                ~ fitted
    ),
    lower_capped = case_when(
      ptnt_gndr == "M" & lower > CAP_M ~ CAP_M,
      ptnt_gndr == "F" & lower > CAP_F ~ CAP_F,
      TRUE                               ~ lower
    ),
    upper_capped = case_when(
      ptnt_gndr == "M" & upper > CAP_M ~ CAP_M,
      ptnt_gndr == "F" & upper > CAP_F ~ CAP_F,
      TRUE                               ~ upper
    )
  )

p2 <- ggplot() +
  # 95% CI shading (actual periods only, not counterfactual extension)
  geom_ribbon(data = trend_data_cens %>% filter(!extended),
              aes(x = time_quarter_floor, ymin = lower_capped, ymax = upper_capped,
                  fill = period_color),
              alpha = 0.5) +
  # County mean per quarter
  geom_point(data = obs_data_mean_cens %>% filter(!censored),
             aes(x = time_quarter_floor, y = mean_count_capped, color = period_color),
             size = 4, alpha = 0.8, shape = 16) +
  geom_point(data = obs_data_mean_cens %>% filter(censored),
             aes(x = time_quarter_floor, y = mean_count_capped, color = period_color),
             size = 4, alpha = 0.8, shape = 17) +
  # Trend lines (solid = actual, dashed = counterfactual)
  geom_line(data = trend_data_cens,
            aes(x = time_quarter_floor, y = fitted_capped,
                color = period_color, linetype = linetype),
            linewidth = 1.2) +
  scale_color_identity() +
  scale_fill_identity() +
  scale_linetype_identity() +
  geom_vline(xintercept = SB159_TIME, linetype = "dashed",
             color = "gray30", linewidth = 0.5) +
  facet_wrap(~ ptnt_gndr, ncol = 1, scales = "free_y",
             labeller = labeller(ptnt_gndr = c("M" = "Males", "F" = "Females"))) +
  scale_y_continuous(labels = comma) +
  expand_limits(y = 0) +
  scale_x_continuous(breaks = x_breaks, labels = x_labels) +
  labs(
    x        = "Time (quarters since baseline)",
    y        = "PrEP prescriptions per county"
  ) +
  theme_minimal() +
  theme(
    strip.text       = element_text(size = 12, face = "bold"),
    panel.grid.minor = element_blank(),
    axis.text.x      = element_text(angle = 45, hjust = 1)
  )

p2


#### 6. TOTAL PREP PRESCRIPTIONS FOLLOWING COVID-19 (GLMMTMB ITS) ####
# Description: Parallel to Section 5 but using the COVID-19 shelter-in-place (SIP)
#   interruption.

model_covid_prep <- fit_or_load("model_covid_prep_20261112", dir = file.path(project_dir, "GileadData"), expr = glmmTMB(
  n_quarter ~ time_quarter_floor * sip_interruption * ptnt_gndr +
    time_quarter_floor * sip_interruption * ptnt_age_scaled10yrs +
    (1 | county) +
    ar1(time_quarter_floor_f + 0 | county),
  data   = obs_summary,
  family = nbinom2(link = "log")
))
summary(model_covid_prep)

# Rate ratios with 95% CIs
exp(confint(model_covid_prep, parm = "beta_", level = 0.95))

# Post-SIP slopes by sex
emm_slopes_covid <- emtrends(model_covid_prep,
                             ~ ptnt_gndr | sip_interruption,
                             var = "time_quarter_floor",
                             at  = list(sip_interruption = 1))
summary(emm_slopes_covid, infer = TRUE) %>%
  mutate(RR       = exp(time_quarter_floor.trend),
         RR_lower = exp(asymp.LCL),
         RR_upper = exp(asymp.UCL))

# Age effects by SIP period and sex
emm_age_covid <- emtrends(model_covid_prep,
                          ~ sip_interruption + ptnt_gndr,
                          var = "ptnt_age_scaled10yrs")
summary(emm_age_covid, infer = TRUE) %>%
  mutate(RR_per_10yrs = exp(ptnt_age_scaled10yrs.trend),
         RR_lower     = exp(asymp.LCL),
         RR_upper     = exp(asymp.UCL))

# Pre-SIP slopes by sex
summary(emtrends(model_covid_prep,
                 ~ ptnt_gndr | sip_interruption,
                 var = "time_quarter_floor",
                 at  = list(sip_interruption = 0)), infer = TRUE) %>%
  mutate(RR       = exp(time_quarter_floor.trend),
         RR_lower = exp(asymp.LCL),
         RR_upper = exp(asymp.UCL))

# Change in slope at SIP by sex, at the average age in the model data
slope_change(model_covid_prep, "sip_interruption", "time_quarter_floor")
overall_slopes(model_covid_prep, "sip_interruption")


#### 7. HIV DIAGNOSES BY SEX: DATA PREPARATION ####
# Description: Builds a county x month x sex dataset (2018 to 2021) that joins Office of
#   AIDS HIV diagnoses to county PrEP fills from IQVIA (allocated to counties as in
#   Section 5). PrEP fills are lagged 12 months, the expected delay between PrEP use
#   and its effect on diagnoses, and split into:
#     - prep_12mos_cgm: the county's average lagged fills (between-county comparison);
#     - prep_12mos_cwc: each month's deviation from that average (within-county
#       comparison, not confounded by stable differences between counties).
#   Both are divided by their SD, so estimates are per SD. In this section and later,
#   the variable gender_category holds sex (Male, Female), aligned with claims sex.
#   A sensitivity analysis using poverty lagged 12 months did not change interpretation,
#   so the concurrent poverty measure is used.

# Load OA HIV incidence (individual-level, 2018–2021)
oa <- read_csv(
  file.path(project_dir, "OAData/HIVIncidence_2018to2021_IndividualLevel.csv"),
  show_col_types = FALSE
)

# Aggregate OA data by sex category per county-year-month
# Align OA gender with the sex recorded in claims data: transgender men are grouped
# with Female (assigned female at birth); transgender women with Male (assigned male at birth)
oa_gender <- oa %>%
  filter(category == "Current Gender") %>%
  select(year, county, subcategory, Jan:Dec) %>%
  rename(gender_category = subcategory) %>%
  mutate(
    gender_category = case_when(
      gender_category == "Cisgender men"     ~ "Male",
      gender_category == "Cisgender women"   ~ "Female",
      gender_category == "Transgender men"   ~ "Female",
      gender_category == "Transgender women" ~ "Male",
      TRUE                                    ~ NA_character_
    )
  ) %>%
  pivot_longer(cols = Jan:Dec, names_to = "month", values_to = "hiv_incidence_num") %>%
  group_by(year, county, gender_category, month) %>%
  summarise(hiv_incidence_num = sum(hiv_incidence_num, na.rm = TRUE), .groups = "drop")

# Weighted IQVIA PrEP prescriptions by county, gender, and month
prep_by_county_gender <- obs %>%
  mutate(
    ptnt_zip3 = as.character(ptnt_zip3),
    month_num = month(prep_dt),
    year_num  = year(prep_dt)
  ) %>%
  filter(ptnt_gndr != "U") %>%
  left_join(zip3_county_weights, by = c("ptnt_zip3" = "ZIP3")) %>%
  group_by(county_name, year_num, month_num, ptnt_gndr) %>%
  summarise(weighted_prep = sum(weight, na.rm = TRUE), .groups = "drop")

# Reformat IQVIA side to match OA variable names
iqvia_gender <- prep_by_county_gender %>%
  rename(year = year_num) %>%
  mutate(
    month           = factor(month(month_num, label = TRUE, abbr = TRUE), levels = month.abb),
    county          = str_trim(str_remove(county_name, regex("county$", ignore_case = TRUE))),
    gender_category = case_when(
      ptnt_gndr == "M" ~ "Male",
      ptnt_gndr == "F" ~ "Female",
      TRUE             ~ NA_character_
    )
  ) %>%
  group_by(year, county, gender_category, month) %>%
  summarise(weighted_prep = sum(weighted_prep), .groups = "drop")

# Load supplemental county populations (used in build_hiv_dataset)
population_df <- read_excel(
  file.path(project_dir, "OAData/OA_CountyPopulations.xlsx")
) %>%
  select(-...4) %>%
  mutate(year_num = as.numeric(year_num)) %>%
  complete(county, year_num = 2015:2021) %>%
  group_by(county) %>%
  mutate(total_population_impute = round(approx(
    year_num[!is.na(total_population_impute)],
    total_population_impute[!is.na(total_population_impute)],
    xout = year_num, rule = 2
  )$y)) %>%
  ungroup() %>%
  rename(year = year_num)

# Function: build monthly analytic dataset with OA/IQVIA merge and population join
build_hiv_dataset <- function(iqvia_df, oa_df,
                              join_vars = c("county", "year", "month", "gender_category")) {
  full_join(iqvia_df, oa_df, by = join_vars) %>%
    filter(year >= 2015, year <= 2021) %>%
    left_join(population_df %>% select(county, year, total_population_impute),
              by = c("county", "year")) %>%
    mutate(
      hiv_incidence_num = case_when(
        year < 2018              ~ NA_integer_,
        is.na(hiv_incidence_num) ~ 0L,
        TRUE                     ~ hiv_incidence_num
      ),
      weighted_prep = coalesce(weighted_prep, 0),
      month         = factor(month, levels = c("Jan","Feb","Mar","Apr","May","Jun",
                                               "Jul","Aug","Sep","Oct","Nov","Dec")),
      date          = as.Date(paste(year, month, "1", sep = "-"), format = "%Y-%b-%d"),
      month_num     = match(month, month.abb)
    )
}

# Build analytic dataset with 12-month lagged PrEP, CWC/CGM centering, ITS flags
dat_gender <- build_hiv_dataset(iqvia_gender, oa_gender) %>%
  arrange(county, gender_category, date) %>%
  group_by(county, gender_category) %>%
  mutate(
    weighted_prep_lag12mos = lag(weighted_prep, 12),
    time_index             = (year - 2018) * 12 + (month_num - 1),  # Jan 2018 = 0
    # SB159 effective Oct 2019 = month 21; SIP effective Mar 2020 = month 26
    interruption_SB159     = as.integer(time_index >= 22),
    interruption_SIP       = as.integer(time_index >= 27)
  ) %>%
  ungroup() %>%
  group_by(county) %>%
  mutate(
    prep_12mos_cgm = mean(weighted_prep_lag12mos, na.rm = TRUE),
    prep_12mos_cwc = weighted_prep_lag12mos - prep_12mos_cgm
  ) %>%
  ungroup() %>%
  mutate(
    prep_12mos_cwc_scaled = prep_12mos_cwc / sd(prep_12mos_cwc, na.rm = TRUE),
    prep_12mos_cgm_scaled = prep_12mos_cgm / sd(prep_12mos_cgm, na.rm = TRUE),
    gender_category       = relevel(factor(gender_category), ref = "Male")
  ) %>%
  filter(year >= 2018, year <= 2021)


#### 8. COUNTY POPULATION DENSITY AND POVERTY: DATA PREPARATION ####
# Description: Adds county population density (zipcodeR) and sex-specific poverty
#   from the California Poverty Measure (CPM) to the HIV dataset, for the extended
#   model in 9B, which asks whether post-SIP changes in HIV diagnoses differed by
#   these county characteristics. CPM has no 2020 release; 2020 is the mean of 2019
#   and 2021.

# Load CPM data (multi-sheet Excel; one sheet per year)
cpm_path  <- file.path(project_dir, "GileadData/CaliforniaPovertyMeasure")
xlsx_file <- list.files(cpm_path, pattern = "\\.xlsx$", full.names = TRUE)[1]
sheet_names <- excel_sheets(xlsx_file) %>% .[!tolower(.) %in% "readme"]

read_cpm_sheet <- function(sheet) {
  read_excel(xlsx_file, sheet = sheet) %>%
    clean_names() %>%
    rename_with(~ paste0("overall_poverty_", sheet), matches("overall|total|all")) %>%
    rename_with(~ paste0("male_", sheet),             matches("^male")) %>%
    rename_with(~ paste0("female_", sheet),           matches("^female")) %>%
    rename_with(~ paste0("ages_13_and_older_", sheet), matches("13|age_13|thirteen"))
}

expand_counties <- function(df) {
  df %>%
    mutate(county = str_split(county_county_grouping, "/|\\s*&\\s*|,\\s*")) %>%
    unnest(county) %>%
    mutate(county = str_to_title(str_trim(county))) %>%
    select(-county_county_grouping, everything()) %>%
    distinct()
}

cpm_wide <- map(sheet_names, read_cpm_sheet) %>%
  set_names(sheet_names) %>%
  map(expand_counties) %>%
  reduce(full_join, by = "county") %>%
  select(-starts_with("county_county_grouping"))

cpm_long <- cpm_wide %>%
  pivot_longer(
    cols          = -county,
    names_to      = c("category", "year"),
    names_pattern = "^(.+)_(\\d{4})$",
    values_to     = "poverty_estimate"
  ) %>%
  mutate(year = as.integer(year))

# Impute 2020 as average of 2019 and 2021 (no CPM released for 2020)
cpm_final <- cpm_long %>%
  bind_rows(
    cpm_long %>%
      filter(year %in% c(2019, 2021)) %>%
      group_by(county, category) %>%
      summarise(poverty_estimate = mean(poverty_estimate, na.rm = TRUE), .groups = "drop") %>%
      mutate(year = 2020L)
  ) %>%
  arrange(county, category, year)

# Prepare sex-specific CPM (male/female categories only)
cpm_gender <- cpm_final %>%
  filter(category %in% c("male", "female")) %>%
  mutate(gender_category = if_else(category == "male", "Male", "Female")) %>%
  select(county, year, gender_category, cpm = poverty_estimate)

# Build county-level population density
county_density <- zip_code_db %>%
  filter(state == "CA") %>%
  group_by(county) %>%
  summarise(pop_density = mean(population_density, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    county = str_trim(str_remove(county, regex("\\s*county$", ignore_case = TRUE))),
    pop_density_per100_centered = (pop_density / 100) - mean(pop_density / 100, na.rm = TRUE)
  ) %>%
  select(county, pop_density_per100_centered)

# Merge CPM and density into dat_gender
# Note: type coercion required — gender_category is factor in dat_gender,
# character in cpm_gender
dat_gender <- dat_gender %>%
  mutate(
    year            = as.integer(year),
    gender_category = as.character(gender_category)
  ) %>%
  left_join(cpm_gender, by = c("county", "year", "gender_category")) %>%
  left_join(county_density, by = "county") %>%
  mutate(gender_category = relevel(factor(gender_category), ref = "Male"))

# Coverage checks
dat_gender %>%
  summarise(
    n_missing_cpm     = sum(is.na(cpm)),
    n_missing_density = sum(is.na(pop_density_per100_centered))
  )

# Remaining NA cpm rows expected: gender_category = NA in OA data (unrecorded gender)
dat_gender %>%
  filter(is.na(cpm)) %>%
  distinct(county, gender_category)

# Center time at the first post-interruption month, so the interruption term is the
# pre/post change at that date
dat_gender_sip   <- dat_gender %>% mutate(time_index_c = time_index - SIP_MONTH)
dat_gender_sb159 <- dat_gender %>% mutate(time_index_c = time_index - SB159_MONTH)


#### 9A. HIV DIAGNOSES FOCAL MODEL: COVID-19 SIP ####
# Main model reported in Results. SIP (March 2020) is the interruption because it fit
# the data better than SB159 (AIC/BIC in 9C) and the pandemic disrupted HIV testing.
# Negative binomial GLMM with a county random intercept and log(county population) as
# the offset, so estimates are rate ratios for diagnoses per person. Terms: time x SIP
# (level and slope change), sex, within- and between-county PrEP x sex, and time x sex.

model_hiv_covid <- glmmTMB(
  hiv_incidence_num ~
    time_index_c * interruption_SIP +
    gender_category +
    prep_12mos_cwc_scaled * gender_category +
    prep_12mos_cgm_scaled * gender_category +
    time_index_c * gender_category +
    (1 | county) +
    offset(log(total_population_impute)),
  family = nbinom2(),
  data   = dat_gender_sip
)

summary(model_hiv_covid)
exp(confint(model_hiv_covid, parm = "beta_", level = 0.95))

# Yearly trends before and after SIP and the change in trend (Results), males (reference);
# time x sex tests whether females differ
bind_rows(
  rr_lincom(model_hiv_covid, c(time_index_c = 12), "Pre-SIP trend per year"),
  rr_lincom(model_hiv_covid, c(interruption_SIP = 1), "Immediate change at SIP"),
  rr_lincom(model_hiv_covid, c(time_index_c = 12, "time_index_c:interruption_SIP" = 12), "Post-SIP trend per year"),
  rr_lincom(model_hiv_covid, c("time_index_c:interruption_SIP" = 12), "Change in trend per year")
)

# Diagnoses in December 2021 relative to the pre-pandemic projection
rr_lincom(model_hiv_covid,
          c(interruption_SIP = 1, "time_index_c:interruption_SIP" = 47 - SIP_MONTH),
          "December 2021 vs. projection")

# Within-county PrEP association among females
rr_lincom(model_hiv_covid,
          c(prep_12mos_cwc_scaled = 1, "gender_categoryFemale:prep_12mos_cwc_scaled" = 1),
          "Within-county PrEP, females")


#### 9B. HIV DIAGNOSES EXTENDED MODEL: COVID-19 SIP ####
# Extends the focal model (9A) with county random slopes and structural
# covariates (population density and CPM) to examine geographic heterogeneity
# in post-SIP HIV trajectories and whether structural factors explain it.

model_hiv_covid_extended <- glmmTMB(
  hiv_incidence_num ~
    time_index_c * interruption_SIP +
    gender_category +
    prep_12mos_cwc_scaled * gender_category +
    prep_12mos_cgm_scaled * gender_category +
    time_index_c * gender_category +
    pop_density_per100_centered * interruption_SIP +
    cpm * interruption_SIP +
    (1 + interruption_SIP | county) +
    offset(log(total_population_impute)),
  family = nbinom2(),
  data   = dat_gender_sip
)

summary(model_hiv_covid_extended)
exp(confint(model_hiv_covid_extended, parm = "beta_", level = 0.95))

# County-level random slopes: post-COVID change relative to the average county (%)
ranef(model_hiv_covid_extended)$cond$county %>%
  as.data.frame() %>%
  tibble::rownames_to_column("county") %>%
  mutate(pct_vs_average_county = (exp(interruption_SIP) - 1) * 100) %>%
  arrange(desc(interruption_SIP)) %>%
  head(10)


#### 9C. HIV DIAGNOSES SUPPLEMENTAL MODELS: SB159 INTERRUPTION ####
# Same structure as focal model (9A) but using SB159 as the interruption.
# Density and poverty excluded (less theoretically motivated for SB159 period).
# Reported in Supplemental Materials S3 and Supplemental Table S1.

model_hiv_sb159 <- glmmTMB(
  hiv_incidence_num ~
    time_index_c * interruption_SB159 +
    gender_category +
    prep_12mos_cwc_scaled * gender_category +
    prep_12mos_cgm_scaled * gender_category +
    time_index_c * gender_category +
    (1 + interruption_SB159 | county) +
    offset(log(total_population_impute)),
  family = nbinom2(),
  data   = dat_gender_sb159
)

summary(model_hiv_sb159)
exp(confint(model_hiv_sb159, parm = "beta_", level = 0.95))

# Random-slope COVID-19 model, for comparison with the SB159 model above
model_hiv_covid_slope <- glmmTMB(
  hiv_incidence_num ~
    time_index_c * interruption_SIP +
    gender_category +
    prep_12mos_cwc_scaled * gender_category +
    prep_12mos_cgm_scaled * gender_category +
    time_index_c * gender_category +
    (1 + interruption_SIP | county) +
    offset(log(total_population_impute)),
  family = nbinom2(),
  data   = dat_gender_sip
)

# Model fit comparison
AIC(model_hiv_sb159, model_hiv_covid_slope)
BIC(model_hiv_sb159, model_hiv_covid_slope)


#### 9D. FIGURE 4: HIV DIAGNOSES OVER TIME ####
# Aggregate by time, gender, and county (individual county data) - UNCENSORED
its_data_county <- dat_gender %>%
  filter(!is.na(gender_category)) %>%
  group_by(date, gender_category, interruption_SIP, county) %>%
  summarise(
    total_hiv = sum(hiv_incidence_num, na.rm = TRUE),
    total_pop = sum(total_population_impute, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    hiv_rate = (total_hiv / total_pop) * 100000,  # Rate per 100,000
    period_color = ifelse(interruption_SIP == 0, "#2494BD", "#BD4D24"),
    gender_category = factor(gender_category, levels = c("Male", "Female"))
  )

# Aggregate by time and sex (statewide rate) - UNCENSORED
its_data_mean <- dat_gender %>%
  filter(!is.na(gender_category)) %>%
  group_by(date, gender_category, interruption_SIP) %>%
  summarise(
    total_hiv = sum(hiv_incidence_num, na.rm = TRUE),
    total_pop = sum(total_population_impute, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    hiv_rate = (total_hiv / total_pop) * 100000,  # Rate per 100,000
    period_color = ifelse(interruption_SIP == 0, "#2494BD", "#BD4D24"),
    gender_category = factor(gender_category, levels = c("Male", "Female"))
  )

# Create CENSORED versions for display with sex-specific thresholds
its_data_county_display <- its_data_county %>%
  mutate(
    censor_threshold = ifelse(gender_category == "Male", 1.5, 0.3),
    hiv_rate_display = ifelse(hiv_rate > censor_threshold, censor_threshold, hiv_rate),
    censored = hiv_rate > censor_threshold
  )

its_data_mean_display <- its_data_mean %>%
  mutate(
    censor_threshold = ifelse(gender_category == "Male", 1.5, 0.3),
    hiv_rate_display = ifelse(hiv_rate > censor_threshold, censor_threshold, hiv_rate),
    censored = hiv_rate > censor_threshold
  )

# Fit linear trends for pre and post periods (using UNCENSORED mean data)
trend_data_base <- its_data_mean %>%
  group_by(gender_category, interruption_SIP) %>%
  group_modify(~ {
    mod <- lm(hiv_rate ~ date, data = .x)
    
    newdata <- data.frame(date = seq(min(.x$date), 
                                     max(.x$date), 
                                     length.out = 100))
    
    pred <- predict(mod, newdata = newdata, interval = "confidence", level = 0.95)
    data.frame(
      date = newdata$date,
      fitted = pred[, "fit"],
      lower = pred[, "lwr"],
      upper = pred[, "upr"]
    )
  }) %>%
  ungroup()

# Create extended pre-period trend (projection into post period) - UNCENSORED
trend_data_pre_extended <- its_data_mean %>%
  filter(interruption_SIP == 0) %>%
  group_by(gender_category) %>%
  group_modify(~ {
    mod <- lm(hiv_rate ~ date, data = .x)
    
    max_date <- max(its_data_mean$date)
    pre_end <- max(.x$date)
    
    newdata <- data.frame(date = seq(pre_end, 
                                     max_date, 
                                     length.out = 100))
    
    pred <- predict(mod, newdata = newdata, interval = "confidence", level = 0.95)
    data.frame(
      date = newdata$date,
      fitted = pred[, "fit"],
      lower = pred[, "lwr"],
      upper = pred[, "upr"],
      interruption_SIP = 0,
      extended = TRUE
    )
  }) %>%
  ungroup()

# Combine trends
trend_data <- bind_rows(
  trend_data_base %>% mutate(extended = FALSE),
  trend_data_pre_extended
) %>%
  mutate(
    period_color = ifelse(interruption_SIP == 0, "#2494BD", "#BD4D24"),
    linetype = ifelse(interruption_SIP == 0 & extended, "dashed", "solid"),
    gender_category = factor(gender_category, levels = c("Male", "Female"))
  )

trend_data_display <- trend_data

# Create the plot with jittered points
p_fig4 <- ggplot() +
  # 95% CI shading
  geom_ribbon(data = trend_data_display %>% filter(!extended),
              aes(x = date, ymin = lower, ymax = upper, fill = period_color),
              alpha = 0.3) +
  
  # Statewide rate per month
  geom_point(data = its_data_mean_display,
             aes(x = date, y = hiv_rate, color = period_color),
             size = 4, alpha = 0.8, shape = 16) +
  
  # Trend lines (solid for actual, dashed for projection) - UNCENSORED
  geom_line(data = trend_data_display,
            aes(x = date, y = fitted, color = period_color, linetype = linetype),
            linewidth = 1.2) +
  
  # COVID-19 SIP line
  geom_vline(xintercept = as.Date("2020-03-01"), 
             linetype = "dashed", color = "gray30", linewidth = 0.5) +
  
  scale_color_identity() +
  scale_fill_identity() +
  scale_linetype_identity() +
  
  # Custom x-axis with breaks every 3 months
  scale_x_date(
    date_breaks = "3 months",
    date_labels = "%b-%Y",
    expand = c(0.02, 0)
  ) +
  
  facet_wrap(~ gender_category, ncol = 1, scales = "free_y",
             labeller = labeller(gender_category = c("Male" = "Males", "Female" = "Females"))) +
  expand_limits(y = 0) +
  
  labs(
    x = "Month",
    y = "New HIV diagnoses per 100,000 population per month"
  ) +
  
  theme_minimal() +
  theme(
    strip.text = element_text(size = 12, face = "bold"),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(face = "bold", size = 14)
  )

p_fig4


#### 10. HIV DIAGNOSES BY AGE: DATA PREPARATION ####
# Description: Office of AIDS releases diagnoses by sex and by age in separate files,
#   so sex and age cannot be modeled together. This section builds a county x month x
#   age-group dataset with the same steps as Section 7: county-allocated PrEP fills,
#   lagged 12 months, split into between-county (county average) and within-county
#   (deviation) parts, each divided by its SD. Ages 70 and older are combined, and
#   ages 0 to 9 are dropped. Models are in 10A (SB159) and 10B (SIP); Tables S2 and S3.

age_groups <- function(age) {
  case_when(
    age >= 0  & age <= 9  ~ "0-9",
    age >= 10 & age <= 19 ~ "10-19",
    age >= 20 & age <= 29 ~ "20-29",
    age >= 30 & age <= 39 ~ "30-39",
    age >= 40 & age <= 49 ~ "40-49",
    age >= 50 & age <= 59 ~ "50-59",
    age >= 60 & age <= 69 ~ "60-69",
    age >= 70 & age <= 79 ~ "70-79",
    age >= 80 & age <= 89 ~ "80-89",
    age >= 90             ~ ">= 90",
    TRUE                  ~ NA_character_
  )
}

# County-allocated PrEP fills by county, month, and age group
iqvia_age <- obs %>%
  mutate(
    ptnt_zip3    = as.character(ptnt_zip3),
    month_num    = month(prep_dt),
    year         = year(prep_dt),
    age_category = age_groups(ptnt_age)
  ) %>%
  left_join(zip3_county_weights, by = c("ptnt_zip3" = "ZIP3")) %>%
  group_by(county_name, year, month_num, age_category) %>%
  summarise(weighted_prep = sum(weight, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    month  = factor(month(month_num, label = TRUE, abbr = TRUE), levels = month.abb),
    county = str_trim(str_remove(county_name, regex("county$", ignore_case = TRUE)))
  ) %>%
  select(-county_name, -month_num)

# Office of AIDS diagnoses by county, year, month, and age group
oa_age <- oa %>%
  filter(category == "Age at HIV Disease Diagnosis (yr)") %>%
  select(year, county, subcategory, total_population_impute, Jan:Dec) %>%
  rename(age_category = subcategory) %>%
  pivot_longer(cols = Jan:Dec, names_to = "month", values_to = "hiv_incidence_num")

# Join, add county population, and set months without diagnoses to 0
dat_age <- full_join(iqvia_age, oa_age, by = c("county", "year", "month", "age_category")) %>%
  filter(year >= 2015, year <= 2021) %>%
  left_join(population_df %>% select(county, year, total_population_impute), by = c("county", "year")) %>%
  mutate(
    total_population_impute = coalesce(total_population_impute.x, total_population_impute.y),
    hiv_incidence_num = case_when(
      year < 2018              ~ NA,
      is.na(hiv_incidence_num) ~ 0,
      TRUE                     ~ hiv_incidence_num
    ),
    weighted_prep = coalesce(weighted_prep, 0),
    month         = factor(month, levels = month.abb),
    date          = as.Date(paste(year, month, "1", sep = "-"), format = "%Y-%b-%d"),
    month_num     = match(month, month.abb)
  ) %>%
  select(-total_population_impute.x, -total_population_impute.y)

# 12-month lag, ITS time index and interruption flags, and between/within-county PrEP
dat_age <- dat_age %>%
  arrange(county, age_category, date) %>%
  group_by(county, age_category) %>%
  mutate(
    weighted_prep_lag12mos = lag(weighted_prep, 12),
    time_index             = (year - 2018) * 12 + (month_num - 1)   # Jan 2018 = 0
  ) %>%
  ungroup() %>%
  group_by(county) %>%
  mutate(
    prep_12mos_cgm = mean(weighted_prep_lag12mos, na.rm = TRUE),
    prep_12mos_cwc = weighted_prep_lag12mos - prep_12mos_cgm
  ) %>%
  ungroup() %>%
  mutate(
    prep_12mos_cwc_scaled = prep_12mos_cwc / sd(prep_12mos_cwc, na.rm = TRUE),
    prep_12mos_cgm_scaled = prep_12mos_cgm / sd(prep_12mos_cgm, na.rm = TRUE),
    interruption_SB159    = as.integer(time_index >= SB159_MONTH),
    interruption_SIP      = as.integer(time_index >= SIP_MONTH)
  ) %>%
  filter(year >= 2018, year <= 2021)

# New HIV diagnoses in each age group
dat_age %>%
  group_by(age_category) %>%
  summarise(total_n = sum(hiv_incidence_num))

# Combine ages 70 and older (few diagnoses) and drop ages 0 to 9
dat_age <- dat_age %>%
  mutate(
    age_category = if_else(age_category %in% c("70-79", "80-89", ">= 90"), "70+", age_category),
    age_category = relevel(factor(age_category), ref = "30-39")
  ) %>%
  filter(age_category != "0-9")

# Center time at the first post-interruption month
dat_age_sip   <- dat_age %>% mutate(time_index_c = time_index - SIP_MONTH)
dat_age_sb159 <- dat_age %>% mutate(time_index_c = time_index - SB159_MONTH)


#### 10A. HIV DIAGNOSES AND AGE: SB159 INTERRUPTION ####
# SB159
model_hiv_age_sb159 <- glmmTMB(
  hiv_incidence_num ~ 
    time_index_c * interruption_SB159 +           # ITS effect
    age_category +                           # main effect of age
    prep_12mos_cwc_scaled * age_category +  # within-county effect × age
    prep_12mos_cgm_scaled * age_category +  # between-county effect × age
    time_index_c * age_category +            # overall time × age
    (1 | county) +
    offset(log(total_population_impute)),
  family = nbinom2(),
  data = dat_age_sb159
)

summary(model_hiv_age_sb159)
exp(confint(model_hiv_age_sb159, parm = "beta_", level = 0.95))

#### 10B. HIV DIAGNOSES AND AGE: COVID-19 INTERRUPTION ####
# COVID-19
model_hiv_age_covid <- glmmTMB(
  hiv_incidence_num ~ 
    time_index_c * interruption_SIP +           # ITS effect
    age_category +                           # main effect of age
    prep_12mos_cwc_scaled * age_category +  # within-county effect × age
    prep_12mos_cgm_scaled * age_category +  # between-county effect × age
    time_index_c * age_category +            # overall time × age
    (1 | county) +
    offset(log(total_population_impute)),
  family = nbinom2(),
  data = dat_age_sip
)

summary(model_hiv_age_covid)
exp(confint(model_hiv_age_covid, parm = "beta_", level = 0.95))

#### 11. FORMATTED SUPPLEMENTAL TABLES ####
# Function: format glmmTMB model as a publication-ready kable table
format_hiv_table_apa <- function(model, title, n_obs, n_counties,
                                 omit_ns_interactions = FALSE,
                                 p_threshold = 0.10,
                                 footnote = NULL) {
  
  # Extract and format fixed effects
  fixed_df <- broom.mixed::tidy(model, conf.int = TRUE, conf.level = 0.95) %>%
    filter(effect == "fixed") %>%
    mutate(
      RR       = exp(estimate),
      CI_lower = exp(conf.low),
      CI_upper = exp(conf.high),
      p_fmt    = case_when(
        p.value < .001 ~ "< .001",
        TRUE           ~ sprintf("%.3f", p.value)
      ),
      RR_fmt   = case_when(
        term == "(Intercept)" ~ sprintf("%.2e", RR),
        TRUE                  ~ sprintf("%.2f", RR)
      ),
      CI_fmt   = sprintf("[%.2f, %.2f]", CI_lower, CI_upper)
    )
  
  # Optionally omit non-significant interaction terms
  if (omit_ns_interactions) {
    interaction_terms <- grep(":", fixed_df$term, value = TRUE)
    ns_interactions   <- fixed_df %>%
      filter(term %in% interaction_terms, p.value > p_threshold) %>%
      pull(term)
    fixed_df <- fixed_df %>% filter(!term %in% ns_interactions)
  }
  
  # Clean term labels
  fixed_df <- fixed_df %>%
    mutate(Parameter = recode(term,
                              "(Intercept)"                                 = "Intercept",
                              "time_index_c"                                = "Time (per month)",
                              "interruption_SIP"                            = "Post- vs. pre-COVID-19 SIP",
                              "interruption_SB159"                          = "Post- vs. pre-SB159",
                              "gender_categoryFemale"                       = "Female",
                              "age_category10-19"                           = "10–19 years",
                              "age_category20-29"                           = "20–29 years",
                              "age_category40-49"                           = "40–49 years",
                              "age_category50-59"                           = "50–59 years",
                              "age_category60-69"                           = "60–69 years",
                              "age_category70+"                             = "70+ years",
                              "prep_12mos_cwc_scaled" = "Within-county PrEP (per SD)",
                              "prep_12mos_cgm_scaled" = "Between-county PrEP (per SD)",
                              "time_index_c:interruption_SIP"               = "Time × COVID-19",
                              "time_index_c:interruption_SB159"             = "Time × SB159",
                              "gender_categoryFemale:prep_12mos_cwc_scaled" = "Female × within-county PrEP (per SD)",
                              "gender_categoryFemale:prep_12mos_cgm_scaled" = "Female × between-county PrEP (per SD)",
                              "time_index_c:gender_categoryFemale"          = "Time × Female",
                              "age_category10-19:prep_12mos_cwc_scaled"     = "10–19 × within-county PrEP (per SD)",
                              "age_category20-29:prep_12mos_cwc_scaled"     = "20–29 × within-county PrEP (per SD)",
                              "age_category40-49:prep_12mos_cwc_scaled"     = "40–49 × within-county PrEP (per SD)",
                              "age_category50-59:prep_12mos_cwc_scaled"     = "50–59 × within-county PrEP (per SD)",
                              "age_category60-69:prep_12mos_cwc_scaled"     = "60–69 × within-county PrEP (per SD)",
                              "age_category70+:prep_12mos_cwc_scaled"       = "70+ × within-county PrEP (per SD)\u2020",
                              "age_category10-19:prep_12mos_cgm_scaled"     = "10–19 × PrEP (between-county)",
                              "age_category20-29:prep_12mos_cgm_scaled"     = "20–29 × PrEP (between-county)",
                              "age_category40-49:prep_12mos_cgm_scaled"     = "40–49 × PrEP (between-county)",
                              "age_category50-59:prep_12mos_cgm_scaled"     = "50–59 × PrEP (between-county)",
                              "age_category60-69:prep_12mos_cgm_scaled"     = "60–69 × PrEP (between-county)",
                              "age_category70+:prep_12mos_cgm_scaled"       = "70+ × PrEP (between-county)\u2020",
                              "time_index_c:age_category10-19"              = "Time × 10–19",
                              "time_index_c:age_category20-29"              = "Time × 20–29",
                              "time_index_c:age_category40-49"              = "Time × 40–49",
                              "time_index_c:age_category50-59"              = "Time × 50–59",
                              "time_index_c:age_category60-69"              = "Time × 60–69",
                              "time_index_c:age_category70+"                = "Time × 70+\u2020"
    )) %>%
    select(Parameter, RR = RR_fmt, `95% CI` = CI_fmt, `p` = p_fmt)
  
  # Determine section boundaries for pack_rows
  # Identify which rows belong to each section by term content
  is_intercept   <- grepl("Intercept",       fixed_df$Parameter)
  is_time        <- grepl("^Time \\(per",    fixed_df$Parameter)
  is_interrupt   <- grepl("Post- vs. pre-",  fixed_df$Parameter)
  is_demo        <- grepl("^Female$|years$", fixed_df$Parameter)
  is_prep        <- grepl("^(Within|Between)-county PrEP$", fixed_df$Parameter)
  is_time_int    <- grepl("^Time ×",         fixed_df$Parameter)
  is_demo_prep   <- grepl("(Female|\\d{2}).*× PrEP", fixed_df$Parameter)
  is_demo_time   <- grepl("Time × (Female|\\d)", fixed_df$Parameter) &
    !grepl("Post- vs. pre-|per month", fixed_df$Parameter)
  
  # Random effects rows
  re_var <- as.data.frame(VarCorr(model)$cond$county)
  
  re_rows <- data.frame(
    Parameter = "County intercept variance",
    RR        = sprintf("%.3f", re_var["(Intercept)", "(Intercept)"]),
    `95% CI`  = "—",
    p         = "—",
    check.names = FALSE
  )
  
  if (nrow(re_var) > 1) {
    slope_name  <- rownames(re_var)[2]
    slope_label <- if_else(
      grepl("SIP", slope_name),
      "County SIP slope variance",
      "County SB159 slope variance"
    )
    re_rows <- bind_rows(
      re_rows,
      data.frame(
        Parameter = slope_label,
        RR        = sprintf("%.3f", re_var[slope_name, slope_name]),
        `95% CI`  = "—",
        p         = "—",
        check.names = FALSE
      )
    )
  }
  
  # Combine all rows
  full_df <- bind_rows(fixed_df, re_rows)
  n_fixed <- nrow(fixed_df)
  n_total <- nrow(full_df)
  
  # Identify section row ranges from fixed_df
  rows_intercept  <- which(is_intercept)
  rows_time       <- which(is_time | is_interrupt)
  rows_demo       <- which(is_demo)
  rows_prep       <- which(is_prep)
  rows_slope      <- which(is_time_int & !is_demo_time)
  rows_demo_prep  <- which(is_demo_prep)
  rows_demo_time  <- which(is_demo_time)
  rows_re         <- (n_fixed + 1):n_total
  
  # Build table
  tbl <- full_df %>%
    kable(
      format  = "html",
      caption = NULL,
      align   = c("l", "r", "r", "r"),
      booktabs = TRUE
    ) %>%
    kable_styling(
      bootstrap_options = "none",
      full_width        = FALSE,
      font_size         = 12,
      html_font         = "Times New Roman"
    ) %>%
    # APA-style: only top, header-bottom, and bottom borders
    row_spec(0,         bold = TRUE,  extra_css = "border-top: 2px solid black; border-bottom: 1px solid black;") %>%
    row_spec(n_total,   extra_css = "border-bottom: 2px solid black;") %>%
    row_spec(n_fixed,   extra_css = "border-bottom: 1px solid black;") %>%
    # Section grouping labels (indented, italic)
    add_header_above(
      c(" " = 1, " " = 1, " " = 1, " " = 1),
      line = FALSE
    )
  
  # Add pack_rows section headers only for non-empty sections
  if (length(rows_intercept) > 0)
    tbl <- tbl %>% pack_rows("Fixed Effects", min(rows_intercept), min(rows_intercept),
                             bold = FALSE, italic = TRUE, indent = FALSE)
  if (length(rows_time) > 0)
    tbl <- tbl %>% pack_rows("Time Trend", min(rows_time), max(rows_time),
                             bold = FALSE, italic = TRUE, indent = FALSE)
  if (length(rows_demo) > 0)
    tbl <- tbl %>% pack_rows("Demographic Effects", min(rows_demo), max(rows_demo),
                             bold = FALSE, italic = TRUE, indent = FALSE)
  if (length(rows_prep) > 0)
    tbl <- tbl %>% pack_rows("PrEP Effects", min(rows_prep), max(rows_prep),
                             bold = FALSE, italic = TRUE, indent = FALSE)
  if (length(rows_slope) > 0)
    tbl <- tbl %>% pack_rows("Slope Change", min(rows_slope), max(rows_slope),
                             bold = FALSE, italic = TRUE, indent = FALSE)
  if (length(rows_demo_prep) > 0)
    tbl <- tbl %>% pack_rows("Demographic × PrEP Interactions", min(rows_demo_prep), max(rows_demo_prep),
                             bold = FALSE, italic = TRUE, indent = FALSE)
  if (length(rows_demo_time) > 0)
    tbl <- tbl %>% pack_rows("Demographic × Time Interactions", min(rows_demo_time), max(rows_demo_time),
                             bold = FALSE, italic = TRUE, indent = FALSE)
  if (length(rows_re) > 0)
    tbl <- tbl %>% pack_rows("Random Effects", min(rows_re), max(rows_re),
                             bold = FALSE, italic = TRUE, indent = FALSE)
  
  # Title above table (APA style: above the table, not as caption)
  cat(paste0("\n", title,
             "\n(n = ", format(n_obs, big.mark = ","),
             " county-month observations; ", n_counties, " counties)\n\n"))
  
  # Note at bottom
  if (!is.null(footnote)) {
    tbl <- tbl %>%
      footnote(
        general       = footnote,
        general_title = "Note.",
        footnote_as_chunk = TRUE,
        escape        = FALSE
      )
  }
  
  tbl
}

# Supplemental Table S1: SB159 interruption, by sex
format_hiv_table_apa(
  model      = model_hiv_sb159,
  title      = "Supplemental Table S1",
  n_obs      = nobs(model_hiv_sb159),
  n_counties = 58,
  footnote   = "RR = rate ratio. CI = confidence interval. Random effects reported as variance estimates."
)

# Supplemental Table S2: COVID-19 SIP interruption, by age group
format_hiv_table_apa(
  model                = model_hiv_age_covid,
  title                = "Supplemental Table S2",
  n_obs                = nobs(model_hiv_age_covid),
  n_counties           = 58,
  footnote             = "RR = rate ratio. CI = confidence interval. Random effects reported as variance estimates. \u2020 70+ interactions should be interpreted with caution given sparse case counts."
)

# Supplemental Table S3: SB159 interruption, by age group
format_hiv_table_apa(
  model                = model_hiv_age_sb159,
  title                = "Supplemental Table S3",
  n_obs                = nobs(model_hiv_age_sb159),
  n_counties           = 58,
  footnote             = "RR = rate ratio. CI = confidence interval. Random effects reported as variance estimates. \u2020 70+ interactions should be interpreted with caution given sparse case counts."
)


#### 12. REJECTED CLAIMS LATER FILLED ####
# Description: Claims from the same person within 14 days of each other, or sharing a
#   claim ID, are treated as one prescription attempt. An attempt with a rejection counts
#   as filled when a dispensed claim occurs on or after its earliest rejection.

claims_episode <- full_join(
  obs %>% transmute(ptnt_id, clam_id = as.character(clam_id), prep_dt_obs = prep_dt),
  rej %>% transmute(ptnt_id, clam_id = as.character(clam_id), prep_dt_rej = prep_dt),
  by = c("ptnt_id", "clam_id"),
  relationship = "many-to-many"
) %>%
  mutate(prep_dt = coalesce(prep_dt_obs, prep_dt_rej)) %>%
  arrange(ptnt_id, prep_dt) %>%
  mutate(
    same_ptnt = ptnt_id == lag(ptnt_id),
    new_claim = case_when(
      is.na(same_ptnt) | !same_ptnt                    ~ 1L,
      !is.na(clam_id) & clam_id == lag(clam_id)        ~ 0L,
      as.numeric(prep_dt - lag(prep_dt)) <= 14         ~ 0L,
      TRUE                                             ~ 1L
    ),
    claim_number = cumsum(new_claim)
  )

rejected_attempts <- claims_episode %>%
  filter(!is.na(prep_dt_rej)) %>%
  group_by(claim_number) %>%
  summarise(rej_dt = min(prep_dt_rej), .groups = "drop")

filled_attempts <- claims_episode %>%
  filter(!is.na(prep_dt_obs)) %>%
  inner_join(rejected_attempts, by = "claim_number") %>%
  filter(prep_dt_obs >= rej_dt) %>%
  group_by(claim_number) %>%
  summarise(fill_dt = min(prep_dt_obs), .groups = "drop")

rejected_attempts %>%
  left_join(filled_attempts, by = "claim_number") %>%
  mutate(days_to_fill = as.numeric(fill_dt - rej_dt)) %>%
  summarise(
    n_attempts   = n(),
    n_filled     = sum(!is.na(fill_dt)),
    pct_filled   = mean(!is.na(fill_dt)) * 100,
    median_days  = median(days_to_fill, na.rm = TRUE),
    q1_days      = quantile(days_to_fill, 0.25, na.rm = TRUE),
    q3_days      = quantile(days_to_fill, 0.75, na.rm = TRUE),
    pct_within_7 = mean(days_to_fill <= 7, na.rm = TRUE) * 100
  )


#### 13. BONFERRONI CHECK FOR PAIRWISE CONTRASTS ####
# Adjusted p-values for each family of contrasts against a common reference group

bonferroni_table <- function(p_values, family) {
  tibble(family = family, term = names(p_values), p = p_values,
         p_bonferroni = pmin(1, p_values * length(p_values)))
}

pa_p <- summary(fit_product_no_ffs)$coefficients$cond[, "Pr(>|z|)"]
bonferroni_table(pa_p[grepl("^product_brand", names(pa_p))], "PrEP product")
bonferroni_table(pa_p[grepl("^mthd_of_pmnt.*:sb159", names(pa_p))], "Payer × period")

table3_terms <- fit_nb_table(prep_retention, "total_days_prep") %>% filter(grepl("^Specialty", term))
bonferroni_table(setNames(table3_terms$p.value, table3_terms$term), "Prescriber type")


#### 14. FIGURES S2 AND S4, AND MODEL-ONLY VERSIONS OF FIGURES 3, 4, AND S4 ####
# Description: Figure S2 maps the county change in pharmacists prescribing PrEP.
#   Figure S4 plots observed county-months with a linear fit within each county. The
#   model-only versions omit county-level points and show population-level model
#   estimates, at the mean of the other covariates, with 95% CIs.

period_colors <- c("Pre" = "#2494BD", "Post" = "#BD4D24")
sex_labels    <- c("M" = "Males", "F" = "Females", "Male" = "Males", "Female" = "Females")

# Figure S2: change in prescribing pharmacists by county
ca_counties <- tigris::counties(state = "CA", cb = TRUE, year = 2021, progress_bar = FALSE)

p_figS2 <- ca_counties %>%
  left_join(county_analysis, by = c("NAMELSAD" = "county")) %>%
  ggplot() +
  geom_sf(aes(fill = total_change), color = "grey60", linewidth = 0.2) +
  scale_fill_gradient(low = "#DCE9F5", high = "#08306B", na.value = "white",
                      name = "Change in\npharmacists") +
  labs(title = "Change in Pharmacists Prescribing PrEP by County, Pre- to Post-SB159") +
  theme_void(base_size = 13)

# Reshape emmeans output and add an indicator for the counterfactual extension
period_grid <- function(df, period_var, first_post, time_var, shift) {
  df %>%
    mutate(
      period_value = .data[[period_var]],
      time         = .data[[time_var]] + shift,
      segment = case_when(
        period_value == 1 & time >= first_post ~ "Post",
        period_value == 0 & time <  first_post ~ "Pre",
        period_value == 0                      ~ "Counterfactual",
        TRUE                                   ~ NA_character_
      )
    ) %>%
    filter(!is.na(segment))
}

# Estimated trends by sex: pre, post, and the pre-period trend extended
plot_model_trend <- function(df, sex_var, x_var, line_x, y_label, title, x_scale) {
  df <- df %>%
    mutate(sex = factor(sex_labels[as.character(.data[[sex_var]])], levels = c("Males", "Females")),
           x   = .data[[x_var]])
  ggplot(df, aes(x = x)) +
    geom_ribbon(data = filter(df, segment != "Counterfactual"),
                aes(ymin = lower, ymax = upper, fill = segment), alpha = 0.25) +
    geom_line(data = filter(df, segment != "Counterfactual"),
              aes(y = estimate, color = segment), linewidth = 1.1) +
    geom_line(data = filter(df, segment == "Counterfactual"),
              aes(y = estimate), color = period_colors[["Pre"]], linewidth = 1, linetype = "dashed") +
    geom_vline(xintercept = line_x, linetype = "dashed", color = "grey40") +
    facet_wrap(~ sex, ncol = 1, scales = "free_y") +
    scale_color_manual(values = period_colors, breaks = c("Pre", "Post"), name = NULL) +
    scale_fill_manual(values = period_colors, breaks = c("Pre", "Post"), name = NULL) +
    x_scale +
    labs(x = NULL, y = y_label, title = title,
         subtitle = "Model estimates with 95% CIs; dashed line = pre-period trend extended") +
    theme_minimal(base_size = 13) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid.minor = element_blank(),
          strip.text = element_text(face = "bold"), legend.position = "bottom")
}

# Figure 3, model only: PrEP prescriptions by sex
prep_grid <- setNames(list(seq(0, 37), c(0, 1)), c("time_quarter_floor", "sb159_interruption"))
fig3_model <- emmeans(model_sb159_prep, ~ time_quarter_floor | sb159_interruption * ptnt_gndr,
                      at = prep_grid, type = "response", data = obs_summary) %>%
  as.data.frame() %>%
  rename(estimate = response, lower = asymp.LCL, upper = asymp.UCL) %>%
  filter(ptnt_gndr %in% c("M", "F")) %>%
  period_grid("sb159_interruption", SB159_TIME + 1, "time_quarter_floor", 0)

p_fig3_model <- plot_model_trend(
  fig3_model, "ptnt_gndr", "time", 19.5,
  "Estimated PrEP prescriptions per county–age stratum, per quarter",
  "Model-Estimated PrEP Prescriptions by Sex",
  scale_x_continuous(breaks = seq(0, 36, by = 4), labels = time_to_date(seq(0, 36, by = 4)))
)

# Figure 4, model only: HIV diagnoses per 100,000 by sex
fig4_model <- emmeans(model_hiv_covid, ~ time_index_c | interruption_SIP * gender_category,
                      at = list(time_index_c = seq(0, 47) - SIP_MONTH, interruption_SIP = c(0, 1)),
                      offset = log(100000), type = "response", data = dat_gender_sip) %>%
  as.data.frame() %>%
  rename(estimate = response, lower = asymp.LCL, upper = asymp.UCL) %>%
  period_grid("interruption_SIP", SIP_MONTH, "time_index_c", SIP_MONTH) %>%
  mutate(date = as.Date("2018-01-01") %m+% months(time))

p_fig4_model <- plot_model_trend(
  fig4_model, "gender_category", "date", as.Date("2020-03-19"),
  "Estimated HIV diagnoses per 100,000 per month",
  "Model-Estimated HIV Diagnoses by Sex",
  scale_x_date(date_breaks = "6 months", date_labels = "%b-%Y")
)

# Fitted within-county PrEP association from the focal model, before the SIP order,
# drawn over the central 95% of PrEP values for each sex
cwc_range <- dat_gender_sip %>%
  filter(!is.na(gender_category), !is.na(prep_12mos_cwc_scaled)) %>%
  group_by(gender_category) %>%
  summarise(min_x = quantile(prep_12mos_cwc_scaled, 0.025), max_x = quantile(prep_12mos_cwc_scaled, 0.975), .groups = "drop")

figS4_line <- emmeans(model_hiv_covid, ~ prep_12mos_cwc_scaled | gender_category,
                      at = list(prep_12mos_cwc_scaled = seq(min(cwc_range$min_x), max(cwc_range$max_x), length.out = 80),
                                time_index_c = 0, interruption_SIP = 0),
                      offset = log(100000), type = "response", data = dat_gender_sip) %>%
  as.data.frame() %>%
  rename(estimate = response, lower = asymp.LCL, upper = asymp.UCL) %>%
  left_join(cwc_range, by = "gender_category") %>%
  filter(prep_12mos_cwc_scaled >= min_x, prep_12mos_cwc_scaled <= max_x) %>%
  mutate(sex = factor(sex_labels[as.character(gender_category)], levels = c("Males", "Females")))

# Figure S4: lagged PrEP fills and HIV diagnoses for each county-month, with a linear
# fit within each county (so slopes show the within-county relation); larger counties labeled
figS4_points <- dat_gender_sip %>%
  filter(!is.na(gender_category), !is.na(weighted_prep_lag12mos)) %>%
  mutate(sex = factor(sex_labels[as.character(gender_category)], levels = c("Males", "Females")))

large_counties <- c("Los Angeles", "San Diego", "San Francisco")
figS4_labels <- figS4_points %>%
  filter(county %in% large_counties) %>%
  group_by(sex, county) %>%
  summarise(weighted_prep_lag12mos = max(weighted_prep_lag12mos),
            hiv_incidence_num      = median(hiv_incidence_num), .groups = "drop")

p_figS4 <- ggplot(figS4_points, aes(x = weighted_prep_lag12mos, y = hiv_incidence_num, color = county)) +
  geom_point(alpha = 0.6, size = 1.6) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 0.8) +
  ggrepel::geom_text_repel(data = figS4_labels, aes(label = county), color = "black", size = 3.5,
                           nudge_y = 1, min.segment.length = Inf, show.legend = FALSE) +
  facet_wrap(~ sex, scales = "free") +
  scale_x_continuous(labels = comma) +
  labs(x = "PrEP Prescription Fills Per Month",
       y = "New HIV Diagnoses Per Month (12 months after PrEP)",
       color = "County") +
  guides(color = guide_legend(ncol = 5, override.aes = list(size = 2, linewidth = 0.6))) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(),
        strip.text = element_text(size = 13))

# Figure S4, model only
p_figS4_model <- ggplot(figS4_line, aes(x = prep_12mos_cwc_scaled, y = estimate)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#2494BD", alpha = 0.3) +
  geom_line(color = "#2494BD", linewidth = 1.1) +
  facet_wrap(~ sex, scales = "free") +
  labs(x = "Within-county PrEP fills, 12 months earlier (SD from county mean)",
       y = "Estimated HIV diagnoses per 100,000 per month",
       title = "Model-Estimated Within-County PrEP Association with HIV Diagnoses",
       subtitle = "Model estimates with 95% CIs, at the level just before the SIP order") +
  theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(), strip.text = element_text(face = "bold"))


# ---- Save figures ----
figures <- list(Figure1 = p1, Figure2 = p5, Figure3 = p2, Figure4 = p_fig4, FigureS2 = p_figS2, FigureS3 = p_option2,
                FigureS4 = p_figS4, Figure3_model = p_fig3_model, Figure4_model = p_fig4_model,
                FigureS4_model = p_figS4_model)
for (name in names(figures)) {
  dims <- if (name == "FigureS4") c(10, 12) else c(10, 8)   # Figure S4 has a 58-county legend
  ggsave(file.path(output_dir, paste0(name, ".png")), figures[[name]], width = dims[1], height = dims[2], dpi = 300)
}

sessionInfo()
