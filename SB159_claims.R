## ---------------------------
##
## Project: Effect of CA Senate Bill 159
##
## Author: MJ Heise
##
## Date Created: 2025-08-06
## Last Run: 2026-03-23
##
## ---------------------------
## CODE DESCRIPTION:
##   This script analyzes the effect of California Senate Bill 159 (SB159),
##   which authorized pharmacists to prescribe PrEP without a physician order
##   (effective October 7, 2019), and the subsequent impact of COVID-19
##   shelter-in-place orders on PrEP uptake and HIV incidence across California.
##
##   Sections:
##     0.   Read in data
##     1.   Table 1: Patient-level demographics
##     2.   Table 2: Claim-level descriptives (dispensed vs. rejected)
##     3.   Pharmacist PrEP prescribing trends (ITS)
##     3B.  Geographic analysis of pharmacist prescribing
##     3C.  PrEP retention and duration by provider type
##     3D.  Reversed claims by provider type
##     4.   Prior authorization rejection rates (ITS)
##     5.   Changes in total PrEP prescriptions following SB159 (GLMM ITS)
##     5A.  Figure: Mean PrEP prescriptions per county
##     5B.  Figure: Statewide total PrEP prescriptions
##     5C.  Figure: County-level prescriptions with censoring
##     6.   Changes in total PrEP prescriptions following COVID-19 (GLMM ITS)
##     7.   HIV diagnoses by gender (focal and extended models)
##     8.   HIV diagnoses by urbanicity and poverty (data preparation)
##     9A.  HIV diagnoses focal model: COVID-19 SIP interruption
##     9B.  HIV diagnoses extended model: COVID-19 SIP + density + poverty
##     9C.  HIV diagnoses supplemental model: SB159 interruption
##     9D.  Forest plots for HIV diagnosis models
##     10.  HIV diagnoses by age group
##     10A. HIV diagnoses and age: SB159 interruption
##     10B. HIV diagnoses and age: COVID-19 interruption
##     11.  Formatted supplemental tables
## ---------------------------


# ---- Libraries ----
library(MASS)         # v. 7.3    glm.nb() negative binomial regression
library(tidyverse)    # v. 2.0.0  data wrangling, ggplot2, stringr, lubridate, purrr
library(patchwork)    # v. 1.3.0  multi-panel plot layout
library(kableExtra)   # v. 1.4.0  formatted HTML/LaTeX tables
library(readxl)       # v. 1.4.5  read Excel files
library(rvg)          # v. 0.3.4  vector graphics for PowerPoint export
library(officer)      # v. 0.6.8  write ggplots to PowerPoint
library(table1)       # v. 1.4.3  Table 1 descriptive summaries
library(emmeans)      # v. 1.11.0 estimated marginal means and contrasts
library(zipcodeR)     # v. 0.3.5  ZIP code metadata (zip_code_db, search_state)
library(tidycensus)   # v. 1.7.1  fips_codes reference table
library(glmmTMB)      # v. 1.1.11 negative binomial mixed-effects models
library(gtsummary)    # v. 2.1.0  publication-ready regression tables
library(scales)       # v. 1.4.0  axis formatting (comma, percent_format, pretty_breaks)
library(broom)        # v. 1.0.7  tidy() for base R models
library(broom.mixed)  # v. 0.2.9  tidy() for mixed-effects models
library(janitor)      # v. 2.2.0  clean_names() for column standardization


# ---- Functions ----

# Write a ggplot object to a new or existing PowerPoint file.
# Creates the file if it does not exist; appends a new slide otherwise.
create_pptx <- function(plt = last_plot(), path = "output.pptx", width = 0, height = 0) {
  out <- if (file.exists(path)) read_pptx(path) else read_pptx()
  
  if (width != 0 & height != 0) {
    out <- out %>%
      add_slide(layout = "Title and Content", master = "Office Theme") %>%
      ph_with(value = dml(ggobj = plt),
              location = ph_location(left = 0, top = 0, width = width, height = height))
  } else {
    out <- out %>%
      add_slide(layout = "Title and Content", master = "Office Theme") %>%
      ph_with(value = dml(ggobj = plt), location = ph_location_fullsize())
  }
  
  print(out, target = path)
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

# Output PowerPoint path
pptx_path <- "C:/Users/mheise/.../SB159_Figures_20260122.pptx"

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
  "C:/Users/mheise/...csv",
  col_types = cols()
)

# Insurance plan information
plan <- read_csv(
  "C:/Users/mheise/...csv",
  col_types = cols()
)

# Provider information (specialty, NPI, ZIP)
prvdr <- read_csv(
  "C:/Users/mheise/...csv",
  col_types = cols(prvdr_id = col_double())
)

# Dispensed PrEP claims (previously merged with plan info)
obs <- read_csv(
  "C:/Users/mheise/...csv",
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
  "C:/Users/mheise/...csv",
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


#### 1. TABLE 1: PATIENT-LEVEL DEMOGRAPHICS ####
# Description: Combine dispensed and rejected claims into a patient-level dataset
#   (one row per patient, based on first PrEP fill). Summarize age, gender, payer,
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

# Provider-level specialty summary (most recent claim per provider)
demo %>%
  group_by(prvdr_id) %>%
  slice_max(prep_dt, n = 1) %>%
  ungroup() %>%
  count(spec_category, sort = TRUE)

demo %>%
  group_by(prvdr_id) %>%
  slice_max(prep_dt, n = 1) %>%
  ungroup() %>%
  count(spec_pharmacy, sort = TRUE)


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
  filter(year_quarter != "2024 Q3") %>%   # remove incomplete final quarter
  mutate(
    time_index         = row_number() - 1,
    interruption_SB159 = as.integer(time_index >= 20)
  )

# Raw observed counts
ggplot(provider_data, aes(x = year_quarter, y = n_pharmacists)) +
  geom_point(size = 3, color = "#ff9966") +
  geom_line(aes(group = 1), color = "#ff9966", linewidth = 1) +
  scale_y_continuous(labels = comma, breaks = pretty_breaks(accuracy = 1)) +
  labs(
    title = "Unique Pharmacy Providers by Quarter",
    x = "Quarter", y = "Unique Providers"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title   = element_text(size = 16, face = "bold"),
    axis.title   = element_text(size = 14),
    axis.text.x  = element_text(angle = 45, hjust = 1, size = 10),
    axis.text.y  = element_text(size = 12)
  )

# Poisson ITS model: time trend × SB159 interruption
fit_pharm <- glm(
  n_pharmacists ~ time_index * interruption_SB159,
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
    title = "Interrupted Time Series: Pharmacists Prescribing PrEP",
    subtitle = "Impact of SB159",
    color  = "California Senate Bill (SB) 159"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

p1
# create_pptx(plt = p1, path = pptx_path)


#### 3B. GEOGRAPHIC ANALYSIS OF PHARMACIST PRESCRIBING ####
# Description: Map changes in unique pharmacist prescribers from pre- to post-SB159
#   at the ZIP code level. Classify ZIPs as urban/rural and aggregate to county.
#   Compute both absolute and population-adjusted changes.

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

cat("Top 10 by ABSOLUTE change:\n")
print(head(select(arrange(county_analysis, desc(total_change)), county, total_change, change_per_100k, total_population), 10))

cat("\nTop 10 by POPULATION-ADJUSTED change (per 100k):\n")
print(head(select(arrange(county_analysis, desc(change_per_100k)), county, total_change, change_per_100k, total_population), 10))

# write.csv(county_analysis, "C:/Users/.../SB159_ChangeinPharmacists_CAcounties.csv", row.names = FALSE)

# Urban vs. rural comparison with population-adjusted rates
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

# Prescriptions per pharmacist per year
obs_pharm %>%
  filter(spec_pharmacy == "PHARMACY") %>%
  mutate(year = year(prep_dt)) %>%
  group_by(year, prvdr_npi) %>%
  summarise(n_prescriptions = n(), .groups = "drop") %>%
  group_by(year) %>%
  summarise(
    mean_prescriptions   = mean(n_prescriptions),
    median_prescriptions = median(n_prescriptions),
    min_prescriptions    = min(n_prescriptions),
    max_prescriptions    = max(n_prescriptions),
    .groups = "drop"
  ) %>%
  kable(digits = 1, caption = "Prescriptions by Pharmacists per Year") %>%
  kable_styling(bootstrap_options = c("striped", "hover"))


#### 3C. RETENTION AND PREP DURATION BY PROVIDER TYPE ####
# Description: Among patients initiating PrEP after SB159 (≥ 2019-10-07), compare
#   total days on PrEP and total prescription count by initiating provider specialty.
#   Use negative binomial regression adjusting for age and gender.

# Patient-level retention: days of coverage and prescription count
build_retention_data <- function(obs_data, filter_products = NULL) {
  if (!is.null(filter_products)) {
    obs_data <- obs_data %>% filter(product %in% filter_products)
  }
  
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

# Pill-only (F/TDF and F/TAF)
prep_retention_tdftaf <- build_retention_data(obs, filter_products = c("TDF", "TAF"))

# Distribution of first PrEP date by specialty (confirm temporal overlap)
prep_retention %>%
  group_by(spec_category_pharm) %>%
  summarise(
    n           = n(),
    min_date    = min(first_prep_dt, na.rm = TRUE),
    median_date = median(first_prep_dt, na.rm = TRUE),
    max_date    = max(first_prep_dt, na.rm = TRUE)
  )

kruskal.test(first_prep_dt ~ spec_category_pharm, data = prep_retention)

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

# All-products models: Number of prescriptions filled
fit_nb_table(prep_retention, "total_prescriptions") %>%
  kable(digits = 3, col.names = c("Term", "Rate Ratio", "% Change", "P-value", "95% CI Lower", "95% CI Upper"),
        caption = "NB Regression: Total Prescriptions (all products)") %>%
  kable_styling(bootstrap_options = c("striped", "hover", "condensed"), full_width = FALSE)

# Pill-only models (sensitivity analysis): Days on PrEP
fit_nb_table(prep_retention_tdftaf, "total_days_prep") %>%
  kable(digits = 3, col.names = c("Term", "Rate Ratio", "% Change", "P-value", "95% CI Lower", "95% CI Upper"),
        caption = "NB Regression: Total Days on PrEP (F/TDF and F/TAF only)") %>%
  kable_styling(bootstrap_options = c("striped", "hover", "condensed"), full_width = FALSE)

# Pill-only models (sensitivity analysis): Number of prescriptions filled
fit_nb_table(prep_retention_tdftaf, "total_prescriptions") %>%
  kable(digits = 3, col.names = c("Term", "Rate Ratio", "% Change", "P-value", "95% CI Lower", "95% CI Upper"),
        caption = "NB Regression: Total Prescriptions (F/TDF and F/TAF only)") %>%
  kable_styling(bootstrap_options = c("striped", "hover", "condensed"), full_width = FALSE)


#### 3D. REVERSED CLAIMS BY PROVIDER TYPE ####
# Description: Among dispensed claims with a reversal (RV) or paid (PD) status,
#   compare reversal rates across provider specialties. Fit adjusted logistic
#   regression for post-SB159 patients to estimate the effect of provider type,
#   age, gender, and product on odds of reversal.

# Unadjusted reversal rates by specialty
reversal_comparison <- obs %>%
  left_join(prvdr, by = "prvdr_id") %>%
  filter(clam_type %in% c("RV", "PD")) %>%
  mutate(
    spec_category       = recode_specialty(spec_desc),
    spec_category_pharm = recode_specialty_pharm(spec_category),
    is_reversed         = clam_type == "RV"
  ) %>%
  group_by(spec_category_pharm) %>%
  summarise(
    total_claims    = n(),
    reversed_claims = sum(is_reversed),
    picked_up_claims = sum(!is_reversed),
    reversal_rate   = mean(is_reversed) * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(reversal_rate))

reversal_comparison

# Adjusted logistic regression (post-SB159 patients only)
reversal_model_data <- obs %>%
  left_join(prvdr, by = "prvdr_id") %>%
  group_by(ptnt_id) %>%
  mutate(first_prep_dt = min(prep_dt)) %>%
  ungroup() %>%
  filter(first_prep_dt >= SB159_DATE, clam_type %in% c("RV", "PD")) %>%
  mutate(
    spec_category       = recode_specialty(spec_desc),
    spec_category_pharm = recode_specialty_pharm(spec_category),
    spec_category_pharm = relevel(factor(spec_category_pharm), ref = "PHARMACY"),
    ptnt_gndr           = relevel(factor(ptnt_gndr), ref = "M"),
    is_reversed         = as.numeric(clam_type == "RV")
  )

reversal_model_adjusted <- glm(is_reversed ~ spec_category_pharm + ptnt_age + ptnt_gndr + product,
                               data = reversal_model_data,
                               family = binomial(link = "logit"))

tbl_regression(reversal_model_adjusted, exp = TRUE)


#### 4. PRIOR AUTHORIZATION REJECTION RATES ####
# Description: Aggregate rejected claims to the quarter level by product and payer.
#   Fit zero-inflated negative binomial mixed models with a ZIP3-level random intercept
#   to estimate whether the PA rejection rate changed following SB159, controlling
#   for demographics, product, payer, and time trend.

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

# Function: fit zero-inflated NB model for PA rejection rate
fit_pa_model <- function(data) {
  fit <- glmmTMB(
    n_quarter_pa ~ ptnt_age + ptnt_gndr + product_brand +
      mthd_of_pmnt * sb159_interruption +
      time_quarter * sb159_interruption +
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
fit_product_no_ffs <- fit_pa_model(rej_summary_no_ffs)

# Sensitivity: include FFS Medicaid generic F/TDF
rej_summary <- prep_rej_summary(rej, exclude_ffs_generic = FALSE)
fit_product <- fit_pa_model(rej_summary)

# Sensitivity: F/TDF only
rej_summary_ftdf <- rej_summary_no_ffs %>%
  filter(product_brand %in% c("Brand F/TDF", "Generic F/TDF"))
fit_product_ftdf <- fit_pa_model(rej_summary_ftdf)

# Descriptives: PA proportion by product and period
rej_summary_no_ffs %>%
  group_by(product_brand, sb159_interruption) %>%
  summarise(total = sum(total_rej_claims),
            pa = sum(n_quarter_pa),
            pct_pa = pa / total * 100,
            .groups = "drop")

rej_summary_no_ffs %>%
  group_by(mthd_of_pmnt) %>%
  summarise(n = sum(total_rej_claims))

# Figure 1: PA rate + volume panel (primary figure)
pa_obs <- rej_summary_no_ffs %>%
  filter(time_quarter < max(time_quarter, na.rm = TRUE)) %>%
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
  labs(title = "PA Rejection Rates by PrEP Product", y = "Proportion of Rejections Due to PA") +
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

p5 <- p_rate / p_vol
p5
# create_pptx(p5, pptx_path)

# Figure 2: Generic F/TDF PA rejections by payer (supplemental)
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
# create_pptx(p_option2, pptx_path)


#### 5. TOTAL PREP PRESCRIPTIONS FOLLOWING SB159 (GLMMTMB ITS) ####
# Description: Weight patient-level dispensed claims by ZIP3-to-county residential
#   fraction (HUD crosswalk). Aggregate to county-quarter-demographic cells.
#   Fit a negative binomial GLMM with AR(1) county correlation to estimate how
#   SB159 affected PrEP prescription volume, stratified by gender and age.

# Load HUD ZIP-to-county residential crosswalk
hud <- read_excel("C:/Users/mheise/...ZIP_COUNTY_122020.xlsx")

# Build weighted ZIP3 → county lookup
zip3_county_weights <- hud %>%
  mutate(ZIP3 = substr(ZIP, 1, 3)) %>%
  group_by(ZIP3, COUNTY) %>%
  summarise(weight = sum(RES_RATIO, na.rm = TRUE), .groups = "drop") %>%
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
  # Exclude unknown gender and the final incomplete quarter
  filter(ptnt_gndr != "U", time_quarter_floor != 38)

# SB159 model (AR(1) correlation across quarters within county)
# model_sb159_prep <- glmmTMB(
#   n_quarter ~ time_quarter_floor * sb159_interruption * ptnt_gndr +
#     time_quarter_floor * sb159_interruption * ptnt_age_scaled10yrs +
#     (1 | county) +
#     ar1(time_quarter_floor_f + 0 | county),
#   data   = obs_summary,
#   family = nbinom2(link = "log")
# )
# saveRDS(model_sb159_prep, "C:/Users/mheise/.../model_sb159_prep.rds")

model_sb159_prep <- readRDS("C:/Users/mheise/...model_sb159_prep.rds")
summary(model_sb159_prep)

# Post-SB159 time slopes by gender (as rate ratios per quarter)
emm_slopes <- emtrends(model_sb159_prep,
                       ~ ptnt_gndr | sb159_interruption,
                       var = "time_quarter_floor",
                       at  = list(sb159_interruption = 1))
summary(emm_slopes, infer = TRUE) %>%
  mutate(RR       = exp(time_quarter_floor.trend),
         RR_lower = exp(asymp.LCL),
         RR_upper = exp(asymp.UCL))

# Age × SB159 × gender slopes
age_values <- c(2, 4, 6, 8)      # scaled ages: 20, 40, 60, 80 years
age_labels <- c("Age 20", "Age 40", "Age 60", "Age 80")

emm_slopes_age <- emtrends(model_sb159_prep,
                           ~ ptnt_gndr + ptnt_age_scaled10yrs | sb159_interruption,
                           var  = "time_quarter_floor",
                           at   = list(sb159_interruption = c(0, 1),
                                       ptnt_age_scaled10yrs = age_values),
                           data = obs_summary)

slopes_age_summary <- summary(emm_slopes_age, infer = TRUE) %>%
  as.data.frame() %>%
  mutate(
    RR        = exp(time_quarter_floor.trend),
    RR_lower  = exp(asymp.LCL),
    RR_upper  = exp(asymp.UCL),
    age_label = rep(age_labels, each = 2, times = 2),
    ptnt_gndr = factor(ptnt_gndr, levels = c("M", "F"))
  )

print(slopes_age_summary %>% select(ptnt_gndr, sb159_interruption, age_label, RR, RR_lower, RR_upper, p.value))

# Immediate SB159 effect by gender
emm_sb159 <- emmeans(model_sb159_prep,
                     ~ sb159_interruption * ptnt_gndr,
                     at = list(time_quarter_floor = 0, ptnt_age_scaled10yrs = 0))

contrast(emm_sb159,
         method = list(
           "SB159 effect Males"   = c(-1, 1, 0, 0),
           "SB159 effect Females" = c( 0, 0,-1, 1)
         ),
         type = "response", infer = TRUE)

emm_age_sb <- emtrends(model_sb159_prep,
                       ~ sb159_interruption + ptnt_gndr,
                       var = "ptnt_age_scaled10yrs")

summary(emm_age_sb, infer = TRUE) %>%
  mutate(RR_per_10yrs = exp(ptnt_age_scaled10yrs.trend),
         RR_lower     = exp(asymp.LCL),
         RR_upper     = exp(asymp.UCL))

emtrends(model_sb159_prep,
         ~ ptnt_gndr | sb159_interruption,
         var = "time_quarter_floor",
         at  = list(sb159_interruption = 0))

#### 5A. FIGURE: MEAN PREP PRESCRIPTIONS PER COUNTY ####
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

# Aggregate to county totals per quarter, then average across counties
county_quarter_totals <- obs_summary %>%
  filter(ptnt_gndr %in% c("M", "F")) %>%
  group_by(county, time_quarter_floor, sb159_interruption, ptnt_gndr) %>%
  summarise(n_quarter_total = sum(n_quarter, na.rm = TRUE), .groups = "drop")

obs_data_mean <- county_quarter_totals %>%
  group_by(time_quarter_floor, sb159_interruption, ptnt_gndr) %>%
  summarise(mean_count = mean(n_quarter_total, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    period_color = if_else(sb159_interruption == 0, "#2494BD", "#BD4D24"),
    ptnt_gndr    = factor(ptnt_gndr, levels = c("M", "F"))
  )

trend_data_mean <- fit_linear_trends(obs_data_mean, y_var = "mean_count")

# Assign x-labels
x_breaks <- seq(0, max(obs_summary$time_quarter_floor), by = 2)
x_labels <- time_to_date(x_breaks)

p_males_mean <- ggplot() +
  geom_ribbon(data = trend_data_mean %>% filter(ptnt_gndr == "M", !extended),
              aes(x = time_quarter_floor, ymin = lower, ymax = upper, fill = period_color),
              alpha = 0.3) +
  geom_point(data = obs_data_mean %>% filter(ptnt_gndr == "M"),
             aes(x = time_quarter_floor, y = mean_count, color = period_color),
             size = 4, alpha = 0.8) +
  geom_line(data = trend_data_mean %>% filter(ptnt_gndr == "M"),
            aes(x = time_quarter_floor, y = fitted, color = period_color, linetype = linetype),
            linewidth = 1.2) +
  scale_color_identity() + scale_fill_identity() + scale_linetype_identity() +
  geom_vline(xintercept = SB159_TIME, linetype = "dashed", color = "gray30", linewidth = 0.5) +
  scale_y_continuous(labels = comma) +
  scale_x_continuous(breaks = x_breaks, labels = x_labels) +
  labs(title = "Males", x = NULL, y = "Mean PrEP prescriptions per county") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1))


p_females_mean <- ggplot() +
  geom_ribbon(data = trend_data_mean %>% filter(ptnt_gndr == "F", !extended),
              aes(x = time_quarter_floor, ymin = lower, ymax = upper, fill = period_color),
              alpha = 0.3) +
  geom_point(data = obs_data_mean %>% filter(ptnt_gndr == "F"),
             aes(x = time_quarter_floor, y = mean_count, color = period_color),
             size = 4, alpha = 0.8) +
  geom_line(data = trend_data_mean %>% filter(ptnt_gndr == "F"),
            aes(x = time_quarter_floor, y = fitted, color = period_color, linetype = linetype),
            linewidth = 1.2) +
  scale_color_identity() + scale_fill_identity() + scale_linetype_identity() +
  geom_vline(xintercept = SB159_TIME, linetype = "dashed", color = "gray30", linewidth = 0.5) +
  scale_y_continuous(labels = comma) +
  scale_x_continuous(breaks = x_breaks, labels = x_labels) +
  labs(title = "Females", x = "Time (quarters since baseline)", y = "Mean PrEP prescriptions per county") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1))

p_mean <- p_males_mean / p_females_mean +
  plot_annotation(
    title    = "Mean PrEP Prescriptions per County by Gender",
    subtitle = "Points = county mean; Dashed = counterfactual; Shaded = 95% CI"
  )

p_mean
# create_pptx(plt = p_mean, path = pptx_path)

# Figure caption stats: min/max county total across quarters
obs_summary %>%
  filter(ptnt_gndr %in% c("M", "F")) %>%
  group_by(county, time_quarter_floor) %>%
  summarise(total_prep_quarter = sum(n_quarter, na.rm = TRUE), .groups = "drop") %>%
  group_by(county) %>%
  summarise(
    total_prep_overall = sum(total_prep_quarter, na.rm = TRUE),
    min_quarter        = min(total_prep_quarter, na.rm = TRUE),
    max_quarter        = max(total_prep_quarter, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(total_prep_overall) %>%
  slice(c(1, n())) %>%
  mutate(county_size = c("Smallest", "Largest"))


#### 5B. FIGURE: STATEWIDE TOTAL PREP PRESCRIPTIONS ####
# Sum across all counties per quarter (no averaging)
obs_data_total <- obs_summary %>%
  filter(ptnt_gndr %in% c("M", "F")) %>%
  group_by(time_quarter_floor, sb159_interruption, ptnt_gndr) %>%
  summarise(total_prep = sum(n_quarter, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    period_color = if_else(sb159_interruption == 0, "#2494BD", "#BD4D24"),
    ptnt_gndr    = factor(ptnt_gndr, levels = c("M", "F"))
  )

trend_data_total <- fit_linear_trends(obs_data_total, y_var = "total_prep")

p_males_total <- ggplot() +
  geom_ribbon(data = trend_data_total %>% filter(ptnt_gndr == "M", !extended),
              aes(x = time_quarter_floor, ymin = lower, ymax = upper, fill = period_color),
              alpha = 0.3) +
  geom_point(data = obs_data_total %>% filter(ptnt_gndr == "M"),
             aes(x = time_quarter_floor, y = total_prep, color = period_color),
             size = 4, alpha = 0.8) +
  geom_line(data = trend_data_total %>% filter(ptnt_gndr == "M"),
            aes(x = time_quarter_floor, y = fitted, color = period_color, linetype = linetype),
            linewidth = 1.2) +
  scale_color_identity() + scale_fill_identity() + scale_linetype_identity() +
  geom_vline(xintercept = SB159_TIME, linetype = "dashed", color = "gray30", linewidth = 0.5) +
  scale_y_continuous(labels = comma) +
  scale_x_continuous(breaks = x_breaks, labels = x_labels) +
  labs(title = "Males", x = NULL, y = "Total PrEP prescriptions (statewide)") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1))

p_females_total <- ggplot() +
  geom_ribbon(data = trend_data_total %>% filter(ptnt_gndr == "F", !extended),
              aes(x = time_quarter_floor, ymin = lower, ymax = upper, fill = period_color),
              alpha = 0.3) +
  geom_point(data = obs_data_total %>% filter(ptnt_gndr == "F"),
             aes(x = time_quarter_floor, y = total_prep, color = period_color),
             size = 4, alpha = 0.8) +
  geom_line(data = trend_data_total %>% filter(ptnt_gndr == "F"),
            aes(x = time_quarter_floor, y = fitted, color = period_color, linetype = linetype),
            linewidth = 1.2) +
  scale_color_identity() + scale_fill_identity() + scale_linetype_identity() +
  geom_vline(xintercept = SB159_TIME, linetype = "dashed", color = "gray30", linewidth = 0.5) +
  scale_y_continuous(labels = comma) +
  scale_x_continuous(breaks = x_breaks, labels = x_labels) +
  labs(title = "Females", x = "Time (quarters since baseline)", y = "Total PrEP prescriptions (statewide)") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1))

p_total <- p_males_total / p_females_total +
  plot_annotation(
    title    = "Total Statewide PrEP Prescriptions by Gender",
    subtitle = "Points = statewide total; Dashed = counterfactual; Shaded = 95% CI"
  )

p_total
# create_pptx(plt = p_total, path = pptx_path)


#### 5C. FIGURE: OBSERVED COUNTY-LEVEL PREP PRESCRIPTIONS (WITH CENSORING) ####
# Description: Plot individual county prescription counts per quarter alongside
#   the cross-county mean. Values exceeding gender-specific thresholds are censored
#   and marked with triangles (M > 100,000; F > 5,000). Linear pre/post trends
#   with counterfactual extension are overlaid.

# Sum across age groups to get county-quarter totals per gender
county_quarter_totals_cens <- obs_summary %>%
  filter(ptnt_gndr %in% c("M", "F")) %>%
  group_by(county, time_quarter_floor, sb159_interruption, ptnt_gndr) %>%
  summarise(n_quarter_total = sum(n_quarter, na.rm = TRUE), .groups = "drop") %>%
  mutate(ptnt_gndr = factor(ptnt_gndr, levels = c("M", "F")))

# Individual county data with censoring flags
obs_data_counties <- county_quarter_totals_cens %>%
  mutate(
    censor_threshold = if_else(ptnt_gndr == "M", 100000, 5000),
    n_quarter_capped = case_when(
      ptnt_gndr == "M" & n_quarter_total > 100000 ~ 100000,
      ptnt_gndr == "F" & n_quarter_total > 5000   ~ 5000,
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
    censor_threshold  = if_else(ptnt_gndr == "M", 100000, 5000),
    mean_count_capped = case_when(
      ptnt_gndr == "M" & mean_count > 100000 ~ 100000,
      ptnt_gndr == "F" & mean_count > 5000   ~ 5000,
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
      ptnt_gndr == "M" & fitted > 100000 ~ 100000,
      ptnt_gndr == "F" & fitted > 5000   ~ 5000,
      TRUE                                ~ fitted
    ),
    lower_capped = case_when(
      ptnt_gndr == "M" & lower > 100000 ~ 100000,
      ptnt_gndr == "F" & lower > 5000   ~ 5000,
      TRUE                               ~ lower
    ),
    upper_capped = case_when(
      ptnt_gndr == "M" & upper > 100000 ~ 100000,
      ptnt_gndr == "F" & upper > 5000   ~ 5000,
      TRUE                               ~ upper
    )
  )

p2 <- ggplot() +
  # 95% CI shading (actual periods only, not counterfactual extension)
  geom_ribbon(data = trend_data_cens %>% filter(!extended),
              aes(x = time_quarter_floor, ymin = lower_capped, ymax = upper_capped,
                  fill = period_color),
              alpha = 0.5) +
  # Individual county points: circles = uncensored, triangles = censored
  geom_jitter(data = obs_data_counties %>% filter(!censored),
              aes(x = time_quarter_floor, y = n_quarter_capped, color = period_color),
              alpha = 0.2, size = 3, width = 0.3, height = 0, shape = 16) +
  geom_jitter(data = obs_data_counties %>% filter(censored),
              aes(x = time_quarter_floor, y = n_quarter_capped, color = period_color),
              alpha = 0.2, size = 3, width = 0.3, height = 0, shape = 17) +
  # Cross-county mean: circles = uncensored, triangles = censored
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
  # Censoring threshold annotations
  geom_text(
    data = data.frame(ptnt_gndr = factor("M", levels = c("M", "F")),
                      x = 0, y = 100000),
    aes(x = x, y = y, label = ">100,000"),
    hjust = -0.2, vjust = 0.5, size = 3, color = "gray30"
  ) +
  geom_text(
    data = data.frame(ptnt_gndr = factor("F", levels = c("M", "F")),
                      x = 0, y = 5000),
    aes(x = x, y = y, label = ">5,000"),
    hjust = -0.2, vjust = 0.5, size = 3, color = "gray30"
  ) +
  geom_vline(xintercept = SB159_TIME, linetype = "dashed",
             color = "gray30", linewidth = 0.5) +
  facet_wrap(~ ptnt_gndr, ncol = 1, scales = "free_y",
             labeller = labeller(ptnt_gndr = c("M" = "Males", "F" = "Females"))) +
  scale_y_continuous(labels = comma) +
  scale_x_continuous(breaks = x_breaks, labels = x_labels) +
  labs(
    x        = "Time (quarters since baseline)",
    y        = "PrEP prescriptions per county",
    title    = "Observed PrEP Prescriptions by Gender and County",
    subtitle = "Small dots = individual counties; Large dots = county mean; Triangles = censored (M >100k, F >5k); Dashed = counterfactual"
  ) +
  theme_minimal() +
  theme(
    strip.text       = element_text(size = 12, face = "bold"),
    panel.grid.minor = element_blank(),
    axis.text.x      = element_text(angle = 45, hjust = 1)
  )

p2
# create_pptx(plt = p2, path = pptx_path)


#### 6. TOTAL PREP PRESCRIPTIONS FOLLOWING COVID-19 (GLMMTMB ITS) ####
# Description: Parallel to Section 5 but using the COVID-19 shelter-in-place (SIP)
#   interruption. Model already saved to disk; load and interpret here.

# model_covid_prep <- glmmTMB(
#   n_quarter ~ time_quarter_floor * sip_interruption * ptnt_gndr +
#     time_quarter_floor * sip_interruption * ptnt_age_scaled10yrs +
#     (1 | county) +
#     ar1(time_quarter_floor_f + 0 | county),
#   data   = obs_summary,
#   family = nbinom2(link = "log")
# )
# saveRDS(model_covid_prep, "C:/Users/mheise/.../model_covid_prep.rds")

model_covid_prep <- readRDS("C:/Users/mheise/.../model_covid_prep.rds")
summary(model_covid_prep)

# Rate ratios with 95% CIs
exp(confint(model_covid_prep, parm = "beta_", level = 0.95))

# Post-SIP slopes by gender
emm_slopes_covid <- emtrends(model_covid_prep,
                             ~ ptnt_gndr | sip_interruption,
                             var = "time_quarter_floor",
                             at  = list(sip_interruption = 1))
summary(emm_slopes_covid, infer = TRUE) %>%
  mutate(RR       = exp(time_quarter_floor.trend),
         RR_lower = exp(asymp.LCL),
         RR_upper = exp(asymp.UCL))

# Age effects by SIP period and gender
emm_age_covid <- emtrends(model_covid_prep,
                          ~ sip_interruption + ptnt_gndr,
                          var = "ptnt_age_scaled10yrs")
summary(emm_age_covid, infer = TRUE) %>%
  mutate(RR_per_10yrs = exp(ptnt_age_scaled10yrs.trend),
         RR_lower     = exp(asymp.LCL),
         RR_upper     = exp(asymp.UCL))

# Post-SIP slopes by gender (parallel to Section 5 emmeans)
emm_slopes_covid <- emtrends(model_covid_prep,
                             ~ ptnt_gndr | sip_interruption,
                             var = "time_quarter_floor",
                             at  = list(sip_interruption = 1))
summary(emm_slopes_covid, infer = TRUE) %>%
  mutate(RR       = exp(time_quarter_floor.trend),
         RR_lower = exp(asymp.LCL),
         RR_upper = exp(asymp.UCL))

# Immediate SIP effect by gender
emm_sip <- emmeans(model_covid_prep,
                   ~ sip_interruption * ptnt_gndr,
                   at = list(time_quarter_floor = 0, ptnt_age_scaled10yrs = 0))

contrast(emm_sip,
         method = list(
           "SIP effect Males"   = c(-1, 1, 0, 0),
           "SIP effect Females" = c( 0, 0,-1, 1)
         ),
         type = "response", infer = TRUE)

# Age × SIP × gender slopes (parallel to Section 5)
emm_slopes_age_covid <- emtrends(model_covid_prep,
                                 ~ ptnt_gndr + ptnt_age_scaled10yrs | sip_interruption,
                                 var  = "time_quarter_floor",
                                 at   = list(sip_interruption = c(0, 1),
                                             ptnt_age_scaled10yrs = age_values),
                                 data = obs_summary)

summary(emm_slopes_age_covid, infer = TRUE) %>%
  as.data.frame() %>%
  mutate(
    RR        = exp(time_quarter_floor.trend),
    RR_lower  = exp(asymp.LCL),
    RR_upper  = exp(asymp.UCL),
    age_label = rep(age_labels, each = 2, times = 2),
    ptnt_gndr = factor(ptnt_gndr, levels = c("M", "F"))
  ) %>%
  select(ptnt_gndr, sip_interruption, age_label, RR, RR_lower, RR_upper, p.value)


#### 7. HIV DIAGNOSES BY GENDER ####
# Description: Join IQVIA weighted PrEP counts with county-level HIV incidence from
#   the California OA surveillance data. Apply 12-month lagged PrEP exposure with
#   within-county centering (CWC) and between-county grand-mean centering (CGM).
#   Fit negative binomial GLMMs for SB159 and COVID-19 ITS effects on HIV incidence,
#   with population offset. Focal model uses county random intercept only; extended
#   model adds county random slopes and structural covariates (population density,
#   CPM). Primary interruption: COVID-19 SIP. SB159 results in Supplemental Materials.
#   Sensitivity analyses using CPM lagged 12 months did not meaningfully change
#   interpretation; concurrent CPM specification retained for parsimony.

# Load OA HIV New Diagnoses (individual-level, 2018–2021)
oa <- read_csv(
  "C:/Users/mheise/.../HIVIncidence_2018to2021_IndividualLevel.csv",
  show_col_types = FALSE
)

# Aggregate OA data by gender category per county-year-month
# Transgender men → Male; Transgender women → Female (per study protocol)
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
  "C:/Users/mheise/.../OA_CountyPopulations.xlsx"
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
    time_index_c          = time_index - mean(time_index),
    prep_12mos_cwc_scaled = prep_12mos_cwc / sd(prep_12mos_cwc, na.rm = TRUE),
    prep_12mos_cgm_scaled = prep_12mos_cgm / sd(prep_12mos_cgm, na.rm = TRUE),
    gender_category       = relevel(factor(gender_category), ref = "Male")
  ) %>%
  filter(year >= 2018, year <= 2021)


#### 8. HIV DIAGNOSES BY URBANICITY AND POVERTY: DATA PREPARATION ####
# Description: Extend the COVID-19 HIV model with county-level population density
#   and California Poverty Measure (CPM) to assess whether geographic disparities
#   in post-SIP HIV trends are explained by structural factors.

# Load CPM data (multi-sheet Excel; one sheet per year)
cpm_path  <- "C:/Users/mheise/.../CaliforniaPovertyMeasure"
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

# Prepare gender-specific CPM (male/female categories only)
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


#### 9A. HIV DIAGNOSES FOCAL MODEL: COVID-19 SIP ####
# Focal model: random intercept only, no structural covariates.
# Used for primary reporting of PrEP, gender, and time effects.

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
  data   = dat_gender
)

summary(model_hiv_covid)
exp(confint(model_hiv_covid, parm = "beta_", level = 0.95))

# County-level random effects: which counties have highest residual HIV burden?
ranef(model_hiv_covid)$cond$county %>%
  as.data.frame() %>%
  tibble::rownames_to_column("county") %>%
  arrange(desc(`(Intercept)`)) %>%
  head(10)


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
  data   = dat_gender
)

summary(model_hiv_covid_extended)
exp(confint(model_hiv_covid_extended, parm = "beta_", level = 0.95))

# County-level random slopes: which counties had the largest post-COVID HIV increases?
ranef(model_hiv_covid_extended)$cond$county %>%
  as.data.frame() %>%
  tibble::rownames_to_column("county") %>%
  arrange(desc(interruption_SIP)) %>%
  head(10)


#### 9C. HIV DIAGNOSES SUPPLEMENTAL MODELS: SB159 INTERRUPTION ####
# Same structure as focal model (9A) but using SB159 as the interruption.
# Density and poverty excluded (less theoretically motivated for SB159 period).
# Reported in Supplemental Materials.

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
  data   = dat_gender
)

summary(model_hiv_sb159)
exp(confint(model_hiv_sb159, parm = "beta_", level = 0.95))

# Model fit comparison
AIC(model_hiv_sb159, model_hiv_covid, model_hiv_covid_extended)
BIC(model_hiv_sb159, model_hiv_covid, model_hiv_covid_extended)


#### 9D. HIV DIAGNOSES FOREST PLOTS ####

# Focal model forest plot
covid_term_labels <- c(
  "time_index_c"                                = "Time trend (per month)",
  "interruption_SIP"                            = "COVID-19 SIP (immediate)",
  "gender_categoryFemale"                       = "Female (vs Male)",
  "prep_12mos_cwc_scaled"                       = "PrEP (within-county)",
  "prep_12mos_cgm_scaled"                       = "PrEP (between-county)",
  "time_index_c:interruption_SIP"               = "SIP × Time (per month)",
  "gender_categoryFemale:prep_12mos_cwc_scaled" = "Female × PrEP (within)",
  "gender_categoryFemale:prep_12mos_cgm_scaled" = "Female × PrEP (between)",
  "time_index_c:gender_categoryFemale"          = "Female × Time"
)

covid_param_order <- c(
  "Female × Time", "Female × PrEP (within)", "Female × PrEP (between)",
  "Female (vs Male)", "PrEP (within-county)", "PrEP (between-county)",
  "SIP × Time (per month)", "Time trend (per month)", "COVID-19 SIP (immediate)"
)

coef_df_covid <- build_forest_df(model_hiv_covid, covid_term_labels, covid_param_order)

p_forest_covid <- ggplot(coef_df_covid, aes(x = RR, y = parameter)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50", linewidth = 0.8) +
  geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0.3, linewidth = 1,
                 color = "steelblue") +
  geom_point(size = 4, color = "steelblue") +
  geom_text(aes(label = p_label, x = upper), hjust = -0.1, vjust = 0.5, size = 3) +
  scale_x_log10(
    breaks = c(0.04, 0.1, 0.2, 0.5, 1, 1.5, 2, 3),
    labels = c("0.04", "0.1", "0.2", "0.5", "1.0", "1.5", "2.0", "3.0"),
    limits = c(0.04, 3.5)
  ) +
  labs(
    title    = "Rate Ratios: COVID-19 SIP Impact on HIV Diagnoses",
    subtitle = "Focal model",
    x = "Rate Ratio (95% CI, log scale)", y = NULL
  ) +
  theme_minimal() +
  theme(
    axis.text.y        = element_text(size = 10),
    panel.grid.major.y = element_line(color = "gray90"),
    panel.grid.minor   = element_blank()
  )

p_forest_covid
# create_pptx(plt = p_forest_covid, path = pptx_path)

# Extended model forest plot (adds random slope, density, and poverty terms)
extended_term_labels <- c(
  covid_term_labels,
  "pop_density_per100_centered"                  = "Population density (per 100/sq mi)",
  "cpm"                                          = "Poverty (CPM)",
  "interruption_SIP:pop_density_per100_centered" = "SIP × Population density",
  "interruption_SIP:cpm"                         = "SIP × Poverty"
)

extended_param_order <- c(
  "SIP × Poverty", "Poverty (CPM)",
  "SIP × Population density", "Population density (per 100/sq mi)",
  covid_param_order
)

coef_df_extended <- build_forest_df(model_hiv_covid_extended, extended_term_labels, extended_param_order)

p_forest_extended <- ggplot(coef_df_extended, aes(x = RR, y = parameter)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50", linewidth = 0.8) +
  geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0.3, linewidth = 1,
                 color = "steelblue") +
  geom_point(size = 4, color = "steelblue") +
  geom_text(aes(label = p_label, x = upper), hjust = -0.1, vjust = 0.5, size = 3) +
  scale_x_log10(
    breaks = c(0.04, 0.1, 0.2, 0.5, 1, 1.5, 2, 3),
    labels = c("0.04", "0.1", "0.2", "0.5", "1.0", "1.5", "2.0", "3.0"),
    limits = c(0.04, 3.5)
  ) +
  labs(
    title    = "Rate Ratios: COVID-19 SIP Impact on HIV Diagnoses",
    subtitle = "Extended model with random slopes, population density, and poverty",
    x = "Rate Ratio (95% CI, log scale)", y = NULL
  ) +
  theme_minimal() +
  theme(
    axis.text.y        = element_text(size = 10),
    panel.grid.major.y = element_line(color = "gray90"),
    panel.grid.minor   = element_blank()
  )

p_forest_extended
# create_pptx(plt = p_forest_extended, path = pptx_path)

#### 10. HIV DIAGNOSES BY AGE ####
# 1. Create age categories
obs_weighted <- obs %>%
  mutate(
    ptnt_zip3 = as.character(ptnt_zip3),
    month_num = month(prep_dt),         # numeric month
    year_num  = year(prep_dt),          # numeric year
    age_category = case_when(
      ptnt_age >= 0 & ptnt_age <= 9    ~ "0-9",
      ptnt_age >= 10 & ptnt_age <= 19  ~ "10-19",
      ptnt_age >= 20 & ptnt_age <= 29  ~ "20-29",
      ptnt_age >= 30 & ptnt_age <= 39  ~ "30-39",
      ptnt_age >= 40 & ptnt_age <= 49  ~ "40-49",
      ptnt_age >= 50 & ptnt_age <= 59  ~ "50-59",
      ptnt_age >= 60 & ptnt_age <= 69  ~ "60-69",
      ptnt_age >= 70 & ptnt_age <= 79  ~ "70-79",
      ptnt_age >= 80 & ptnt_age <= 89  ~ "80-89",
      ptnt_age >= 90                  ~ ">= 90",
      TRUE                             ~ NA_character_
    )
  ) %>%
  left_join(zip3_county_weights, by = c("ptnt_zip3" = "ZIP3"))

# 2. Weighted aggregation by age group
prep_by_county_age <- obs_weighted %>%
  group_by(county_name, year_num, month_num, age_category) %>%
  summarise(
    weighted_prep = sum(1 * weight, na.rm = TRUE),  # each row = 1 claim
    total_weight  = sum(weight, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(county_name, year_num, month_num, age_category)

# Clean OA data to just save the counts (n)
oa_age <- oa %>%
  filter(category == 'Age at HIV Disease Diagnosis (yr)') %>%
  select(year, county, subcategory, total_population_impute, Jan:Dec) %>%
  rename(age_category = subcategory) %>%
  pivot_longer(cols = Jan:Dec,
               names_to = 'month',
               values_to = 'hiv_incidence_num')

# Match obs_summary to oa_age variable formatting
iqvia_age <- prep_by_county_age %>%
  rename(year = year_num) %>%
  # Extract year and month
  mutate(
    month = month(month_num, label = TRUE, abbr = TRUE), # Jan, Feb, ...
    month = factor(month, levels = month.abb),           # ensure Jan -> Dec order
    county = str_remove(county_name, regex("county$", ignore_case = TRUE)),  # remove "County" at end
    county = str_trim(county)) %>%
  select(-county_name, -month_num)

# Full join on year, month, age_category
dat_age <- full_join(iqvia_age, oa_age, 
                     by = c("county", "year", "month", "age_category")) %>% 
  filter(year >= 2015 & year <= 2021)

# Merge with dat_age
dat_age <- dat_age %>%
  left_join(population_df %>% select(county, year, total_population_impute), by = c("county", "year")) %>%
  mutate(total_population_impute = coalesce(total_population_impute.x, total_population_impute.y)) %>%
  select(-total_population_impute.x, -total_population_impute.y) %>%
  mutate(hiv_incidence_num = case_when(year < 2018 ~ NA,
                                       is.na(hiv_incidence_num) ~ 0, 
                                       !is.na(hiv_incidence_num) ~ hiv_incidence_num, 
                                       TRUE ~ NA_integer_),
         weighted_prep = case_when(is.na(weighted_prep) ~ 0,
                                   TRUE ~ weighted_prep))

# Ensure month is ordered correctly
dat_age <- dat_age %>%
  mutate(month = factor(month, 
                        levels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun",
                                   "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")),
         # create a proper date variable (first day of month)
         date = as.Date(paste(year, month, "1", sep = "-"), format = "%Y-%b-%d"))

# Lag weighted prep
dat_age <- dat_age %>%
  # create date column
  mutate(date = as.Date(paste(year, month, "1", sep = "-"), format = "%Y-%b-%d"),
         # month number for time_index
         month_num = match(month, month.abb)) %>%
  arrange(county, age_category, date) %>%  # ensure chronological order
  group_by(county, age_category) %>%       # compute lagged values within group
  mutate(
    weighted_prep_lag12mos = lag(weighted_prep, 12),
    time_index = (year - 2018) * 12 + (month_num - 1),  # Jan 2018 = 0
    interruption_SIP = case_when(time_index <= 26 ~ 0,
                                 time_index >= 27 ~ 1)) %>%
  ungroup() %>%
  group_by(county) %>%
  mutate(
    prep_12mos_cgm = mean(weighted_prep_lag12mos, na.rm = TRUE),  # between-cluster (grand mean)
    prep_12mos_cwc = weighted_prep_lag12mos - prep_12mos_cgm            # within-cluster (centered)
  ) %>%
  ungroup() %>%
  mutate(time_index_c = time_index - mean(time_index))

# Save original SDs for back-transformation
sd_cwc <- sd(dat_age$prep_12mos_cwc, na.rm = TRUE)
sd_cgm <- sd(dat_age$prep_12mos_cgm, na.rm = TRUE)
sd_time <- sd(dat_age$time_index_c, na.rm = TRUE)

# Save PrEP centered-within-clusters and grand-mean-centered
dat_age <- dat_age %>%
  mutate(
    prep_12mos_cwc_scaled = prep_12mos_cwc / sd_cwc,
    prep_12mos_cgm_scaled = prep_12mos_cgm / sd_cgm,
    time_index_c_scaled = time_index_c / sd_time
  )

# Set factor levels
dat_age <- dat_age %>%
  mutate(gender_category = relevel(factor(age_category), ref = "30-39"),
         interruption_SB159 = case_when(time_index >= 22 ~ 1,
                                        time_index < 22 ~ 0),
         interruption_SIP = case_when(time_index >= 27 ~ 1,
                                      time_index < 27 ~ 0)) %>%
  filter(year >= 2018 & year <= 2021)

# Number of observations (new HIV diagnoses) for each age category
dat_age %>%
  group_by(age_category) %>%
  summarize(total_n = sum(hiv_incidence_num))

# Consolidate 70+ age group and remove 0-9 HIV diagnoses
dat_age <- dat_age %>%
  mutate(
    age_category = case_when(
      age_category %in% c("70-79", "80-89", ">= 90") ~ "70+",
      TRUE                                             ~ age_category
    ),
    age_category = relevel(factor(age_category), ref = "30-39")
  ) %>%
  filter(age_category != "0-9")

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
  data = dat_age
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
  data = dat_age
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
                              "interruption_SIP"                            = "COVID-19 SIP (level shift)",
                              "interruption_SB159"                          = "SB159 (level shift)",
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
  is_interrupt   <- grepl("level shift",     fixed_df$Parameter)
  is_demo        <- grepl("^Female$|years$", fixed_df$Parameter)
  is_prep        <- grepl("^(Within|Between)-county PrEP$", fixed_df$Parameter)
  is_time_int    <- grepl("^Time ×",         fixed_df$Parameter)
  is_demo_prep   <- grepl("(Female|\\d{2}).*× PrEP", fixed_df$Parameter)
  is_demo_time   <- grepl("Time × (Female|\\d)", fixed_df$Parameter) &
    !grepl("level shift|per month", fixed_df$Parameter)
  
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

# Supplemental Table S1: SB159 gender model
format_hiv_table_apa(
  model      = model_hiv_sb159,
  title      = "Supplemental Table S1",
  n_obs      = 5559,
  n_counties = 58,
  footnote   = "RR = rate ratio. CI = confidence interval. Non-significant sex × PrEP and time × sex interactions (p > .10) retained for completeness. Random effects reported as variance estimates."
)

# Supplemental Table S2: COVID age model
format_hiv_table_apa(
  model                = model_hiv_age_covid,
  title                = "Supplemental Table S2",
  n_obs                = 18019,
  n_counties           = 58,
  omit_ns_interactions = FALSE,
  p_threshold          = 0.10,
  footnote             = "RR = rate ratio. CI = confidence interval. Non-significant age × PrEP and time × age interactions (p > .10) omitted for brevity. \u2020 70+ interactions should be interpreted with caution given sparse case counts (n = 150). Random effects reported as variance estimates."
)

# Supplemental Table S3: SB159 age model
format_hiv_table_apa(
  model                = model_hiv_age_sb159,
  title                = "Supplemental Table S3",
  n_obs                = 18019,
  n_counties           = 58,
  omit_ns_interactions = FALSE,
  p_threshold          = 0.10,
  footnote             = "RR = rate ratio. CI = confidence interval. Non-significant age × PrEP and time × age interactions (p > .10) omitted for brevity. \u2020 70+ interactions should be interpreted with caution given sparse case counts (n = 150). Random effects reported as variance estimates."
)
