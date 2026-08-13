# CDISC Clinical Trial Pipeline: SDTM -> ADaM -> TLF
# ============================================================
# Demonstrates a simplified but CDISC-compliant workflow using
# the open-source "pharmaverse" R ecosystem.
#
# Packages:
#   pharmaversesdtm - synthetic SDTM data for practice/demo
#   admiral         - CDISC-compliant ADaM derivations
#   dplyr           - data manipulation
#   gtsummary       - Table 1 / demographic summaries
#   flextable       - RTF/Word output for TLFs
# ============================================================

# ---- 1. Install & load packages ----
required_pkgs <- c("pharmaversesdtm", "admiral", "dplyr",
                    "gtsummary", "flextable")
new_pkgs <- required_pkgs[!(required_pkgs %in% installed.packages()[, "Package"])]
if (length(new_pkgs)) install.packages(new_pkgs)

library(pharmaversesdtm)
library(admiral)
library(dplyr)
library(gtsummary)
library(flextable)

# ---- 2. Load synthetic SDTM data ----
# pharmaversesdtm ships pre-built SDTM domains that mimic a
# real Phase III trial (DM, EX, AE, VS, LB, etc.)
data("dm")   # Demographics domain
data("ex")   # Exposure domain

glimpse(dm)  # inspect structure — this is what a real DM domain looks like

# ---- 3. Derive ADSL (subject-level analysis dataset) ----
# Mirrors real ADaM derivation logic used in industry submissions

adsl <- dm %>%
  select(STUDYID, USUBJID, SUBJID, SITEID, AGE, AGEU, SEX, RACE, ETHNIC,
         ARM, ARMCD, ACTARM, ACTARMCD, COUNTRY) %>%
  mutate(
    TRT01P = ARM,
    TRT01A = ACTARM
  ) %>%
  derive_vars_merged(
    dataset_add = ex,
    filter_add  = !is.na(EXSTDTC),
    new_vars    = exprs(TRTSDT = convert_dtc_to_dt(EXSTDTC)),
    order       = exprs(TRTSDT),
    mode        = "first",
    by_vars     = exprs(STUDYID, USUBJID)
  ) %>%
  derive_vars_merged(
    dataset_add = ex,
    filter_add  = !is.na(EXENDTC),
    new_vars    = exprs(TRTEDT = convert_dtc_to_dt(EXENDTC)),
    order       = exprs(TRTEDT),
    mode        = "last",
    by_vars     = exprs(STUDYID, USUBJID)
  ) %>%
  mutate(
    TRTDUR = as.numeric(TRTEDT - TRTSDT) + 1,
    SAFFL  = if_else(!is.na(TRTSDT), "Y", "N"),  # Safety population flag
    AGEGR1 = case_when(
      AGE < 18             ~ "<18",
      AGE >= 18 & AGE < 65  ~ "18-64",
      AGE >= 65             ~ ">=65",
      TRUE                  ~ NA_character_
    )
  )

# ---- 4. Build a Table 1: Demographic & Baseline Characteristics ----
# A real TLF (Table, Listing, Figure) deliverable — the kind
# statistical programmers produce for a clinical study report.

adsl_saf <- adsl %>% filter(SAFFL == "Y")

table1 <- adsl_saf %>%
  select(TRT01A, AGE, AGEGR1, SEX, RACE, TRTDUR) %>%
  tbl_summary(
    by = TRT01A,
    statistic = list(
      all_continuous()  ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    digits = all_continuous() ~ 1,
    label = list(
      AGE    ~ "Age (years)",
      AGEGR1 ~ "Age Group",
      SEX    ~ "Sex",
      RACE   ~ "Race",
      TRTDUR ~ "Treatment Duration (days)"
    )
  ) %>%
  add_overall() %>%
  add_p() %>%
  bold_labels() %>%
  modify_header(label ~ "**Characteristic**") %>%
  modify_caption("**Table 1. Demographic and Baseline Characteristics (Safety Population)**")

table1

# ---- 5. Export as RTF (industry-standard TLF output format) ----
table1_ft <- as_flex_table(table1)
save_as_rtf(table1_ft, path = "table1_demographics.rtf")

  
