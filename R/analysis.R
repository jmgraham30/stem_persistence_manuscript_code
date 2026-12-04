# =============================================================================
# Secondary credentials and persistence of undergraduate STEM students
# Analysis script
#
# Reproduces the analyses reported in the manuscript:
#   - cohort construction and credential-arm classification
#   - four pairwise propensity-score-matched comparisons with STEM Only students
#   - logistic regression models M1-M4 and the early-declarer model (M_clean)
#   - sensitivity analyses (entry class, landmark, matching order, alternative
#     methods), outcome rates with Wilson intervals, and tests of whether the
#     association differs by credential type
#
# DATA: The student-level enrollment data cannot be shared (student privacy).
#   To run the script without the real data, create a synthetic file with
#   simulate_data.R (same columns; the results are NOT meaningful) and set
#   DATA_FILE below. With the real data, set DATA_FILE to the enrollment file.
#
# EXPECTED INPUT: one row per student per fall term, with the columns
#   Anonymous Student ID, Term, Academic_Class ("01"-"04", "GR"), Gender,
#   Major1, Major2, Major3, Minor1, Minor2, Minor3,
#   SAT_Combined, New_SAT_Math, New_SAT_Read,
#   Math_Placement_DAT, Math_Placement_PT, ALEKS
#
# OUTPUT: tables are printed and written as CSV files to OUT_DIR.
#
# Run time: about a minute (the matching-order check repeats matching 400 times).
# Packages: tidyverse, readxl, MatchIt, broom (see the sessionInfo() note at the end).
# =============================================================================

library(tidyverse)   # dplyr, tidyr, purrr, stringr, readr
library(readxl)      # reading Excel files
library(MatchIt)     # propensity score matching
library(broom)       # tidy model output

# ---- User settings ----------------------------------------------------------
DATA_FILE <- "data/synthetic_enrollment_data.csv"   # path to the enrollment file (.csv or .xlsx)
OUT_DIR   <- "results"                        # folder for the output tables
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

# Print a table and save it as CSV
save_table <- function(x, name) {
  print(as.data.frame(x), digits = 4)
  write_csv(x, file.path(OUT_DIR, paste0(name, ".csv")))
  invisible(x)
}

# ==========================================================================
# 1. Load data
# ==========================================================================

fall <- (if (grepl("\\.csv$", DATA_FILE, ignore.case = TRUE)) {
           read_csv(DATA_FILE, guess_max = 100000, show_col_types = FALSE)
         } else {
           read_excel(DATA_FILE, guess_max = 100000)
         }) |>
  mutate(ALEKS = as.numeric(ALEKS),
         across(c(Academic_Class, Gender, Major1, Major2, Major3, Minor1, Minor2, Minor3),
                as.character))

# Academic year = first four digits of the term code (e.g., 202110 -> 2021)
fall <- fall |>
  mutate(
    AY = str_sub(replace_na(as.character(Term), "0"), 1, 4)
  ) |>
  filter(str_detect(AY, "^\\d{4}$")) |>
  mutate(AY = as.integer(AY))


# ==========================================================================
# 2. Classification lists (major / minor codes)
# ==========================================================================

STEM_MAJORS <- c(
  "BIOL","BCMB","BCHM","CHE","CHEM","NEUR","ENS","PSIO",
  "PHYS","MATH","MATS","AMAT","BMAT","CS","BPHY","FCHE"
)

# Qualifying humanities minors (Minor1/2/3 columns)
HUM_MINORS <- c(
  "PHIL","ENG","HIS","THEA",
  "MODH","MODF","MODC","MODG","MODI","MODJ","MODR","MODP",  # Modern languages
  "LAT","ARAB","ARTH","MUHS","T/RS","WRIT","SPCM","FRNC","CLL"
)

# Qualifying humanities second/third majors (Major2/3 columns)
HUM_MAJORS <- c(
  "PHIL","ENG","HIS","THEA","FRNC","HISP","SPST","CLL",
  "T/RS","WOMS","COMM","SCOM","THEO"
)

# Non-humanities credential sub-arm codes
STEM_CREDS <- unique(c(
  STEM_MAJORS,
  "BCHM","BCMB","NEUR","ENS","PSIO","PHYS","MATH","MATS",
  "AMAT","BMAT","CS","BPHY","CENG","CYBR"
))
SOC_SCI <- c(
  "PSYC","PSY","CJ","CRIM","SOC","ECO","ECON",
  "POLS","POLSC","ANTH","WOMS","SOW","NURS"
)
PROF_BUS <- c(
  "BUS","FIN","HADM","ACC","ENTR","BLDR","LEAD","MKT",
  "MGMT","ACCT","MGT","EDUS","EDUC","HS","CIC"
)

# Education credentials (EDUS, EDUC) are classified as Social Science
PROF_BUS <- setdiff(PROF_BUS, c("EDUS", "EDUC"))
SOC_SCI  <- c(SOC_SCI, "EDUS", "EDUC")


# ==========================================================================
# 3. Term-level flags
# ==========================================================================

stem <- fall |>
  filter(Major1 %in% STEM_MAJORS) |>

  mutate(
    hum_minor  = (replace_na(Minor1, "") %in% HUM_MINORS) |
                 (replace_na(Minor2, "") %in% HUM_MINORS) |
                 (replace_na(Minor3, "") %in% HUM_MINORS),
    hum_major2 = (replace_na(Major2, "") %in% HUM_MAJORS) |
                 (replace_na(Major3, "") %in% HUM_MAJORS),
    has_hum    = hum_minor | hum_major2,

    # SAT: prefer New SAT (Math + Reading), fall back to SAT_Combined
    SAT_c  = na_if(SAT_Combined, 0),
    NewSAT = if_else(!is.na(New_SAT_Math) & !is.na(New_SAT_Read),
                     New_SAT_Math + New_SAT_Read,
                     NA_real_),
    SAT    = coalesce(NewSAT, SAT_c),

    # Math placement scores (0 = missing)
    DAT     = na_if(Math_Placement_DAT, 0),
    PT      = na_if(Math_Placement_PT,  0),
    ALEKS_r = na_if(ALEKS, 0)
  )

classify_nonhum_cred <- function(Minor1, Minor2, Minor3, Major1, Major2, Major3) {
  codes   <- na.omit(c(Minor1, Minor2, Minor3, Major2, Major3))
  codes   <- setdiff(codes, Major1)
  non_hum <- setdiff(codes, c(HUM_MINORS, HUM_MAJORS))
  if (length(non_hum) == 0)         return("none")
  if (any(non_hum %in% STEM_CREDS)) return("stem_cred")
  if (any(non_hum %in% SOC_SCI))    return("soc_sci")
  if (any(non_hum %in% PROF_BUS))   return("prof_bus")
  return("other_nonhum")
}

stem <- stem |>
  mutate(
    nonhum_type = pmap_chr(
      list(Minor1, Minor2, Minor3, Major1, Major2, Major3),
      classify_nonhum_cred
    )
  )

hum_t <- stem |>
  filter(has_hum) |>
  group_by(`Anonymous Student ID`) |>
  summarise(AY_hum_first = min(AY), .groups = "drop")


# ==========================================================================
# 4. Student-level aggregation (one row per student)
# ==========================================================================

first_nonmissing <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) NA else x[1]
}

entry <- stem |>
  arrange(AY) |>
  group_by(`Anonymous Student ID`) |>
  summarise(
    AY_entry         = min(AY),
    AY_last          = max(AY),
    n_fall_terms     = n(),
    class_entry      = first(Academic_Class),
    Major1_entry     = first(Major1),
    Gender           = first(Gender),
    SAT              = first(SAT),
    DAT              = first(DAT),
    PT               = first(PT),
    ALEKS_first      = first_nonmissing(ALEKS_r),
    ever_hum         = max(has_hum),
    ever_hum_minor   = max(hum_minor),
    ever_hum_major2  = max(hum_major2),
    ever_senior_stem = as.integer("04" %in% Academic_Class),
    nonhum_type_ever = case_when(
      "stem_cred"    %in% nonhum_type ~ "stem_cred",
      "soc_sci"      %in% nonhum_type ~ "soc_sci",
      "prof_bus"     %in% nonhum_type ~ "prof_bus",
      "other_nonhum" %in% nonhum_type ~ "other_nonhum",
      TRUE                            ~ "none"
    ),
    .groups = "drop"
  ) |>
  left_join(hum_t,    by = "Anonymous Student ID") |>
  mutate(years_to_hum = AY_hum_first - AY_entry)


# ==========================================================================
# 5. Credential arms (mutually exclusive, hierarchical priority)
# ==========================================================================

# ── 5-arm credential arm (mutually exclusive, hierarchical priority) ─────────
# Priority: Humanities > STEM Credential > Social Science > Business/Prof > STEM Only
# Students whose only secondary codes fall outside all four lists → "Other credential"
# (retained in descriptives, excluded from pairwise PSM comparisons)
# NOTE: ever_hum is integer (0/1) after aggregation, so use == 1 / == 0 for
#       logical comparisons inside case_when rather than bare ever_hum / !ever_hum
entry <- entry |>
  mutate(
    cred_arm5 = case_when(
      # 1. Humanities (highest priority)
      ever_hum == 1                                             ~ "Humanities",
      # 2. STEM credential (no humanities)
      ever_hum == 0 & nonhum_type_ever == "stem_cred"          ~ "STEM Credential",
      # 3. Social Science (no humanities, no STEM cred)
      ever_hum == 0 & nonhum_type_ever == "soc_sci"            ~ "Social Science",
      # 4. Business / Professional
      ever_hum == 0 & nonhum_type_ever == "prof_bus"           ~ "Business/Prof",
      # 5. STEM Only (no qualifying secondary credential)
      ever_hum == 0 & nonhum_type_ever == "none"               ~ "STEM Only",
      # Residual: other non-humanities credential
      TRUE                                                      ~ "Other credential"
    ),
    cred_arm5 = factor(
      cred_arm5,
      levels = c("STEM Only", "Humanities", "STEM Credential",
                 "Social Science", "Business/Prof", "Other credential")
    )
  )

# ── STEM discipline group ────────────────────────────────────────────────────
major_group_fn <- function(m) {
  case_when(
    m %in% c("BIOL","BCMB","BCHM","PSIO","NEUR","ENS") ~ "BioMed",
    m %in% c("CHE","CHEM","PHYS","BPHY","FCHE")         ~ "PhysChem",
    m %in% c("MATH","MATS","AMAT","BMAT","CS")          ~ "Math/CS",
    TRUE                                                ~ "Other"
  )
}

entry <- entry |> mutate(major_group = major_group_fn(Major1_entry))

print(entry |> count(cred_arm5) |> mutate(pct = round(n / sum(n) * 100, 1)))


# ==========================================================================
# 6. Analytic cohort
# ==========================================================================

N_BEFORE_GR <- entry |>
  filter(!class_entry %in% c("04"), AY_entry <= 2022) |>
  nrow()

df <- entry |>
  filter(!class_entry %in% c("04", "GR"), AY_entry <= 2022)

N_AFTER_GR <- nrow(df)

cat(sprintf("Cohort before GR exclusion: N = %d\n", N_BEFORE_GR))
cat(sprintf("GR students excluded:       N = %d\n", N_BEFORE_GR - N_AFTER_GR))
cat(sprintf("Final analytic cohort:      N = %d\n", N_AFTER_GR))

df <- df |>
  mutate(
    female      = as.integer(Gender == "F"),
    class_fr    = as.integer(class_entry == "01"),
    class_soph  = as.integer(class_entry == "02"),
    class_jun   = as.integer(class_entry == "03"),
    mg_BioMed   = as.integer(major_group == "BioMed"),
    mg_PhysChem = as.integer(major_group == "PhysChem"),
    AY_c        = AY_entry - 2016,    # cohort year centered at 2016

    across(c(ever_hum, ever_hum_minor, ever_hum_major2), as.integer),

    early_declarer = as.integer(ever_hum == 1 & !is.na(years_to_hum) & years_to_hum <= 1),
    late_declarer  = as.integer(ever_hum == 1 & !is.na(years_to_hum) & years_to_hum >= 2),
    hum_yr01       = early_declarer,

    # Binary treatment indicators for each of the 4 pairwise PSM arms
    treat_hum  = as.integer(cred_arm5 == "Humanities"),
    treat_stem = as.integer(cred_arm5 == "STEM Credential"),
    treat_ss   = as.integer(cred_arm5 == "Social Science"),
    treat_bus  = as.integer(cred_arm5 == "Business/Prof"),

    # Flag: eligible for pairwise PSM (one of the 4 arms OR STEM Only)
    psm_eligible = as.integer(cred_arm5 %in% c(
      "STEM Only", "Humanities", "STEM Credential", "Social Science", "Business/Prof"
    ))
  )


# ==========================================================================
# 7. Math preparedness z-score
# ==========================================================================

df <- df |>
  mutate(
    DAT_PT_combo = case_when(
      !is.na(DAT) & !is.na(PT) ~ (DAT + PT),
      TRUE                     ~ NA_real_
    )
  )

DAT_PT_MEAN <- mean(df$DAT_PT_combo, na.rm = TRUE)
DAT_PT_SD   <- sd(df$DAT_PT_combo,   na.rm = TRUE)

ALEKS_MEAN <- mean(df$ALEKS_first, na.rm = TRUE)
ALEKS_SD   <- sd(df$ALEKS_first,   na.rm = TRUE)

df <- df |>
  mutate(
    math_z_dat_pt = (DAT_PT_combo - DAT_PT_MEAN) / DAT_PT_SD,
    math_z_aleks  = (ALEKS_first  - ALEKS_MEAN)  / ALEKS_SD,
    math_z        = coalesce(math_z_dat_pt, math_z_aleks),
    math_z_source = case_when(
      !is.na(math_z_dat_pt) ~ "DAT+PT",
      !is.na(math_z_aleks)  ~ "ALEKS",
      TRUE                  ~ "none"
    )
  )

cat(sprintf("math_z coverage: %d (%.1f%%)\n",
            sum(!is.na(df$math_z)),
            mean(!is.na(df$math_z)) * 100))
cat(sprintf("  DAT+PT: %d\n",  sum(df$math_z_source == "DAT+PT")))
cat(sprintf("  ALEKS:  %d\n",  sum(df$math_z_source == "ALEKS")))
cat(sprintf("  None:   %d\n",  sum(df$math_z_source == "none")))


# ==========================================================================
# 8. Outcomes
# ==========================================================================

all_sids <- df$`Anonymous Student ID`
all_rows <- fall |> filter(`Anonymous Student ID` %in% all_sids)

outcome_df <- all_rows |>
  arrange(`Anonymous Student ID`, AY) |>
  group_by(`Anonymous Student ID`) |>
  summarise(
    ever_senior_any     = as.integer("04" %in% Academic_Class),
    ever_senior_nonstem = as.integer(
      any(Academic_Class == "04" & !(Major1 %in% STEM_MAJORS), na.rm = TRUE)
    ),
    appeared_after_stem = {
      stem_mask <- Major1 %in% STEM_MAJORS
      stem_AYs  <- AY[stem_mask]
      if (length(stem_AYs) == 0 || max(AY) <= max(stem_AYs)) 0L else 1L
    },
    switched_to = {
      stem_mask <- Major1 %in% STEM_MAJORS
      stem_AYs  <- AY[stem_mask]
      if (length(stem_AYs) == 0) {
        ""
      } else {
        ay_last_stem <- max(stem_AYs)
        after_mask   <- AY > ay_last_stem & !stem_mask
        paste(sort(unique(na.omit(Major1[after_mask]))), collapse = ",")
      }
    },
    .groups = "drop"
  )

df <- df |> left_join(outcome_df, by = "Anonymous Student ID")

df <- df |>
  mutate(
    outcome_category = case_when(
      ever_senior_stem    == 1 ~ "Graduated STEM",
      ever_senior_nonstem == 1 ~ "Graduated non-STEM",
      appeared_after_stem == 1 ~ "Switched, stayed, no degree",
      TRUE                     ~ "Left institution"
    )
  )


# ==========================================================================
# 9. Credential timing (early vs. late declarers)
# ==========================================================================

stem_cred_t <- stem |>
  filter(nonhum_type == "stem_cred") |>
  group_by(`Anonymous Student ID`) |>
  summarise(AY_stem_first = min(AY), .groups = "drop")

entry <- entry |>
  left_join(stem_cred_t, by = "Anonymous Student ID") |>
  mutate(years_to_stem = AY_stem_first - AY_entry)

df <- df |>
  left_join(
    entry |> select(`Anonymous Student ID`, years_to_stem),
    by = "Anonymous Student ID"
  ) |>
  mutate(
    early_stem = as.integer(
      treat_stem == 1 & !is.na(years_to_stem) & years_to_stem <= 1
    ),
    late_stem  = as.integer(
      treat_stem == 1 & !is.na(years_to_stem) & years_to_stem >= 2
    )
  )

ss_t <- stem |>
  filter(nonhum_type == "soc_sci") |>
  group_by(`Anonymous Student ID`) |>
  summarise(AY_ss_first = min(AY), .groups = "drop")

entry <- entry |>
  left_join(ss_t, by = "Anonymous Student ID") |>
  mutate(years_to_ss = AY_ss_first - AY_entry)

df <- df |>
  left_join(
    entry |> select(`Anonymous Student ID`, years_to_ss),
    by = "Anonymous Student ID"
  ) |>
  mutate(
    early_ss = as.integer(
      treat_ss == 1 & !is.na(years_to_ss) & years_to_ss <= 1
    ),
    late_ss  = as.integer(
      treat_ss == 1 & !is.na(years_to_ss) & years_to_ss >= 2
    )
  )

bus_t <- stem |>
  filter(nonhum_type == "prof_bus") |>
  group_by(`Anonymous Student ID`) |>
  summarise(AY_bus_first = min(AY), .groups = "drop")

entry <- entry |>
  left_join(bus_t, by = "Anonymous Student ID") |>
  mutate(years_to_bus = AY_bus_first - AY_entry)

df <- df |>
  left_join(
    entry |> select(`Anonymous Student ID`, years_to_bus),
    by = "Anonymous Student ID"
  ) |>
  mutate(
    early_bus = as.integer(
      treat_bus == 1 & !is.na(years_to_bus) & years_to_bus <= 1
    ),
    late_bus  = as.integer(
      treat_bus == 1 & !is.na(years_to_bus) & years_to_bus >= 2
    )
  )


# ==========================================================================
# 10. Propensity score matching (four pairwise comparisons vs. STEM Only)
# ==========================================================================

PSM_FEATS <- c("SAT","math_z","female","class_fr","mg_BioMed","mg_PhysChem","AY_c")

# Shared STEM Only control pool (PSM-eligible students with complete covariate data)
psm_base <- df |>
  filter(psm_eligible == 1) |>
  drop_na(all_of(PSM_FEATS))

# Generic pairwise PSM runner
run_psm <- function(treat_col, pool_df = psm_base) {
  pool <- pool_df |>
    filter(.data[[treat_col]] == 1 | cred_arm5 == "STEM Only")
  fmla <- as.formula(paste(treat_col, "~", paste(PSM_FEATS, collapse = " + ")))
  matchit(fmla, data = pool,
          method = "nearest", distance = "glm",
          ratio = 1, replace = FALSE,
          caliper = 0.20, std.caliper = TRUE)
}

m_hum   <- run_psm("treat_hum")
mdf_hum <- match.data(m_hum)

cat("── Humanities vs. STEM Only ──────────────────────────────────\n")
cat(sprintf("  Pool:    %d treated, %d control\n",
            sum(psm_base$treat_hum), sum(psm_base$cred_arm5 == "STEM Only")))
cat(sprintf("  Matched: %d pairs\n", nrow(mdf_hum) / 2))
summary(m_hum, un = FALSE)

m_stem   <- run_psm("treat_stem")
mdf_stem <- match.data(m_stem)

cat("── STEM Credential vs. STEM Only ────────────────────────────\n")
cat(sprintf("  Pool:    %d treated, %d control\n",
            sum(psm_base$treat_stem), sum(psm_base$cred_arm5 == "STEM Only")))
cat(sprintf("  Matched: %d pairs\n", nrow(mdf_stem) / 2))
summary(m_stem, un = FALSE)

m_ss   <- run_psm("treat_ss")
mdf_ss <- match.data(m_ss)

cat("── Social Science vs. STEM Only ─────────────────────────────\n")
cat(sprintf("  Pool:    %d treated, %d control\n",
            sum(psm_base$treat_ss), sum(psm_base$cred_arm5 == "STEM Only")))
cat(sprintf("  Matched: %d pairs\n", nrow(mdf_ss) / 2))
summary(m_ss, un = FALSE)

m_bus   <- run_psm("treat_bus")
mdf_bus <- match.data(m_bus)

cat("── Business/Prof vs. STEM Only ──────────────────────────────\n")
cat(sprintf("  Pool:    %d treated, %d control\n",
            sum(psm_base$treat_bus), sum(psm_base$cred_arm5 == "STEM Only")))
cat(sprintf("  Matched: %d pairs\n", nrow(mdf_bus) / 2))
summary(m_bus, un = FALSE)

# Covariate balance tables (MatchIt standardized mean differences)
balance_table <- function(m, arm) {
  s  <- summary(m, un = TRUE)
  a  <- as.data.frame(s$sum.all)
  b  <- as.data.frame(s$sum.matched)
  tibble(Arm = arm, Covariate = rownames(a),
         `Treated mean (before)` = a[["Means Treated"]], `Control mean (before)` = a[["Means Control"]],
         `SMD (before)` = a[["Std. Mean Diff."]],
         `Treated mean (after)`  = b[["Means Treated"]], `Control mean (after)`  = b[["Means Control"]],
         `SMD (after)`  = b[["Std. Mean Diff."]])
}
balance_all <- bind_rows(balance_table(m_hum,  "Humanities"),
                         balance_table(m_stem, "STEM Credential"),
                         balance_table(m_ss,   "Social Science"),
                         balance_table(m_bus,  "Business/Prof"))
save_table(balance_all, "balance")


# ==========================================================================
# 11. Models M1-M4 and M_clean
# ==========================================================================

# Wilson confidence interval for a proportion
wilson_ci <- function(x, n, conf = 0.95) {
  z      <- qnorm(1 - (1 - conf) / 2)
  p      <- x / n
  denom  <- 1 + z^2 / n
  center <- (p + z^2 / (2 * n)) / denom
  margin <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / denom
  c(lo = center - margin, hi = center + margin)
}

# Logistic regression — returns OR, 95% CI, p, N, significance stars
logit_or <- function(data, treat_col, covs = NULL, outcome = "ever_senior_stem") {
  cols <- c(treat_col, covs)
  d2   <- data |> drop_na(all_of(c(cols, outcome)))
  fmla <- as.formula(paste(outcome, "~", paste(cols, collapse = " + ")))
  fit  <- glm(fmla, data = d2, family = binomial)
  coef_tbl <- tidy(fit, conf.int = TRUE, exponentiate = TRUE)
  row  <- coef_tbl |> filter(term == treat_col)
  OR   <- row$estimate; lo <- row$conf.low; hi <- row$conf.high
  p    <- row$p.value;  n  <- nrow(d2)
  sig  <- case_when(p < 0.001 ~ "***", p < 0.01 ~ "**", p < 0.05 ~ "*", TRUE ~ "ns")
  list(OR = OR, lo = lo, hi = hi, p = p, n = n, sig = sig)
}

# Dummy-code entry class (freshman = reference)
df <- df |>
  mutate(
    class_soph2 = as.integer(class_entry == "02"),
    class_jun2  = as.integer(class_entry == "03")
  )

sat_sub <- df |>
  filter(!is.na(SAT), !is.na(math_z)) |>
  mutate(
    class_soph2 = as.integer(class_entry == "02"),
    class_jun2  = as.integer(class_entry == "03")
  )

# Covariate sets: M1 (COV_BASE), M2 and M4 (COV_FULL)
COV_BASE         <- c("female","mg_BioMed","mg_PhysChem","class_soph2","class_jun2","AY_c")
COV_FULL         <- c("SAT","math_z","female","mg_BioMed","mg_PhysChem",
                      "class_soph2","class_jun2","AY_c")
COV_FULL_NOCLASS <- c("SAT","math_z","female","mg_BioMed","mg_PhysChem","AY_c")

# Add entry-class dummies to the matched data sets
add_class <- function(d) d |>
  mutate(class_soph2 = as.integer(class_entry == "02"),
         class_jun2  = as.integer(class_entry == "03"))
mdf_hum  <- add_class(mdf_hum)
mdf_stem <- add_class(mdf_stem)
mdf_ss   <- add_class(mdf_ss)
mdf_bus  <- add_class(mdf_bus)

# M1 and M2 compare ONE credential arm with the STEM Only group
arm_vs_only <- function(d, treat_col) {
  d |> filter(.data[[treat_col]] == 1 | cred_arm5 == "STEM Only")
}

# Early-declarer analysis (M_clean): treated = students whose first credential of the
# given type was acquired 0-1 years after entry; controls = STEM Only; 1:1 matching on
# PSM_FEATS, caliper 0.20 SD; bivariate logistic model. With landmark = TRUE every
# student must also still be observed in the fall of their second year.
run_mclean <- function(early_col, landmark = FALSE) {
  pool <- df |> filter(.data[[early_col]] == 1 | cred_arm5 == "STEM Only")
  if (landmark) pool <- pool |> filter(AY_last >= AY_entry + 1)
  pool <- pool |> drop_na(all_of(PSM_FEATS))
  m  <- matchit(as.formula(paste(early_col, "~", paste(PSM_FEATS, collapse = " + "))),
                data = pool, method = "nearest", distance = "glm",
                ratio = 1, replace = FALSE, caliper = 0.20, std.caliper = TRUE)
  md <- match.data(m)
  list(match = m, data = md, res = logit_or(md, early_col, outcome = "ever_senior_stem"),
       n_pool = sum(pool[[early_col]] == 1))
}

# Outcome rates (with Wilson intervals) in each matched sample
report_rates <- function(mdf, treat_col, arm_label) {
  trt  <- mdf |> filter(.data[[treat_col]] == 1)
  ctrl <- mdf |> filter(.data[[treat_col]] == 0)
  ci_t <- wilson_ci(sum(trt$ever_senior_stem),  nrow(trt))
  ci_c <- wilson_ci(sum(ctrl$ever_senior_stem), nrow(ctrl))
  cat(sprintf("── %s ──\n", arm_label))
  cat(sprintf("  Treated: %.1f%% [%.3f, %.3f]  (n=%d)\n",
              mean(trt$ever_senior_stem) * 100, ci_t["lo"], ci_t["hi"], nrow(trt)))
  cat(sprintf("  Control: %.1f%% [%.3f, %.3f]  (n=%d)\n",
              mean(ctrl$ever_senior_stem) * 100, ci_c["lo"], ci_c["hi"], nrow(ctrl)))
  cat(sprintf("  Gap:    %+.1f pp\n\n",
              (mean(trt$ever_senior_stem) - mean(ctrl$ever_senior_stem)) * 100))
}

report_rates(mdf_hum,  "treat_hum",  "Humanities vs. STEM Only")
report_rates(mdf_stem, "treat_stem", "STEM Credential vs. STEM Only")
report_rates(mdf_ss,   "treat_ss",   "Social Science vs. STEM Only")
report_rates(mdf_bus,  "treat_bus",  "Business/Prof vs. STEM Only")

# Humanities.  M1: arm vs STEM Only, adjusted for sex, discipline, entry class, entry year
rH1 <- logit_or(arm_vs_only(df,      "treat_hum"), "treat_hum", COV_BASE)
# M2: adds SAT and math z-score (students with both), no matching
rH2 <- logit_or(arm_vs_only(sat_sub, "treat_hum"), "treat_hum", COV_FULL)
# M3: matched pairs, no further adjustment
rH3 <- logit_or(mdf_hum,       "treat_hum")
# M4: matched pairs, adjusted for the M2 covariates
rH4 <- logit_or(mdf_hum,       "treat_hum", COV_FULL)

# M_clean: early declarers (credential acquired within one year of entry), re-matched
mc_hum <- run_mclean("hum_yr01")
mdf_c  <- mc_hum$data
rHc    <- mc_hum$res

for (nm in c("H.M1","H.M2","H.M3","H.M4","H.M_clean")) {
  r <- list("H.M1"=rH1,"H.M2"=rH2,"H.M3"=rH3,"H.M4"=rH4,"H.M_clean"=rHc)[[nm]]
  cat(sprintf("%s: OR=%.3f [%.3f, %.3f]  p=%.4f %s  N=%d\n",
              nm, r$OR, r$lo, r$hi, r$p, r$sig, r$n))
}

rS1 <- logit_or(arm_vs_only(df,      "treat_stem"), "treat_stem", COV_BASE)
rS2 <- logit_or(arm_vs_only(sat_sub, "treat_stem"), "treat_stem", COV_FULL)
rS3 <- logit_or(mdf_stem, "treat_stem")
rS4 <- logit_or(mdf_stem, "treat_stem", COV_FULL)
mc_stem <- run_mclean("early_stem")
rSc     <- mc_stem$res

for (nm in c("S.M1","S.M2","S.M3","S.M4","S.M_clean")) {
  r <- list("S.M1"=rS1,"S.M2"=rS2,"S.M3"=rS3,"S.M4"=rS4,"S.M_clean"=rSc)[[nm]]
  cat(sprintf("%s: OR=%.3f [%.3f, %.3f]  p=%.4f %s  N=%d\n",
              nm, r$OR, r$lo, r$hi, r$p, r$sig, r$n))
}

rSS1 <- logit_or(arm_vs_only(df,      "treat_ss"), "treat_ss", COV_BASE)
rSS2 <- logit_or(arm_vs_only(sat_sub, "treat_ss"), "treat_ss", COV_FULL)
rSS3 <- logit_or(mdf_ss, "treat_ss")
rSS4 <- logit_or(mdf_ss, "treat_ss", COV_FULL)
mc_ss <- run_mclean("early_ss")
rSSc  <- mc_ss$res

for (nm in c("SS.M1","SS.M2","SS.M3","SS.M4","SS.M_clean")) {
  r <- list("SS.M1"=rSS1,"SS.M2"=rSS2,"SS.M3"=rSS3,"SS.M4"=rSS4,"SS.M_clean"=rSSc)[[nm]]
  cat(sprintf("%s: OR=%.3f [%.3f, %.3f]  p=%.4f %s  N=%d\n",
              nm, r$OR, r$lo, r$hi, r$p, r$sig, r$n))
}

rB1 <- logit_or(arm_vs_only(df,      "treat_bus"), "treat_bus", COV_BASE)
rB2 <- logit_or(arm_vs_only(sat_sub, "treat_bus"), "treat_bus", COV_FULL)
rB3 <- logit_or(mdf_bus,"treat_bus")
rB4 <- logit_or(mdf_bus,"treat_bus", COV_FULL)
mc_bus <- run_mclean("early_bus")
rBc    <- mc_bus$res

for (nm in c("B.M1","B.M2","B.M3","B.M4","B.M_clean")) {
  r <- list("B.M1"=rB1,"B.M2"=rB2,"B.M3"=rB3,"B.M4"=rB4,"B.M_clean"=rBc)[[nm]]
  cat(sprintf("%s: OR=%.3f [%.3f, %.3f]  p=%.4f %s  N=%d\n",
              nm, r$OR, r$lo, r$hi, r$p, r$sig, r$n))
}

model_n <- tribble(
  ~Arm,                    ~`M1 (arm + STEM Only)`, ~`M2 (with SAT and math)`, ~`M3/M4 (matched pairs)`, ~`M_clean (pairs)`,
  "STEM + Humanities",       rH1$n,  rH2$n,  nrow(mdf_hum)/2,  nrow(mc_hum$data)/2,
  "STEM + STEM",             rS1$n,  rS2$n,  nrow(mdf_stem)/2, nrow(mc_stem$data)/2,
  "STEM + Social Science",   rSS1$n, rSS2$n, nrow(mdf_ss)/2,   nrow(mc_ss$data)/2,
  "STEM + Business/Prof.",   rB1$n,  rB2$n,  nrow(mdf_bus)/2,  nrow(mc_bus$data)/2
)
save_table(model_n, "model_n")

all_results <- tribble(
  ~Arm,               ~Model,           ~label,                                   ~OR,     ~lo,     ~hi,     ~p,
  "Humanities",       "M1 (full)",      "Humanities — M1 (arm vs STEM Only)",     rH1$OR,  rH1$lo,  rH1$hi,  rH1$p,
  "Humanities",       "M2 (SAT+math)",  "Humanities — M2 (+ SAT, math)",          rH2$OR,  rH2$lo,  rH2$hi,  rH2$p,
  "Humanities",       "M3 (PSM biv.)",  "Humanities — M3 (PSM bivariate)",        rH3$OR,  rH3$lo,  rH3$hi,  rH3$p,
  "Humanities",       "M4 (PSM+cov)",   "Humanities — M4 (PSM + covariates)",     rH4$OR,  rH4$lo,  rH4$hi,  rH4$p,
  "Humanities",       "M_clean",        "Humanities — M_clean (early decl.)",     rHc$OR,  rHc$lo,  rHc$hi,  rHc$p,
  "STEM Credential",  "M1 (full)",      "STEM Cred — M1 (arm vs STEM Only)",      rS1$OR,  rS1$lo,  rS1$hi,  rS1$p,
  "STEM Credential",  "M2 (SAT+math)",  "STEM Cred — M2 (+ SAT, math)",           rS2$OR,  rS2$lo,  rS2$hi,  rS2$p,
  "STEM Credential",  "M3 (PSM biv.)",  "STEM Cred — M3 (PSM bivariate)",         rS3$OR,  rS3$lo,  rS3$hi,  rS3$p,
  "STEM Credential",  "M4 (PSM+cov)",   "STEM Cred — M4 (PSM + covariates)",      rS4$OR,  rS4$lo,  rS4$hi,  rS4$p,
  "STEM Credential",  "M_clean",        "STEM Cred — M_clean (early decl.)",      rSc$OR,  rSc$lo,  rSc$hi,  rSc$p,
  "Social Science",   "M1 (full)",      "Social Sci — M1 (arm vs STEM Only)",     rSS1$OR, rSS1$lo, rSS1$hi, rSS1$p,
  "Social Science",   "M2 (SAT+math)",  "Social Sci — M2 (+ SAT, math)",          rSS2$OR, rSS2$lo, rSS2$hi, rSS2$p,
  "Social Science",   "M3 (PSM biv.)",  "Social Sci — M3 (PSM bivariate)",        rSS3$OR, rSS3$lo, rSS3$hi, rSS3$p,
  "Social Science",   "M4 (PSM+cov)",   "Social Sci — M4 (PSM + covariates)",     rSS4$OR, rSS4$lo, rSS4$hi, rSS4$p,
  "Social Science",   "M_clean",        "Social Sci — M_clean (early decl.)",     rSSc$OR, rSSc$lo, rSSc$hi, rSSc$p,
  "Business/Prof",    "M1 (full)",      "Business — M1 (arm vs STEM Only)",      rB1$OR,  rB1$lo,  rB1$hi,  rB1$p,
  "Business/Prof",    "M2 (SAT+math)",  "Business — M2 (+ SAT, math)",           rB2$OR,  rB2$lo,  rB2$hi,  rB2$p,
  "Business/Prof",    "M3 (PSM biv.)",  "Business — M3 (PSM bivariate)",         rB3$OR,  rB3$lo,  rB3$hi,  rB3$p,
  "Business/Prof",    "M4 (PSM+cov)",   "Business — M4 (PSM + covariates)",      rB4$OR,  rB4$lo,  rB4$hi,  rB4$p,
  "Business/Prof",    "M_clean",        "Business — M_clean (early decl.)",      rBc$OR,  rBc$lo,  rBc$hi,  rBc$p
)
save_table(all_results |> select(Arm, Model, OR, lo, hi, p), "all_results")


# ==========================================================================
# 12. Sensitivity analyses
# ==========================================================================

class_sens <- bind_rows(lapply(
  list(list("Humanities",      "treat_hum",  mdf_hum),
       list("STEM Credential", "treat_stem", mdf_stem),
       list("Social Science",  "treat_ss",   mdf_ss),
       list("Business/Prof",   "treat_bus",  mdf_bus)),
  function(a) {
    arm <- a[[1]]; tc <- a[[2]]; mm <- a[[3]]
    sub <- arm_vs_only(sat_sub, tc)
    specs <- list(
      "M2 without entry class (previous)" = logit_or(sub, tc, COV_FULL_NOCLASS),
      "M2 with entry class (current)"     = logit_or(sub, tc, COV_FULL),
      "M4 without entry class (previous)" = logit_or(mm,  tc, COV_FULL_NOCLASS),
      "M4 with entry class (current)"     = logit_or(mm,  tc, COV_FULL))
    bind_rows(lapply(names(specs), function(n) {
      r <- specs[[n]]
      tibble(Arm = arm, Model = n, OR = r$OR, lo = r$lo, hi = r$hi, p = r$p, N = r$n)
    }))
  }))
save_table(class_sens, "entry_class_sensitivity")

lm_runs <- list(Humanities = run_mclean("hum_yr01",   landmark = TRUE),
                `STEM Credential` = run_mclean("early_stem", landmark = TRUE),
                `Social Science`  = run_mclean("early_ss",   landmark = TRUE),
                `Business/Prof`   = run_mclean("early_bus",  landmark = TRUE))
mc_runs <- list(Humanities = mc_hum, `STEM Credential` = mc_stem,
                `Social Science` = mc_ss, `Business/Prof` = mc_bus)
ecol    <- c(Humanities = "hum_yr01", `STEM Credential` = "early_stem",
             `Social Science` = "early_ss", `Business/Prof` = "early_bus")

landmark_tbl <- bind_rows(lapply(names(lm_runs), function(a) {
  bind_rows(
    tibble(Arm = a, Analysis = "M_clean (early declarers)", run = list(mc_runs[[a]])),
    tibble(Arm = a, Analysis = "M_clean + landmark",         run = list(lm_runs[[a]]))
  ) |>
    rowwise() |>
    mutate(pairs = nrow(run$data) / 2,
           treated_rate = mean(run$data$ever_senior_stem[run$data[[ecol[[a]]]] == 1]),
           control_rate = mean(run$data$ever_senior_stem[run$data[[ecol[[a]]]] == 0]),
           OR = run$res$OR, lo = run$res$lo, hi = run$res$hi, p = run$res$p) |>
    ungroup() |> select(-run)
}))
save_table(landmark_tbl, "early_declarer_landmark")

so <- df |> filter(cred_arm5 == "STEM Only") |>
  mutate(present_fall2 = AY_last >= AY_entry + 1)
cat(sprintf("STEM Only students observed in their second fall: %.1f%% (n = %d of %d)\n",
            100 * mean(so$present_fall2), sum(so$present_fall2), nrow(so)))
cat(sprintf("STEM senior-year persistence, all STEM Only: %.1f%%; among those present in fall 2: %.1f%%\n",
            100 * mean(so$ever_senior_stem), 100 * mean(so$ever_senior_stem[so$present_fall2])))

match_order_sens <- function(tc, default_or, reps = 100) {
  pool <- psm_base |> filter(.data[[tc]] == 1 | cred_arm5 == "STEM Only")
  fmla <- as.formula(paste(tc, "~", paste(PSM_FEATS, collapse = " + ")))
  out <- map_dfr(seq_len(reps), function(i) {
    set.seed(1000 + i)
    m <- matchit(fmla, data = pool, method = "nearest", distance = "glm",
                 ratio = 1, replace = FALSE, caliper = 0.20, std.caliper = TRUE,
                 m.order = "random")
    d <- match.data(m)
    fit <- glm(reformulate(tc, "ever_senior_stem"), data = d, family = binomial)
    tibble(OR = unname(exp(coef(fit)[2])), pairs = sum(d[[tc]] == 1))
  })
  tibble(`Default order OR` = default_or,
         `Median OR (random orders)` = median(out$OR),
         `Min OR` = min(out$OR), `Max OR` = max(out$OR),
         `Median pairs` = median(out$pairs))
}

match_order_tbl <- bind_rows(
  Humanities        = match_order_sens("treat_hum",  rH3$OR),
  `STEM Credential` = match_order_sens("treat_stem", rS3$OR),
  `Social Science`  = match_order_sens("treat_ss",   rSS3$OR),
  `Business/Prof`   = match_order_sens("treat_bus",  rB3$OR),
  .id = "Arm"
)
save_table(match_order_tbl, "matching_order")

robust_or <- function(y, treat, w) {
  X   <- cbind(1, treat)
  fit <- suppressWarnings(glm(y ~ treat, family = quasibinomial, weights = w))
  p   <- fitted(fit)
  bread <- solve(crossprod(X * sqrt(w * p * (1 - p))))
  meat  <- crossprod(X * (w * (y - p)))
  V     <- bread %*% meat %*% bread
  b     <- unname(coef(fit)[2]); se <- sqrt(V[2, 2])
  c(OR = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se),
    p = 2 * pnorm(-abs(b / se)))
}

max_smd <- function(d, treat, w) {
  s <- sapply(PSM_FEATS, function(v) {
    x1 <- d[[v]][treat == 1]; x0 <- d[[v]][treat == 0]
    (weighted.mean(x1, w[treat == 1]) - weighted.mean(x0, w[treat == 0])) / sd(x1)
  })
  max(abs(s))
}

alt_methods <- function(tc, arm, default_fit, default_or) {
  pool <- psm_base |> filter(.data[[tc]] == 1 | cred_arm5 == "STEM Only")
  fmla <- as.formula(paste(tc, "~", paste(PSM_FEATS, collapse = " + ")))
  # (1) default: 1:1 without replacement (the M3 analysis)
  sm   <- summary(default_fit, un = FALSE)$sum.matched
  r1   <- c(OR = default_or$OR, lo = default_or$lo, hi = default_or$hi, p = default_or$p)
  row1 <- tibble(Arm = arm, Method = "1:1 without replacement (M3)",
                 OR = r1["OR"], lo = r1["lo"], hi = r1["hi"], p = r1["p"],
                 `Treated used` = sum(default_fit$weights[default_fit$treat == 1] > 0),
                 `Effective controls` = sum(default_fit$weights[default_fit$treat == 0] > 0),
                 `Max SMD` = max(abs(sm[rownames(sm) != "distance", "Std. Mean Diff."])))
  # (2) 1:1 with replacement
  mr <- matchit(fmla, data = pool, method = "nearest", distance = "glm", ratio = 1,
                replace = TRUE, caliper = 0.20, std.caliper = TRUE)
  dr <- match.data(mr)
  rr <- robust_or(dr$ever_senior_stem, dr[[tc]], dr$weights)
  smr <- summary(mr, un = FALSE)$sum.matched
  ctl <- dr$weights[dr[[tc]] == 0]
  row2 <- tibble(Arm = arm, Method = "1:1 with replacement",
                 OR = rr["OR"], lo = rr["lo"], hi = rr["hi"], p = rr["p"],
                 `Treated used` = sum(dr[[tc]] == 1),
                 `Effective controls` = sum(ctl)^2 / sum(ctl^2),
                 `Max SMD` = max(abs(smr[rownames(smr) != "distance", "Std. Mean Diff."])))
  # (3) ATT propensity-score weighting
  ps  <- fitted(glm(fmla, data = pool, family = binomial))
  tr  <- pool[[tc]]
  w   <- ifelse(tr == 1, 1, ps / (1 - ps))
  rw  <- robust_or(pool$ever_senior_stem, tr, w)
  row3 <- tibble(Arm = arm, Method = "ATT propensity-score weighting",
                 OR = rw["OR"], lo = rw["lo"], hi = rw["hi"], p = rw["p"],
                 `Treated used` = sum(tr == 1),
                 `Effective controls` = sum(w[tr == 0])^2 / sum(w[tr == 0]^2),
                 `Max SMD` = max_smd(pool, tr, w))
  bind_rows(row1, row2, row3)
}

alt_tbl <- bind_rows(
  alt_methods("treat_hum",  "Humanities",      m_hum,  rH3),
  alt_methods("treat_stem", "STEM Credential", m_stem, rS3),
  alt_methods("treat_ss",   "Social Science",  m_ss,   rSS3),
  alt_methods("treat_bus",  "Business/Prof",   m_bus,  rB3)
)
save_table(alt_tbl, "alternative_methods")


# ==========================================================================
# 13. Persistence rates with Wilson intervals; remaining at the institution
# ==========================================================================

wilson <- function(x, n, z = qnorm(0.975)) {
  p <- x / n; d <- 1 + z^2 / n
  ctr <- (p + z^2 / (2 * n)) / d
  h <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / d
  tibble(lo = 100 * (ctr - h), hi = 100 * (ctr + h))
}
rate_row <- function(sample, group, left, senior) {
  n <- length(left)
  tibble(Sample = sample, Group = group, n = n,
         `STEM senior n` = sum(senior), `STEM senior %` = 100 * mean(senior),
         `lo (senior)` = wilson(sum(senior), n)$lo, `hi (senior)` = wilson(sum(senior), n)$hi,
         `Stayed n` = sum(!left), `Stayed %` = 100 * mean(!left),
         `lo (stayed)` = wilson(sum(!left), n)$lo, `hi (stayed)` = wilson(sum(!left), n)$hi)
}
d_all <- df |> filter(cred_arm5 != "Other credential") |>
  mutate(left = outcome_category == "Left institution")
full_rows <- lapply(c("STEM Only", "Humanities", "STEM Credential", "Social Science", "Business/Prof"),
                    function(a) { s <- d_all |> filter(cred_arm5 == a)
                                  rate_row("Full cohort", a, s$left, s$ever_senior_stem == 1) })
matched_sets <- list(list("Humanities", mdf_hum, "treat_hum"),
                     list("STEM Credential", mdf_stem, "treat_stem"),
                     list("Social Science", mdf_ss, "treat_ss"),
                     list("Business/Prof", mdf_bus, "treat_bus"))
matched_rows <- unlist(lapply(matched_sets, function(x) {
  d <- x[[2]] |> mutate(left = outcome_category == "Left institution")
  tr <- d[[x[[3]]]] == 1
  list(rate_row("Matched", x[[1]], d$left[tr],  d$ever_senior_stem[tr]  == 1),
       rate_row("Matched", paste(x[[1]], "STEM Only"), d$left[!tr], d$ever_senior_stem[!tr] == 1))
}), recursive = FALSE)
wilson_tbl <- bind_rows(c(full_rows, matched_rows))
save_table(wilson_tbl, "rates_wilson")


# ==========================================================================
# 14. Tests of whether the association differs by credential type
# ==========================================================================

het_dat <- df |> filter(cred_arm5 != "Other credential") |>
  mutate(arm = factor(cred_arm5, levels = c("STEM Only", "Humanities", "STEM Credential",
                                            "Social Science", "Business/Prof")),
         any_cred = as.integer(arm != "STEM Only"))
het_fit <- function(cov) {
  dd <- het_dat |> filter(if_all(all_of(cov), ~ !is.na(.x)))
  m_full <- glm(reformulate(c("arm", cov), "ever_senior_stem"), data = dd, family = binomial)
  m_red  <- glm(reformulate(c("any_cred", cov), "ever_senior_stem"), data = dd, family = binomial)
  lr <- anova(m_red, m_full, test = "LRT")
  list(N = nrow(dd), stat = lr$Deviance[2], p = lr$`Pr(>Chi)`[2], fit = m_full)
}
h1 <- het_fit(COV_BASE)
h2 <- het_fit(COV_FULL)
cochran_q <- function(model_label) {
  rr <- all_results |> filter(Model == model_label)
  lb <- log(rr$OR); se <- (log(rr$hi) - log(rr$lo)) / (2 * qnorm(0.975)); w <- 1 / se^2
  Q <- sum(w * (lb - sum(w * lb) / sum(w))^2)
  c(Q = Q, p = pchisq(Q, length(lb) - 1, lower.tail = FALSE))
}
q3 <- cochran_q("M3 (PSM biv.)"); q4 <- cochran_q("M4 (PSM+cov)")
het_tbl <- tibble(
  Analysis  = c("Pooled M1-type model (likelihood-ratio test)",
                "Pooled M2-type model, adds SAT and math (likelihood-ratio test)",
                "Matched M3 odds ratios (Cochran Q)", "Matched M4 odds ratios (Cochran Q)"),
  N         = c(h1$N, h2$N, NA, NA),
  Statistic = c(h1$stat, h2$stat, q3[["Q"]], q4[["Q"]]),
  df        = 3,
  p         = c(h1$p, h2$p, q3[["p"]], q4[["p"]])
)
save_table(het_tbl, "heterogeneity_tests")

hb <- coef(h1$fit)[2:5]; hV <- vcov(h1$fit)[2:5, 2:5]
nm <- c("Humanities", "STEM Credential", "Social Science", "Business/Prof")
pairwise_het <- map_dfr(combn(1:4, 2, simplify = FALSE), function(ix) {
  cc <- rep(0, 4); cc[ix[1]] <- 1; cc[ix[2]] <- -1
  est <- sum(cc * hb); se <- sqrt(drop(t(cc) %*% hV %*% cc))
  tibble(Contrast = paste(nm[ix[1]], "vs", nm[ix[2]]), `Ratio of ORs` = exp(est),
         lo = exp(est - qnorm(0.975) * se), hi = exp(est + qnorm(0.975) * se),
         p = 2 * pnorm(-abs(est / se)))
}) |> mutate(`p (Holm)` = p.adjust(p, "holm"))
save_table(pairwise_het, "heterogeneity_pairwise")


# =============================================================================
# End of analysis. To record the software environment, run sessionInfo() (do not
# share the output in the anonymous submission if it contains file paths).
# =============================================================================
