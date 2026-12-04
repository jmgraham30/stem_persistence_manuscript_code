# =============================================================================
# simulate_data.R
#
# Creates a SYNTHETIC enrollment file with the same columns as the real data so
# that analysis.R can be run end to end. The values are random numbers drawn
# from simple models; they are not real students and the results of analysis.R
# on this file are NOT meaningful and will not match the manuscript.
#
# Usage:  source("simulate_data.R")   # writes synthetic_enrollment_data.csv
# Base R only.
# =============================================================================

set.seed(2026)
N <- 3500

stem_majors <- c("BIOL","BCMB","BCHM","CHE","CHEM","NEUR","ENS","PSIO",
                 "PHYS","MATH","MATS","AMAT","BMAT","CS","BPHY","FCHE")
hum_minors  <- c("PHIL","ENG","HIS","THEA","MODH","MODF","LAT","ARTH","WRIT","SPCM")
hum_majors  <- c("PHIL","ENG","HIS","THEA","FRNC","HISP","THEO","COMM")
stem_cred   <- c("MATH","CS","BIOL","CHEM","PHYS","NEUR","CENG","CYBR")
soc_sci     <- c("PSYC","CRIM","SOC","ECON","POLS","ANTH","NURS","EDUS")
prof_bus    <- c("BUS","FIN","ACC","ENTR","MKT","MGMT","HADM","LEAD")
non_stem_majors <- c("PSYC","BUS","COMM","ENG","HIS","NURS","ACC")

# ---- student-level latent traits -------------------------------------------
ay_entry <- sample(2016:2022, N, replace = TRUE, prob = c(2, 1, 1, 1, 1, 1, 1))
class0   <- ifelse(ay_entry == 2016,
                   sample(c(1, 2, 3), N, TRUE, c(0.45, 0.28, 0.27)),
                   sample(c(1, 2, 3), N, TRUE, c(0.88, 0.10, 0.02)))
class0[sample(N, 20)] <- 4                     # a few seniors at entry (excluded by the script)
ability  <- rnorm(N)
female   <- rbinom(N, 1, 0.5)
major1   <- sample(stem_majors, N, TRUE)

sat      <- round(pmin(1600, pmax(600, 1200 + 130 * ability + rnorm(N, 0, 60))) / 10) * 10
sat_miss <- runif(N) < ifelse(ay_entry >= 2021, 0.5, 0.2)
math_sc  <- ability * 0.8 + rnorm(N, 0, 0.6)
math_miss <- runif(N) < 0.15

# credential type and the year (after entry) in which it is acquired
p_any  <- plogis(-1.2 + 0.35 * ability + 0.3 * (class0 > 1))
has_cr <- runif(N) < p_any
cr_type <- rep("none", N)
cr_type[has_cr] <- sample(c("hum", "stem", "soc", "bus"), sum(has_cr), TRUE,
                          prob = c(0.45, 0.30, 0.15, 0.10))
cr_year <- ifelse(has_cr, sample(0:3, N, TRUE, prob = c(0.35, 0.35, 0.2, 0.1)), NA)

# ---- build term-level rows ---------------------------------------------------
rows <- vector("list", N)
for (i in seq_len(N)) {
  cr_eff <- if (cr_type[i] != "none") 1 else 0
  max_t  <- min(2025 - ay_entry[i], 6)
  left_at <- NA; stays_nonstem <- FALSE
  t_vec <- 0
  if (max_t > 0) {
    for (t in 1:max_t) {
      # a credential is only observed if the student is still enrolled at year cr_year
      surv <- plogis(1.1 + 0.55 * ability[i] + 0.5 * cr_eff)
      if (runif(1) > surv) { left_at <- t; break }
      t_vec <- c(t_vec, t)
    }
  }
  # drop credentials that would be acquired after the last observed term
  last_t <- max(t_vec)
  has_cred_i <- cr_type[i] != "none" && !is.na(cr_year[i]) && cr_year[i] <= last_t
  # some leavers switch to a non-STEM major in the next term(s)
  extra <- NULL
  if (!is.na(left_at) && runif(1) < 0.35 && ay_entry[i] + left_at <= 2025) {
    stays_nonstem <- TRUE
    n_extra <- sample(1:2, 1)
    extra <- left_at:(min(left_at + n_extra - 1, 2025 - ay_entry[i]))
  }
  all_t <- c(t_vec, extra)
  n <- length(all_t)
  cls <- pmin(4, class0[i] + all_t)
  cls[1] <- class0[i]
  cls <- pmin(4, class0[i] + seq_len(n) - 1)
  m1 <- rep(major1[i], n)
  if (!is.null(extra)) m1[(length(t_vec) + 1):n] <- sample(non_stem_majors, 1)
  d <- data.frame(
    `Anonymous Student ID` = sprintf("Student_%04d", i),
    Term = (ay_entry[i] + all_t) * 100 + 10,
    Academic_Class = sprintf("%02d", cls),
    Gender = ifelse(female[i] == 1, "F", "M"),
    Major1 = m1, Major2 = NA_character_, Major3 = NA_character_,
    Minor1 = NA_character_, Minor2 = NA_character_, Minor3 = NA_character_,
    SAT_Combined = NA_real_, New_SAT_Math = NA_real_, New_SAT_Read = NA_real_,
    Math_Placement_DAT = NA_real_, Math_Placement_PT = NA_real_, ALEKS = NA_real_,
    check.names = FALSE, stringsAsFactors = FALSE)
  if (!sat_miss[i]) {
    if (runif(1) < 0.6) {
      d$New_SAT_Math <- round(sat[i] / 2 / 10) * 10
      d$New_SAT_Read <- sat[i] - d$New_SAT_Math
    } else d$SAT_Combined <- sat[i]
  }
  if (!math_miss[i]) {
    if (ay_entry[i] <= 2020) {
      d$Math_Placement_DAT <- round(pmin(25, pmax(1, 15 + 5 * math_sc[i] + rnorm(1, 0, 2))))
      d$Math_Placement_PT  <- round(pmin(28, pmax(1, 14 + 6 * math_sc[i] + rnorm(1, 0, 2.5))))
      if (runif(1) < 0.02) d$Math_Placement_PT <- NA   # a few students with only one score
    } else {
      d$ALEKS <- round(pmin(100, pmax(5, 55 + 18 * math_sc[i] + rnorm(1, 0, 6))))
    }
  }
  # credential codes on all rows from the acquisition year onwards
  if (has_cred_i) {
    on <- which(all_t >= cr_year[i] & seq_len(n) <= length(t_vec))
    if (length(on) > 0) {
      code <- switch(cr_type[i],
        hum  = if (runif(1) < 0.7) list("Minor1", sample(hum_minors, 1)) else list("Major2", sample(hum_majors, 1)),
        stem = list("Major2", sample(setdiff(stem_cred, major1[i]), 1)),
        soc  = list("Minor1", sample(soc_sci, 1)),
        bus  = list("Minor1", sample(prof_bus, 1)))
      d[on, code[[1]]] <- code[[2]]
    }
  }
  rows[[i]] <- d
}
fall <- do.call(rbind, rows)
# a few graduate-student rows (excluded by the script)
gr_ids <- sample(unique(fall$`Anonymous Student ID`), 30)
fall$Academic_Class[fall$`Anonymous Student ID` %in% gr_ids & !duplicated(fall$`Anonymous Student ID`)] <- "GR"

write.csv(fall, "data/synthetic_enrollment_data.csv", row.names = FALSE, na = "")
cat(sprintf("Wrote synthetic_enrollment_data.csv: %d rows, %d students\n",
            nrow(fall), length(unique(fall$`Anonymous Student ID`))))
