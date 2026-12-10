# Descriptive statistics: CRDC 2023-24, Colorado vs. Massachusetts
# Unit of analysis = school. Output tables are written to Descriptives/ as CSVs.
#
# CRDC reserve codes (all negative values) are set to NA before anything is computed:
#   -3 skip-logic failure, -5 action plan, -9 not applicable / skipped,
#   -10 not collected (mostly the nonbinary "_X" columns), -11 suppressed for data quality.
#
# Totals follow the CRDC convention: students WITHOUT disabilities (WODIS, which already
# includes Section 504-only students) + students with disabilities served under IDEA.
# The separate 504 columns are a subset and are NOT added again.

library(arrow)
library(tidyverse)
library(readxl)

dict_path <- "Raw CRDC/2023-24 Appendix Workbook (1).xlsx"   # variable lookups; optional
if (file.exists(dict_path)) dictionary <- read_xlsx(dict_path, sheet = "B. CRDC Data Dictionary")

# ---- 1. Load and join ---------------------------------------------------------------

files <- c("school_characteristics", "school_support", "suspensions", "expulsions",
           "referrals_arrests", "restraints_seclusion", "harassment_bullying",
           "offenses", "justice_facilities")

ids <- c("LEA_STATE", "LEA_STATE_NAME", "LEAID", "LEA_NAME", "SCHID", "SCH_NAME",
         "COMBOKEY", "SCH_JUST")

crdc <- read_parquet(paste0("CO_MA_CRDC/", files[1], ".parquet"))
for (f in files[-1]) {
  crdc <- left_join(crdc,
                    read_parquet(paste0("CO_MA_CRDC/", f, ".parquet")) %>% select(-any_of(ids[-7])),
                    by = "COMBOKEY")
}

# Enrollment (denominator for rates). It was not among the filtered files, so pull it
# from the raw zip with the same CO/MA filter.
enroll_path <- "CO_MA_CRDC/enrollment.parquet"
if (!file.exists(enroll_path)) {
  read_csv(unz("Raw CRDC/data/2023-24-crdc-data.zip", "SCH/Enrollment.csv"),
           show_col_types = FALSE) %>%
    filter(LEA_STATE %in% c("CO", "MA")) %>%
    write_parquet(enroll_path)
}
crdc <- left_join(crdc, read_parquet(enroll_path) %>% select(-any_of(ids[-7])),
                  by = "COMBOKEY")

# Reserve codes -> NA
crdc <- crdc %>%
  mutate(across(where(is.numeric), ~ if_else(.x < 0, NA_real_, as.numeric(.x))),
         across(where(is.character) & !any_of(ids), ~ na_if(na_if(.x, "-9"), "-10")))

# ---- 2. School-level measures ---------------------------------------------------------

# Row sum over columns matching a regex; NA only when every one of them is NA.
rsum <- function(data, regex) {
  m <- as.matrix(select(data, matches(regex)))
  out <- rowSums(m, na.rm = TRUE)
  out[rowSums(!is.na(m)) == 0] <- NA
  out
}
yes <- function(x) x == "Yes"

races <- c(HI = "Hispanic", AM = "Am. Indian/AK Native", AS = "Asian",
           HP = "Native HI/Pac. Isl.", BL = "Black", WH = "White", TR = "Two or more")

s <- crdc %>%
  transmute(
    state = LEA_STATE, COMBOKEY,
    # characteristics
    charter = yes(SCH_STATUS_CHARTER), magnet = yes(SCH_STATUS_MAGNET),
    alternative = yes(SCH_STATUS_ALT), special_ed = yes(SCH_STATUS_SPED),
    justice = yes(SCH_JUST_IND),
    serves_elem = if_any(c(SCH_GRADE_KG, SCH_GRADE_G01:SCH_GRADE_G05), yes),
    serves_middle = if_any(SCH_GRADE_G06:SCH_GRADE_G08, yes),
    serves_high = if_any(SCH_GRADE_G09:SCH_GRADE_G12, yes)
  ) %>%
  mutate(
    enr       = rsum(crdc, "^TOT_ENR_[MFX]$"),
    enr_idea  = rsum(crdc, "^SCH_ENR_IDEA_[MFX]$"),
    enr_504   = rsum(crdc, "^SCH_ENR_504_[MFX]$"),
    enr_el    = rsum(crdc, "^SCH_ENR_EL_[MFX]$"),
    enr_female = crdc$TOT_ENR_F,
    !!!set_names(map(names(races), ~ rsum(crdc, paste0("^SCH_ENR_", .x, "_[MFX]$"))),
                 paste0("enr_", names(races))),

    # discipline: unduplicated students
    iss_students  = rsum(crdc, "^TOT_DISCW(O)?DIS_ISS(_IDEA)?_[MFX]$"),
    oos_students  = rsum(crdc, "^TOT_DISCW(O)?DIS_(SING|MULT)OOS(_IDEA)?_[MFX]$"),
    oos_multiple  = rsum(crdc, "^TOT_DISCW(O)?DIS_MULTOOS(_IDEA)?_[MFX]$"),
    oos_instances = rsum(crdc, "^SCH_OOSINSTANCES_(WODIS|IDEA)$"),
    days_missed_oos = rsum(crdc, "^TOT_DAYSMISSED_[MFX]$"),
    expulsions    = rsum(crdc, "^TOT_DISCW(O)?DIS_EXPW(O)?E(_IDEA)?_[MFX]$"),
    expulsions_zt = rsum(crdc, "^TOT_DISCW(O)?DIS_EXPZT(_IDEA)?_[MFX]$"),
    referrals     = rsum(crdc, "^TOT_DISCW(O)?DIS_REF(_IDEA)?_[MFX]$"),
    arrests       = rsum(crdc, "^TOT_DISCW(O)?DIS_ARR(_IDEA)?_[MFX]$"),

    # restraint & seclusion: students subjected
    phys_restraint = rsum(crdc, "^TOT_RS_(NON)?IDEA_PHYS_[MFX]$"),
    mech_restraint = rsum(crdc, "^TOT_RS_(NON)?IDEA_MECH_[MFX]$"),
    seclusion      = rsum(crdc, "^TOT_RS_(NON)?IDEA_SECL_[MFX]$"),
    phys_restraint_inst = rsum(crdc, "^SCH_RSINSTANCES_PHYS_(WODIS|IDEA)$"),
    seclusion_inst      = rsum(crdc, "^SCH_RSINSTANCES_SECL_(WODIS|IDEA)$"),

    # harassment / bullying
    hb_allegations = rsum(crdc, "^SCH_HBALLEGATIONS_(SEX|ORI|RAC|DIS|REL|GEN)$"),
    hb_alleg_race  = crdc$SCH_HBALLEGATIONS_RAC,
    hb_alleg_sex   = crdc$SCH_HBALLEGATIONS_SEX,
    hb_alleg_dis   = crdc$SCH_HBALLEGATIONS_DIS,
    hb_victims     = rsum(crdc, "^TOT_HBREPORTED_(SEX|RAC|DIS)_[MFX]$"),
    hb_disciplined = rsum(crdc, "^TOT_HBDISCIPLINED_(SEX|RAC|DIS)_[MFX]$"),

    # offenses (incidents)
    physical_attacks = rsum(crdc, "^SCH_OFFENSE_ATTW(O)?W$"),
    threats          = rsum(crdc, "^SCH_OFFENSE_THRW(O)?W$"),
    robbery          = rsum(crdc, "^SCH_OFFENSE_ROBW(O)?W$"),
    sexual_offenses  = rsum(crdc, "^SCH_OFFENSE_(RAPE|BATT)$"),
    firearm_possession = crdc$SCH_OFFENSE_POSSWX,
    firearm_incident = yes(crdc$SCH_FIREARM_IND),

    # staff (FTE)
    fte_teachers  = crdc$SCH_FTETEACH_TOT,
    fte_cert      = crdc$SCH_FTETEACH_CERT,
    fte_first_yr  = crdc$SCH_FTETEACH_FY,
    fte_absent    = crdc$SCH_FTETEACH_ABSENT,
    fte_counselors = crdc$SCH_FTECOUNSELORS,
    fte_police    = crdc$SCH_FTESECURITY_LEO,
    fte_guards    = crdc$SCH_FTESECURITY_GUA,
    fte_nurses    = crdc$SCH_FTESERVICES_NUR,
    fte_psych     = crdc$SCH_FTESERVICES_PSY,
    fte_social    = crdc$SCH_FTESERVICES_SOC
  )

# Skip logic: when a school reports 0 instances (or answers "No" to the restraint /
# seclusion question), CRDC codes the student counts as -9 rather than 0. Recode those
# to 0 for schools that answered the gating item, so rates use every reporting school.
gate_zero <- function(x, gate) if_else(is.na(x) & !is.na(gate), 0, x)

gates <- list(
  oos  = rsum(crdc, "^SCH_OOSINSTANCES_"),
  ref  = rsum(crdc, "^SCH_REFINSTANCES_"),
  # arrests are asked only of schools with referrals, so fall back on the referral gate
  arr  = coalesce(rsum(crdc, "^SCH_ARRINSTANCES_"), rsum(crdc, "^SCH_REFINSTANCES_"))
)

s <- s %>%
  mutate(
    across(c(oos_students, oos_multiple), ~ gate_zero(.x, oos_instances)),
    referrals      = gate_zero(referrals, gates$ref),
    arrests        = gate_zero(arrests,   gates$arr),
    phys_restraint = gate_zero(phys_restraint, crdc$SCH_PHYS_IND),
    mech_restraint = gate_zero(mech_restraint, crdc$SCH_MECH_IND),
    seclusion      = gate_zero(seclusion,      crdc$SCH_SECL_IND),
    across(c(hb_victims, hb_disciplined), ~ gate_zero(.x, hb_allegations))
  )

# ---- 3. Table 1: school characteristics -----------------------------------------------

pct <- function(x) round(100 * mean(x, na.rm = TRUE), 1)

t1_characteristics <- s %>%
  group_by(state) %>%
  summarise(
    schools = n(),
    total_enrollment = sum(enr, na.rm = TRUE),
    mean_school_size = round(mean(enr, na.rm = TRUE), 1),
    median_school_size = median(enr, na.rm = TRUE),
    pct_charter = pct(charter), pct_magnet = pct(magnet),
    pct_alternative = pct(alternative), pct_special_ed_school = pct(special_ed),
    pct_justice_facility = pct(justice),
    pct_serve_elem = pct(serves_elem), pct_serve_middle = pct(serves_middle),
    pct_serve_high = pct(serves_high),
    # student composition (state-wide shares of enrolled students)
    across(c(enr_female, enr_idea, enr_504, enr_el, starts_with("enr_") & matches("_[A-Z]{2}$")),
           ~ round(100 * sum(.x, na.rm = TRUE) / sum(enr, na.rm = TRUE), 1),
           .names = "pct_{.col}")
  ) %>%
  rename_with(~ str_replace(.x, paste0("pct_enr_(", paste(names(races), collapse = "|"), ")$"),
                            "pct_students_\\1"))

# ---- 4. Table 2: state totals and rates per 100 students ------------------------------

# Rate uses only schools that report both the numerator and enrollment.
rate100 <- function(num, den) {
  ok <- !is.na(num) & !is.na(den)
  round(100 * sum(num[ok]) / sum(den[ok]), 2)
}

count_vars <- c("iss_students", "oos_students", "oos_multiple", "oos_instances",
                "days_missed_oos", "expulsions", "expulsions_zt", "referrals", "arrests",
                "phys_restraint", "mech_restraint", "seclusion",
                "hb_allegations", "hb_victims", "hb_disciplined",
                "physical_attacks", "threats", "robbery", "sexual_offenses",
                "firearm_possession")

t2_totals_rates <- s %>%
  group_by(state) %>%
  summarise(across(all_of(count_vars),
                   list(total = ~ sum(.x, na.rm = TRUE),
                        per100 = ~ rate100(.x, enr),
                        pct_schools_any = ~ pct(.x > 0)))) %>%
  pivot_longer(-state, names_to = c("measure", "stat"),
               names_pattern = "(.*)_(total|per100|pct_schools_any)$") %>%
  pivot_wider(names_from = c(state, stat), values_from = value) %>%
  mutate(measure = factor(measure, levels = count_vars)) %>%
  arrange(measure)

# ---- 5. Table 3: school-level distributions -------------------------------------------

dist_vars <- c("enr", "iss_students", "oos_students", "days_missed_oos", "expulsions",
               "referrals", "arrests", "phys_restraint", "seclusion", "hb_allegations",
               "physical_attacks", "fte_teachers", "fte_counselors", "fte_police",
               "fte_guards", "fte_nurses", "fte_psych", "fte_social")

t3_distributions <- s %>%
  select(state, all_of(dist_vars)) %>%
  pivot_longer(-state, names_to = "measure") %>%
  group_by(measure = factor(measure, levels = dist_vars), state) %>%
  summarise(n_reporting = sum(!is.na(value)),
            mean = mean(value, na.rm = TRUE), sd = sd(value, na.rm = TRUE),
            min = min(value, na.rm = TRUE), p25 = quantile(value, .25, na.rm = TRUE),
            median = median(value, na.rm = TRUE), p75 = quantile(value, .75, na.rm = TRUE),
            max = max(value, na.rm = TRUE), .groups = "drop") %>%
  mutate(across(mean:max, ~ round(.x, 2)))

# ---- 6. Table 4: staffing ratios ------------------------------------------------------

ratio <- function(den, num) {  # students per staff FTE, schools reporting both
  ok <- !is.na(num) & !is.na(den)
  round(sum(den[ok]) / sum(num[ok]), 1)
}

t4_staffing <- s %>%
  group_by(state) %>%
  summarise(
    students_per_teacher   = ratio(enr, fte_teachers),
    students_per_counselor = ratio(enr, fte_counselors),
    students_per_nurse     = ratio(enr, fte_nurses),
    students_per_psych     = ratio(enr, fte_psych),
    students_per_social_wk = ratio(enr, fte_social),
    pct_schools_with_police = pct(fte_police > 0),
    pct_schools_with_guard  = pct(fte_guards > 0),
    pct_schools_police_no_counselor = pct(fte_police > 0 & fte_counselors == 0),
    pct_teachers_certified  = round(100 * sum(fte_cert, na.rm = TRUE) / sum(fte_teachers, na.rm = TRUE), 1),
    pct_teachers_first_year = round(100 * sum(fte_first_yr, na.rm = TRUE) / sum(fte_teachers, na.rm = TRUE), 1),
    pct_teachers_absent_10plus = round(100 * sum(fte_absent, na.rm = TRUE) / sum(fte_teachers, na.rm = TRUE), 1)
  )

# ---- 7. Table 5: discipline by race (rate per 100 enrolled students of that race) ------

race_measure <- function(r, stem) rsum(crdc, paste0("^SCH_DISCW(O)?DIS_", stem, "(_IDEA)?_", r, "_[MFX]$"))

t5_race <- map_dfr(names(races), function(r) {
  tibble(state = crdc$LEA_STATE,
         race = races[[r]],
         enr  = rsum(crdc, paste0("^SCH_ENR_", r, "_[MFX]$")),
         iss  = race_measure(r, "ISS"),
         oos  = gate_zero(race_measure(r, "(SING|MULT)OOS"), gates$oos),
         exp  = race_measure(r, "EXPW(O)?E"),
         ref  = gate_zero(race_measure(r, "REF"), gates$ref),
         arr  = gate_zero(race_measure(r, "ARR"), gates$arr))
}) %>%
  group_by(state, race) %>%
  summarise(enrollment = sum(enr, na.rm = TRUE),
            across(c(iss, oos, exp, ref, arr), ~ rate100(.x, enr), .names = "{.col}_per100"),
            .groups = "drop") %>%
  group_by(state) %>%
  mutate(pct_of_enrollment = round(100 * enrollment / sum(enrollment), 1),
         oos_risk_ratio_vs_white = round(oos_per100 / oos_per100[race == "White"], 2)) %>%
  ungroup() %>%
  arrange(race, state)

# ---- 8. Print and save ----------------------------------------------------------------

tables <- list(t1_characteristics = t1_characteristics, t2_totals_rates = t2_totals_rates,
               t3_distributions = t3_distributions, t4_staffing = t4_staffing,
               t5_race = t5_race)

dir.create("Descriptives", showWarnings = FALSE)
iwalk(tables, ~ write_csv(.x, file.path("Descriptives", paste0(.y, ".csv"))))

options(width = 200, pillar.print_max = 100)
print(t(t1_characteristics))
iwalk(tables[-1], ~ { cat("\n=====", .y, "=====\n"); print(as.data.frame(.x)) })
