# ============================================================
# Predicted VO2 (ml/min) and Percent Predicted Calculator
# Version 3.1 | Cooper adaptive pediatric default. Original Cooper rows unchanged.
# Height <130 cm uses measured weight (local adaptation, not ideal weight).
# Otherwise BMI <19 selects tall/thin, BMI >=19 selects standard.
# Run vo2_references() or vo2_references("Wasserman") after sourcing.
# Only guazzi2012 applies the treadmill x1.11 in this version.
#
# Source this file to start. The plot reflows on resize. Replot the last case
# with rerun_last_vo2(text_scale = 1.15) or rerun_last_vo2(applicable_only = TRUE).
# For a pediatric cycle case, press A at the repeat prompt or call amedro_last().
# Example: amedro_last(hr_peak = 181, vat = 1150, vevco2_slope = 32)
# Batch example: add_pred_vo2_columns(DF, amedro_cols = c(hr_peak = "HR_peak"))
# To run the embedded regression checks explicitly: run_vo2_checks()
# For noninteractive sourcing in RStudio, set options(vo2.autorun = FALSE).
#
# Equations (all return ml/min unless noted):
#   1) Cooper 1984 (weight-based, children) -> ml/min
#   2) Cooper 1984 (height-based, children) -> ml/min
#   2a) Cooper adaptive, sex-specific, treadmill x1.08 (short/tall-thin) or x1.075 (standard)
#   3) Gavotto 2023 (pediatric cycle VO2) -> expected mL/min at Z=0 and Z-score
#   4) Burstein 2021 (pediatric age/sex/BMI/race model; cycle) -> ml/min
#   5) Hansen/Wasserman 2001 (cycle implementation) -> mL/min
#   6) Wasserman 1999 simplified (Pistea table; cycle) -> ml/min
#   7) FRIEND 1 | Myers 2017 (treadmill)
#   8) FRIEND 2 | de Souza e Silva 2018 (treadmill/cycle)
#   9) FRIEND 3 | Nevill 2019 (allometric, treadmill)
#  10) Santana 2026 TM-BC (body fat-adjusted, treadmill)
#  11) Santana 2026 TM-NW (normal-weight reference, treadmill)
#  12) Santana 2026 Cycle-BC (cycle ergometry)
#  13) Blackie 1989 (adults >55 years, cycle ergometry)
#  14) Jones 1985 (cycle ergometry)
#  15) Koch 2009 / SHIP (age >65 implementation from Pistea table)
#  16) Hakola 2011 (ages 57-78, cycle ergometry)
#  17) Blanchard 2018 (cycle, 12 to <18 years) -> expected at Z=0 and Z-score
#  18) Wasserman/Hansen (Guazzi 2012, Table 2), key guazzi2012, * treadmill x1.11
# Separate Amedro 2023 cycle panel (ages 5 to <18) covers non-peak-VO2 parameters.
# Use decimal years when available, especially near the Blanchard BMI cutoff.
# Logical FALSE in a female-only imported column is handled as F with a note.
# Missing mode defaults to treadmill and is flagged in batch output.
# A default equation can be outside its reference range. Applicability is
# limited to the coded age, mode, input and size checks, not clinical validation.
#
# Units expected:
#   sex               = Male/Female (or M/F; normalized)
#   age               = years
#   height            = cm
#   weight            = kg
#   race               = White/Black/Other (required only for Burstein 2021)
#   test_mode         = Treadmill/Cycle
#   Peak_VO2_ml_min   = measured peak VO2 (ml/min)
#
# Automatic equation-selection logic:
#   age < 18                         -> Cooper adaptive
#   age >= 18                        -> FRIEND 2018 De Souza
#   The primary rule is unchanged. Ages 18-19 are flagged as extrapolations.
#
# FRIEND names follow Santana et al. (2026), Figure 3. Examples for one case:
#   calc_pred_and_percent("FRIEND 3", "F", 30, 60, 165, 1500, "Treadmill")
#   calc_pred_and_percent("santana2026", "F", 30, 60, 165, 1500, "Cycle")
# Use "santana2026_tm", "santana2026_tm_nw" or "santana2026_cycle"
# to select an individual comparison. "santana2026" uses test mode alone.
# Named comparisons retain extrapolations. Review Status or the batch
# applicable_* columns before interpreting them. These checks do not
# assess maximal effort, underlying disease or other study exclusions.
#
# Notes:
#   - Prefer Source() rather than Run in interactive R sessions.
#   - Helper functions + equations are defined first.
#   - Bulk DF calculator provided for reuse.
#   - Interactive prompt runs only when interactive().
#   - Gavotto and Blanchard use Z-scores. Only use flags from applicable rows.
#   - For Gavotto 2023, impaired aerobic fitness is defined as Z < -2.
# ============================================================


# ============================================================
# =====================================================================
# REFERENCE INDEX | Search by equation key, author, DOI or topic.
# vo2_references()                       # all sources
# vo2_references("Wasserman")            # all related implementations
# vo2_references("guazzi2012")           # source and treadmill rule
# View(vo2_references())                 # searchable RStudio table
# No network or additional packages required. Each row links one or more
# calculator keys to a source. Secondary tables are identified explicitly.
# =====================================================================
vo2_references <- function(query = NULL) {
  ref <- function(keys, citation, locator, note) {
    data.frame(equations = keys, citation = citation,
               url = if (startsWith(locator, "https://")) locator else paste0("https://doi.org/", locator),
               implementation = note, stringsAsFactors = FALSE)
  }
  refs <- rbind(
    ref("cooper_weight",
        "Cooper DM et al. Aerobic parameters of exercise as a function of body size during growth in children. J Appl Physiol. 1984;56:628-634.",
        "10.1152/jappl.1984.56.3.628", "Weight-based cycle reference. No treadmill multiplier in this version."),
    ref("cooper_height",
        "Cooper DM, Weiler-Ravell D. Gas exchange response to exercise in children. Am Rev Respir Dis. 1984;129:S47-S48.",
        "10.1164/arrd.1984.129.2P2.S47", "Original height-based cycle reference without a treadmill adjustment."),
    ref("gavotto2023, gavotto_amedro2023",
        "Gavotto A et al. Reference values of aerobic fitness in the contemporary paediatric population. Eur J Prev Cardiol. 2023.",
        "10.1093/eurjpc/zwad054", "Peak VO2 Z-score and expected VO2 at Z=0. Second key is a legacy alias."),
    ref("burstein2021",
        "Burstein DS et al. Normative values for cardiopulmonary exercise stress testing using ramp cycle ergometry in children and adolescents. J Pediatr. 2021.",
        "10.1016/j.jpeds.2020.09.018", "Pediatric cycle model with age, sex, BMI and race."),
    ref("hansen2001",
        "Wasserman K et al. Principles of Exercise Testing and Interpretation. 5th ed. Lippincott Williams & Wilkins, 2012.",
        "https://search.worldcat.org/search?q=isbn%3A9781609138998",
        "Chapter 7, Tables 7.1 and 7.2, Hansen/Wasserman. Reference 52 is Hansen JE, personal communication, 2001. Cycle only. The code uses an age floor of 30."),
    ref("hansen2001, wasserman1999_simplified, guazzi2012",
        "Hansen JE, Sue DY, Wasserman K. Predicted values for clinical exercise testing. Am Rev Respir Dis. 1984;129:S49-S55.",
        "10.1164/arrd.1984.129.2P2.S49", "Historical background. See the specific source for each implementation."),
    ref("wasserman1999_simplified, jones1985, koch2009_pistea, hakola2011",
        "Pistea C et al. Maximal aerobic capacity in ageing subjects: actual measurements versus predicted values. ERJ Open Res. 2016;2:00068-2015.",
        "10.1183/23120541.00068-2015", "Table 1. Simplified Wasserman 1999 uses actual weight and has no treadmill adjustment. Koch uses the oldest age category."),
    ref("guazzi2012",
        "Guazzi M et al. Clinical recommendations for cardiopulmonary exercise testing data assessment in specific patient populations. Circulation. 2012;126:2261-2274.",
        "10.1161/CIR.0b013e31826fb946", "Wasserman/Guazzi 2012*. Table 2, steps 1-4. Multiply the weight-adjusted prediction by 1.11 once for treadmill only. Never adjust measured VO2."),
    ref("cooper_adaptive, jones1985, hansen2001",
        "Rhodes J, Alexander ME, Opotowsky AR, eds. Exercise Physiology for the Pediatric and Congenital Cardiologist. Springer, 2019.",
        "10.1007/978-3-030-16818-6", "Chapter 11 p. 54 and appendix pp. 321-322. Cooper adaptive is a local selection rule based on Cooper and Rhodes. Below 130 cm it uses measured weight instead of growth-chart ideal weight. At >=130 cm BMI <19 selects weight, otherwise height. Treadmill x1.08 for either weight branch and x1.075 for height. Original Cooper rows retain cycle coefficients. The appendix Jones formula differs from jones1985."),
    ref("friend2017_myers, FRIEND 1",
        "Myers J et al. A reference equation for normal standards for VO2 max: analysis from the FRIEND registry. Prog Cardiovasc Dis. 2017.",
        "10.1016/j.pcad.2017.03.002", "Treadmill. Weight input converted to pounds."),
    ref("friend2018_desouza, FRIEND 2",
        "de Souza e Silva CG et al. A reference equation for maximal aerobic power for treadmill and cycle ergometer exercise testing: analysis from the FRIEND registry. Eur J Prev Cardiol. 2018.",
        "10.1177/2047487318763958", "Treadmill and cycle. Adult default is a calculator policy."),
    ref("friend2019_nevill, FRIEND 3",
        "Nevill AM et al. Improving reference equations for cardiorespiratory fitness using multiplicative allometric rather than additive linear models. Prog Cardiovasc Dis. 2019.",
        "10.1016/j.pcad.2019.11.011", "Equation 6, p. 520. Allometric treadmill model."),
    ref("santana2026_tm, santana2026_tm_nw, santana2026",
        "Santana EJ et al. Reference equations for peak oxygen uptake for treadmill cardiopulmonary exercise tests based on the NHANES lean body mass equations, a FRIEND registry study. Eur J Prev Cardiol. 2026.",
        "10.1093/eurjpc/zwaf045", "TM-BC body composition and TM-NW normal-weight comparator. The mode alias selects BC."),
    ref("santana2026_cycle, santana2026",
        "Santana EJ et al. Reference equations for peak oxygen uptake during cycle ergometry based on body composition estimates. BMJ Open Sport Exerc Med. 2026.",
        "10.1136/bmjsem-2025-003127", "Cycle-BC. BMI outside 18.5 to <40 flagged as extrapolated."),
    ref("blackie1989",
        "Blackie SP et al. Prediction of maximal oxygen uptake and power during cycle ergometry in subjects older than 55 years of age. Am Rev Respir Dis. 1989.",
        "10.1164/ajrccm/139.6.1424", "Sex-specific cycle equations."),
    ref("jones1985",
        "Jones NL et al. Normal standards for an incremental progressive cycle ergometer test. Am Rev Respir Dis. 1985.",
        "10.1164/arrd.1985.131.5.700", "Height, age and sex model as reproduced by Pistea, Table 1."),
    ref("koch2009_pistea",
        "Koch B et al. Reference values for cardiopulmonary exercise testing in healthy volunteers: the SHIP study. Eur Respir J. 2009.",
        "10.1183/09031936.00074208", "SHIP source. See Pistea, Table 1 for the restricted implementation."),
    ref("hakola2011",
        "Hakola L et al. Cardiorespiratory fitness in aging men and women: the DR's EXTRA study. Scand J Med Sci Sports. 2011.",
        "10.1111/j.1600-0838.2010.01127.x", "Sex-specific age equations as reproduced by Pistea, Table 1."),
    ref("blanchard2018",
        "Blanchard J et al. New reference values for cardiopulmonary exercise testing in children. Med Sci Sports Exerc. 2018.",
        "10.1249/MSS.0000000000001559", "Tables 2-3. Peak VO2 Z-score and corrected weight."),
    ref("blanchard2018",
        "World Health Organization. Growth reference data for 5-19 years. BMI-for-age, 2007.",
        "https://www.who.int/tools/growth-reference-data-for-5to19-years/indicators/bmi-for-age",
        "Source for embedded sex-specific BMI thresholds and interpolation."),
    ref("amedro2023",
        "Amedro P et al. Reference values of cardiopulmonary exercise test parameters in the contemporary paediatric population. Sports Med Open. 2023.",
        "10.1186/s40798-023-00622-3", "Table 2. Companion cycle panel, separate from the Gavotto peak VO2 model.")
  )
  if (is.null(query)) return(refs)
  if (!is.character(query) || length(query) != 1L || is.na(query))
    stop("Supply one search string or omit query.")
  keep <- Reduce('|', lapply(refs, function(x) grepl(tolower(trimws(query)), tolower(x), fixed = TRUE)))
  refs[keep, , drop = FALSE]
}

# Helpers
# ============================================================

normalize_sex <- function(sex) {
  s <- tolower(trimws(as.character(sex)))
  if (s %in% c("m", "male")) return("Male")
  if (s %in% c("f", "female")) return("Female")
  stop("sex must be Male/Female (or M/F).")
}

normalize_race <- function(race, allow_missing = FALSE) {
  r <- tolower(trimws(as.character(race)))
  
  if (length(r) != 1 || is.na(r) || r == "") {
    if (isTRUE(allow_missing)) return(NA_character_)
    stop("race must be White, Black, or Other for the Burstein 2021 equation.")
  }
  
  if (r %in% c("w", "white", "caucasian")) return("White")
  if (r %in% c("b", "black", "african american", "african-american")) {
    return("Black")
  }
  if (r %in% c(
    "o", "other", "non-white non-black", "nonwhite nonblack",
    "non-white/non-black"
  )) {
    return("Other")
  }
  
  stop("race must be White, Black, or Other for the Burstein 2021 equation.")
}

normalize_test_mode <- function(test_mode) {
  t <- tolower(trimws(as.character(test_mode)))
  if (is.na(t) || t == "" || t %in% c("t", "tm", "treadmill")) return("Treadmill")
  if (t %in% c("c", "cy", "cycle", "bike", "erg", "ergometer")) return("Cycle")
  stop("test_mode must be Treadmill or Cycle (or T/C).")
}

read_num <- function(prompt) {
  x <- suppressWarnings(as.numeric(readline(prompt)))
  if (is.na(x)) stop(paste0("Expected a numeric value for: ", prompt))
  x
}

assert_required_cols <- function(df, required) {
  missing <- setdiff(required, names(df))
  if (length(missing) > 0) {
    stop("DF is missing required columns: ", paste(missing, collapse = ", "))
  }
  invisible(TRUE)
}


# ============================================================
# Equations (all return ml/min)
# ============================================================

# ------------------------------------------------------------
# Cooper - WEIGHT-based VO2max (children)
# J Appl Physiol 1984
# ------------------------------------------------------------
# Sources: vo2_references("cooper_weight")
pred_cooper_weight <- function(sex, weight) {
  sex <- normalize_sex(sex)
  if (sex == "Male") {
    52.8 * weight - 303.4
  } else {
    28.5 * weight + 288.2
  }
}

# ------------------------------------------------------------
# Cooper - HEIGHT-based VO2max (children)
# Am Rev Respir Dis 1984
# ------------------------------------------------------------
# Sources: vo2_references("cooper_height")
pred_cooper_height <- function(sex, height) {
  if (normalize_sex(sex) == "Male") 43.6 * height - 4547.1 else 22.5 * height - 1837.8
}

# Local adaptive rule based on Cooper 1984 and Rhodes et al. (2019).
# All weights are measured kg, including below 130 cm. The textbook uses
# ideal weight-for-height for that branch. Height in cm, prediction in mL/min.
cooper_variant <- function(weight, height) {
  if (height < 130) return("Short stature")
  bmi <- weight / (height / 100)^2
  if (bmi < 19 - 1e-12) "Tall/thin" else "Standard"
}

cooper_factor <- function(variant, test_mode) {
  if (normalize_test_mode(test_mode) == "Cycle") return(1)
  if (variant == "Standard") 1.075 else 1.08
}

pred_cooper_adaptive <- function(sex, weight, height, test_mode = "Cycle") {
  male <- normalize_sex(sex) == "Male"
  variant <- cooper_variant(weight, height)
  base <- switch(variant,
                 "Short stature" = if (male) 42 * weight else 38 * weight,
                 "Tall/thin" = if (male) 52.8 * weight - 303 else 28.5 * weight + 288,
                 "Standard" = if (male) 43.6 * height - 4547 else 22.5 * height - 1838)
  base * cooper_factor(variant, test_mode)
}

# ------------------------------------------------------------
# Hansen/Wasserman 2001 - clinical exercise testing
# Output: ml/min (converted from L/min)
# Age floor: 30 y
# ------------------------------------------------------------
# Sources: vo2_references("hansen2001")
pred_hansen2001 <- function(sex, age, weight, height) {
  sex <- normalize_sex(sex)
  
  age_used <- max(age, 30)
  
  if (sex == "Male") {
    ideal_wt <- 0.79 * height - 60.7
    wt_diff  <- weight - ideal_wt
    
    base <- 0.0337 * height - 0.000165 * age_used * height - 1.963
    
    vo2_L <- if (weight >= ideal_wt) {
      base + 0.006 * wt_diff
    } else {
      base + 0.014 * wt_diff
    }
    
  } else {
    ideal_wt <- 0.65 * height - 42.8
    wt_diff  <- weight - ideal_wt
    
    vo2_L <- 0.001 * height * (14.783 - 0.11 * age_used) +
      0.006 * wt_diff
  }
  
  vo2_L * 1000
}

# ------------------------------------------------------------
# Wasserman 1999 simplified equations
# Reproduced in Pistea et al. Table 1
# Cycle ergometry
#
# Men:
#   VO2max = (50.72 - 0.372*age) * weight
#
# Women:
#   VO2max = (22.78 - 0.17*age) * (weight + 43)
#
# Inputs:
#   age    = years
#   weight = kg
#
# Output: ml/min
#
# This is retained as a separate equation and does not replace the
# Hansen/Wasserman textbook implementation above.
# ------------------------------------------------------------
# Sources: vo2_references("wasserman1999_simplified")
pred_wasserman1999_simplified <- function(sex, age, weight) {
  sex <- normalize_sex(sex)
  
  if (sex == "Male") {
    (50.72 - 0.372 * age) * weight
  } else {
    (22.78 - 0.17 * age) * (weight + 43)
  }
}

# ------------------------------------------------------------
# Guazzi M et al. Clinical recommendations for cardiopulmonary exercise
# testing data assessment in specific patient populations. Circulation.
# 2012;126:2261-2274. Table 2, steps 1-4. doi:10.1161/CIR.0b013e31826fb946
# Apply the treadmill factor to the weight-adjusted prediction only.
guazzi_note <- "* Treadmill prediction = cycle prediction x 1.11 (Guazzi et al., Circulation 2012, Table 2)"
guazzi_label <- function(mode) ifelse(mode == "Treadmill", "Wasserman/Guazzi 2012*", "Wasserman/Guazzi 2012")
# Sources: vo2_references("guazzi2012")
pred_guazzi2012 <- function(sex, age, weight, height, test_mode) {
  male <- normalize_sex(sex) == "Male"
  ideal <- if (male) 0.79 * height - 60.7 else 0.65 * height - 42.8
  factor <- if (male) 50.72 - 0.372 * age else 22.78 - 0.17 * age
  offset <- if (male) 0 else 43
  cycle <- if (weight <= ideal) {
    ((ideal + weight) / 2 + offset) * factor
  } else {
    (ideal + offset) * factor + 6 * (weight - ideal)
  }
  if (normalize_test_mode(test_mode) == "Treadmill") cycle * 1.11 else cycle
}

# FRIEND 1 | Myers 2017, treadmill. DOI 10.1016/j.pcad.2017.03.002
# Original output: ml/kg/min; converted to ml/min
# ------------------------------------------------------------
# Sources: vo2_references("friend2017_myers")
pred_friend2017_myers <- function(sex, age, weight) {
  sex <- normalize_sex(sex)
  
  weight_lbs <- weight * 2.20462
  gender01   <- if (sex == "Male") 0 else 1
  
  vo2_ml_kg_min <- 79.9 -
    0.39 * age -
    13.7 * gender01 -
    0.127 * weight_lbs
  
  vo2_ml_kg_min * weight
}

# ------------------------------------------------------------
# FRIEND 2 | de Souza e Silva 2018. DOI 10.1177/2047487318763958
# Original output: ml/kg/min; converted to ml/min
# ------------------------------------------------------------
# Sources: vo2_references("friend2018_desouza")
pred_friend2018_desouza <- function(
    sex,
    age,
    weight,
    height,
    test_mode = "Treadmill"
) {
  sex       <- normalize_sex(sex)
  test_mode <- normalize_test_mode(test_mode)
  
  weight_lbs <- weight * 2.20462
  height_in  <- height / 2.54
  
  sex_term  <- if (sex == "Male") 1 else 2
  mode_term <- if (test_mode == "Treadmill") 1 else 2
  
  vo2_ml_kg_min <-
    45.2 -
    0.35 * age -
    10.9 * sex_term -
    0.15 * weight_lbs +
    0.68 * height_in -
    0.46 * mode_term
  
  vo2_ml_kg_min * weight
}

# ------------------------------------------------------------
# FRIEND 3 | Nevill et al. 2019, treadmill, Eq. 6 (p. 520)
# DOI 10.1016/j.pcad.2019.11.011
# Use kg and cm. The published model returns ml/kg/min.
# ------------------------------------------------------------
# Sources: vo2_references("friend2019_nevill")
pred_friend2019_nevill <- function(sex, age, weight, height) {
  female <- as.integer(normalize_sex(sex) == "Female")
  if (!is.finite(age) || !is.finite(weight) || weight <= 0 ||
      !is.finite(height) || height <= 0) return(NA_real_)
  
  vo2_ml_kg_min <- weight^(-0.854) * height^1.44 *
    exp(0.424 - 0.346 * female - 0.011 * age)
  vo2_ml_kg_min * weight
}

# ------------------------------------------------------------
# Santana et al. 2026, treadmill. DOI 10.1093/eurjpc/zwaf045
# Simplified equations from Table 2 (p. 950), both in ml/min.
# Enter actual mass in kg and height in cm. No fat measurement
# or extra multiplication by weight is required.
# ------------------------------------------------------------
# Sources: vo2_references("santana2026_tm")
pred_santana2026_tm <- function(sex, age, weight, height) {
  sex <- normalize_sex(sex)
  if (!is.finite(age) || !is.finite(weight) || weight <= 0 ||
      !is.finite(height) || height <= 0) return(NA_real_)
  
  if (sex == "Male") {
    -911.3 + 4.34 * weight + 26.8 * height - 9.82 * age - 0.23 * age^2
  } else {
    -800.4 + 9.6 * weight + 16.4 * height - 4.01 * age - 0.16 * age^2
  }
}

# NW describes the derivation sample. Keep the patient's actual weight.
# Sources: vo2_references("santana2026_tm_nw")
pred_santana2026_tm_nw <- function(sex, age, weight, height) {
  sex <- normalize_sex(sex)
  if (!is.finite(age) || !is.finite(weight) || weight <= 0 ||
      !is.finite(height) || height <= 0) return(NA_real_)
  
  if (sex == "Male") {
    586.0 + 22.6 * weight + 10.1 * height - 3.43 * age - 0.30 * age^2
  } else {
    -239.1 + 17.6 * weight + 10.2 * height - 2.33 * age - 0.195 * age^2
  }
}

# ------------------------------------------------------------
# Santana et al. 2026, cycle. DOI 10.1136/bmjsem-2025-003127
# Simplified equations on pp. 3-4, in ml/min. The published
# male coefficient for body mass in kg is negative.
# ------------------------------------------------------------
# Sources: vo2_references("santana2026_cycle")
pred_santana2026_cycle <- function(sex, age, weight, height) {
  sex <- normalize_sex(sex)
  if (!is.finite(age) || !is.finite(weight) || weight <= 0 ||
      !is.finite(height) || height <= 0) return(NA_real_)
  
  if (sex == "Male") {
    -1527.8 - 0.76 * weight + 27.4 * height - 10.1 * age - 0.134 * age^2
  } else {
    -388.9 + 3.23 * weight + 12.8 * height - 3.2 * age - 0.119 * age^2
  }
}

# The mode-matched Santana comparison always uses the adjusted model.
# The normal-weight comparison is available independently at any BMI.
santana2026_key <- function(test_mode) {
  if (normalize_test_mode(test_mode) == "Cycle") {
    "santana2026_cycle"
  } else {
    "santana2026_tm"
  }
}

# Sources: vo2_references("santana2026")
pred_santana2026 <- function(sex, age, weight, height, test_mode = "Treadmill") {
  fn <- vo2_new_friend_models[[santana2026_key(test_mode)]]
  fn(sex, age, weight, height)
}

vo2_new_friend_models <- list(
  friend2019_nevill = pred_friend2019_nevill,
  santana2026_tm = pred_santana2026_tm,
  santana2026_tm_nw = pred_santana2026_tm_nw,
  santana2026_cycle = pred_santana2026_cycle
)

# Keep the original names of the first two rows for downstream matching.
vo2_friend_labels <- c(
  friend2017_myers = "FRIEND 2017 Myers",
  friend2018_desouza = "FRIEND 2018 De Souza",
  friend2019_nevill = "FRIEND 2019 Nevill",
  santana2026_tm = "Santana 2026 TM",
  santana2026_tm_nw = "Santana 2026 TM-NW",
  santana2026_cycle = "Santana 2026 Cycle"
)

# One set of checks for individual cases and bulk data. Mode is normalized.
# An age reported in whole years includes that year up to the next birthday.
# For treadmill Santana, use the calculator's adult cutoff of 18 years.
vo2_friend_checks <- function(key, age, weight, height, mode) {
  age_min <- if (startsWith(key, "santana")) 18 else 20
  age_end <- switch(key, friend2018_desouza = 86, friend2019_nevill = Inf, 80)
  range <- if (is.infinite(age_end)) {
    ">=20 years"
  } else {
    sprintf("%d-%d years", age_min, age_end - 1)
  }
  age_ok <- is.finite(age) & age >= age_min & age < age_end
  mode_ok <- switch(key,
                    friend2018_desouza = mode %in% c("Cycle", "Treadmill"),
                    santana2026_cycle = mode == "Cycle",
                    mode == "Treadmill"
  )
  size_ok <- rep(TRUE, length(age))
  size_note <- ""
  reason <- rep("", length(age))
  if (startsWith(key, "santana")) {
    bmi <- round(weight / (height / 100)^2, 10)
    # TM-NW was derived at BMI 18.5-24.9 but serves as a comparator
    # across the full cohort. Flag extrapolation beyond that cohort.
    size_ok <- is.finite(bmi) & bmi >= 18.5 & bmi < 40
    reason <- ifelse(!is.finite(bmi), "BMI unavailable",
                     ifelse(bmi < 18.5, "BMI < 18.5", ifelse(bmi >= 40, "BMI >= 40", "")))
    size_note <- "BMI 18.5 to <40"
    if (key != "santana2026_cycle") {
      size_ok <- size_ok & height >= 150 & height <= 220 &
        weight >= 40 & weight <= 150
      ht <- ifelse(height < 150, "Ht < 150 cm", ifelse(height > 220, "Ht > 220 cm", ""))
      wt <- ifelse(weight < 40, "Wt < 40 kg", ifelse(weight > 150, "Wt > 150 kg", ""))
      for (extra in list(ht, wt)) {
        add <- which(!is.na(extra) & nzchar(extra))
        reason[add] <- ifelse(nzchar(reason[add]), paste(reason[add], extra, sep = ", "), extra[add])
      }
      size_note <- paste0(size_note, ", 150-220 cm, 40-150 kg")
    }
  }
  extrapolated <- if (startsWith(key, "santana"))
    is.finite(bmi) & (bmi < 18.5 | bmi >= 40) else rep(FALSE, length(age))
  list(age_ok = age_ok, mode_ok = mode_ok, size_ok = size_ok,
       bmi_extrapolated = extrapolated,
       age_range = range, size_range = size_note, size_reason = reason)
}


# ------------------------------------------------------------
# Blackie 1989 - adults >55 years, cycle ergometry
#
# Inputs:
#   age    = years
#   height = cm
#   weight = kg
#
# Original output: L/min
# Function output: ml/min
#
# Men:
#   VO2max = 0.0142*height - 0.0494*age +
#            0.00257*weight + 3.015
#
# Women:
#   VO2max = 0.0142*height - 0.0115*age +
#            0.00974*weight - 0.651
# ------------------------------------------------------------
# Sources: vo2_references("blackie1989")
pred_blackie1989 <- function(sex, age, weight, height) {
  sex <- normalize_sex(sex)
  
  if (!is.finite(age)) {
    stop("Age must be finite for Blackie 1989.")
  }
  
  if (age <= 55 || age > 80) {
    warning(
      paste(
        "Blackie 1989 was derived in adults aged 56-80 years;",
        "this prediction is an extrapolation."
      )
    )
  }
  
  if (sex == "Male") {
    vo2_L_min <-
      0.0142 * height -
      0.0494 * age +
      0.00257 * weight +
      3.015
  } else {
    vo2_L_min <-
      0.0142 * height -
      0.0115 * age +
      0.00974 * weight -
      0.651
  }
  
  vo2_L_min * 1000
}


# ------------------------------------------------------------
# Jones 1985 - cycle ergometry
# Pistea et al. Table 1
#
# VO2max (L/min) = 0.046*height - 0.021*age - 0.62*sex - 4.31
# Sex coding: male = 0, female = 1
# Function output: ml/min
# ------------------------------------------------------------
# Sources: vo2_references("jones1985")
pred_jones1985 <- function(sex, age, height) {
  sex <- normalize_sex(sex)
  sex01 <- if (sex == "Male") 0 else 1
  
  vo2_L_min <-
    0.046 * height -
    0.021 * age -
    0.62 * sex01 -
    4.31
  
  vo2_L_min * 1000
}

# ------------------------------------------------------------
# Koch 2009 - SHIP study, cycle ergometry
# Pistea et al. Table 1 implementation for adults >65 years
#
# The Pistea table codes:
#   age >65 years = 5
#   sex: male = 1, female = 2
#   BMI <=25 = 0; BMI >25 = 1
#
# The equation returns ml/kg/min; converted here to ml/min.
# This implementation is intentionally restricted to age >65 because
# Pistea only provides the age-category coding needed for that group.
# ------------------------------------------------------------
# Sources: vo2_references("koch2009_pistea")
pred_koch2009_pistea <- function(sex, age, weight, height) {
  sex <- normalize_sex(sex)
  
  if (!is.finite(age)) {
    stop("Age must be finite for the Koch 2009 / SHIP equation.")
  }
  
  if (age <= 65 || age > 80) {
    warning(
      paste(
        "The current Pistea-table Koch implementation uses the",
        "age >65 category code and is being extrapolated outside",
        "the 66-80-year applicability range."
      )
    )
  }
  
  bmi <- weight / ((height / 100)^2)
  age_code <- 5
  sex_code <- if (sex == "Male") 1 else 2
  bmi_code <- if (bmi <= 25) 0 else 1
  
  vo2_ml_kg_min <-
    47.7565 -
    0.988 * age_code -
    0.2356 * age_code^2 -
    8.8697 * sex_code +
    2.3597 * bmi_code -
    2.0308 * age_code * bmi_code -
    3.7405 * sex_code * bmi_code +
    0.2512 * age_code * sex_code +
    1.3797 * age_code * sex_code * bmi_code
  
  vo2_ml_kg_min * weight
}

# ------------------------------------------------------------
# Hakola 2011 - adults aged 57-78 years, cycle ergometry
# Pistea et al. Table 1
#
# Men:   VO2max = 4.846 - 0.039*age (L/min)
# Women: VO2max = 3.475 - 0.031*age (L/min)
# Function output: ml/min
# ------------------------------------------------------------
# Sources: vo2_references("hakola2011")
pred_hakola2011 <- function(sex, age) {
  sex <- normalize_sex(sex)
  
  if (!is.finite(age) || age < 57 || age > 78) {
    warning(
      "Hakola 2011 was derived in adults aged 57-78 years; prediction is extrapolated."
    )
  }
  
  vo2_L_min <- if (sex == "Male") {
    4.846 - 0.039 * age
  } else {
    3.475 - 0.031 * age
  }
  
  vo2_L_min * 1000
}


# ------------------------------------------------------------
# Gavotto 2023 - pediatric cycle ergometry
# Reference values of aerobic fitness in the contemporary
# paediatric population (Gavotto et al., Eur J Prev Cardiol 2023).
# This is the source article containing the published VO2max Z-score equations.
#
# Derivation/validation age range: 5-18 years.
# Applicable across normal and extreme BMI ranges in the study.
#
# Published Z-score equations:
# Girls:
#   Z = [ln(VO2max) + 2.826 - 1.863*ln(height)
#        - 0.285*ln(BMI)] / 0.146
# Boys:
#   Z = [ln(VO2max) + 4.448 - 2.305*ln(height)
#        - 0.139*ln(BMI)] / 0.142
#
# pred_gavotto2023() returns the expected reference value at Z = 0.
# zscore_gavotto2023() returns the patient measured VO2max Z-score.
# Percent predicted is intentionally not used for this model.
# Inputs: height in cm, weight in kg, VO2 in ml/min.
# ------------------------------------------------------------
# Sources: vo2_references("gavotto2023")
pred_gavotto2023 <- function(sex, weight, height) {
  sex <- normalize_sex(sex)
  
  if (!is.finite(weight) || weight <= 0 || !is.finite(height) || height <= 0) {
    stop("Weight and height must be positive finite values.")
  }
  
  bmi <- weight / ((height / 100)^2)
  
  if (sex == "Male") {
    exp(-4.448 + 2.305 * log(height) + 0.139 * log(bmi))
  } else {
    exp(-2.826 + 1.863 * log(height) + 0.285 * log(bmi))
  }
}

zscore_gavotto2023 <- function(
    sex,
    weight,
    height,
    peak_vo2_ml_min
) {
  sex <- normalize_sex(sex)
  
  if (
    !is.finite(weight) || weight <= 0 ||
    !is.finite(height) || height <= 0 ||
    !is.finite(peak_vo2_ml_min) || peak_vo2_ml_min <= 0
  ) {
    stop("Weight, height, and measured peak VO2 must be positive finite values.")
  }
  
  bmi <- weight / ((height / 100)^2)
  
  if (sex == "Male") {
    (
      log(peak_vo2_ml_min) + 4.448 -
        2.305 * log(height) -
        0.139 * log(bmi)
    ) / 0.142
  } else {
    (
      log(peak_vo2_ml_min) + 2.826 -
        1.863 * log(height) -
        0.285 * log(bmi)
    ) / 0.146
  }
}

# Backward-compatible aliases retained for code written against version 2.3.
pred_gavotto_amedro2023 <- pred_gavotto2023
zscore_gavotto_amedro2023 <- zscore_gavotto2023

# ------------------------------------------------------------
# Burstein 2021 - pediatric ramp cycle ergometry
# Normative values for CPET using ramp cycle ergometry in children
# and adolescents (J Pediatr 2021;229:61-69).
#
# Derivation age range: 6-18 years.
# BMI was restricted to the 5th-95th percentiles in the study.
# Race coding in the published model:
#   White: black = 0, other = 0
#   Black: black = 1, other = 0
#   Other: black = 0, other = 1
#
# Output: predicted peak VO2 in ml/min.
# ------------------------------------------------------------
# Sources: vo2_references("burstein2021")
pred_burstein2021 <- function(sex, age, weight, height, race) {
  sex <- normalize_sex(sex)
  race <- normalize_race(race)
  
  if (
    !is.finite(age) || age <= 0 ||
    !is.finite(weight) || weight <= 0 ||
    !is.finite(height) || height <= 0
  ) {
    stop("Age, weight, and height must be positive finite values.")
  }
  
  bmi <- weight / ((height / 100)^2)
  black <- as.numeric(race == "Black")
  other <- as.numeric(race == "Other")
  
  if (sex == "Male") {
    663.4761 -
      109.0507 * age^2 +
      25.73226 * age^3 -
      6.791189 * age^3 * log(age) +
      96.15952 * bmi -
      187.1794 * black -
      94.15266 * other
  } else {
    -738.0738 +
      43.88493 * age^2 -
      13.26705 * age^2 * log(age) +
      45.71032 * bmi -
      200.6486 * black -
      74.13314 * other
  }
}


# ============================================================
# Common unit checks for the single-test and bulk entry points.
# These screens catch obvious metre and litre entries. They do not infer units.
vo2_check_inputs <- function(age, weight, height, peak = NA_real_) {
  if (length(age) != 1L || !is.finite(age) || age <= 0)
    stop("Age must be positive and in years.")
  if (length(height) != 1L || !is.finite(height) || height < 10)
    stop("Enter height in cm. Check for a value given in metres.")
  if (length(weight) != 1L || !is.finite(weight) || weight <= 0)
    stop("Enter a positive weight in kg.")
  if (length(peak) != 1L || is.nan(peak) ||
      (!is.na(peak) && (!is.finite(peak) || peak < 10)))
    stop("Enter measured peak VO2 in mL/min. Check for a value given in L/min.")
  invisible(TRUE)
}

vo2_primary <- function(age) {
  ifelse(age < 18, "Cooper adaptive", "FRIEND 2018 De Souza")
}

# Blanchard et al. 2018. DOI 10.1249/MSS.0000000000001559
# Tables 2-3, peak VO2 only. Use BMI for age and sex, not adult BMI cutoffs.
# WHO 2007 BMI reference, months 144-216 (last month is an interpolation anchor).
# Derived from the WHO LMS values at z = -2, qnorm(0.85), +2 using
# M * (1 + L*S*z)^(1/L). Interpolate the thresholds for fractional months.
# https://www.who.int/tools/growth-reference-data-for-5to19-years/indicators/bmi-for-age
# No online data or additional packages are needed at runtime.
vo2_bmi_boys <- cbind(
  minus2 = c(
    14.453332, 14.490323, 14.527771, 14.565937, 14.604663, 14.644021,
    14.683827, 14.724394, 14.765613, 14.807192, 14.849210, 14.892031,
    14.934994, 14.978677, 15.022711, 15.066957, 15.111599, 15.156556,
    15.201720, 15.247063, 15.292747, 15.338282, 15.383775, 15.429446,
    15.475184, 15.520715, 15.566069, 15.611407, 15.656792, 15.701887,
    15.746610, 15.791299, 15.835696, 15.879949, 15.923892, 15.967774,
    16.011201, 16.054237, 16.097132, 16.139605, 16.181654, 16.223518,
    16.264959, 16.306137, 16.346651, 16.386903, 16.426651, 16.465895,
    16.504916, 16.543398, 16.581333, 16.618727, 16.655573, 16.692165,
    16.727922, 16.763426, 16.798346, 16.832761, 16.866548, 16.900050,
    16.932789, 16.964898, 16.996804, 17.028082, 17.058816, 17.088736,
    17.118333, 17.147303, 17.175804, 17.203715, 17.231268, 17.258001,
    17.284144
  ),
  p85 = c(
    20.051705, 20.122171, 20.193433, 20.265316, 20.338126, 20.411437,
    20.485537, 20.560288, 20.635552, 20.711483, 20.788195, 20.865045,
    20.942830, 21.020632, 21.099091, 21.177998, 21.257051, 21.336131,
    21.415654, 21.494990, 21.574368, 21.653699, 21.733119, 21.812343,
    21.891229, 21.969969, 22.048584, 22.126739, 22.204479, 22.281951,
    22.359038, 22.435589, 22.511869, 22.587469, 22.662728, 22.737420,
    22.811603, 22.885329, 22.958367, 23.030920, 23.102988, 23.174274,
    23.245072, 23.314972, 23.384679, 23.453486, 23.521687, 23.589284,
    23.656003, 23.722091, 23.787482, 23.852241, 23.916303, 23.979459,
    24.042191, 24.104017, 24.165119, 24.225613, 24.285294, 24.344040,
    24.402477, 24.460102, 24.516906, 24.572898, 24.628253, 24.683211,
    24.737145, 24.790327, 24.842927, 24.894802, 24.945625, 24.996051,
    25.045753
  ),
  plus2 = c(
    23.581117, 23.677382, 23.774369, 23.871265, 23.969119, 24.066711,
    24.164970, 24.263332, 24.361513, 24.460187, 24.559481, 24.657719,
    24.757251, 24.855563, 24.954312, 25.053361, 25.151714, 25.249222,
    25.347002, 25.443789, 25.539845, 25.635460, 25.730911, 25.825339,
    25.918449, 26.011106, 26.103456, 26.194336, 26.284043, 26.373147,
    26.461507, 26.548552, 26.634986, 26.719814, 26.804197, 26.887109,
    26.969136, 27.050582, 27.130422, 27.209530, 27.287906, 27.364697,
    27.440759, 27.515104, 27.589574, 27.662332, 27.734229, 27.805268,
    27.874756, 27.943238, 28.010883, 28.077525, 28.143333, 28.207456,
    28.271434, 28.333734, 28.395057, 28.455543, 28.515069, 28.572786,
    28.630497, 28.687255, 28.742350, 28.796500, 28.849681, 28.902867,
    28.954285, 29.004607, 29.054262, 29.102971, 29.149792, 29.196618,
    29.242504
  )
)

vo2_bmi_girls <- cbind(
  minus2 = c(
    14.390636, 14.435612, 14.480938, 14.526368, 14.572102, 14.617778,
    14.663396, 14.709158, 14.754701, 14.800390, 14.845781, 14.891160,
    14.936161, 14.980852, 15.025421, 15.069790, 15.113471, 15.156916,
    15.200159, 15.242824, 15.284947, 15.326640, 15.367795, 15.408365,
    15.448438, 15.487699, 15.526228, 15.564259, 15.601442, 15.638093,
    15.673941, 15.708905, 15.743227, 15.776351, 15.809077, 15.840527,
    15.871347, 15.901011, 15.930170, 15.958098, 15.985405, 16.011684,
    16.037057, 16.061569, 16.085381, 16.108257, 16.130312, 16.151467,
    16.171601, 16.191290, 16.210005, 16.227905, 16.244942, 16.261211,
    16.276542, 16.291392, 16.305431, 16.318482, 16.330978, 16.342820,
    16.354220, 16.364681, 16.374597, 16.384121, 16.393073, 16.401271,
    16.409236, 16.416735, 16.423792, 16.430511, 16.436738, 16.442843,
    16.448475
  ),
  p85 = c(
    20.929269, 21.012718, 21.096256, 21.180128, 21.263995, 21.347959,
    21.432018, 21.515833, 21.599508, 21.682935, 21.766100, 21.848781,
    21.931079, 22.013051, 22.094387, 22.174967, 22.255263, 22.334773,
    22.413461, 22.491435, 22.568723, 22.644894, 22.720377, 22.794504,
    22.867970, 22.940364, 23.011747, 23.081884, 23.150860, 23.218502,
    23.285011, 23.350325, 23.414098, 23.476850, 23.537766, 23.597542,
    23.655773, 23.713012, 23.768263, 23.822404, 23.874997, 23.926154,
    23.976025, 24.024639, 24.071639, 24.117266, 24.161721, 24.204887,
    24.246616, 24.287025, 24.326027, 24.363857, 24.400481, 24.435965,
    24.470126, 24.502934, 24.534568, 24.565443, 24.594847, 24.623311,
    24.650506, 24.676974, 24.702703, 24.727197, 24.750867, 24.774128,
    24.796387, 24.818025, 24.838990, 24.859484, 24.879272, 24.898261,
    24.917224
  ),
  plus2 = c(
    24.966714, 25.072195, 25.177189, 25.282321, 25.386972, 25.491470,
    25.595810, 25.699371, 25.802482, 25.904802, 26.006521, 26.107158,
    26.207045, 26.306513, 26.404578, 26.501093, 26.597718, 26.692615,
    26.786154, 26.878668, 26.970329, 27.060000, 27.148813, 27.235353,
    27.321207, 27.405607, 27.488904, 27.570060, 27.649795, 27.727425,
    27.803811, 27.878599, 27.951180, 28.022846, 28.091483, 28.159065,
    28.224442, 28.289084, 28.350381, 28.410804, 28.469027, 28.525374,
    28.580165, 28.633581, 28.684444, 28.733793, 28.781730, 28.828116,
    28.872631, 28.915240, 28.956162, 28.995676, 29.033604, 29.070305,
    29.105282, 29.138187, 29.169690, 29.200736, 29.229577, 29.257297,
    29.282918, 29.308262, 29.332587, 29.354999, 29.376437, 29.397831,
    29.417598, 29.436493, 29.454732, 29.472416, 29.489267, 29.504607,
    29.520491
  )
)


blanchard2018_reference <- function(sex, age, weight, height) {
  sex <- normalize_sex(sex)
  empty <- list(expected = NA_real_, sd = NA_real_, corrected_kg = NA_real_,
                bmi85 = NA_real_, bmi_ok = NA, age_ok = FALSE)
  # No pediatric growth-curve extrapolation outside the recruitment ages.
  if (!is.finite(age) || age < 12 || age >= 18) return(empty)
  vo2_check_inputs(age, weight, height)
  tab <- if (sex == "Male") vo2_bmi_boys else vo2_bmi_girls
  month <- (age - 12) * 12
  i <- min(72L, floor(month) + 1L)
  cut <- tab[i, ] + (month - (i - 1)) * (tab[i + 1L, ] - tab[i, ])
  area <- (height / 100)^2
  bmi <- weight / area
  corrected <- min(weight, cut[["p85"]] * area)
  if (sex == "Male") {
    expected <- -0.297 * height^2 + 105.9 * height + 36.6 * corrected - 8660
    sd <- 6.45 * height - 717.1
  } else {
    expected <- -0.244 * height^2 + 86.80 * height + 14.70 * corrected - 6424
    sd <- 2.12 * height - 45.9
  }
  if (sd <= 0 || expected <= 0) expected <- sd <- NA_real_
  list(expected = expected, sd = sd, corrected_kg = corrected,
       bmi85 = cut[["p85"]], bmi_ok = bmi >= cut[["minus2"]] && bmi <= cut[["plus2"]],
       age_ok = TRUE)
}

# Sources: vo2_references("blanchard2018")
pred_blanchard2018 <- function(sex, age, weight, height) {
  blanchard2018_reference(sex, age, weight, height)$expected
}

zscore_blanchard2018 <- function(sex, age, weight, height, peak_vo2_ml_min) {
  vo2_check_inputs(age, weight, height, peak_vo2_ml_min)
  ref <- blanchard2018_reference(sex, age, weight, height)
  (peak_vo2_ml_min - ref$expected) / ref$sd
}

# Amedro et al. 2023, Table 2. DOI 10.1186/s40798-023-00622-3
# Twelve additional pediatric cycle measures. The paper refers back to
# Gavotto for peak VO2. Neither VAT nor oxygen pulse is a second peak VO2.
# Supply named measurements in the units below. VAT is VO2 at VAT in mL/min.
# Use absolute OUES (VO2 in mL/min vs log10 VE), not OUES/kg. The VE/VCO2
# slope ends at RCP when present. Breathing reserve is in percentage points.
# VEqCO2 and VEqO2 are ratios at peak, not the nadir or slope.
vo2_amedro_units <- c(hr_peak = "bpm", rer_peak = "ratio", workload_peak = "W",
                      o2pulse_peak = "mL/beat", vat = "mL/min", vevco2_slope = "slope",
                      oues = "mL/min", vt_peak = "L", rr_peak = "breaths/min",
                      breathing_reserve = "%", veqco2_peak = "ratio", veqo2_peak = "ratio")

# Sources: vo2_references("amedro2023")
amedro2023 <- function(sex, age, weight, height, test_mode, ...) {
  vo2_check_inputs(age, weight, height)
  if (age < 5 || age >= 18 || normalize_test_mode(test_mode) != "Cycle")
    stop("Amedro 2023 is for pediatric cycle tests from age 5 up to the 18th birthday.")
  boy <- normalize_sex(sex) == "Male"
  a <- log(age)
  h <- log(height)
  w <- log(weight)
  # Location and SD on the scale used by each published equation.
  mu <- c(
    hr_peak = 188.1,
    rer_peak = if (boy) -2.01 + 0.475*h - 0.064*w else 0.985 + 0.015*age,
    workload_peak = if (boy) -7.662 + 2.309*h + 0.408*a else -5.951 + 1.947*h + 0.39*a,
    o2pulse_peak = if (boy) -8.04 + 0.15*w + 1.946*h else
      -6.266 + 1.049*w - 0.091*w^2 + 1.147*h,
    vat = if (boy) -1.5616 + 1.5681*h + 0.228*w else 1.603 + 0.7875*h + 0.3824*w,
    vevco2_slope = if (boy) 4.016 - 0.255*a else 3.80 - 0.158*a,
    oues = if (boy) -3.1486 + 2.0259*h + 0.1520*w else 0.4262 + 1.1554*h + 0.3173*w,
    vt_peak = if (boy) -13.4373 + 2.6582*h + 0.0998*w else
      -12.1409 + 2.3285*h + 0.17293*w,
    rr_peak = if (boy) 4.42 - 0.133*w else 73.62 - 0.161*height,
    breathing_reserve = if (boy) 24.31 else 28.70,
    veqco2_peak = 3.421,
    veqo2_peak = if (boy) 3.544 else 3.575
  )
  sd <- if (boy) {
    c(8.9, 0.0769, 0.1713, 0.1458, 0.1714, 0.123, 0.1848, 0.1727,
      0.194, 13.71, 0.1195, 0.1488)
  } else {
    c(8.9, 0.098, 0.1932, 0.1484, 0.1872, 0.1411, 0.1906, 0.17085,
      9.56, 15.48, 0.1195, 0.1602)
  }
  keys <- names(vo2_amedro_units)
  stopifnot(identical(names(mu), keys), length(sd) == length(keys))
  linear <- c("hr_peak", "breathing_reserve", if (!boy) c("rer_peak", "rr_peak"))
  logged <- !keys %in% linear
  observations <- list(...)
  obs <- setNames(rep(NA_real_, length(keys)), keys)
  if (length(observations)) {
    nm <- names(observations)
    if (is.null(nm) || anyDuplicated(nm) || any(!nm %in% keys))
      stop("Supply distinct named measurements from: ", paste(keys, collapse = ", "))
    for (k in nm) {
      val <- observations[[k]]
      if (length(val) != 1L) stop("Supply one value for ", k)
      if (is.na(val)) next
      if (!is.numeric(val) || !is.finite(val) ||
          (k != "breathing_reserve" && val <= 0) ||
          (k %in% c("vat", "oues") && val < 10))
        stop("Check ", k, " in ", vo2_amedro_units[[k]])
      obs[k] <- val
    }
  }
  expected <- mu
  expected[logged] <- exp(mu[logged])
  observed_scale <- obs
  observed_scale[logged] <- log(obs[logged])
  data.frame(Parameter = keys, Units = unname(vo2_amedro_units),
             Expected_Z0 = expected, Measured = obs, Z_score = (observed_scale - mu)/sd,
             row.names = NULL, stringsAsFactors = FALSE)
}

# After running a pediatric cycle case, use amedro_last() for all references,
# or amedro_last(hr_peak = 180, vat = 1100, vevco2_slope = 31) for Z-scores.
amedro_last <- function(...) {
  x <- get0("last_vo2_inputs", envir = .GlobalEnv, inherits = FALSE)
  if (is.null(x)) stop("Run a case first.")
  amedro2023(x$sex, x$age, x$weight_kg, x$height_cm, x$test_mode, ...)
}

# Optional action at the repeat prompt. An empty response skips a parameter.
vo2_read_amedro <- function() {
  panel <- amedro_last()
  cat("\nAMEDRO 2023    Pediatric cycle measurements\n")
  cat("Press Enter to skip any measurement. Use absolute VAT and OUES.\n")
  values <- list()
  for (i in seq_len(nrow(panel))) {
    k <- panel$Parameter[i]
    repeat {
      ans <- trimws(readline(sprintf("%s (%s): ", k, panel$Units[i])))
      if (!nzchar(ans)) break
      value <- suppressWarnings(as.numeric(ans))
      if (is.finite(value) && (k == "breathing_reserve" || value > 0) &&
          (!k %in% c("vat", "oues") || value >= 10)) {
        values[[k]] <- value
        break
      }
      cat("Check the measurement and units, or press Enter to skip.\n")
    }
  }
  panel <- do.call(amedro_last, values)
  assign("last_amedro_results", panel, envir = .GlobalEnv)
  display <- panel
  display$Expected_Z0 <- round(display$Expected_Z0, 3)
  display$Z_score <- round(display$Z_score, 2)
  print(display, row.names = FALSE, right = FALSE)
  cat("\nAmedro results for the current case are in last_amedro_results.\n")
  invisible(panel)
}


# Generic wrapper: predicted + percent predicted
# ============================================================

calc_pred_and_percent <- function(
    equation,
    sex,
    age,
    weight,
    height,
    peak_vo2_ml_min,
    test_mode = "Treadmill",
    race = NA_character_
) {
  vo2_check_inputs(age, weight, height, peak_vo2_ml_min)
  equation <- tolower(trimws(equation))
  # Accept FRIEND 1, FRIEND2, friend_3, etc. as well as the original keys.
  alias <- gsub("[[:space:]_-]", "", equation)
  equation <- switch(alias,
                     blanchard2018 = "blanchard2018",
                     friend1 = "friend2017_myers",
                     friend2 = "friend2018_desouza",
                     friend3 = "friend2019_nevill",
                     santana2026 = santana2026_key(test_mode),
                     equation
  )
  
  if (equation == "blanchard2018" && (age < 12 || age >= 18))
    stop("Blanchard 2018 requires age 12 to <18 years.")
  pred <- switch(
    equation,
    "amedro2023" = stop("Use amedro2023() for other CPET parameters or gavotto2023 for peak VO2."),
    "blanchard2018" = pred_blanchard2018(sex, age, weight, height),
    "cooper_weight" = pred_cooper_weight(sex, weight),
    "cooper_height" = pred_cooper_height(sex, height),
    "cooper_adaptive" = pred_cooper_adaptive(sex, weight, height, test_mode),
    "gavotto2023" = pred_gavotto2023(
      sex, weight, height
    ),
    "gavotto_amedro2023" = pred_gavotto2023(
      sex, weight, height
    ),
    "burstein2021" = pred_burstein2021(
      sex, age, weight, height, race
    ),
    "guazzi2012" = pred_guazzi2012(sex, age, weight, height, test_mode),
    "hansen2001" = pred_hansen2001(sex, age, weight, height),
    "wasserman1999_simplified" = pred_wasserman1999_simplified(
      sex, age, weight
    ),
    "friend2017_myers" = pred_friend2017_myers(sex, age, weight),
    "friend2018_desouza" = pred_friend2018_desouza(
      sex, age, weight, height, test_mode
    ),
    "friend2019_nevill" = pred_friend2019_nevill(sex, age, weight, height),
    "santana2026_tm" = pred_santana2026_tm(sex, age, weight, height),
    "santana2026_tm_nw" = pred_santana2026_tm_nw(sex, age, weight, height),
    "santana2026_cycle" = pred_santana2026_cycle(sex, age, weight, height),
    "blackie1989" = pred_blackie1989(
      sex, age, weight, height
    ),
    "jones1985" = pred_jones1985(
      sex, age, height
    ),
    "koch2009_pistea" = pred_koch2009_pistea(
      sex, age, weight, height
    ),
    "hakola2011" = pred_hakola2011(
      sex, age
    ),
    stop(
      paste(
        "Unknown equation. Use:",
        "cooper_weight, cooper_height, cooper_adaptive, gavotto2023, blanchard2018,",
        "gavotto_amedro2023 (legacy alias),",
        "burstein2021, guazzi2012, hansen2001, wasserman1999_simplified,",
        "friend2017_myers, friend2018_desouza, friend2019_nevill,",
        "santana2026, santana2026_tm, santana2026_tm_nw,",
        "santana2026_cycle, blackie1989,",
        "jones1985, koch2009_pistea, hakola2011"
      )
    )
  )
  
  if (!is.finite(pred) || pred <= 0) {
    stop("Predicted VO2 is non-positive/invalid (check inputs/range).")
  }
  
  is_gavotto <- equation %in% c("gavotto2023", "gavotto_amedro2023")
  is_z <- is_gavotto || equation == "blanchard2018"
  perc <- if (is_z) {
    NA_real_
  } else {
    (peak_vo2_ml_min / pred) * 100
  }
  
  result <- list(
    pred_ml_min = pred,
    percent_pred = perc,
    reference_type = if (is_z) "Expected VO2 at Z = 0" else "Predicted VO2"
  )
  
  if (equation %in% c("cooper_height","cooper_weight","cooper_adaptive")) {
    result$equation <- equation
    result$age_appropriate <- age < 18
    result$mode_appropriate <- normalize_test_mode(test_mode) == "Cycle" || equation == "cooper_adaptive"
    if (equation == "cooper_adaptive") {
      result$variant <- cooper_variant(weight, height)
      result$multiplier <- cooper_factor(result$variant, test_mode)
    }
    result$size_appropriate <- equation != "cooper_height" || height >= 130
    result$overall_applicable <- result$age_appropriate && result$mode_appropriate && result$size_appropriate
  }
  if (equation %in% names(vo2_friend_labels)) {
    check <- vo2_friend_checks(equation, age, weight, height,
                               normalize_test_mode(test_mode))
    result$equation <- equation
    result$age_appropriate <- check$age_ok
    result$mode_appropriate <- check$mode_ok
    result$size_appropriate <- check$size_ok
    result$size_reason <- check$size_reason
    result$bmi_extrapolated <- check$bmi_extrapolated
    if (equation == "santana2026_tm_nw") result$reference_type <- "Normal-weight comparator"
    result$overall_applicable <- check$age_ok && check$mode_ok && check$size_ok
  }
  
  if (equation == "guazzi2012") {
    mode <- normalize_test_mode(test_mode)
    result$equation <- guazzi_label(mode)
    result$mode_appropriate <- TRUE
    result$age_appropriate <- age >= 18
    result$overall_applicable <- age >= 18 && is.finite(pred) && pred > 0
    if (mode == "Treadmill") result$note <- guazzi_note
  }
  if (is_z || equation == "hansen2001") {
    result$mode_appropriate <- normalize_test_mode(test_mode) == "Cycle"
    result$age_appropriate <- if (is_gavotto) age >= 5 && age <= 18 else if (is_z) age >= 12 && age < 18 else age >= 18
    result$size_appropriate <- TRUE
    if (equation == "blanchard2018") {
      b <- blanchard2018_reference(sex, age, weight, height)
      result$size_appropriate <- b$bmi_ok
      result$sd_ml_min <- b$sd
      result$corrected_kg <- b$corrected_kg
      result$bmi85 <- b$bmi85
      result$z_score <- (peak_vo2_ml_min - pred) / b$sd
    } else if (is_gavotto) {
      result$z_score <- if (is.na(peak_vo2_ml_min)) NA_real_ else
        zscore_gavotto2023(sex, weight, height, peak_vo2_ml_min)
    }
    result$overall_applicable <- result$mode_appropriate && result$age_appropriate &&
      result$size_appropriate
    if (is_z) result$impaired_aerobic_fitness <- if (result$overall_applicable)
      result$z_score < -2 else NA
  }
  
  result
}


# ============================================================
# Bulk DF calculator
#
# Adds:
#   - all individual predicted VO2 columns
#   - selected pred_VO2
#   - pred_VO2_equation
#   - perc_pred_VO2 when measured VO2 is available
#   - pred_VO2_* and applicable_* for the six FRIEND comparisons
#   - pred_VO2_santana2026 and pred_VO2_santana2026_equation by test mode
#   - perc_pred_VO2_* for those comparisons if a measurement is supplied
# For compatibility, a blank or missing test mode still defaults to treadmill.
# VO2_test_mode_assumed identifies these rows for review.
#
# Selection:
#   age < 18                      -> Cooper adaptive
#   age >= 18                     -> FRIEND 2018
# ============================================================

add_pred_vo2_columns <- function(
    DF, sex_col = "sex", age_col = "Age", height_col = "height",
    weight_col = "weight", test_mode_col = "test_mode",
    peak_vo2_col = "Peak_VO2_ml_min", race_col = "race",
    amedro_cols = NULL
) {
  DF <- as.data.frame(DF)
  n <- nrow(DF)
  if (missing(age_col) && !"Age" %in% names(DF) && "age" %in% names(DF)) age_col <- "age"
  assert_required_cols(DF, c(sex_col, age_col, height_col, weight_col))
  as_num <- function(x) suppressWarnings(as.numeric(if (is.factor(x)) as.character(x) else x))
  blank <- function(x) is.na(x) | trimws(as.character(x)) == ""
  normalize <- function(x, fun) vapply(seq_len(n), function(i) {
    tryCatch(fun(x[[i]]), error = function(e) NA_character_)
  }, character(1))
  notes <- rep("", n)
  note <- function(mask, msg) {
    idx <- which(mask)
    if (length(idx)) notes[idx] <<- ifelse(notes[idx] == "", msg,
                                           paste(notes[idx], msg, sep = " | "))
  }
  
  sex_input <- DF[[sex_col]]
  # read.csv may convert a female-only column of "F" to logical FALSE.
  # Never silently guess the coding for a column containing TRUE.
  if (is.logical(sex_input) && !any(sex_input, na.rm = TRUE)) {
    note(!is.na(sex_input), "logical FALSE read as F, verify sex")
    sex_input <- ifelse(is.na(sex_input), NA_character_, "F")
  }
  sex <- normalize(sex_input, normalize_sex)
  age <- as_num(DF[[age_col]])
  height <- as_num(DF[[height_col]])
  weight <- as_num(DF[[weight_col]])
  race_raw <- if (race_col %in% names(DF)) DF[[race_col]] else rep(NA_character_, n)
  race <- normalize(race_raw, normalize_race)
  tm <- if (test_mode_col %in% names(DF)) DF[[test_mode_col]] else rep(NA_character_, n)
  mode <- normalize(tm, normalize_test_mode)
  note(is.na(sex), "missing or invalid sex")
  note(!is.finite(age) | age <= 0, "check age in years")
  note(!is.finite(height) | height < 10, "check height in cm")
  note(!is.finite(weight) | weight <= 0, "check weight in kg")
  note(is.na(race) & !blank(race_raw), "unrecognized race, Burstein omitted")
  note(blank(tm), "treadmill assumed")
  note(is.na(mode), "unknown test mode")
  has_peak <- peak_vo2_col %in% names(DF)
  peak <- if (has_peak) as_num(DF[[peak_vo2_col]]) else rep(NA_real_, n)
  bad_peak <- !is.finite(peak) | peak < 10
  if (has_peak) note(bad_peak & !blank(DF[[peak_vo2_col]]), "check peak VO2 in mL/min")
  peak[bad_peak] <- NA_real_
  
  # Compute only rows with valid units and required demographics. Leave failed
  # fields missing on the original row. No imputation or automatic unit conversion.
  age[!is.finite(age) | age <= 0] <- NA_real_
  height[!is.finite(height) | height < 10] <- NA_real_
  weight[!is.finite(weight) | weight <= 0] <- NA_real_
  ok <- !is.na(sex) & is.finite(age) & is.finite(height) & is.finite(weight)
  run <- function(fn, ..., valid = ok) {
    args <- list(...)
    ans <- rep(NA_real_, n)
    idx <- which(valid)
    if (length(idx)) {
      ans[idx] <- suppressWarnings(do.call(mapply, c(list(FUN = fn),
                                                     lapply(args, function(x) x[idx]), list(USE.NAMES = FALSE))))
    }
    ans[!is.finite(ans)] <- NA_real_
    ans
  }
  pct <- function(pred) {
    val <- rep(NA_real_, n)
    keep <- is.finite(pred) & pred > 0 & is.finite(peak)
    val[keep] <- peak[keep] / pred[keep] * 100
    val
  }
  
  DF$weight_lbs <- weight * 2.20462
  DF$height_in <- height / 2.54
  DF$pred_VO2_cooper_weight <- run(pred_cooper_weight, sex, weight)
  DF$pred_VO2_cooper_height <- run(pred_cooper_height, sex, height)
  DF$pred_VO2_cooper_adaptive <- run(pred_cooper_adaptive, sex, weight, height, mode, valid = ok & !is.na(mode))
  DF$cooper_variant <- rep(NA_character_, n)
  idx <- which(ok)
  if (length(idx)) DF$cooper_variant[idx] <- mapply(cooper_variant, weight[idx], height[idx])
  DF$cooper_multiplier <- run(cooper_factor, DF$cooper_variant, mode, valid = ok & !is.na(mode))
  DF$applicable_cooper_adaptive <- ok & age < 18 & is.finite(DF$pred_VO2_cooper_adaptive) & DF$pred_VO2_cooper_adaptive > 0
  DF$expected_VO2_gavotto2023_z0 <- run(pred_gavotto2023, sex, weight, height)
  DF$pred_VO2_gavotto_amedro2023 <- DF$expected_VO2_gavotto2023_z0
  DF$pred_VO2_burstein2021 <- run(pred_burstein2021, sex, age, weight, height, race,
                                  valid = ok & !is.na(race))
  DF$pred_VO2_guazzi2012 <- run(pred_guazzi2012, sex, age, weight, height, mode,
                                valid = ok & !is.na(mode))
  DF$pred_VO2_guazzi2012_equation <- ifelse(is.finite(DF$pred_VO2_guazzi2012), guazzi_label(mode), NA_character_)
  DF$applicable_guazzi2012 <- is.finite(DF$pred_VO2_guazzi2012) & age >= 18 & DF$pred_VO2_guazzi2012 > 0
  if (has_peak) DF$perc_pred_VO2_guazzi2012 <- pct(DF$pred_VO2_guazzi2012)
  DF$pred_VO2_hansen2001 <- run(pred_hansen2001, sex, age, weight, height)
  DF$pred_VO2_wasserman1999_simplified <- run(pred_wasserman1999_simplified, sex, age, weight)
  DF$pred_VO2_friend2017_myers <- run(pred_friend2017_myers, sex, age, weight)
  DF$pred_VO2_friend2018_desouza <- run(pred_friend2018_desouza, sex, age, weight, height,
                                        mode, valid = ok & !is.na(mode))
  DF$pred_VO2_jones1985 <- run(pred_jones1985, sex, age, height)
  DF$pred_VO2_koch2009_pistea <- run(pred_koch2009_pistea, sex, age, weight, height)
  DF$pred_VO2_hakola2011 <- run(pred_hakola2011, sex, age)
  DF$pred_VO2_blackie1989 <- run(pred_blackie1989, sex, age, weight, height)
  
  DF$pred_VO2 <- ifelse(age < 18, DF$pred_VO2_cooper_adaptive, DF$pred_VO2_friend2018_desouza)
  DF$pred_VO2_equation <- vo2_primary(age)
  note(is.finite(DF$pred_VO2) & DF$pred_VO2 <= 0, "nonpositive default prediction")
  DF$pred_VO2[!is.finite(DF$pred_VO2) | DF$pred_VO2 <= 0] <- NA_real_
  if (has_peak) {
    DF$perc_pred_VO2 <- pct(DF$pred_VO2)
    for (key in c("cooper_adaptive","cooper_height","cooper_weight"))
      DF[[paste0("perc_pred_VO2_",key)]] <- pct(DF[[paste0("pred_VO2_",key)]])
    DF$z_VO2_gavotto2023 <- run(zscore_gavotto2023, sex, weight, height, peak,
                                valid = ok & is.finite(peak))
    DF$gavotto2023_impaired_aerobic_fitness <- ifelse(
      ok & age >= 5 & age <= 18 & mode %in% "Cycle", DF$z_VO2_gavotto2023 < -2, NA)
    DF$z_VO2_gavotto_amedro2023 <- DF$z_VO2_gavotto2023
  }
  DF$VO2_test_mode_assumed <- blank(tm)
  for (key in names(vo2_new_friend_models)) {
    DF[[paste0("pred_VO2_", key)]] <- run(vo2_new_friend_models[[key]], sex, age, weight, height)
  }
  for (key in names(vo2_friend_labels)) {
    check <- vo2_friend_checks(key, age, weight, height, mode)
    pred <- DF[[paste0("pred_VO2_", key)]]
    DF[[paste0("applicable_", key)]] <- ok & !is.na(mode) & check$age_ok & check$mode_ok &
      check$size_ok & is.finite(pred) & pred > 0
    if (startsWith(key, "santana"))
      DF[[paste0("bmi_extrapolated_", key)]] <- ok & check$bmi_extrapolated & is.finite(pred) & pred > 0
  }
  cycle <- mode == "Cycle"
  DF$pred_VO2_santana2026_equation <- ifelse(
    cycle, vo2_friend_labels[["santana2026_cycle"]], vo2_friend_labels[["santana2026_tm"]])
  DF$pred_VO2_santana2026 <- ifelse(
    cycle, DF$pred_VO2_santana2026_cycle, DF$pred_VO2_santana2026_tm)
  DF$bmi_extrapolated_santana2026 <- ifelse(
    cycle, DF$bmi_extrapolated_santana2026_cycle, DF$bmi_extrapolated_santana2026_tm)
  DF$applicable_santana2026 <- !is.na(mode) & ifelse(
    cycle, DF$applicable_santana2026_cycle, DF$applicable_santana2026_tm)
  if (has_peak) {
    for (key in c(names(vo2_friend_labels), "santana2026")) {
      DF[[paste0("perc_pred_VO2_", key)]] <- pct(DF[[paste0("pred_VO2_", key)]])
    }
  }
  DF$applicable_gavotto2023 <- ok & age >= 5 & age <= 18 & mode %in% "Cycle"
  DF$applicable_hansen2001 <- ok & age >= 18 & mode %in% "Cycle" & DF$pred_VO2_hansen2001 > 0
  DF$applicable_default <- is.finite(DF$pred_VO2) & (age < 18 | DF$applicable_friend2018_desouza)
  note(ok & age >= 18 & (age < 20 | age >= 86), "default outside reference age")
  
  idx <- which(ok & age >= 12 & age < 18)
  refs <- lapply(idx, function(i) blanchard2018_reference(sex[i], age[i], weight[i], height[i]))
  extract <- function(key, missing = NA_real_) {
    v <- rep(missing, n)
    v[idx] <- vapply(refs, function(x) x[[key]], missing)
    v
  }
  DF$expected_VO2_blanchard2018_z0 <- extract("expected")
  DF$sd_VO2_blanchard2018 <- extract("sd")
  DF$blanchard2018_corrected_kg <- extract("corrected_kg")
  DF$blanchard2018_bmi85 <- extract("bmi85")
  DF$applicable_blanchard2018 <- is.finite(DF$sd_VO2_blanchard2018) &
    mode %in% "Cycle" & extract("bmi_ok", NA)
  if (has_peak) {
    DF$z_VO2_blanchard2018 <- (peak - DF$expected_VO2_blanchard2018_z0) / DF$sd_VO2_blanchard2018
    DF$blanchard2018_impaired_aerobic_fitness <- ifelse(
      DF$applicable_blanchard2018, DF$z_VO2_blanchard2018 < -2, NA)
  }
  
  # Optional named mapping, e.g. amedro_cols = c(hr_peak="HR_peak", vat="VO2_at_VAT").
  if (length(amedro_cols)) {
    keys <- names(amedro_cols)
    if (is.null(keys) || anyDuplicated(keys) || any(!keys %in% names(vo2_amedro_units)))
      stop("Use distinct Amedro keys from names(vo2_amedro_units).")
    assert_required_cols(DF, unname(amedro_cols))
    valid_a <- ok & age >= 5 & age < 18 & mode %in% "Cycle"
    obs <- lapply(keys, function(k) {
      x <- as_num(DF[[amedro_cols[[k]]]])
      invalid <- !is.finite(x) | (k != "breathing_reserve" & x <= 0) |
        (k %in% c("vat", "oues") & x < 10)
      note(valid_a & invalid & !blank(DF[[amedro_cols[[k]]]]), paste("check", k))
      x[invalid] <- NA_real_
      x
    })
    names(obs) <- keys
    arows <- which(valid_a)
    companion <- lapply(arows, function(i) do.call(amedro2023,
                                                   c(list(sex[i], age[i], weight[i], height[i], mode[i]), lapply(obs, "[[", i))))
    for (k in keys) {
      j <- match(k, names(vo2_amedro_units))
      for (f in c("Expected_Z0", "Z_score")) {
        v <- rep(NA_real_, n)
        v[arows] <- vapply(companion, function(x) x[[f]][j], numeric(1))
        prefix <- if (f == "Z_score") "z_" else "expected_"
        DF[[paste0(prefix, k, "_amedro2023")]] <- v
      }
    }
  }
  DF$input_note <- notes
  DF
}

# ============================================================
# All-equation single-patient calculator
# ============================================================

safe_prediction <- function(expr) {
  tryCatch(
    suppressWarnings(as.numeric(expr)),
    error = function(e) NA_real_
  )
}

calculate_all_vo2_predictions <- function(
    sex,
    age,
    height,
    weight,
    peak_vo2_ml_min,
    test_mode = "Treadmill",
    race = NA_character_
) {
  sex <- normalize_sex(sex)
  test_mode <- normalize_test_mode(test_mode)
  vo2_check_inputs(age, weight, height, peak_vo2_ml_min)
  race_norm <- normalize_race(race, allow_missing = TRUE)
  bl <- blanchard2018_reference(sex, age, weight, height)
  
  friend_checks <- lapply(names(vo2_friend_labels), function(key) {
    vo2_friend_checks(key, age, weight, height, test_mode)
  })
  friend_values <- c(
    friend2017_myers = safe_prediction(pred_friend2017_myers(sex, age, weight)),
    friend2018_desouza = safe_prediction(
      pred_friend2018_desouza(sex, age, weight, height, test_mode)
    ),
    vapply(vo2_new_friend_models, function(fn) {
      safe_prediction(fn(sex, age, weight, height))
    }, numeric(1))
  )
  names(friend_values) <- unname(vo2_friend_labels[names(friend_values)])
  
  predictions <- c(
    "Cooper adaptive" = safe_prediction(pred_cooper_adaptive(sex, weight, height, test_mode)),
    "Cooper 1984 height-based" = safe_prediction(pred_cooper_height(sex, height)),
    "Cooper 1984 weight-based" = safe_prediction(pred_cooper_weight(sex, weight)),
    "Gavotto 2023 Z-score" = safe_prediction(
      pred_gavotto2023(sex, weight, height)
    ),
    "Blanchard 2018 Z-score" = unname(bl$expected),
    "Burstein 2021" = if (is.na(race_norm)) {
      NA_real_
    } else {
      safe_prediction(
        pred_burstein2021(sex, age, weight, height, race_norm)
      )
    },
    "Hansen/Wasserman 2001" = safe_prediction(
      pred_hansen2001(sex, age, weight, height)
    ),
    "Wasserman 1999 simplified" = safe_prediction(
      pred_wasserman1999_simplified(sex, age, weight)
    ),
    setNames(safe_prediction(pred_guazzi2012(sex, age, weight, height, test_mode)), guazzi_label(test_mode)),
    friend_values,
    "Blackie 1989" = safe_prediction(
      pred_blackie1989(sex, age, weight, height)
    ),
    "Jones 1985" = safe_prediction(
      pred_jones1985(sex, age, height)
    ),
    "Koch 2009 / SHIP" = safe_prediction(
      pred_koch2009_pistea(sex, age, weight, height)
    ),
    "Hakola 2011" = safe_prediction(
      pred_hakola2011(sex, age)
    )
  )
  
  z_scores <- rep(NA_real_, length(predictions))
  names(z_scores) <- names(predictions)
  z_scores["Gavotto 2023 Z-score"] <- safe_prediction(
    zscore_gavotto2023(
      sex = sex,
      weight = weight,
      height = height,
      peak_vo2_ml_min = peak_vo2_ml_min
    )
  )
  
  z_scores["Blanchard 2018 Z-score"] <- (peak_vo2_ml_min - bl$expected) / bl$sd
  
  age_appropriate <- c(
    rep(age < 18, 3),
    age >= 5 && age <= 18,
    bl$age_ok,
    age >= 6 && age <= 18,
    age >= 18,
    if (sex == "Male") age >= 34 && age <= 74 else age >= 29 && age <= 73,
    age >= 18,
    vapply(friend_checks, function(x) x$age_ok, logical(1)),
    age > 55 && age <= 80,
    age >= 15 && age <= 71,
    age > 65 && age <= 80,
    age >= 57 && age <= 78
  )
  
  mode_appropriate <- c(
    TRUE,                               # Cooper adaptive
    rep(test_mode == "Cycle", 2),       # Original Cooper
    rep(test_mode == "Cycle", 5),       # Gavotto through Wasserman 1999
    TRUE,
    vapply(friend_checks, function(x) x$mode_ok, logical(1)),
    test_mode == "Cycle",
    test_mode == "Cycle",
    test_mode == "Cycle",
    test_mode == "Cycle"
  )
  
  age_range <- c(
    rep("<18 years", 3),
    "5-18 years",
    "12 to <18 years, WHO BMI-for-age Z from -2 to +2",
    "6-18 years; BMI 5th-95th percentile in derivation cohort",
    "Adults; age 30 substituted when younger than 30",
    if (sex == "Male") "34-74 years" else "29-73 years",
    "Adults (>=18), calculator cutoff",
    vapply(friend_checks, function(x) x$age_range, character(1)),
    "56-80 years",
    "15-71 years",
    "66-80 years in this Pistea-table implementation",
    "57-78 years"
  )
  
  # Only apply size checks to equations for which these limits are coded.
  size_appropriate <- rep(TRUE, length(predictions))
  size_range <- rep("", length(predictions))
  is_ch <- names(predictions) == "Cooper 1984 height-based"
  size_appropriate[is_ch] <- height >= 130
  size_range[is_ch] <- "Height >=130 cm"
  is_bl <- names(predictions) == "Blanchard 2018 Z-score"
  size_appropriate[is_bl] <- !bl$age_ok || isTRUE(bl$bmi_ok)
  size_range[is_bl] <- "BMI-for-age Z from -2 to +2"
  friend_rows <- match(vo2_friend_labels, names(predictions))
  size_appropriate[friend_rows] <- vapply(
    friend_checks, function(x) x$size_ok, logical(1)
  )
  size_range[friend_rows] <- vapply(
    friend_checks, function(x) x$size_range, character(1)
  )
  
  input_requirements_met <- rep(TRUE, length(predictions))
  input_requirements_met[names(predictions) == "Burstein 2021"] <-
    !is.na(race_norm)
  
  is_z <- is_bl | names(predictions) == "Gavotto 2023 Z-score"
  
  percent_predicted <- ifelse(
    is.finite(predictions) & predictions > 0 & !is_z,
    peak_vo2_ml_min / predictions * 100,
    NA_real_
  )
  
  impaired_aerobic_fitness <- rep(NA, length(predictions))
  z_ok <- is_z & is.finite(z_scores) & age_appropriate & mode_appropriate & size_appropriate
  impaired_aerobic_fitness[z_ok] <- z_scores[z_ok] < -2
  
  results <- data.frame(
    Equation = names(predictions),
    Predicted_VO2_ml_min = unname(predictions),
    Reference_type = ifelse(
      is_z,
      "Expected VO2 at Z = 0",
      "Predicted VO2"
    ),
    Percent_predicted = percent_predicted,
    Z_score = unname(z_scores),
    Impaired_aerobic_fitness = impaired_aerobic_fitness,
    Interpretation_metric = ifelse(
      is_z,
      "Z-score; impaired if Z < -2",
      "Percent predicted"
    ),
    Age_appropriate = age_appropriate,
    Mode_appropriate = mode_appropriate,
    Input_requirements_met = input_requirements_met,
    Age_range = age_range,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  
  adaptive <- results$Equation == "Cooper adaptive"
  results$Cooper_variant <- ifelse(adaptive, cooper_variant(weight, height), NA_character_)
  results$Cooper_multiplier <- ifelse(adaptive, cooper_factor(cooper_variant(weight, height), test_mode), NA_real_)
  attr(results, "vo2_version") <- "v3.1"
  results$Overall_applicable <-
    results$Age_appropriate &
    results$Mode_appropriate &
    results$Input_requirements_met &
    size_appropriate &
    is.finite(results$Predicted_VO2_ml_min) &
    results$Predicted_VO2_ml_min > 0
  
  results$Size_appropriate <- size_appropriate
  results$Size_range <- size_range
  results$Santana_by_mode <- results$Equation ==
    vo2_friend_labels[[santana2026_key(test_mode)]]
  results$Default_equation <- results$Equation == vo2_primary(age)
  results$BMI_extrapolated <- FALSE
  results$BMI_extrapolated[friend_rows] <- vapply(friend_checks, function(x) x$bmi_extrapolated, logical(1))
  nw <- results$Equation == vo2_friend_labels[["santana2026_tm_nw"]]
  results$Reference_type[nw] <- "Normal-weight comparator"
  results$Status <- ifelse(nw, "Comparator", "Applicable")
  results$Status[z_ok] <- ifelse(impaired_aerobic_fitness[z_ok],
                                 "Applicable | Z < -2", "Applicable | use Z-score")
  results$Status[!mode_appropriate] <- if (test_mode == "Cycle") "Treadmill only" else "Cycle only"
  results$Status[!age_appropriate] <- "Outside age range"
  results$Size_reason <- ""
  results$Size_reason[friend_rows] <- vapply(friend_checks, function(x) x$size_reason, character(1))
  results$Size_reason[is_bl & !size_appropriate] <- "BMI Z outside +/-2"
  for (i in which(!size_appropriate)) {
    results$Status[i] <- paste(c(
      if (!mode_appropriate[i]) if (test_mode == "Cycle") "Treadmill only" else "Cycle only",
      if (!age_appropriate[i]) "Outside age range",
      if (results$BMI_extrapolated[i]) "Extrapolated",
      results$Size_reason[i]), collapse = " | ")
  }
  results$Status[!is.finite(predictions) & age_appropriate] <- "Not calculable"
  results$Size_reason[is_ch & !size_appropriate] <- "Height <130 cm"
  results$Status[is_ch & !size_appropriate] <- "Height <130 cm"
  results$Status[is.finite(predictions) & predictions <= 0] <- "Invalid prediction"
  results$Status[!input_requirements_met] <- "Race required for Burstein 2021"
  results$Status[results$Default_equation & results$Overall_applicable] <- "Default"
  
  results
}

# --- Comparison view -------------------------------------------------------
# grid.record reruns layout calculations when the device is replayed at a
# different size. The header, legend, table and scale are inside the canvas.
# Label the Santana references without list numbers. Keep the original
# Equation values for scripts that join on names or use the batch output.
vo2_display_labels <- function(equations) {
  labels <- as.character(equations)
  names_out <- c(
    friend2017_myers = "FRIEND 1 | Myers 2017",
    friend2018_desouza = "FRIEND 2 | de Souza 2018",
    friend2019_nevill = "FRIEND 3 | Nevill 2019",
    santana2026_tm = "Santana 2026 TM-BC",
    santana2026_tm_nw = "Santana 2026 TM-NW",
    santana2026_cycle = "Santana 2026 Cycle-BC"
  )
  i <- match(labels, vo2_friend_labels[names(names_out)])
  labels[!is.na(i)] <- names_out[i[!is.na(i)]]
  labels
}

# Sort by applicability first, then keep each family together at its first
# visible position. A row retains its own status and color within the family.
vo2_plot_order <- function(equations, group, fits, applicable_only = FALSE) {
  idx <- order(group, seq_along(group))
  if (isTRUE(applicable_only)) idx <- idx[fits[idx]]
  families <- list(
    c("friend2017_myers", "friend2018_desouza", "friend2019_nevill"),
    c("santana2026_tm", "santana2026_tm_nw", "santana2026_cycle")
  )
  for (keys in families) {
    block <- match(vo2_friend_labels[keys], equations)
    block <- block[block %in% idx]
    if (length(block) < 2L) next
    first <- min(match(block, idx))
    idx <- append(idx[!idx %in% block], block, after = first - 1L)
  }
  idx
}

plot_all_vo2_predictions <- function(
    results, measured_vo2_ml_min, patient_age, patient_sex, patient_height_cm,
    patient_weight_kg, test_mode, main = NULL, robust_axis = TRUE,
    axis_upper = NULL, text_scale = getOption("vo2.text_scale", 1),
    applicable_only = FALSE
) {
  if (length(text_scale) != 1L || !is.finite(text_scale) || text_scale <= 0)
    stop("text_scale must be a positive number.")
  if (!is.finite(measured_vo2_ml_min) || measured_vo2_ml_min < 10)
    stop("Check the measured peak VO2 in mL/min.")
  if (patient_age >= 6 && patient_height_cm < 90)
    warning("Check the height in cm. It is unusually low for age.")
  patient_bmi <- patient_weight_kg / (patient_height_cm / 100)^2
  if (!is.finite(patient_bmi) || patient_bmi < 8 || patient_bmi > 60)
    warning("Check height and weight. The calculated BMI is unusual.")
  mode <- normalize_test_mode(test_mode)
  version <- attr(results, "vo2_version", exact = TRUE)
  if (is.null(version)) {
    version <- "Unversioned"
    if (!any(grepl("Guazzi", results$Equation)))
      warning("No Guazzi row in supplied results. Recalculate with rerun_last_vo2() for the latest full comparison.")
  }
  plot_df <- results
  primary <- plot_df$Equation == vo2_primary(patient_age)
  finite <- is.finite(plot_df$Predicted_VO2_ml_min)
  valid <- finite & plot_df$Predicted_VO2_ml_min > 0
  size_ok <- if ("Size_appropriate" %in% names(plot_df)) plot_df$Size_appropriate else TRUE
  age_ok <- plot_df$Age_appropriate
  mode_ok <- plot_df$Mode_appropriate
  fits <- plot_df$Overall_applicable %in% TRUE & valid
  label <- vo2_display_labels(plot_df$Equation)
  label[label == "Blanchard 2018 Z-score"] <- "Blanchard 2018"
  label[label == "Gavotto 2023 Z-score"] <- "Gavotto 2023"
  # The automatic selection rule does not override a failed range check.
  group <- ifelse(fits, ifelse(primary, 1L, 2L),
                  ifelse(!age_ok | !size_ok, 4L, ifelse(!valid, 5L,
                                                        ifelse(!mode_ok, 3L, 5L))))
  why <- c("Default", "Applicable", if (mode == "Cycle") "Treadmill only" else "Cycle only",
           "Age mismatch", "Unavailable")[group]
  why[fits & plot_df$Equation == vo2_friend_labels[["santana2026_tm_nw"]]] <- "Comparator"
  # Keep the specific range problem visible alongside a modality warning.
  for (i in which(!size_ok)) {
    reason <- if ("Size_reason" %in% names(plot_df)) plot_df$Size_reason[i] else "Outside range"
    extra <- c(if (!mode_ok[i]) if (mode == "Cycle") "Treadmill only" else "Cycle only",
               if (!age_ok[i]) "Age",
               if (isTRUE(plot_df$BMI_extrapolated[i]) && valid[i]) "Extrapolated")
    why[i] <- paste(c(if (length(extra)) paste(extra, collapse = " + "), reason), collapse = "\n")
  }
  why[!finite & plot_df$Equation == "Burstein 2021"] <- "Race missing"
  group[!finite & plot_df$Equation == "Burstein 2021"] <- 5L
  why[finite & !valid] <- "Invalid"
  group[finite & !valid] <- 5L
  why[primary & !fits] <- ifelse(!age_ok[primary & !fits], "Default / age", "Default invalid")
  if (patient_age < 18) {
    variant <- cooper_variant(patient_weight_kg, patient_height_cm)
    label[primary] <- paste("Cooper adaptive |", variant)
  }
  plot_df$Plot_label <- label
  plot_df$Plot_group <- group
  plot_df$Plot_status <- why
  idx <- vo2_plot_order(plot_df$Equation, group, fits, applicable_only)
  if (!length(idx)) stop("No applicable equations. Use applicable_only = FALSE to see the reasons.")
  plot_df <- plot_df[idx, , drop = FALSE]
  plot_df$plot_y <- rev(seq_len(nrow(plot_df)))
  prediction_values <- plot_df$Predicted_VO2_ml_min
  positive_predictions <- prediction_values[is.finite(prediction_values) & prediction_values > 0]
  # VO2 cannot be negative, so the displayed axis always begins at zero.
  # A robust upper boundary prevents one extreme equation from compressing
  # all of the clinically relevant values. Off-scale values are retained in
  # labels and shown with arrows at the plot boundary.
  x_min <- 0
  
  if (!is.null(axis_upper)) {
    if (!is.finite(axis_upper) || axis_upper <= measured_vo2_ml_min) {
      stop("axis_upper must be finite and greater than measured VO2.")
    }
    x_max <- axis_upper
  } else if (!robust_axis || length(positive_predictions) < 4) {
    x_max <- max(c(measured_vo2_ml_min, positive_predictions), na.rm = TRUE)
    x_max <- x_max * 1.08
  } else {
    quartiles <- as.numeric(
      stats::quantile(
        positive_predictions,
        probs = c(0.25, 0.75),
        na.rm = TRUE,
        names = FALSE,
        type = 7
      )
    )
    prediction_iqr <- quartiles[2] - quartiles[1]
    
    robust_upper <- if (is.finite(prediction_iqr) && prediction_iqr > 0) {
      quartiles[2] + 1.5 * prediction_iqr
    } else {
      max(positive_predictions, na.rm = TRUE)
    }
    
    minimum_useful_upper <- max(
      measured_vo2_ml_min * 1.35,
      stats::median(positive_predictions, na.rm = TRUE) * 1.35,
      500
    )
    
    x_max <- max(robust_upper, minimum_useful_upper)
    x_max <- min(
      x_max,
      max(c(measured_vo2_ml_min, positive_predictions), na.rm = TRUE)
    )
    x_max <- max(x_max, measured_vo2_ml_min * 1.15, 500)
    x_max <- x_max * 1.05
  }
  
  if (!is.finite(x_max) || x_max <= x_min) {
    x_max <- max(measured_vo2_ml_min * 1.5, 500)
  }
  
  x_span <- x_max - x_min
  
  plot_df$off_left <- plot_df$Predicted_VO2_ml_min < x_min
  plot_df$off_right <- plot_df$Predicted_VO2_ml_min > x_max
  plot_df$display_x <- pmin(
    pmax(plot_df$Predicted_VO2_ml_min, x_min),
    x_max
  )
  payload <- list(version = version, d = plot_df, peak = measured_vo2_ml_min, upper = x_max,
                  mode = mode, sex = normalize_sex(patient_sex), age = patient_age,
                  ht = patient_height_cm, wt = patient_weight_kg, bmi = patient_bmi,
                  main = main, scale = text_scale, only = isTRUE(applicable_only))
  grid::grid.newpage()
  grid::grid.record(draw(payload), list(draw = vo2_draw_comparison, payload = payload))
  invisible(plot_df)
}

vo2_draw_comparison <- function(p) {
  d <- p$d
  n <- nrow(d)
  W <- grid::convertWidth(grid::unit(1, "npc"), "bigpts", valueOnly = TRUE)
  H <- grid::convertHeight(grid::unit(1, "npc"), "bigpts", valueOnly = TRUE)
  if (W <= 1 || H <= 1) return(invisible(NULL))
  gp <- grid::gpar
  u <- function(x) grid::unit(x, "bigpts")
  # All geometry, including font size, is derived from the current device.
  f <- min(H / (max(n, 12) * 1.85 + 10.5), W / 64) * p$scale
  f <- min(f, H / (n * 1.41 + 9), W / 46)
  ink <- "#142E46"
  muted <- "#4D6175"
  blue <- "#1263AD"
  cols <- c("#114D83", "#036856", "#9C4A04", "#52667B", "#645D6D")
  shade <- c("#DEEDFC", "#E1F5EF", "#FFF1DB", "#F0F3F6", "#F3F1F5")
  symbols <- c(18, 16, 17, 1, 4)
  box <- function(x, y, w, h, fill) {
    grid::grid.rect(u(x), u(H-y), u(w), u(h), just = c("left","top"),
                    gp = gp(fill = fill, col = NA))
  }
  line <- function(x0, y0, x1, y1, col, lwd = 1, lty = 1) {
    grid::grid.segments(u(x0), u(H-y0), u(x1), u(H-y1),
                        gp = gp(col = col, lwd = lwd, lty = lty, lineend = "butt"))
  }
  mark <- function(x, y, i, size = 1) {
    grid::grid.points(u(x), u(H-y), pch = symbols[i], size = u(f * size),
                      gp = gp(col = cols[i], lwd = max(0.7, f * 0.115)))
  }
  width <- function(x, fs = f, bold = FALSE) {
    g <- grid::textGrob(x, gp = gp(fontsize = fs, fontface = if (bold) 2 else 1,
                                   fontfamily = "sans"))
    grid::convertWidth(grid::grobWidth(g), "bigpts", valueOnly = TRUE)
  }
  txt <- function(x, y, value, fs = f, color = ink, bold = FALSE,
                  align = "left", maxw = Inf) {
    if (is.finite(maxw)) {
      tw <- width(value, fs, bold)
      if (tw > maxw && tw > 0) fs <- fs * maxw / tw * 0.98
    }
    grid::grid.text(value, x = u(x), y = u(H-y), just = c(align,"centre"),
                    gp = gp(fontsize = fs, col = color, fontface = if (bold) 2 else 1,
                            fontfamily = "sans"))
  }
  num <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
  val <- function(x) format(round(x, 1), scientific = FALSE, trim = TRUE)
  pad <- 1.08*f
  top <- 3.72*f
  banner <- 2.28*f
  head <- top + banner
  start <- head + 2.22*f
  show_guazzi <- any(d$Plot_label == guazzi_label("Treadmill"))
  end <- H - (if (show_guazzi) 3.3 else 2.05)*f
  row <- (end-start)/n
  y <- start + (seq_len(n)-0.5)*row
  g <- d$Plot_group
  xname <- pad
  # Allow for the longer body-composition label on wider devices.
  label_width <- max(vapply(d$Plot_label, width, numeric(1), bold = TRUE))
  xstatus <- max(0.229*W, min(0.302*W, label_width + pad + 0.80*f))
  status_w <- max(vapply(d$Plot_status, width, numeric(1), fs = 0.88*f))
  x0 <- max(0.392*W, xstatus + min(0.25*W, max(7.95*f, status_w + 1.90*f)))
  x1 <- min(0.765*W, W - 13.6*f)
  xref <- W - pad - 6.50*f
  xres <- W - pad
  xpos <- function(v) x0 + (x1-x0) * v / p$upper
  measured <- xpos(p$peak)
  box(0,0,W,H,"white")
  box(0,0,W,top,"#102E49")
  txt(pad, top/2, paste0("Measured peak VO2    ", num(p$peak), " mL/min"),
      1.43*f, "white", TRUE, maxw = W*0.56 - pad)
  heading <- if (is.null(p$main)) paste(p$mode, p$sex, paste(val(p$age), "years"),
                                        sep = "   /   ") else paste(p$main, collapse = " ")
  txt(W-pad, 1.25*f, gsub("[\r\n]+", " ", heading), 1.05*f, "white", TRUE,
      "right", 0.41*W-pad)
  txt(W-pad, 2.56*f, sprintf("%s cm    %s kg    BMI %.1f", val(p$ht), val(p$wt), p$bmi),
      0.95*f, "#D5E7F7", FALSE, "right", 0.41*W-pad)
  
  # Dedicated legend band. Shape and text duplicate color information.
  box(0,top,W,banner,"#F2F6FA")
  labs <- c("Default", "Applicable", "Other mode", "Outside range", "Unavailable", "Measured")
  jset <- if (p$only) c(1,2,6) else 1:6
  sizes <- vapply(labs[jset], width, numeric(1), fs = 0.93*f, bold = TRUE) + 1.42*f
  span <- min(W-2*pad, sum(sizes) + (length(jset)-1)*4*f)
  x <- (W-span)/2
  key_y <- top + banner/2
  for (k in seq_along(jset)) {
    j <- jset[k]
    if (j == 6) {
      line(x + 0.44*f, key_y-0.59*f, x+0.44*f, key_y+0.59*f, blue, 0.19*f, 2)
    } else mark(x+0.44*f, key_y, j, 1.10)
    txt(x+1.24*f, key_y, labs[j], 0.93*f, if (j==6) blue else cols[j], TRUE)
    x <- x + sizes[k] + (span-sum(sizes))/(length(jset)-1)
  }
  line(0,head,W,head,"#CFDBE5",0.08*f)
  hdr <- head+1.14*f
  txt(xname, hdr, "Equation", 0.95*f, ink, TRUE)
  txt(xstatus, hdr, "Status", 0.95*f, ink, TRUE)
  txt((x0+x1)/2, hdr, "Peak VO2 (mL/min)", 0.94*f, ink, TRUE, "center", x1-x0)
  txt(xref, hdr, "Ref. mL/min", 0.9*f, ink, TRUE, "right", xref-x1-0.42*f)
  txt(xres, hdr, "% pred. / Z", 0.91*f, ink, TRUE, "right", xres-xref-0.35*f)
  
  bg <- ifelse(g <= 2, shade[g], ifelse(seq_len(n) %% 2 == 0, "#F6F8FB","white"))
  box(0, y-row/2, W, row, bg)
  box(0, y-row/2, 0.32*f, row, cols[g])
  line(0,start,W,start,"#C7D5E2",0.085*f)
  line(0,end,W,end,"#C7D5E2",0.085*f)
  ticks <- pretty(c(0,p$upper), n = if (x1-x0 > 20*f) 5 else 3)
  ticks <- ticks[ticks >= 0 & ticks <= p$upper]
  tx <- xpos(ticks)
  line(tx, start, tx, end, "#D4DFE9", 0.058*f)
  txt(tx, end+0.87*f, num(ticks), 0.84*f, muted, align = "center")
  line(measured, start, measured, end, blue, max(0.9,0.15*f), 2)
  txt(xname, end+0.87*f, "TM-NW = normal-weight treadmill  |  BC = body composition", 0.78*f,
      muted, maxw = x0 - xname - 1.95*f)
  if (show_guazzi) txt(xname, end+2.22*f, guazzi_note, 0.8*f, ink, maxw = W-2*pad)
  txt(xres, end+0.87*f, paste("Z = standard score  | ", p$version), 0.8*f, muted, align = "right",
      maxw = W-x1-pad-1.95*f)
  
  for (i in seq_len(n)) {
    k <- g[i]
    emph <- k <= 2L
    c0 <- cols[k]
    yc <- y[i]
    ref <- d$Predicted_VO2_ml_min[i]
    good <- is.finite(ref) && ref > 0
    result <- if (!good) "-" else if (is.finite(d$Z_score[i])) {
      sprintf("Z %.2f", d$Z_score[i])
    } else if (is.finite(d$Percent_predicted[i])) {
      sprintf("%.1f%%", d$Percent_predicted[i])
    } else "-"
    txt(xname, yc, d$Plot_label[i], f, if (emph) c0 else ink, emph,
        maxw = xstatus - xname - 0.70*f)
    mark(xstatus+0.4*f, yc, k, 1.0)
    parts <- strsplit(d$Plot_status[i], "\n", fixed = TRUE)[[1]]
    if (length(parts) == 1L && width(parts, 0.90*f) > x0-xstatus-1.78*f &&
        grepl(", ", parts, fixed = TRUE)) {
      parts <- strsplit(sub(", ", "\n", parts, fixed = TRUE), "\n", fixed = TRUE)[[1]]
    }
    status_fs <- if (length(parts) == 1L) 0.92*f else min(0.81*f, row*0.40)
    for (j in seq_along(parts)) {
      txt(xstatus+1.25*f, yc + (j-(length(parts)+1)/2)*row*0.45, parts[j],
          status_fs, c0, emph, maxw = x0-xstatus-1.78*f)
    }
    if (good) {
      x <- xpos(d$display_x[i])
      line(measured, yc, x, yc, if (emph) c0 else "#ADBBC9",
           if (emph) 0.23*f else 0.13*f)
      if (d$off_right[i]) {
        line(x-0.6*f, yc-0.30*f, x, yc, c0, 0.13*f)
        line(x-0.6*f, yc+0.30*f, x, yc, c0, 0.13*f)
      } else mark(x,yc,k, if (emph) 1.23 else 1)
    }
    txt(xref, yc, if (good) num(ref) else "-", f, if (emph) c0 else ink, emph,
        "right", xref-x1-0.4*f)
    txt(xres, yc, result, 1.02*f, c0, TRUE, "right", xres-xref-0.38*f)
  }
  invisible(NULL)
}

print_vo2_prediction_results <- function(results, measured_vo2_ml_min) {
  display <- results
  display$Equation <- vo2_display_labels(display$Equation)
  display$Predicted_VO2_ml_min <- ifelse(
    is.finite(display$Predicted_VO2_ml_min),
    round(display$Predicted_VO2_ml_min, 1),
    NA_real_
  )
  display$Percent_predicted <- ifelse(
    is.finite(display$Percent_predicted),
    round(display$Percent_predicted, 1),
    NA_real_
  )
  if ("Z_score" %in% names(display)) {
    display$Z_score <- ifelse(
      is.finite(display$Z_score),
      round(display$Z_score, 2),
      NA_real_
    )
  }
  
  cat("\nMEASURED PEAK VO2\n")
  cat("-----------------\n")
  cat(sprintf("%.1f ml/min\n\n", measured_vo2_ml_min))
  
  if (any(display$Equation == guazzi_label("Treadmill"))) cat(guazzi_note, "\n")
  cat("ALL PREDICTION EQUATIONS\n")
  cat("------------------------\n")
  print(
    display[, c(
      "Equation",
      "Predicted_VO2_ml_min",
      "Reference_type",
      "Percent_predicted",
      "Z_score",
      "Impaired_aerobic_fitness",
      "Interpretation_metric",
      "Age_appropriate",
      "Mode_appropriate",
      "Status",
      "Age_range"
    )],
    row.names = FALSE,
    right = FALSE
  )
  
  cat("\nPrimary automatic equation under the current rule:\n")
  primary <- if (isTRUE(results$Age_appropriate[
    results$Equation == "Cooper adaptive"
  ])) {
    "Cooper adaptive"
  } else {
    "FRIEND 2018 De Souza"
  }
  cat(sprintf("  %s\n\n", vo2_display_labels(primary)))
}



# ------------------------------------------------------------
# Tibble formatting helper
# ------------------------------------------------------------
as_nice_vo2_tibble <- function(results_df) {
  display <- results_df
  display$Equation <- vo2_display_labels(display$Equation)
  
  display$Predicted_VO2_ml_min <- round(
    as.numeric(display$Predicted_VO2_ml_min),
    0
  )
  display$Percent_predicted <- round(
    as.numeric(display$Percent_predicted),
    1
  )
  display$Z_score <- round(
    as.numeric(display$Z_score),
    2
  )
  
  display <- display[, c(
    "Equation",
    "Predicted_VO2_ml_min",
    "Reference_type",
    "Percent_predicted",
    "Z_score",
    "Impaired_aerobic_fitness",
    "Interpretation_metric",
    "Age_appropriate",
    "Mode_appropriate",
    "Overall_applicable",
    "Age_range",
    "Status"
  ), drop = FALSE]
  
  names(display) <- c(
    "Equation",
    "Reference VO2 (ml/min)",
    "Reference type",
    "Percent predicted",
    "Z-score (when available)",
    "Impaired aerobic fitness",
    "Interpretation metric",
    "Age appropriate",
    "Mode appropriate",
    "Overall appropriate",
    "Derivation age range",
    "Interpretation"
  )
  
  if (requireNamespace("tibble", quietly = TRUE)) {
    tibble::as_tibble(display)
  } else {
    display
  }
}


# ============================================================
# Interactive calculator and repeat-last-input helpers
# ============================================================

read_vo2_inputs_interactive <- function() {
  list(
    sex = normalize_sex(
      readline("Sex used by the reference equations (Male/Female or M/F): ")
    ),
    age = read_num("Age (years): "),
    height_cm = read_num("Height (cm): "),
    weight_kg = read_num("Weight (kg): "),
    race = normalize_race(
      readline(
        "Race for Burstein 2021 (White/Black/Other; blank omits equation): "
      ),
      allow_missing = TRUE
    ),
    test_mode = normalize_test_mode(
      readline("Test mode (Treadmill/Cycle) [default Treadmill]: ")
    ),
    measured_peak_vo2_ml_min = read_num("Measured peak VO2 (ml/min): ")
  )
}

validate_vo2_input_list <- function(inputs) {
  required <- c(
    "sex",
    "age",
    "height_cm",
    "weight_kg",
    "race",
    "test_mode",
    "measured_peak_vo2_ml_min"
  )
  
  missing <- setdiff(required, names(inputs))
  if (length(missing) > 0) {
    stop(
      "Input list is missing: ",
      paste(missing, collapse = ", ")
    )
  }
  
  inputs$sex <- normalize_sex(inputs$sex)
  inputs$test_mode <- normalize_test_mode(inputs$test_mode)
  inputs$race <- normalize_race(inputs$race, allow_missing = TRUE)
  
  numeric_names <- c(
    "age",
    "height_cm",
    "weight_kg",
    "measured_peak_vo2_ml_min"
  )
  
  for (nm in numeric_names) {
    inputs[[nm]] <- suppressWarnings(as.numeric(inputs[[nm]]))
    if (length(inputs[[nm]]) != 1 || !is.finite(inputs[[nm]])) {
      stop(nm, " must be one finite numeric value.")
    }
  }
  
  vo2_check_inputs(inputs$age, inputs$weight_kg, inputs$height_cm,
                   inputs$measured_peak_vo2_ml_min)
  inputs
}

run_vo2_from_inputs <- function(
    inputs,
    robust_axis = TRUE,
    axis_upper = NULL,
    show_plot = TRUE,
    text_scale = getOption("vo2.text_scale", 1),
    applicable_only = FALSE
) {
  inputs <- validate_vo2_input_list(inputs)
  
  all_vo2_results <- calculate_all_vo2_predictions(
    sex = inputs$sex,
    age = inputs$age,
    height = inputs$height_cm,
    weight = inputs$weight_kg,
    peak_vo2_ml_min = inputs$measured_peak_vo2_ml_min,
    test_mode = inputs$test_mode,
    race = inputs$race
  )
  
  console_summary <- data.frame(
    Equation = vo2_display_labels(all_vo2_results$Equation),
    Pred_ml_min = round(all_vo2_results$Predicted_VO2_ml_min, 0),
    Percent_pred = round(all_vo2_results$Percent_predicted, 1),
    Z_score = round(all_vo2_results$Z_score, 2),
    Impaired = ifelse(
      is.na(all_vo2_results$Impaired_aerobic_fitness),
      "",
      ifelse(all_vo2_results$Impaired_aerobic_fitness, "Yes", "No")
    ),
    Metric = all_vo2_results$Interpretation_metric,
    Age_OK = ifelse(all_vo2_results$Age_appropriate, "Yes", "No"),
    Mode_OK = ifelse(all_vo2_results$Mode_appropriate, "Yes", "No"),
    Status = all_vo2_results$Status,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  
  console_summary$Equation <- sub(
    "Koch 2009 / SHIP \\(Pistea implementation\\)",
    "Koch 2009 / SHIP",
    console_summary$Equation
  )
  
  cat("\nMEASURED PEAK VO2\n")
  cat("-----------------\n")
  cat(sprintf("%.1f ml/min\n", inputs$measured_peak_vo2_ml_min))
  
  cat("\nPREDICTION SUMMARY  |  v3.1\n")
  cat("------------------\n")
  cat("FRIEND 1 = Myers | FRIEND 2 = de Souza e Silva | FRIEND 3 = Nevill\n")
  if (any(console_summary$Equation == guazzi_label("Treadmill"))) cat(guazzi_note, "\n")
  cat("TM = treadmill | BC = adjusted for body composition | NW = normal weight\n")
  print(
    console_summary,
    row.names = FALSE,
    right = FALSE,
    max = nrow(console_summary) * ncol(console_summary)
  )
  
  age_reference <- data.frame(
    Equation = vo2_display_labels(all_vo2_results$Equation),
    Age_range = all_vo2_results$Age_range,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  
  age_reference$Equation <- sub(
    "Koch 2009 / SHIP \\(Pistea implementation\\)",
    "Koch 2009 / SHIP",
    age_reference$Equation
  )
  
  cat("\nDERIVATION AGE RANGES\n")
  cat("---------------------\n")
  for (i in seq_len(nrow(age_reference))) {
    cat(sprintf(
      "%-33s %s\n",
      age_reference$Equation[i],
      age_reference$Age_range[i]
    ))
  }
  
  primary_equation <- vo2_primary(inputs$age)
  
  cat("\nPRIMARY AUTOMATIC EQUATION\n")
  cat("--------------------------\n")
  cat(vo2_display_labels(primary_equation), "\n")
  chosen <- all_vo2_results[all_vo2_results$Equation == primary_equation, ]
  if (inputs$age < 18) cat(sprintf("  %s | %s x%s\n", chosen$Cooper_variant,
                                   inputs$test_mode, chosen$Cooper_multiplier))
  if (!isTRUE(chosen$Overall_applicable)) cat("  ", chosen$Status, "\n", sep = "")
  santana <- all_vo2_results[all_vo2_results$Santana_by_mode, ]
  santana$Equation <- vo2_display_labels(santana$Equation)
  cat("\nSANTANA COMPARISON BY TEST MODE\n")
  cat("--------------------------------\n")
  if (is.finite(santana$Percent_predicted)) {
    cat(sprintf("%s | %.1f ml/min | %.1f%% predicted\n", santana$Equation,
                santana$Predicted_VO2_ml_min, santana$Percent_predicted))
  } else {
    cat(santana$Equation, "\n")
  }
  if (!isTRUE(santana$Overall_applicable)) cat("  ", santana$Status, "\n", sep = "")
  
  last_vo2_tibble <- as_nice_vo2_tibble(all_vo2_results)
  last_vo2_tibble_compact <- if (
    requireNamespace("tibble", quietly = TRUE)
  ) {
    tibble::as_tibble(console_summary)
  } else {
    console_summary
  }
  
  if (isTRUE(show_plot)) {
    plot_all_vo2_predictions(
      results = all_vo2_results,
      measured_vo2_ml_min = inputs$measured_peak_vo2_ml_min,
      patient_age = inputs$age,
      patient_sex = inputs$sex,
      patient_height_cm = inputs$height_cm,
      patient_weight_kg = inputs$weight_kg,
      test_mode = inputs$test_mode,
      robust_axis = robust_axis,
      axis_upper = axis_upper,
      text_scale = text_scale, applicable_only = applicable_only
    )
  }
  
  # Keep optional observations tied to the current case on repeated plots.
  if (!identical(get0("last_vo2_inputs", envir = .GlobalEnv, inherits = FALSE), inputs)) {
    assign("last_amedro_results", NULL, envir = .GlobalEnv)
  }
  assign("last_vo2_inputs", inputs, envir = .GlobalEnv)
  assign("last_vo2_results", all_vo2_results, envir = .GlobalEnv)
  assign("last_vo2_tibble", last_vo2_tibble, envir = .GlobalEnv)
  assign("last_vo2_console_summary", console_summary, envir = .GlobalEnv)
  assign("last_vo2_age_reference", age_reference, envir = .GlobalEnv)
  assign(
    "last_vo2_tibble_compact",
    last_vo2_tibble_compact,
    envir = .GlobalEnv
  )
  
  if (inputs$age >= 5 && inputs$age < 18 && inputs$test_mode == "Cycle") {
    cat("\nAmedro 2023 panel    amedro_last()\n")
    cat("Example              amedro_last(hr_peak = 180, vat = 1100, vevco2_slope = 31)\n")
  }
  cat("\nResults are available as: last_vo2_results\n")
  cat("Formatted tibble:         last_vo2_tibble\n")
  cat("Saved inputs:             last_vo2_inputs\n")
  cat("Repeat the same case:     rerun_last_vo2()\n\n")
  
  invisible(all_vo2_results)
}

rerun_last_vo2 <- function(
    robust_axis = TRUE,
    axis_upper = NULL,
    show_plot = TRUE,
    text_scale = getOption("vo2.text_scale", 1),
    applicable_only = FALSE
) {
  if (!exists("last_vo2_inputs", envir = .GlobalEnv, inherits = FALSE)) {
    stop(
      "No prior inputs are stored. Run the interactive calculator once first."
    )
  }
  
  run_vo2_from_inputs(
    inputs = get("last_vo2_inputs", envir = .GlobalEnv),
    robust_axis = robust_axis,
    axis_upper = axis_upper,
    show_plot = show_plot,
    text_scale = text_scale, applicable_only = applicable_only
  )
}

# Regression checks are opt-in and use only local variables.
run_vo2_checks <- function() {
  near <- function(a, b, tol = 0.5) stopifnot(isTRUE(abs(a - b) < tol))
  fails <- function(expr) stopifnot(inherits(try(expr, silent = TRUE), "try-error"))
  
  near(pred_santana2026_cycle("F", 50, 70, 165), 1491.7)
  near(pred_santana2026_cycle("M", 50, 85, 178), 2444.8)
  near(pred_koch2009_pistea("M", 72, 80, 172), 1974.1)
  near(pred_jones1985("M", 72, 172), 2090)
  near(pred_blackie1989("M", 72, 80, 172), 2106.2)
  
  # Guazzi Table 2: both sexes, below/equal/above predicted weight.
  for (sx in c("M", "F")) {
    wt <- if (sx == "M") 81.5 else 74.2  # 180 cm
    base <- if (sx == "M") 81.5 else 117.2
    cf <- if (sx == "M") 32.12 else 14.28  # 50 years
    for (delta in c(-10, 0, 10)) {
      ref <- (base + min(delta, 0)/2)*cf + 6*max(delta, 0)
      near(pred_guazzi2012(sx, 50, wt+delta, 180, "Cycle"), ref)
      near(pred_guazzi2012(sx, 50, wt+delta, 180, "Treadmill"), ref*1.11)
    }
  }
  # 1. Flag a mode mismatch for the unadjusted Hansen formula on treadmill.
  for (m in c("Treadmill", "Cycle")) {
    r <- calculate_all_vo2_predictions("M", 50, 178, 85, 2400, m)
    stopifnot(r$Mode_appropriate[r$Equation == "Hansen/Wasserman 2001"] ==
                (m == "Cycle"))
  }
  
  # 2-4. Batch: "age" column, negative prediction, bad rows, unknown race
  d <- data.frame(sex = c("M", "M", NA, "F"), age = c(5, 50, 40, 12),
                  height = c(100, 178, 170, 150), weight = c(16, 85, 70, 40),
                  race = c("White", "White", "White", "Asian"),
                  Peak_VO2_ml_min = c(600, 2.4, 2000, 1500))
  o <- add_pred_vo2_columns(d)
  stopifnot(nrow(o) == 4,
            o$pred_VO2[1] == 42 * 16 * 1.08, is.finite(o$perc_pred_VO2[1]), o$pred_VO2_cooper_height[1] < 0,
            is.finite(o$pred_VO2[2]), is.na(o$perc_pred_VO2[2]),
            is.na(o$pred_VO2[3]), grepl("sex", o$input_note[3]),
            is.finite(o$pred_VO2[4]), is.na(o$pred_VO2_burstein2021[4]))
  
  f <- add_pred_vo2_columns(data.frame(sex = FALSE, age = 40,
                                       height = 165, weight = 60))
  stopifnot(is.finite(f$pred_VO2))
  
  # 5. Unit errors are rejected
  fails(calc_pred_and_percent("friend2", "M", 50, 85, 178, 2.4))
  fails(calc_pred_and_percent("friend2", "M", 50, 85, 1.78, 2400))
  
  # Blanchard: both sexes, Z scores, weight correction and reference limits.
  near(pred_blanchard2018("M", 15, 60, 170), 2955.7, 1e-6)
  near(pred_blanchard2018("F", 15, 50, 160), 1952.6, 1e-6)
  near(zscore_blanchard2018("M", 15, 60, 170, 2200), -1.9918292, 1e-6)
  near(zscore_blanchard2018("F", 15, 50, 160, 1800), -0.5202864, 1e-6)
  b <- blanchard2018_reference("M", 12, 50, 150)
  near(b$corrected_kg, 20.051705 * 1.5^2, 1e-5)
  stopifnot(b$bmi_ok, !blanchard2018_reference("M", 12, 70, 150)$bmi_ok,
            is.na(pred_blanchard2018("M", 11.99, 50, 150)),
            is.na(pred_blanchard2018("M", 18, 50, 150)))
  r <- calculate_all_vo2_predictions("F", 15, 160, 50, 1800, "C")
  j <- r$Equation == "Blanchard 2018 Z-score"
  stopifnot(nrow(r) == 19L, sum(r$Default_equation) == 1L,
            r$Overall_applicable[j], is.na(r$Percent_predicted[j]))
  z <- calc_pred_and_percent("blanchard2018", "F", 15, 50, 160, 1800, "T")
  stopifnot(!z$overall_applicable, is.na(z$impaired_aerobic_fitness))
  
  near(pred_cooper_adaptive("M", 35, 129, "T"), 42 * 35 * 1.08, 1e-6)
  near(pred_cooper_adaptive("F", 22, 129, "C"), 38 * 22, 1e-6)
  near(pred_cooper_adaptive("M", 30, 130, "C"), 52.8 * 30 - 303, 1e-6)
  near(pred_cooper_adaptive("F", 42.74, 150, "T"), (28.5 * 42.74 + 288) * 1.08, 1e-6)
  near(pred_cooper_adaptive("M", 42.75, 150, "T"), (43.6 * 150 - 4547) * 1.075, 1e-6)
  near(pred_cooper_adaptive("F", 60, 150, "C"), 1537, 1e-6)
  near(pred_cooper_height("F", 150), 1537.2, 1e-6)
  near(pred_cooper_weight("F", 60), 1998.2, 1e-6)
  stopifnot(r$Equation[r$Default_equation] == "Cooper adaptive")
  # Companion: confirm linear and log equations and optional batch fields.
  panel <- amedro2023("F", 15, 55, 165, "C", hr_peak = 188.1, vat = 1200)
  stopifnot(nrow(panel) == 12L, panel$Z_score[1] == 0)
  near(panel$Z_score[panel$Parameter == "vat"], -0.35395, 1e-5)
  fails(amedro2023("M", 13, 55, 165, "T"))
  fails(amedro2023("M", 25, 55, 165, "C"))
  p <- data.frame(sex = "F", age = 15, height = 165, weight = 55,
                  test_mode = c("Cycle", "Treadmill"), HR = 188.1,
                  VAT = 1200, Peak_VO2_ml_min = 1800)
  q <- add_pred_vo2_columns(p, amedro_cols = c(hr_peak = "HR", vat = "VAT"))
  stopifnot(q$z_hr_peak_amedro2023[1] == 0, is.na(q$z_hr_peak_amedro2023[2]),
            q$applicable_blanchard2018[1], !q$applicable_blanchard2018[2])
  near(q$z_vat_amedro2023[1], -0.35395, 1e-5)
  # TM-NW is a comparator within the full cohort BMI range.
  bmi_cases <- data.frame(sex = "M", age = 35, height = 170, test_mode = "Treadmill",
                          weight = c(18.4, 18.5, 25, 35, 39.99, 40, 42) * 1.7^2)
  bc <- add_pred_vo2_columns(bmi_cases)
  outside <- c(TRUE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE)
  stopifnot(identical(bc$bmi_extrapolated_santana2026, outside),
            identical(bc$applicable_santana2026_tm_nw, !outside),
            all(is.finite(bc$pred_VO2_santana2026_tm_nw)))
  # The default stays blue without moving ahead of FRIEND 1. The cycle
  # comparison stays under the treadmill equations in a full view.
  for (mode in c("Treadmill", "Cycle")) {
    view <- calculate_all_vo2_predictions("M", 28, 163.5, 56.7, 1123, mode)
    fit <- view$Overall_applicable
    groups <- ifelse(fit, ifelse(view$Default_equation, 1L, 2L), 3L)
    ids <- vo2_plot_order(view$Equation, groups, fit)
    shown <- view$Equation[ids]
    stopifnot(identical(shown[shown %in% vo2_friend_labels], unname(vo2_friend_labels)),
              groups[ids[2]] == 1L, length(unique(ids)) == nrow(view))
    ids <- vo2_plot_order(view$Equation, groups, fit, TRUE)
    stopifnot(setequal(ids, which(fit)))
  }
  # Ensure every comparison and the separate pediatric panel have sources.
  keys <- c("cooper_adaptive", "cooper_weight", "cooper_height", "gavotto2023", "burstein2021",
            "hansen2001", "wasserman1999_simplified", names(vo2_friend_labels),
            "blackie1989", "jones1985", "koch2009_pistea", "hakola2011",
            "blanchard2018", "guazzi2012", "amedro2023")
  refs <- vo2_references()
  stopifnot(all(keys %in% unlist(strsplit(refs$equations, ", ", fixed = TRUE))),
            all(startsWith(refs$url, "https://")),
            any(grepl("1.11", vo2_references("GUAZZI2012")$implementation, fixed = TRUE)))
  cat("All VO2 calculator checks passed.\n")
  invisible(TRUE)
}


# ============================================================
# Interactive session
# ============================================================

if (interactive() && isTRUE(getOption("vo2.autorun", TRUE))) {
  
  cat("\nAll-Equation Predicted VO2 Calculator v3.1\n")
  cat("====================================\n")
  cat("Enter patient/test information once.\n")
  cat("Afterward, press Enter to rerun the same case,\n")
  cat("type N for a new case, or type Q to finish.\n\n")
  
  use_saved <- FALSE
  
  if (exists("last_vo2_inputs", envir = .GlobalEnv, inherits = FALSE)) {
    choice <- tolower(trimws(readline(
      paste0(
        "Previous inputs are available. Press Enter to reuse them, ",
        "or type N for new inputs: "
      )
    )))
    use_saved <- choice %in% c("", "r", "repeat", "same", "y", "yes")
  }
  
  if (use_saved) {
    current_inputs <- get("last_vo2_inputs", envir = .GlobalEnv)
  } else {
    current_inputs <- read_vo2_inputs_interactive()
  }
  
  repeat {
    run_vo2_from_inputs(current_inputs)
    
    pediatric_cycle <- current_inputs$age >= 5 && current_inputs$age < 18 &&
      normalize_test_mode(current_inputs$test_mode) == "Cycle"
    repeat {
      action <- tolower(trimws(readline(paste0(
        "Enter to repeat, N for new inputs, ",
        if (pediatric_cycle) "A for Amedro, " else "", "Q to finish: "
      ))))
      if (pediatric_cycle && action %in% c("a", "amedro")) {
        vo2_read_amedro()
      } else break
    }
    
    if (action %in% c("q", "quit", "exit")) {
      break
    }
    
    if (action %in% c("n", "new")) {
      cat("\nEnter the new patient/test information.\n\n")
      current_inputs <- read_vo2_inputs_interactive()
    } else {
      current_inputs <- get("last_vo2_inputs", envir = .GlobalEnv)
    }
  }
  
  cat("\nCalculator finished. Run rerun_last_vo2() at any time\n")
  cat("to repeat the most recently entered case.\n\n")
}
