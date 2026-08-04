# ============================================================
# Predicted VO2 (ml/min) and Percent Predicted Calculator
# Version 2.4: correct Gavotto 2023 Z-score interpretation; preserve repeat-last workflow
#
# Equations (all return ml/min unless noted):
#   1) Cooper 1984 (weight-based, children) -> ml/min
#   2) Cooper 1984 (height-based, children) -> ml/min
#   3) Gavotto 2023 (pediatric Z-score model; cycle) -> expected ml/min at Z=0 + patient Z-score
#   4) Burstein 2021 (pediatric age/sex/BMI/race model; cycle) -> ml/min
#   5) Hansen/Wasserman 2001 (textbook clinical ET) -> ml/min
#   6) Wasserman 1999 simplified (Pistea table; cycle) -> ml/min
#   7) FRIEND 2017 (Myers; ml/kg/min -> ml/min)
#   8) FRIEND 2018 (De Souza; ml/kg/min -> ml/min; treadmill/cycle)
#   9) Blackie 1989 (adults >55 years; cycle ergometry) -> ml/min
#  10) Jones 1985 (cycle ergometry) -> ml/min
#  11) Koch 2009 / SHIP (age >65 implementation from Pistea table) -> ml/min
#  12) Hakola 2011 (ages 57-78; cycle ergometry) -> ml/min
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
#   age < 18                         -> Cooper 1984 height-based
#   age >= 18                        -> FRIEND 2018 De Souza
#
# Notes:
#   - Prefer Source() rather than Run in interactive R sessions.
#   - Helper functions + equations are defined first.
#   - Bulk DF calculator provided for reuse.
#   - Interactive prompt runs only when interactive().
#   - Gavotto 2023 is interpreted using a Z-score, not percent predicted.
#   - For Gavotto 2023, impaired aerobic fitness is defined as Z < -2.
# ============================================================


# ============================================================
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
pred_cooper_height <- function(sex, height) {
  sex <- normalize_sex(sex)
  if (sex == "Male") {
    43.6 * height - 4547.1
  } else {
    22.5 * height - 1837.8
  }
}

# ------------------------------------------------------------
# Hansen/Wasserman 2001 - clinical exercise testing
# Output: ml/min (converted from L/min)
# Age floor: 30 y
# ------------------------------------------------------------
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
pred_wasserman1999_simplified <- function(sex, age, weight) {
  sex <- normalize_sex(sex)

  if (sex == "Male") {
    (50.72 - 0.372 * age) * weight
  } else {
    (22.78 - 0.17 * age) * (weight + 43)
  }
}

# ------------------------------------------------------------
# FRIEND 2017 (Myers)
# Original output: ml/kg/min; converted to ml/min
# ------------------------------------------------------------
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
# FRIEND 2018 (De Souza)
# Original output: ml/kg/min; converted to ml/min
# ------------------------------------------------------------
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
  equation <- tolower(trimws(equation))

  pred <- switch(
    equation,
    "cooper_weight" = pred_cooper_weight(sex, weight),
    "cooper_height" = pred_cooper_height(sex, height),
    "gavotto2023" = pred_gavotto2023(
      sex, weight, height
    ),
    "gavotto_amedro2023" = pred_gavotto2023(
      sex, weight, height
    ),
    "burstein2021" = pred_burstein2021(
      sex, age, weight, height, race
    ),
    "hansen2001" = pred_hansen2001(sex, age, weight, height),
    "wasserman1999_simplified" = pred_wasserman1999_simplified(
      sex, age, weight
    ),
    "friend2017_myers" = pred_friend2017_myers(sex, age, weight),
    "friend2018_desouza" = pred_friend2018_desouza(
      sex, age, weight, height, test_mode
    ),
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
        "cooper_weight, cooper_height, gavotto2023,",
        "gavotto_amedro2023 (legacy alias),",
        "burstein2021, hansen2001, wasserman1999_simplified,",
        "friend2017_myers, friend2018_desouza, blackie1989,",
        "jones1985, koch2009_pistea, hakola2011"
      )
    )
  )

  if (!is.finite(pred) || pred <= 0) {
    stop("Predicted VO2 is non-positive/invalid (check inputs/range).")
  }

  is_gavotto <- equation %in% c("gavotto2023", "gavotto_amedro2023")
  perc <- if (is_gavotto) {
    NA_real_
  } else {
    (peak_vo2_ml_min / pred) * 100
  }

  result <- list(
    pred_ml_min = pred,
    percent_pred = perc,
    reference_type = if (is_gavotto) "Expected VO2 at Z = 0" else "Predicted VO2"
  )

  if (is_gavotto) {
    result$z_score <- zscore_gavotto2023(
      sex = sex,
      weight = weight,
      height = height,
      peak_vo2_ml_min = peak_vo2_ml_min
    )
    result$impaired_aerobic_fitness <- is.finite(result$z_score) &&
      result$z_score < -2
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
#
# Selection:
#   age < 18                      -> Cooper 1984 height-based
#   age >= 18                     -> FRIEND 2018
# ============================================================

add_pred_vo2_columns <- function(
  DF,
  sex_col       = "sex",
  age_col       = "Age",
  height_col    = "height",
  weight_col    = "weight",
  test_mode_col = "test_mode",
  peak_vo2_col  = "Peak_VO2_ml_min",
  race_col      = "race"
) {
  DF <- as.data.frame(DF)

  required <- c(sex_col, age_col, height_col, weight_col)
  assert_required_cols(DF, required)

  sex_norm <- vapply(
    DF[[sex_col]],
    normalize_sex,
    character(1)
  )

  race_norm <- if (race_col %in% names(DF)) {
    vapply(
      DF[[race_col]],
      normalize_race,
      character(1),
      allow_missing = TRUE
    )
  } else {
    rep(NA_character_, nrow(DF))
  }

  test_mode_vec <- if (test_mode_col %in% names(DF)) {
    DF[[test_mode_col]]
  } else {
    rep("Treadmill", nrow(DF))
  }

  test_mode_norm <- vapply(
    test_mode_vec,
    normalize_test_mode,
    character(1)
  )

  age    <- as.numeric(DF[[age_col]])
  height <- as.numeric(DF[[height_col]])
  weight <- as.numeric(DF[[weight_col]])

  DF$weight_lbs <- weight * 2.20462
  DF$height_in  <- height / 2.54

  DF$pred_VO2_cooper_weight <- mapply(
    pred_cooper_weight,
    sex_norm,
    weight
  )

  DF$pred_VO2_cooper_height <- mapply(
    pred_cooper_height,
    sex_norm,
    height
  )

  DF$expected_VO2_gavotto2023_z0 <- mapply(
    function(sex_i, weight_i, height_i) {
      safe_prediction(
        pred_gavotto2023(sex_i, weight_i, height_i)
      )
    },
    sex_norm,
    weight,
    height
  )

  # Legacy alias retained for compatibility with earlier versions.
  DF$pred_VO2_gavotto_amedro2023 <- DF$expected_VO2_gavotto2023_z0

  DF$pred_VO2_burstein2021 <- mapply(
    function(sex_i, age_i, weight_i, height_i, race_i) {
      if (is.na(race_i)) return(NA_real_)
      safe_prediction(
        pred_burstein2021(
          sex = sex_i,
          age = age_i,
          weight = weight_i,
          height = height_i,
          race = race_i
        )
      )
    },
    sex_norm,
    age,
    weight,
    height,
    race_norm
  )

  DF$pred_VO2_hansen2001 <- mapply(
    pred_hansen2001,
    sex_norm,
    age,
    weight,
    height
  )

  DF$pred_VO2_wasserman1999_simplified <- mapply(
    pred_wasserman1999_simplified,
    sex_norm,
    age,
    weight
  )

  DF$pred_VO2_friend2017_myers <- mapply(
    pred_friend2017_myers,
    sex_norm,
    age,
    weight
  )

  DF$pred_VO2_friend2018_desouza <- mapply(
    pred_friend2018_desouza,
    sex_norm,
    age,
    weight,
    height,
    test_mode_norm
  )

  DF$pred_VO2_jones1985 <- mapply(
    pred_jones1985,
    sex_norm,
    age,
    height
  )

  # Calculate Koch/SHIP for all finite inputs. Outside ages 66-80,
  # the Pistea age >65 category implementation is retained as an
  # extrapolation and flagged as age-inappropriate in the plot.
  DF$pred_VO2_koch2009_pistea <- mapply(
    function(sex_i, age_i, weight_i, height_i) {
      if (
        any(is.na(c(age_i, weight_i, height_i))) ||
        !is.finite(age_i)
      ) {
        return(NA_real_)
      }

      suppressWarnings(
        pred_koch2009_pistea(
          sex = sex_i,
          age = age_i,
          weight = weight_i,
          height = height_i
        )
      )
    },
    sex_norm,
    age,
    weight,
    height
  )

  DF$pred_VO2_hakola2011 <- mapply(
    function(sex_i, age_i) {
      if (is.na(age_i) || !is.finite(age_i)) {
        return(NA_real_)
      }
      suppressWarnings(pred_hakola2011(sex_i, age_i))
    },
    sex_norm,
    age
  )

  # Calculate Blackie for all finite inputs. Values outside the
  # 56-80-year derivation range are retained as extrapolations and are
  # flagged as age-inappropriate in the single-patient results/plot.
  DF$pred_VO2_blackie1989 <- mapply(
    function(sex_i, age_i, weight_i, height_i) {
      if (
        any(is.na(c(age_i, weight_i, height_i))) ||
        !is.finite(age_i)
      ) {
        return(NA_real_)
      }

      suppressWarnings(
        pred_blackie1989(
          sex = sex_i,
          age = age_i,
          weight = weight_i,
          height = height_i
        )
      )
    },
    sex_norm,
    age,
    weight,
    height
  )

  # Automatic equation-selection logic is intentionally unchanged:
  # age <18  -> Cooper 1984 height-based
  # age >=18 -> FRIEND 2018 De Souza
  DF$pred_VO2 <- ifelse(
    age < 18,
    DF$pred_VO2_cooper_height,
    DF$pred_VO2_friend2018_desouza
  )

  DF$pred_VO2_equation <- ifelse(
    age < 18,
    "Cooper 1984 height-based",
    "FRIEND 2018 De Souza"
  )

  if (peak_vo2_col %in% names(DF)) {
    measured_vo2 <- as.numeric(DF[[peak_vo2_col]])

    DF$perc_pred_VO2 <- (measured_vo2 / DF$pred_VO2) * 100

    DF$z_VO2_gavotto2023 <- mapply(
      function(sex_i, weight_i, height_i, measured_i) {
        safe_prediction(
          zscore_gavotto2023(
            sex = sex_i,
            weight = weight_i,
            height = height_i,
            peak_vo2_ml_min = measured_i
          )
        )
      },
      sex_norm,
      weight,
      height,
      measured_vo2
    )

    DF$gavotto2023_impaired_aerobic_fitness <- ifelse(
      is.finite(DF$z_VO2_gavotto2023),
      DF$z_VO2_gavotto2023 < -2,
      NA
    )

    # Legacy alias retained for compatibility with earlier versions.
    DF$z_VO2_gavotto_amedro2023 <- DF$z_VO2_gavotto2023
  }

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
  race_norm <- normalize_race(race, allow_missing = TRUE)

  predictions <- c(
    "Cooper 1984 weight-based" = safe_prediction(
      pred_cooper_weight(sex, weight)
    ),
    "Cooper 1984 height-based" = safe_prediction(
      pred_cooper_height(sex, height)
    ),
    "Gavotto 2023 Z-score" = safe_prediction(
      pred_gavotto2023(sex, weight, height)
    ),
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
    "FRIEND 2017 Myers" = safe_prediction(
      pred_friend2017_myers(sex, age, weight)
    ),
    "FRIEND 2018 De Souza" = safe_prediction(
      pred_friend2018_desouza(sex, age, weight, height, test_mode)
    ),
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

  age_appropriate <- c(
    age < 18,
    age < 18,
    age >= 5 && age <= 18,
    age >= 6 && age <= 18,
    age >= 18,
    if (sex == "Male") age >= 34 && age <= 74 else age >= 29 && age <= 73,
    age >= 18,
    age >= 18,
    age > 55 && age <= 80,
    age >= 15 && age <= 71,
    age > 65 && age <= 80,
    age >= 57 && age <= 78
  )

  mode_appropriate <- c(
    TRUE,
    TRUE,
    test_mode == "Cycle",
    test_mode == "Cycle",
    TRUE,
    test_mode == "Cycle",
    TRUE,
    TRUE,
    test_mode == "Cycle",
    test_mode == "Cycle",
    test_mode == "Cycle",
    test_mode == "Cycle"
  )

  age_range <- c(
    "<18 years",
    "<18 years",
    "5-18 years",
    "6-18 years; BMI 5th-95th percentile in derivation cohort",
    "Adults; age 30 substituted when younger than 30",
    if (sex == "Male") "34-74 years" else "29-73 years",
    ">=18 years",
    ">=18 years",
    "56-80 years",
    "15-71 years",
    "66-80 years in this Pistea-table implementation",
    "57-78 years"
  )

  input_requirements_met <- rep(TRUE, length(predictions))
  input_requirements_met[names(predictions) == "Burstein 2021"] <-
    !is.na(race_norm)

  is_gavotto <- names(predictions) == "Gavotto 2023 Z-score"

  percent_predicted <- ifelse(
    is.finite(predictions) & predictions > 0 & !is_gavotto,
    peak_vo2_ml_min / predictions * 100,
    NA_real_
  )

  impaired_aerobic_fitness <- rep(NA, length(predictions))
  impaired_aerobic_fitness[is_gavotto & is.finite(z_scores)] <-
    z_scores[is_gavotto & is.finite(z_scores)] < -2

  results <- data.frame(
    Equation = names(predictions),
    Predicted_VO2_ml_min = unname(predictions),
    Reference_type = ifelse(
      is_gavotto,
      "Expected VO2 at Z = 0",
      "Predicted VO2"
    ),
    Percent_predicted = percent_predicted,
    Z_score = unname(z_scores),
    Impaired_aerobic_fitness = impaired_aerobic_fitness,
    Interpretation_metric = ifelse(
      is_gavotto,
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

  results$Overall_applicable <-
    results$Age_appropriate &
    results$Mode_appropriate &
    results$Input_requirements_met &
    is.finite(results$Predicted_VO2_ml_min) &
    results$Predicted_VO2_ml_min > 0

  results$Status <- ifelse(
    !results$Input_requirements_met,
    "Race required for Burstein 2021 (White/Black/Other)",
    ifelse(
      !is.finite(results$Predicted_VO2_ml_min),
      "Not calculable with entered inputs",
      ifelse(
        results$Predicted_VO2_ml_min <= 0,
        "Invalid non-positive prediction",
        ifelse(
          results$Age_appropriate,
          ifelse(
            results$Mode_appropriate,
            "Age appropriate",
            "Age appropriate; mode differs"
          ),
          "Outside derivation age range; extrapolated"
        )
      )
    )
  )

  gavotto_ok <- results$Equation == "Gavotto 2023 Z-score" &
    results$Age_appropriate &
    results$Mode_appropriate &
    results$Input_requirements_met &
    is.finite(results$Z_score)

  results$Status[gavotto_ok] <- ifelse(
    results$Impaired_aerobic_fitness[gavotto_ok],
    "Age appropriate; Z < -2 indicates impaired aerobic fitness",
    "Age appropriate; interpret using Z-score (impaired if Z < -2)"
  )

  results
}

plot_all_vo2_predictions <- function(
  results,
  measured_vo2_ml_min,
  patient_age,
  patient_sex,
  patient_height_cm,
  patient_weight_kg,
  test_mode,
  main = NULL,
  robust_axis = TRUE,
  axis_upper = NULL
) {
  keep <- is.finite(results$Predicted_VO2_ml_min)

  if (!all(keep)) {
    missing_equations <- results$Equation[!keep]
    warning(
      paste(
        "The following equations could not be plotted because their",
        "predictions were non-finite:",
        paste(missing_equations, collapse = ", ")
      )
    )
  }

  plot_df <- results[keep, , drop = FALSE]

  if (nrow(plot_df) == 0) {
    stop("No finite predicted VO2 values are available to plot.")
  }

  if (!is.finite(measured_vo2_ml_min) || measured_vo2_ml_min <= 0) {
    stop("Measured peak VO2 must be a positive finite value.")
  }

  # Plausibility checks do not block unusual but potentially real patients.
  # They are intended to catch unit errors and missing leading digits.
  if (
    is.finite(patient_age) && patient_age >= 6 &&
    is.finite(patient_height_cm) && patient_height_cm < 90
  ) {
    warning(
      sprintf(
        paste0(
          "Height %.1f cm is unusually low for age %.1f years. ",
          "Check the units or a missing leading digit."
        ),
        patient_height_cm,
        patient_age
      )
    )
  }

  patient_bmi <- patient_weight_kg / ((patient_height_cm / 100)^2)
  if (is.finite(patient_bmi) && (patient_bmi < 8 || patient_bmi > 60)) {
    warning(
      sprintf(
        paste0(
          "Calculated BMI is %.1f kg/m^2, which is outside the usual ",
          "derivation range for these equations. Check height and weight."
        ),
        patient_bmi
      )
    )
  }

  if (is.null(main)) {
    main <- sprintf(
      paste0(
        "Peak VO2 Reference-Equation Comparison\n",
        "Age %.1f years | %s ergometry\n",
        "%s | Height %.1f cm | Weight %.1f kg"
      ),
      patient_age,
      test_mode,
      patient_sex,
      patient_height_cm,
      patient_weight_kg
    )
  }

  # Keep the calculator order, but plot from bottom to top so the first
  # equation appears at the top of the figure.
  plot_df$plot_y <- rev(seq_len(nrow(plot_df)))

  age_ok <- plot_df$Age_appropriate
  mode_ok <- plot_df$Mode_appropriate

  point_colors <- ifelse(age_ok, "#C00000", "#F3B3B3")
  point_pch <- ifelse(!age_ok, 1, ifelse(mode_ok, 19, 17))

  prediction_values <- plot_df$Predicted_VO2_ml_min
  positive_predictions <- prediction_values[
    is.finite(prediction_values) & prediction_values > 0
  ]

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
  boundary_pad <- 0.012 * x_span

  plot_df$off_left <- plot_df$Predicted_VO2_ml_min < x_min
  plot_df$off_right <- plot_df$Predicted_VO2_ml_min > x_max
  plot_df$display_x <- pmin(
    pmax(plot_df$Predicted_VO2_ml_min, x_min),
    x_max
  )

  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par), add = TRUE)
  par(
    mar = c(5.2, 12.5, 5.0, 2.0) + 0.1,
    xaxs = "i",
    yaxs = "i"
  )

  plot(
    NA,
    xlim = c(x_min, x_max),
    ylim = c(0.45, nrow(plot_df) + 0.75),
    xlab = "Peak VO2 (ml/min)",
    ylab = "",
    yaxt = "n",
    main = main,
    bty = "o",
    las = 1
  )

  abline(h = plot_df$plot_y, col = "grey92", lwd = 1)
  abline(
    v = measured_vo2_ml_min,
    col = "black",
    lty = 3,
    lwd = 1.4
  )

  # Segments stop at the visible plotting boundary rather than extending
  # to an extreme or physiologically invalid value.
  segments(
    x0 = measured_vo2_ml_min,
    y0 = plot_df$plot_y,
    x1 = plot_df$display_x,
    y1 = plot_df$plot_y,
    col = ifelse(age_ok, "#D9A0A0", "#F1DADA"),
    lwd = 2
  )

  points(
    plot_df$display_x,
    plot_df$plot_y,
    pch = point_pch,
    cex = ifelse(age_ok, 1.35, 1.20),
    lwd = ifelse(age_ok, 1.2, 1.6),
    col = point_colors
  )

  # Boundary arrows show predictions that are outside the displayed range.
  arrow_length <- 0.035 * x_span

  if (any(plot_df$off_left)) {
    arrows(
      x0 = x_min + arrow_length,
      y0 = plot_df$plot_y[plot_df$off_left],
      x1 = x_min + boundary_pad,
      y1 = plot_df$plot_y[plot_df$off_left],
      length = 0.08,
      angle = 25,
      code = 2,
      col = point_colors[plot_df$off_left],
      lwd = 1.4
    )
  }

  if (any(plot_df$off_right)) {
    arrows(
      x0 = x_max - arrow_length,
      y0 = plot_df$plot_y[plot_df$off_right],
      x1 = x_max - boundary_pad,
      y1 = plot_df$plot_y[plot_df$off_right],
      length = 0.08,
      angle = 25,
      code = 2,
      col = point_colors[plot_df$off_right],
      lwd = 1.4
    )
  }

  points(
    measured_vo2_ml_min,
    nrow(plot_df) + 0.48,
    pch = 4,
    cex = 1.55,
    lwd = 2.3,
    col = "black",
    xpd = NA
  )

  measured_label_pos <- if (
    measured_vo2_ml_min <= x_min + 0.78 * x_span
  ) 4 else 2

  text(
    measured_vo2_ml_min,
    nrow(plot_df) + 0.48,
    labels = sprintf("Measured: %.0f ml/min", measured_vo2_ml_min),
    pos = measured_label_pos,
    offset = 0.55,
    cex = 0.82,
    font = 2,
    col = "black",
    xpd = FALSE
  )

  axis(
    2,
    at = plot_df$plot_y,
    labels = plot_df$Equation,
    las = 1,
    tick = FALSE,
    cex.axis = 0.82,
    line = -0.4
  )

  z_suffix <- if ("Z_score" %in% names(plot_df)) {
    ifelse(
      is.finite(plot_df$Z_score),
      sprintf("  |  Z %.2f", plot_df$Z_score),
      ""
    )
  } else {
    rep("", nrow(plot_df))
  }

  value_labels <- ifelse(
    plot_df$Predicted_VO2_ml_min <= 0,
    sprintf(
      "%.0f ml/min  |  invalid prediction%s",
      plot_df$Predicted_VO2_ml_min,
      z_suffix
    ),
    ifelse(
      is.finite(plot_df$Percent_predicted),
      paste0(
        sprintf(
          "%.0f ml/min  |  %.0f%% predicted",
          plot_df$Predicted_VO2_ml_min,
          plot_df$Percent_predicted
        ),
        z_suffix
      ),
      paste0(
        sprintf("%.0f ml/min", plot_df$Predicted_VO2_ml_min),
        z_suffix
      )
    )
  )

  is_gavotto_plot <- plot_df$Equation == "Gavotto 2023 Z-score"
  gavotto_label_ok <- is_gavotto_plot &
    is.finite(plot_df$Predicted_VO2_ml_min) &
    is.finite(plot_df$Z_score)

  value_labels[gavotto_label_ok] <- sprintf(
    "Expected at Z=0: %.0f ml/min  |  Patient Z %.2f",
    plot_df$Predicted_VO2_ml_min[gavotto_label_ok],
    plot_df$Z_score[gavotto_label_ok]
  )

  value_labels <- ifelse(
    plot_df$off_left | plot_df$off_right,
    paste0(value_labels, "  |  off scale"),
    value_labels
  )

  # Put every value label slightly below its horizontal comparison line.
  # Labels are aligned inward near the plot boundaries so long off-scale
  # annotations remain inside the plotting region and do not cover the line.
  label_side <- ifelse(
    plot_df$off_left,
    "right",
    ifelse(
      plot_df$off_right,
      "left",
      ifelse(
        plot_df$display_x > x_min + 0.72 * x_span,
        "left",
        "right"
      )
    )
  )

  label_gap_x <- max(12, 0.010 * x_span)
  label_drop_y <- 0.16
  label_y <- plot_df$plot_y - label_drop_y

  label_anchor_x <- ifelse(
    label_side == "right",
    plot_df$display_x + label_gap_x,
    plot_df$display_x - label_gap_x
  )

  # Keep off-scale labels comfortably inside the border.
  label_anchor_x[plot_df$off_left] <-
    x_min + max(2 * boundary_pad, label_gap_x)
  label_anchor_x[plot_df$off_right] <-
    x_max - max(2 * boundary_pad, label_gap_x)

  right_labels <- label_side == "right"
  left_labels <- label_side == "left"
  label_colors <- ifelse(age_ok, "#8B0000", "#C98F8F")

  if (any(right_labels)) {
    text(
      x = label_anchor_x[right_labels],
      y = label_y[right_labels],
      labels = value_labels[right_labels],
      adj = c(0, 0.5),
      cex = 0.73,
      col = label_colors[right_labels],
      xpd = FALSE
    )
  }

  if (any(left_labels)) {
    text(
      x = label_anchor_x[left_labels],
      y = label_y[left_labels],
      labels = value_labels[left_labels],
      adj = c(1, 0.5),
      cex = 0.73,
      col = label_colors[left_labels],
      xpd = FALSE
    )
  }

  legend(
    bg = "white",
    box.col = "black",
    bty = "o",
    "bottomright",
    inset = c(0.01, 0.01),
    legend = c(
      "Age and mode appropriate",
      "Age appropriate; mode differs",
      "Outside derivation age range",
      "Measured VO2"
    ),
    pch = c(19, 17, 1, 4),
    col = c("#C00000", "#C00000", "#F3B3B3", "black"),
    pt.cex = c(1.1, 1.1, 1.1, 1.2),
    pt.lwd = c(1, 1, 1.5, 2),
    cex = 0.74
  )

  mtext(
    paste0(
      "The x-axis uses a robust range. Boundary arrows identify off-scale ",
      "predictions; labels retain their actual values."
    ),
    side = 1,
    line = 3.7,
    cex = 0.68,
    col = "grey35"
  )

  invisible(plot_df)
}

print_vo2_prediction_results <- function(results, measured_vo2_ml_min) {
  display <- results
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
    results$Equation == "Cooper 1984 height-based"
  ])) {
    "Cooper 1984 height-based"
  } else {
    "FRIEND 2018 De Souza"
  }
  cat(sprintf("  %s\n\n", primary))
}



# ------------------------------------------------------------
# Tibble formatting helper
# ------------------------------------------------------------
as_nice_vo2_tibble <- function(results_df) {
  display <- results_df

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

  inputs
}

run_vo2_from_inputs <- function(
  inputs,
  robust_axis = TRUE,
  axis_upper = NULL,
  show_plot = TRUE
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
    Equation = all_vo2_results$Equation,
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

  console_summary$Status <- ifelse(
    console_summary$Status == "Outside derivation age range; extrapolated",
    "Outside age range",
    ifelse(
      grepl("^Not calculable", console_summary$Status),
      "Not calculable",
      console_summary$Status
    )
  )

  cat("\nMEASURED PEAK VO2\n")
  cat("-----------------\n")
  cat(sprintf("%.1f ml/min\n", inputs$measured_peak_vo2_ml_min))

  cat("\nPREDICTION SUMMARY\n")
  cat("------------------\n")
  print(
    console_summary,
    row.names = FALSE,
    right = FALSE,
    max = nrow(console_summary)
  )

  age_reference <- data.frame(
    Equation = all_vo2_results$Equation,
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
      "%-29s %s\n",
      age_reference$Equation[i],
      age_reference$Age_range[i]
    ))
  }

  primary_equation <- if (inputs$age < 18) {
    "Cooper 1984 height-based"
  } else {
    "FRIEND 2018 De Souza"
  }

  cat("\nPRIMARY AUTOMATIC EQUATION\n")
  cat("--------------------------\n")
  cat(primary_equation, "\n")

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
      axis_upper = axis_upper
    )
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

  cat("\nResults are available as: last_vo2_results\n")
  cat("Formatted tibble:         last_vo2_tibble\n")
  cat("Saved inputs:             last_vo2_inputs\n")
  cat("Repeat the same case:     rerun_last_vo2()\n\n")

  invisible(all_vo2_results)
}

rerun_last_vo2 <- function(
  robust_axis = TRUE,
  axis_upper = NULL,
  show_plot = TRUE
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
    show_plot = show_plot
  )
}


# ============================================================
# Interactive session
# ============================================================

if (interactive()) {

  cat("\nAll-Equation Predicted VO2 Calculator\n")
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

    action <- tolower(trimws(readline(
      paste0(
        "Press Enter to run again with the same inputs, ",
        "N for new inputs, or Q to finish: "
      )
    )))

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
