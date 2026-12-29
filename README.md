# Predicted peak VO₂ reference equations for CPET

Compare measured peak oxygen uptake with **19 peak VO₂ comparisons** for cardiopulmonary exercise testing (CPET). The R calculator reports absolute VO₂ in **mL/min**, shows percent predicted or a Z-score, and flags which comparisons fit the recorded test.

**Version 3.1** uses **Cooper adaptive** for patients younger than 18 and **FRIEND 2** from age 18 onward. The two original Cooper equations remain available as separate cycle comparisons. The lower-right corner of the plot shows the version.

## Quick start

Save `Percent_predicted_VO2_equations_v3.1.R` in your working directory. The calculator uses standard R packages, including `grid` for plotting. The optional `tibble` package formats summary tables.

### Interactive use

Open the script in RStudio and click **Source** to load the entire file. Enter the test data or press **Enter** to reuse saved inputs. After a case, press **Enter** to repeat, **N** for a new case or **Q** to exit. For eligible pediatric cycle tests, **A** opens the Amedro panel.

After exiting, use `rerun_last_vo2(text_scale = 1.15)` for larger text or `rerun_last_vo2(applicable_only = TRUE)` to display only applicable rows. When switching versions, source the new file and reuse the inputs to recalculate the results. An old plot or saved results table will still reflect the earlier calculations.

### Scripted use

The following examples use synthetic data. Run them in order from the directory containing the script.

```r
options(vo2.autorun = FALSE)
source("Percent_predicted_VO2_equations_v3.1.R")
run_vo2_checks()

case <- list(
  sex = "F", age = 35, height_cm = 165, weight_kg = 86,
  test_mode = "Treadmill", measured_peak_vo2_ml_min = 1850,
  race = NA_character_
)
run_vo2_from_inputs(case)
last_vo2_results[, c("Equation", "Predicted_VO2_ml_min",
                     "Percent_predicted", "Z_score", "Status")]
```

`run_vo2_from_inputs()` prints the summary, draws the plot and saves the case in the current R session. It also creates `last_vo2_inputs`, `last_vo2_tibble`, `last_vo2_console_summary`, `last_vo2_age_reference` and `last_vo2_tibble_compact`. To restore interactive prompts on the next source, set `options(vo2.autorun = TRUE)`.

## Inputs and units

| Batch column | Expected value | Notes |
|---|---|---|
| `sex` | `M`, `F`, `Male` or `Female` | Case-insensitive |
| `Age` or `age` | Years | Use decimal years when available |
| `height` | cm | Enter standing height |
| `weight` | kg | Enter measured body weight |
| `test_mode` | `Treadmill` or `Cycle` | A missing or blank batch mode defaults to treadmill and is flagged |
| `Peak_VO2_ml_min` | mL/min | Optional in batch mode. Convert mL/kg/min to mL/min by multiplying by weight in kg |
| `race` | `White`, `Black` or `Other` | Used only by Burstein. Leave missing if unknown |

The list passed to `run_vo2_from_inputs()` uses the field names in the quick start. For equation functions, use named arguments because the order of height and weight varies.

## Reading the comparison plot

The header shows the measured peak VO₂ and test characteristics. A dashed blue line marks the measured value. Each horizontal segment connects it to the equation's reference value. A point to the right means the reference value exceeds the measurement.

| Marker | Interpretation |
|---|---|
| Blue diamond | Applicable default equation |
| Green circle | Applicable equation or TM-NW comparator |
| Amber triangle | Different exercise mode |
| Open circle | Outside an age or body-size range. The status column gives the reason |
| Cross | Missing input, invalid prediction or unavailable result |

The full plot keeps unavailable rows visible. The status can show multiple reasons, such as `Cycle only` and `Extrapolated`. The rightmost column shows **100 × measured / predicted** or a **Z-score** for Gavotto and Blanchard. For those two equations, the reference column gives the expected VO₂ at Z = 0. The calculator flags Z < −2 only for applicable results.

### Default selection

| Age | Automatic equation |
|---|---|
| <18 years | Cooper adaptive, selected by height and BMI |
| ≥18 years | FRIEND 2, de Souza e Silva 2018 |

Selection and applicability are separate. At ages 18 and 19, the calculator still selects FRIEND 2 but flags the age because the coded range starts at 20. It does not automatically substitute another equation. FRIEND stays in numerical order on the plot.

### Cooper adaptive for children

The plot shows one **Cooper adaptive** row with the selected variant. The calculator checks height first, then uses BMI in kg/m² for children at least 130 cm tall. The formulas below use height **H** in cm and **measured weight W** in kg. The result is predicted peak VO₂ in mL/min.

| Variant | Selection rule | Boys | Girls | Treadmill factor |
|---|---|---|---|---|
| Short stature | H <130 cm, any BMI | 42 × W | 38 × W | 1.08 |
| Tall/thin | H ≥130 cm and BMI <19 | 52.8 × W − 303 | 28.5 × W + 288 | 1.08 |
| Standard | H ≥130 cm and BMI ≥19 | 43.6 × H − 4547 | 22.5 × H − 1838 | 1.075 |

Cycle tests use the formula as shown. Treadmill tests multiply the full prediction by the listed factor. Measured VO₂ stays unchanged. The original Cooper rows use their published decimal coefficients without a treadmill multiplier. On cycle tests, rounding can make an original and adaptive result look identical.

**How the calculator differs from the sources**

Cooper adaptive is a local implementation. The original Cooper papers describe the underlying regressions. The selection rules and treadmill adjustments draw on the later guidance below.

| Decision | Fletcher et al. (2013) | Rhodes et al. (2019) | Calculator v3.1 |
|---|---|---|---|
| Weight below 130 cm | Ideal weight for height | Ideal weight for height | **Measured weight** |
| Tall/thin cutoff | BMI <18 | BMI <19 | BMI <19 |
| Pediatric treadmill factors | No variant-specific factors given | 1.08 for weight, 1.075 for height | Same as Rhodes |

**Below 130 cm**, v3.1 does not estimate ideal weight from a growth chart. If measured weight exceeds ideal weight, predicted VO₂ will be higher and percent predicted lower than with the published ideal-weight approach. For children at least 130 cm tall with BMI from 18 to <19, v3.1 selects tall/thin where Fletcher's cutoff would favor standard.

### Wasserman and the treadmill adjustment

**Wasserman/Guazzi 2012** implements the full sex- and weight-specific calculation in [Guazzi et al., *Circulation* 2012, Table 2](https://doi.org/10.1161/CIR.0b013e31826fb946). Step 4 multiplies the cycle prediction by **1.11** for a treadmill test. The plot adds an asterisk and a citation only when that adjustment is shown. The measured VO₂ stays unchanged.

Hansen/Wasserman 2001 and simplified Wasserman 1999 retain their original cycle calculations. The 1.11 multiplier applies only to `guazzi2012`.

### Santana body composition and normal-weight comparisons

**TM** means treadmill, **BC** means body composition and **NW** means normal weight. The `santana2026` alias selects TM-BC or Cycle-BC by test mode. Select `santana2026_tm_nw` explicitly for the normal-weight comparison.

- For BMI ≥18.5 and <40 kg/m², TM-NW serves as a comparator across weight categories. Its reference group had BMI 18.5–24.9.
- For BMI <18.5 or ≥40, all three estimates remain visible when calculable and are marked **Extrapolated**. The applicable-only view excludes them.
- Both treadmill equations also check height of 150–220 cm and weight of 40–150 kg. Age and test mode are checked separately.

## Equation index

Use the key in `calc_pred_and_percent()`. The age and mode columns describe the checks in v3.1. They do not establish clinical validity for a particular patient, disease population or test effort.

| Reference | Key | Age in years | Mode |
|---|---|---|---|
| Cooper adaptive, pediatric default | `cooper_adaptive` | <18 | Both |
| Cooper 1984, height | `cooper_height` | <18, height ≥130 cm | Cycle |
| Cooper 1984, weight | `cooper_weight` | <18 | Cycle |
| Gavotto 2023, Z-score | `gavotto2023` | 5–18 | Cycle |
| Blanchard 2018, Z-score | `blanchard2018` | 12 to <18 | Cycle |
| Burstein 2021 | `burstein2021` | 6–18 | Cycle |
| Hansen/Wasserman 2001 | `hansen2001` | ≥18 | Cycle |
| Wasserman 1999, simplified | `wasserman1999_simplified` | M 34–74, F 29–73 | Cycle |
| Wasserman/Guazzi 2012 | `guazzi2012` | ≥18 | Both |
| FRIEND 1, Myers 2017 | `friend2017_myers` | 20 to <80 | Treadmill |
| FRIEND 2, de Souza e Silva 2018 | `friend2018_desouza` | 20 to <86 | Both |
| FRIEND 3, Nevill 2019 | `friend2019_nevill` | ≥20 | Treadmill |
| Santana 2026 TM-BC | `santana2026_tm` | 18 to <80 | Treadmill |
| Santana 2026 TM-NW | `santana2026_tm_nw` | 18 to <80 | Treadmill |
| Santana 2026 Cycle-BC | `santana2026_cycle` | 18 to <80 | Cycle |
| Blackie 1989 | `blackie1989` | >55 to 80 | Cycle |
| Jones 1985 | `jones1985` | 15–71 | Cycle |
| Koch 2009 / SHIP, Pistea implementation | `koch2009_pistea` | >65 to 80 | Cycle |
| Hakola 2011 | `hakola2011` | 57–78 | Cycle |

The single-equation calculator also accepts `"FRIEND 1"`, `"FRIEND 2"` and `"FRIEND 3"`. The legacy key `gavotto_amedro2023` maps to Gavotto peak VO₂. Blanchard additionally checks BMI-for-age Z from −2 to +2.

## Examples

### Check the pediatric default

For a 15-year-old girl weighing 60 kg at 150 cm, BMI is 26.7 kg/m². The standard variant predicts 1,537 mL/min on cycle and 1,652 mL/min on treadmill. A measured peak VO₂ of 1,800 mL/min gives 117.1% and 108.9% predicted, respectively.

```r
child <- function(mode) {
  calc_pred_and_percent(
    equation = "cooper_adaptive", sex = "F", age = 15, height = 150,
    weight = 60, peak_vo2_ml_min = 1800, test_mode = mode
  )
}
cycle <- child("Cycle")
treadmill <- child("Treadmill")
stopifnot(cycle$variant == "Standard", cycle$pred_ml_min == 1537,
          treadmill$multiplier == 1.075,
          round(cycle$percent_pred, 1) == 117.1,
          round(treadmill$percent_pred, 1) == 108.9)
vo2_references("cooper_adaptive")
```

### Compare one equation across test modes

```r
guazzi <- function(mode) {
  calc_pred_and_percent(
    equation = "guazzi2012", sex = "M", age = 50, height = 180,
    weight = 85, peak_vo2_ml_min = 2150, test_mode = mode
  )
}
bike <- guazzi("Cycle")
tm <- guazzi("Treadmill")
stopifnot(isTRUE(all.equal(tm$pred_ml_min, 1.11 * bike$pred_ml_min)))
tm$percent_pred
```

### Get all 19 rows without drawing a plot

```r
results <- calculate_all_vo2_predictions(
  sex = "F", age = 35, height = 165, weight = 86,
  peak_vo2_ml_min = 1850, test_mode = "Treadmill"
)
stopifnot(nrow(results) == 19)
subset(results, Overall_applicable,
       select = c(Equation, Predicted_VO2_ml_min, Percent_predicted, Status))
```

Use `Default_equation` to find the automatic selection. The adaptive row records `Cooper_variant` and `Cooper_multiplier`. Inspect `Age_appropriate`, `Mode_appropriate`, `Size_appropriate`, `Size_reason`, `BMI_extrapolated` and `Input_requirements_met` to understand each status.

### Process a data frame

```r
tests <- data.frame(
  sex = c("F", "M"), Age = c(15, 45), height = c(165, 180),
  weight = c(55, 85), test_mode = c("Cycle", "Treadmill"),
  Peak_VO2_ml_min = c(1800, 2400), HR_peak = c(188, 170)
)
out <- add_pred_vo2_columns(tests, amedro_cols = c(hr_peak = "HR_peak"))
out[, c("pred_VO2_equation", "pred_VO2", "perc_pred_VO2",
        "applicable_default", "VO2_test_mode_assumed", "input_note")]
```

The function retains each input row. Map custom column names with `sex_col`, `age_col`, `height_col`, `weight_col`, `test_mode_col`, `peak_vo2_col` and `race_col`.

| Output | Meaning |
|---|---|
| `pred_VO2_equation`, `pred_VO2`, `perc_pred_VO2` | Default name, absolute prediction and percent predicted |
| `cooper_variant`, `cooper_multiplier` | Adaptive branch and mode factor. Check age applicability before interpreting |
| `pred_VO2_cooper_adaptive`, `perc_pred_VO2_cooper_adaptive`, `applicable_cooper_adaptive` | Pediatric prediction, percent predicted when measured VO₂ is supplied, and applicability |
| `applicable_default`, `input_note`, `VO2_test_mode_assumed` | Selection checks, input issues and assumed treadmill mode |
| `pred_VO2_guazzi2012`, `pred_VO2_guazzi2012_equation` | Mode-specific prediction and label with the treadmill asterisk when used |
| `pred_VO2_santana2026`, `bmi_extrapolated_santana2026` | Mode-selected BC prediction and BMI flag |
| `pred_VO2_<key>`, `perc_pred_VO2_<key>`, `applicable_<key>` | Equation-specific fields. Coverage varies by model |
| `expected_VO2_gavotto2023_z0`, `expected_VO2_blanchard2018_z0` | Pediatric expected VO₂ at Z = 0 |
| `z_VO2_gavotto2023`, `z_VO2_blanchard2018` | Pediatric Z-scores when measured VO₂ is supplied |
| `expected_hr_peak_amedro2023`, `z_hr_peak_amedro2023` | Example companion fields generated by the HR mapping above |

### Pediatric cycle panel

Amedro 2023 provides 12 additional CPET parameters for cycle tests at ages 5 to <18. This panel is separate from the 19 peak VO₂ comparisons.

```r
vo2_amedro_units
panel <- amedro2023("F", 15, 55, 165, "Cycle", hr_peak = 188, vat = 1200)
panel
```

For a saved pediatric cycle case, use `amedro_last(hr_peak = 188, vat = 1200)`. Check `vo2_amedro_units` before mapping other measurements.

<details>
<summary>Formula notes for the original 10 equations</summary>

### Cooper 1984, weight-based pediatric equation

#### Male

```text
Predicted VO₂ = 52.8 × weight − 303.4
```

#### Female

```text
Predicted VO₂ = 28.5 × weight + 288.2
```

Use weight in kg.

R function `pred_cooper_weight()`

---

### Cooper 1984, height-based pediatric equation

#### Male

```text
Predicted VO₂ = 43.6 × height − 4547.1
```

#### Female

```text
Predicted VO₂ = 22.5 × height − 1837.8
```

Use height in cm.

R function `pred_cooper_height()`

This original cycle comparison is flagged below 130 cm. The pediatric default uses `pred_cooper_adaptive()`.

---

### Hansen/Wasserman 2001, textbook clinical equation

This is the detailed Hansen/Wasserman equation reproduced in the Wasserman exercise-testing textbook. It is retained separately from the simplified Wasserman equation below.

#### Male

```text
Ideal weight = 0.79 × height − 60.7
```

Base prediction

```text
0.0337 × height − 0.000165 × age × height − 1.963
```

Weight adjustment

```text
If actual weight ≥ ideal weight:
  + 0.006 × (actual weight − ideal weight)

If actual weight < ideal weight:
  + 0.014 × (actual weight − ideal weight)
```

#### Female

```text
Ideal weight = 0.65 × height − 42.8
```

```text
Predicted VO₂ =
0.001 × height × (14.783 − 0.11 × age)
+ 0.006 × (actual weight − ideal weight)
```

The internal result is calculated in L/min and converted to mL/min.

For adults younger than 30 years, the equation uses age 30.

R function `pred_hansen2001()`

---

### Wasserman 1999, simplified equation

This is the simplified Wasserman equation reproduced in Pistea et al. It is included as a **separate equation** and does not replace the detailed Hansen/Wasserman textbook implementation.

#### Male

```text
Predicted VO₂ = (50.72 − 0.372 × age) × weight
```

#### Female

```text
Predicted VO₂ = (22.78 − 0.17 × age) × (weight + 43)
```

The output is already in mL/min.

R function `pred_wasserman1999_simplified()`

Source age ranges

- Male: 34–74 years
- Female: 29–73 years

This equation is treated as cycle-ergometry specific in the applicability display.

---

### FRIEND 1, Myers 2017

```text
VO₂max (mL/kg/min) =
79.9 − 0.39 × age − 13.7 × sex − 0.127 × weight(lb)
```

Sex coding

- Male = 0
- Female = 1

The result is converted from mL/kg/min to mL/min by multiplying by body weight in kg.

R function `pred_friend2017_myers()`

---

### FRIEND 2, de Souza e Silva 2018

```text
VO₂max (mL/kg/min) =
45.2
− 0.35 × age
− 10.9 × sex term
− 0.15 × weight(lb)
+ 0.68 × height(in)
− 0.46 × mode term
```

Model coding

- Sex term: male = 1, female = 2
- Mode term: treadmill = 1, cycle = 2

The result is converted from mL/kg/min to mL/min by multiplying by body weight in kg.

R function `pred_friend2018_desouza()`

This is the default equation for patients aged 18 years or older.


---

### Blackie 1989, adults older than 55 years

Cycle-ergometry equation.

#### Male

```text
VO₂max (L/min) =
0.0142 × height
− 0.0494 × age
+ 0.00257 × weight
+ 3.015
```

#### Female

```text
VO₂max (L/min) =
0.0142 × height
− 0.0115 × age
+ 0.00974 × weight
− 0.651
```

The result is converted from L/min to mL/min.

R function `pred_blackie1989()`

Coded age range 56–80 years.


---

### Jones 1985

Cycle-ergometry equation.

```text
VO₂max (L/min) =
0.046 × height
− 0.021 × age
− 0.62 × sex
− 4.31
```

Sex coding

- Male = 0
- Female = 1

The result is converted from L/min to mL/min.

R function `pred_jones1985()`

Coded age range 15–71 years.

---

### Koch 2009 / SHIP, Pistea implementation

The implementation uses the following Pistea categories.

- Age >65 years = 5
- Male = 1
- Female = 2
- BMI ≤25 kg/m² = 0
- BMI >25 kg/m² = 1

Because the Pistea table only provides the age-category code needed for adults older than 65 years, the calculator flags results outside the coded range.

R function `pred_koch2009_pistea()`

The direct function warns outside the coded range. The comparison can still display the extrapolated result with an age flag.

---

### Hakola 2011

Cycle-ergometry equation.

#### Male

```text
VO₂max (L/min) = 4.846 − 0.039 × age
```

#### Female

```text
VO₂max (L/min) = 3.475 − 0.031 × age
```

The result is converted from L/min to mL/min.

R function `pred_hakola2011()`

Coded age range 57–78 years.

</details>

## Selected references

### Pediatric Cooper equations and selection guidance

- Rhodes J, Alexander ME, Opotowsky AR, eds. (2019). [Exercise Physiology for the Pediatric and Congenital Cardiologist](https://doi.org/10.1007/978-3-030-16818-6). Springer. Chapter 11, p. 54 and appendix, pp. 321–322.
- Fletcher GF, Ades PA, Kligfield P, et al. (2013). [Exercise standards for testing and training](https://doi.org/10.1161/CIR.0b013e31829b5b44). *Circulation*. 128(8), 873–934. Pediatric exercise testing section.
- Cooper DM, Weiler-Ravell D. (1984). [Gas exchange response to exercise in children](https://doi.org/10.1164/arrd.1984.129.2P2.S47). *Am Rev Respir Dis*. 129, S47–S48.
- Cooper DM, Weiler-Ravell D, Whipp BJ, Wasserman K. (1984). [Aerobic parameters of exercise as a function of body size during growth in children](https://doi.org/10.1152/jappl.1984.56.3.628). *J Appl Physiol*. 56(3), 628–634.

### Other references

- Santana et al. (2026). FRIEND body composition equations for [treadmill](https://doi.org/10.1093/eurjpc/zwaf045) and [cycle ergometry](https://doi.org/10.1136/bmjsem-2025-003127).
- Amedro et al. (2023). [Pediatric CPET reference values, Table 2](https://doi.org/10.1186/s40798-023-00622-3).
- Nevill et al. [Allometric FRIEND equations](https://doi.org/10.1016/j.pcad.2019.11.011).
- Blanchard et al. (2018). [Pediatric CPET reference values](https://doi.org/10.1249/MSS.0000000000001559).
- Myers et al. (2017). [FRIEND treadmill equation](https://doi.org/10.1016/j.pcad.2017.03.002).
- Guazzi et al. (2012). [Clinical recommendations for cardiopulmonary exercise testing data assessment in specific patient populations](https://doi.org/10.1161/CIR.0b013e31826fb946). *Circulation*. 126(18), 2261–2274. Table 2, steps 1–4.
- Blackie SP, Fairbarn MS, McElvaney GN, et al. Prediction of maximal oxygen uptake and power during cycle ergometry in subjects older than 55 years of age. *Am Rev Respir Dis*. 1989;139:1424–1429.
- de Souza e Silva CG, Kaminsky LA, Arena R, et al. A reference equation for maximal aerobic power for treadmill and cycle ergometer exercise testing: analysis from the FRIEND registry. *Eur J Prev Cardiol*. 2018;25:742–750.
- Hansen JE. Predicted values for clinical exercise testing, as reproduced in *Wasserman & Whipp's Principles of Exercise Testing and Interpretation*.
- Jones NL, Makrides L, Hitchcock C, et al. Normal standards for an incremental progressive cycle ergometer test. *Am Rev Respir Dis*. 1985;131:700–708.
- Pistea C, Lonsdorfer E, Doutreleau S, et al. Maximal aerobic capacity in ageing subjects: actual measurements versus predicted values. *ERJ Open Res*. 2016;2:00068-2015.
- Sietsema KE, Stringer WW, Sue DY, Ward S. *Wasserman & Whipp's Principles of Exercise Testing and Interpretation*. 6th ed. Lippincott Williams & Wilkins; 2020.
