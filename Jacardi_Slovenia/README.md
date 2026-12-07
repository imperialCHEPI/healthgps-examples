# Jacardi_Slovenia

Author: Mahima Ghosh

Country pack for JACARDI Slovenia (ISO3 `SVN`). Horizon: **2025–2055**.

## Files

| File | Role |
| --- | --- |
| `config.json` | Host; `risk_factors` levels = ladder order |
| `jacardi_model.json` | Init — education lookup, mother group at ages 0–18, employment static, start-duration shares |
| `jacardi_model_update.json` | Update — education Part B, by-mother tables through age 25, newborn mother group, yearly employment |
| `education_*.csv` | Education tables (lookup / draw at 19 / upgrades, 15 Oct 2026) plus the by-mother files (18 Nov 2026) |
| `mother_group_start_2025.csv` | Mother group 1–3 for the 2025 population, ages 0–18 |
| `mother_group_newborn_by_year_ssp2.csv` | Mother group for later births, year capped at 2110 |
| `employment_static_coefs.csv` | Multinomial SCORE coefs (16 Oct 2026), also the first draw at age 19 |
| `employment_4cat_recode.csv` | Map employment_id 1–6 → employment4_id 1–4 |
| `employment_yearly_coefs.csv` | Six From-equations for the yearly transition (17 Nov 2026) |
| `employment_yearly_knots.csv` | Spline knots by last year's status |
| `employment_yearly_anchors.csv` | k, delta_E, and the other additive corrections |
| `employment_education_map.csv` | education_id → EducationScore, EducationISCED02, EducationTertiary |
| `employment_start_duration_shares.csv` | D0 / D1 / D2 when a first draw is Unemployed |
| `statutory_retirement_by_year.csv` | Pension shift, threshold age, and the share retired exactly on that age |
| `hl_coefs.csv` | HLS predicted-score factors (HLS-SI19). `AgePart` has coefficient 1 |
| `hl_age_part.csv` | Precomputed age curve for ages 19–90 (four splines already folded in) |
| `hl_education_map.csv` | education_id 1–7 → UpperSecondary, Tertiary, and the residual group |
| `hl_residual_table.csv` | Residual by real-age band × education group, 21 probability points |
| `hl_education_change.csv` | Shift added when the education group rises |
| `Slovenia.DataFile.csv` | Minimal dataset stub |

`employment_yearly_check.csv` and `hl_check.csv` sit in this folder for tests only. The simulation JSON does not load them. The static employment check CSV lives in the HealthGPS repo under `src/HealthGPS.Tests/data/jacardi/employment/`.

The HLS CSVs are on disk. `jacardi_model.json` and `jacardi_model_update.json` still name the old single-file slots `hls_coefs.csv` and `hls_update_coefs.csv`. The engine does not read the `hl_*.csv` tables until those slots are replaced. `config.json` still lists HLS on 0–50; the score in these tables is 0–100.

Templates: [`../Jacardi_Template/`](../Jacardi_Template/).

## Ladder → where it lives

| Level | Variable | Init file | Update file |
| --- | --- | --- | --- |
| 0 | Age, Sex | UNDB / DemographicModule | ageing in DemographicModule |
| — | Mother group (not a ladder output) | `mother_group_start_2025.csv` for ages 0–18 | `mother_group_newborn_by_year_ssp2.csv` for births. Stored as `MotherGroup`. Not listed in `modelling.risk_factors`. |
| 1 | Education | `education_lookup.csv` | `education_draw_at_19_ssp2.csv` and `education_upgrade_transitions_ssp2.csv`. Ages 19–25 with a mother group use the `*_by_mother_*` files. From 26 everyone uses the original upgrades. |
| 2 | EmploymentDetailed (1–6) + Employment (1–4) | `employment_static_coefs.csv` + `employment_4cat_recode.csv` + start-duration shares | Same static files for the first draw at 19, then the yearly files (17 Nov 2026). The first draw does not also transition that year. |
| 3 | HLS (0–100) | `hl_coefs.csv` + `hl_age_part.csv` + `hl_education_map.csv` + `hl_residual_table.csv` | Keep the score. The only later change is `hl_education_change.csv` when the education group rises. |
| 4–6 | Smoking, PA, BMI, MedicationAdherence, SBP | Named slots in `jacardi_model.json` | Named slots in `jacardi_model_update.json`. Those coefficient CSVs are not in this pack. |
| diseases | Colorectal cancer, cervical cancer | `running.diseases` in `config.json` | DiseaseModule. Myocardial infarction is not in this config. |

Education, mother-group, employment, and the five HLS runtime CSVs are on disk. Smoking through SBP are still named slots only. The engine does not invent those models.

## Factors mean (baseline_adjustments)

With `project_requirements.risk_factors.adjust_to_factors_mean: false`, JACARDI does not calibrate risk factors to population means — no `FactorsMean.*.csv` is needed. Omit `baseline_adjustments.file_names` entirely (do not use `"file_names": {}`; the config schema requires `factorsmean_male` / `factorsmean_female` if that object is present). HLM/FINCH packs still list those files because their loaders read them at init even when adjustment is off.

## SES noise (`ses_model`)

Omit `modelling.ses_model`. JACARDI does not use continuous `Person.ses` noise; socioeconomic pathways go through Education / Employment / … India/HLM packs that still need SES keep the block (or set `"enabled": true`). If a leftover block is present, set `"enabled": false` to ignore it.

## Health literacy (HLS)

Assigned once, after education and employment, for everyone aged 19 or older. Under 19 it stays missing. One uniform number `hl_u` is stored with the score and is never redrawn.

The predicted score uses age capped at 90. `AgePart` is looked up in `hl_age_part.csv` (natural cubic spline, inner knots 38, 52, 65, boundary knots 18 and 90, already combined). Female, basic education (ids 1–2), and employed are the reference. Upper secondary is education id 3. Tertiary is ids 4–7. Employment categories 2, 3, and 4 are unemployed, student, and not in the labour force. After age 70 the upper-secondary and tertiary gaps widen by `max(capped age − 70, 0)` times their After70 coefficients. That bend is applied only when the score is first built.

A residual is then added from the cell for real age (18–64, 65–74, or 75+) and education group, interpolating `hl_u` on the 21 points in `hl_residual_table.csv`. The result is clamped to 0–100.

Ageing and a job change leave the score alone. If the education group rises (possible through age 30), add the matching row of `hl_education_change.csv` and clamp again. A step inside the same group adds nothing.

```mermaid
flowchart TD
  Ready[Age 19 or older and education and employment are set]
  First{HL already stored?}
  Predict[Predicted score from hl_coefs and hl_age_part]
  Resid[Add residual from hl_u and hl_residual_table]
  Clamp[Clamp to 0-100 and store hl and hl_u]
  GroupUp{Education group rose this year?}
  Shift[Add shift from hl_education_change and clamp]
  Keep[Keep hl and hl_u]
  Ready --> First
  First -->|no| Predict --> Resid --> Clamp
  First -->|yes| GroupUp
  GroupUp -->|yes| Shift
  GroupUp -->|no| Keep
```

## Whole ladder

One person, from the start year through a later year. Smoking, physical activity, BMI, medication, SBP, and myocardial infarction are still unwired.

```mermaid
flowchart TD
  Start[Start year 2025]
  Demo[Age and sex from the demographic module]
  Young{Age 0 to 18?}
  MotherStart[Draw mother group 1 to 3]
  NoMother[Mother group stays missing]
  EduA[Education lookup if age is 19 or older]
  EmpA[Employment static draw if age is 19 or older]
  HlsA[HLS once if age is 19 or older]
  Year[Later year after ageing]
  Baby{Newborn age 0?}
  MotherBirth[Draw mother group for this birth year]
  EduB[Education Part B: draw at 19, upgrades 20 to 30]
  EmpB{Employment missing and age 19 or older?}
  EmpFirst[Static first draw then stop]
  EmpYear[Yearly transition or statutory retirement]
  HlsB[HLS: first draw or education-group shift or keep]
  Later[Smoking PA BMI medication SBP MI not built]
  Start --> Demo --> Young
  Young -->|yes| MotherStart --> EduA
  Young -->|no| NoMother --> EduA
  EduA --> EmpA --> HlsA
  Year --> Baby
  Baby -->|yes| MotherBirth --> EduB
  Baby -->|no| EduB
  EduB --> EmpB
  EmpB -->|yes| EmpFirst --> HlsB
  EmpB -->|no| EmpYear --> HlsB
  HlsB --> Later
```

## Status

Engine registers `JacardiModel` / `JacardiModelUpdate`. Education (lookup + Part B, with by-mother tables at ages 19–25) and employment (static start draw, then yearly transitions) run.

`mother_group_*`, `*_by_mother_*`, `employment_yearly_*`, `statutory_retirement_by_year.csv`, `employment_education_map.csv`, and `employment_start_duration_shares.csv` are referenced by the Slovenia JSON.

The five HLS runtime CSVs and `hl_check.csv` are in this folder. The JSON slots and the 0–50 range are not updated yet, so a run still does not assign HLS. Smoking, PA, BMI, MedicationAdherence, and SBP remain named slots only.

**Author:** Mahima Ghosh
