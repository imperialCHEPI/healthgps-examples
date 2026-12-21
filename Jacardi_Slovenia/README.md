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

Both model JSON files name these five tables under `HLS` (`method` `hls_si19`). `config.json` lists HLS on 0–100. `hl_check.csv` is not named by the JSON.

Templates: [`../Jacardi_Template/`](../Jacardi_Template/).

## Ladder → where it lives

| Level | Variable | Init file | Update file |
| --- | --- | --- | --- |
| 0 | Age, Sex | UNDB / DemographicModule | ageing in DemographicModule |
| — | Mother group (not a ladder output) | `mother_group_start_2025.csv` for ages 0–18 | `mother_group_newborn_by_year_ssp2.csv` for births. Stored as `MotherGroup`. Not listed in `modelling.risk_factors`. |
| 1 | Education | `education_lookup.csv` | `education_draw_at_19_ssp2.csv` and `education_upgrade_transitions_ssp2.csv`. Ages 19–25 with a mother group use the `*_by_mother_*` files. From 26 everyone uses the original upgrades. |
| 2 | EmploymentDetailed (1–6) + Employment (1–4) | `employment_static_coefs.csv` + `employment_4cat_recode.csv` + start-duration shares | Same static files for the first draw at 19, then the yearly files (17 Nov 2026). The first draw does not also transition that year. |
| 3 | HLS (0–100) | `hl_coefs.csv` + `hl_age_part.csv` + `hl_education_map.csv` + `hl_residual_table.csv` | Keep the score. The only later change is `hl_education_change.csv` when the education group rises. |
| 4 | Physical activity (days 0–7) | `pa_coefs.csv` + `pa_age_sex_part.csv` | Same two files. One `PaU` for life; the days are read again every year. `pa_check.csv` is tests only. Not a risk factor. |
| 5 | BMI (kg/m², clamp 12–60) | `bmi_coefs.csv` + `bmi_age_sex_part.csv` + `bmi_deviation_table.csv` | Same three files. One `BmiZ` drifts each year. `bmi_check.csv` is tests only. Disease risk factor. Placeholder 12 under 19. |
| — | Untreated SBP, then medication, then final SBP | See the two rows below. Assigned after BMI. | Same files every year. Untreated SBP is not stored as its own result. |
| 5 | Medication (0 or 1) | `medication_coefs.csv` + `medication_age_sex_part.csv` + `medication_drift.csv` | Same three files. Not a risk factor. `medication_check.csv` is tests only. Needs `sbp_z` from the untreated step, and `post_mi` from an earlier year. |
| 6 | SBP (mmHg), the stored value | `sbp_coefs.csv` + `sbp_age_sex_part.csv` + `sbp_children_3_17.csv` | Same three files. Disease risk factor. Final SBP is untreated minus 10 if medicated. `sbp_check.csv` is tests only. |
| diseases | 15 diseases. From the package: ischaemic heart disease, myocardial infarction (one year, no prevalence at the start), hypertensive heart disease, chronic kidney disease, liver cancer, and stroke. Unchanged from FINCH: Alzheimer, asthma, colorectal cancer, diabetes, gallbladder, kidney cancer, low back pain, hip osteoarthritis, knee osteoarthritis. There is no post-MI disease. Stroke is the single disease. | `running.diseases` in `config.json` | DiseaseModule updates ischaemic heart disease before myocardial infarction. A new MI starts IHD in that year. |

Education, mother-group, employment, the five HLS runtime CSVs, the physical-activity CSVs, the BMI CSVs, the medication CSVs, and the SBP CSVs are on disk. BMI and SBP are the disease risk factors. Physical activity and medication are not. Activity reaches diseases through BMI and through blood pressure. Medication changes the stored SBP. `project_requirements.physical_activity.enabled` stays false, so activity is not pulled into the factors-mean adjustment.

For ischaemic heart disease, myocardial infarction, and stroke, a run that lists SBP must have `female_<disease>_bmi_jacardi.csv` and `male_<disease>_bmi_jacardi.csv`. A missing file stops the run and names the path. Other diseases keep one BMI file. The original `*_bmi.csv` stays for runs with no SBP.

Nobody has an MI at the start. Prevalence in `myocardial/D705.csv` is 0. From the first simulated year, ischaemic heart disease is updated before myocardial infarction. A new MI starts IHD in that year. The one relative risk is `myocardial_ischemicheartdisease.csv`. There is no `postmi` disease. `had_mi` on the person becomes 1 when the first MI is assigned, and medication sees it from the next year. In a policy run, from `policy_start_year`, a person whose MI started the previous year gets +10 health literacy once, capped at 100, and the same added amount on `HlDev`. The four hypertension output counts are not written yet.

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

One person, from the start year through a later year. Physical activity, BMI, medication, and SBP are assigned. The order after BMI is untreated SBP, then medication, then final SBP. BMI and SBP are the disease risk factors.

```mermaid
flowchart TD
  Start[Start year 2025]
  Demo[Age and sex from the demographic module]
  Young{Age 0 to 18?}
  MotherStart[Draw mother group 1 to 3]
  NoMother[Mother group stays missing]
  EduA[Education lookup if age is 19 or older]
  EmpA[Employment static draw if age is 19 or older]
  HlsA[HLS once if age is 19 or older and store HlDev]
  PaA[Activity: placeholder 0 under 19, else one PaU and the days]
  BmiA[BMI: placeholder 12 under 19, else mean plus spread times deviation]
  Year[Later year after ageing]
  Baby{Newborn age 0?}
  MotherBirth[Draw mother group for this birth year]
  EduB[Education Part B: draw at 19, upgrades 20 to 30]
  EmpB{Employment missing and age 19 or older?}
  EmpFirst[Static first draw then stop]
  EmpYear[Yearly transition or statutory retirement]
  HlsB[HLS: first draw or education-group shift or keep]
  PaB[Activity re-read from the stored PaU]
  BmiB[BMI: drift BmiZ, then read the mean again]
  Untreated[Untreated SBP from level, BMI, activity, and SbpZ]
  Med[Medication from MedE, SbpZ, BMI, and post_mi]
  Final[Final SBP is untreated minus 10 if medicated]
  Diseases[Diseases read BMI and final SBP]
  Start --> Demo --> Young
  Young -->|yes| MotherStart --> EduA
  Young -->|no| NoMother --> EduA
  EduA --> EmpA --> HlsA --> PaA --> BmiA --> Untreated
  Year --> Baby
  Baby -->|yes| MotherBirth --> EduB
  Baby -->|no| EduB
  EduB --> EmpB
  EmpB -->|yes| EmpFirst --> HlsB
  EmpB -->|no| EmpYear --> HlsB
  HlsB --> PaB --> BmiB --> Untreated --> Med --> Final --> Diseases
```

## Status

Engine registers `JacardiModel` / `JacardiModelUpdate`. Education (lookup + Part B, with by-mother tables at ages 19–25) and employment (static start draw, then yearly transitions) run.

`mother_group_*`, `*_by_mother_*`, `employment_yearly_*`, `statutory_retirement_by_year.csv`, `employment_education_map.csv`, and `employment_start_duration_shares.csv` are referenced by the Slovenia JSON.

HLS is assigned from the five `hl_*.csv` tables: once at 19 or older, then kept, except for an education-group upgrade. The first draw also stores `HlDev`, which physical activity will read. Physical activity JSON names `pa_coefs.csv` and `pa_age_sex_part.csv` on both model files (`method` `pa_ehis`). The days are a whole number 0–7. Under 19 the placeholder is 0 and must not be used. From 19 on, one `PaU` is kept and the days are read again every year from age, sex, education, employment, and `HlDev`. Physical activity is assigned from `pa_coefs.csv` and `pa_age_sex_part.csv`: placeholder 0 under 19, and from 19 on one `PaU` with the days read again every year. BMI is assigned from `bmi_coefs.csv`, `bmi_age_sex_part.csv`, and `bmi_deviation_table.csv`: placeholder 12 under 19, and from 19 on a stored `BmiZ` that drifts each year. The mean is read again from current age, education, employment, activity, and `HlDev`. Medication is assigned from `medication_coefs.csv`, `medication_age_sex_part.csv`, and `medication_drift.csv` (`method` `medication_ehis`) on both model files. It is 0 under 19 and 0 or 1 from 19 on. SBP is assigned from `sbp_coefs.csv`, `sbp_age_sex_part.csv`, and `sbp_children_3_17.csv` (`method` `sbp_si`) on both model files. Ages 0–2 store `SbpZ` and no pressure. Ages 3–17 use the child table. From 18 the adult level is used, and from 19 BMI, activity, and education enter the untreated pressure. Final SBP is untreated minus 10 mmHg when medication is 1. An MI in year t changes medication from year t+1. Everyone with myocardial infarction also has ischaemic heart disease. The reverse is not true. That disease rule is not coded yet.

**Author:** Mahima Ghosh
