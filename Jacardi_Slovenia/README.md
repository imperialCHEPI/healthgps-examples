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
| `Slovenia.DataFile.csv` | Minimal dataset stub |

`employment_yearly_check.csv` sits in this folder for the yearly SCORE test only. The simulation JSON does not load it. The static check CSV lives in the HealthGPS repo under `src/HealthGPS.Tests/data/jacardi/employment/`.

Templates: [`../Jacardi_Template/`](../Jacardi_Template/).

## Ladder → where it lives

| Level | Variable | Init file | Update file |
| --- | --- | --- | --- |
| 0 | Age, Sex | UNDB / DemographicModule | ageing in DemographicModule |
| — | Mother group (not a ladder output) | `mother_group_start_2025.csv` for ages 0–18 | `mother_group_newborn_by_year_ssp2.csv` for births. Stored as `MotherGroup`. Not listed in `modelling.risk_factors`. |
| 1 | Education | `education_lookup.csv` | `education_draw_at_19_ssp2.csv` and `education_upgrade_transitions_ssp2.csv`. Ages 19–25 with a mother group use the `*_by_mother_*` files. From 26 everyone uses the original upgrades. |
| 2 | EmploymentDetailed (1–6) + Employment (1–4) | `employment_static_coefs.csv` + `employment_4cat_recode.csv` + start-duration shares | Same static files for the first draw at 19, then the yearly files (17 Nov 2026). The first draw does not also transition that year. |
| 3–6 | HLS, Smoking, PA, BMI, MedicationAdherence, SBP | Named slots in `jacardi_model.json` | Named slots in `jacardi_model_update.json`. Coefficient CSVs are not in this pack. |
| diseases | Colorectal cancer, cervical cancer | `running.diseases` in `config.json` | DiseaseModule. Myocardial infarction is not in this config. |

Education, mother-group, and employment CSVs (static and yearly) are on disk. HLS through SBP coef CSVs are named in the JSON slots and are not delivered. The engine does not invent those models.

## Factors mean (baseline_adjustments)

With `project_requirements.risk_factors.adjust_to_factors_mean: false`, JACARDI does not calibrate risk factors to population means — no `FactorsMean.*.csv` is needed. Omit `baseline_adjustments.file_names` entirely (do not use `"file_names": {}`; the config schema requires `factorsmean_male` / `factorsmean_female` if that object is present). HLM/FINCH packs still list those files because their loaders read them at init even when adjustment is off.

## SES noise (`ses_model`)

Omit `modelling.ses_model`. JACARDI does not use continuous `Person.ses` noise; socioeconomic pathways go through Education / Employment / … India/HLM packs that still need SES keep the block (or set `"enabled": true`). If a leftover block is present, set `"enabled": false` to ignore it.

## Status

Engine registers `JacardiModel` / `JacardiModelUpdate`. Education (lookup + Part B, with by-mother tables at ages 19–25) and employment (static start draw, then yearly transitions) run. HLS, Smoking, PA, BMI, MedicationAdherence and SBP coef CSVs are still named slots only. Those files are not in this pack, and the engine does not invent models for them.

`mother_group_*`, `*_by_mother_*`, `employment_yearly_*`, `statutory_retirement_by_year.csv`, `employment_education_map.csv`, and `employment_start_duration_shares.csv` are referenced by the Slovenia JSON.

```mermaid
flowchart LR
  Edu[Education lookup then Part B]
  Mother[Mother group ages 0 to 18 and births]
  Emp0[Employment static at start and at 19]
  EmpY[Employment yearly from the next year]
  Block[HLS to MI not delivered]
  Mother --> Edu
  Edu --> Emp0 --> EmpY
  EmpY -.-> Block
```

**Author:** Mahima Ghosh
