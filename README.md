# Clinic Check-up: 7 Years of Outpatient Data in R

**Poliklinikanın müayinəsi** — final project of the Data Analytics course (DA202, Code Academy, 2026).

An end-to-end analysis of a synthetic outpatient clinic: **132 607 patients, 1.25 million visits and 5.2 million measurements (2010–2017)**. The project answers one question: *what should this clinic be prepared for?*

📄 **Report:** full analysis in R Markdown · 📊 **Dashboard:** R Shiny app in [`Shiny/`](Shiny/)

> The course dataset is not shared publicly, so this repository contains **code only**: no raw data, no rendered report with data samples and no app data. The screenshots below show aggregated results only.

![Dashboard home page](images/1_ana_sehife.png)

---

## Dashboard

| Clinic load: visits per year and visit types | Data quality: 29 problems and what was done |
|---|---|
| ![Overview](images/2_umumi_baxis.png) | ![Anomalies](images/5_anomaliyalar.png) |
| **Hypothesis F2:** children with asthma come to emergency care twice as often (t-test, p < 0.0001) | **Forecast:** visits of patients 65+, model error 2.4% vs 3.3% for the naive method |
| ![Hypothesis F2](images/3_ferziyye_f2.png) | ![Forecast 65+](images/4_proqnoz_65.png) |

---

## What I did

| Step | Content | Methods |
|---|---|---|
| **1. Descriptive analysis** | Who comes, when and why; visits per 100 people; causes by age and sex; deaths; statistical summary | `dplyr`, `data.table`, `ggplot2`, `plotly` |
| **2. Anomalies** | 29 data quality problems found and handled (deleted, fixed or flagged); comparison with real CDC norms; traces of synthetic data | data validation, `dcast`, joins |
| **3. Hypotheses** | 7 hypotheses, e.g. *do children with asthma use emergency care more often?* | t-test (Welch), ANOVA + Tukey, correlation, linear regression |
| **4. Forecast** | Monthly visits, measurements and 65+ visits until the end of 2018 | linear regression `lm(count ~ trend + factor(month))`, out-of-sample check, comparison with a naive baseline |
| **5. Dashboard** | Interactive Shiny app with filters, all anomalies, hypothesis outputs and forecasts | `shiny`, `bslib`, `DT` |

## Key findings

- **Total load is stable:** about **179 000 visits a year**; the 2018 forecast is the same (error on unseen months: 0.4%).
- **The mix is changing:** visits of patients **65+ grew by 19.9%** in five years, because there are more older patients; 25 166 visits are expected in 2018.
- **Two small groups load emergency care:** children with asthma come **2× more often**, adults after addiction treatment **5× more often**.
- **Infants visit about 4× more often** than adults (5.8 vs 1.4–1.7 visits a year).
- **Records need work:** the reason is missing in **72% of visits**; 29 quality problems were documented.

## Repository structure

```
├── DA Yekun Layihə Sabrina S 20261112.Rmd   # full analysis (R Markdown)
├── code_academy_logo.png
├── images/                                 # dashboard screenshots
└── Shiny/
    ├── app.R          # dashboard: ui + server
    ├── hazirliq.R     # runs the report code and saves small tables for the app
    └── www/
```

## How to run

The code expects data in the [Synthea](https://github.com/synthetichealth/synthea) format (an open-source synthetic patient generator): `patients.rds`, `encounters.rds` and `observations.rds`, placed in the folder **one level above** the `.Rmd` file.

1. **Report:** knit the `.Rmd` in RStudio.
2. **Dashboard:** in the `Shiny` folder run `source("hazirliq.R")` once (about 4 minutes, it creates `data/shiny_data.rds`), then open `app.R` and click **Run App**.

Packages: `data.table`, `dplyr`, `lubridate`, `ggplot2`, `plotly`, `DT`, `knitr`, `rmarkdown`, `shiny`, `bslib`.

## Limitations

The data is synthetic: the structure and methods are reliable, the clinical numbers are not. The data ends in May 2017, so the 2018 forecast describes that time, not today. Hypotheses show differences, not causes.

---

## Azərbaycan dilində qısa

Bu, Code Academy Data Analitika kursunun (DA202) yekun layihəsidir. Sintetik poliklinika məlumatını (132 607 pasiyent, 1,25 milyon vizit, 5,2 milyon ölçmə) R ilə təhlil etdim: deskriptiv təhlil və statistik xülasə, 29 anomaliya, 7 fərziyyə (t-test, ANOVA, korrelyasiya, reqressiya), 2018 üçün proqnoz və Shiny dashboard. Əsas nəticə: ümumi vizit sayı sabitdir, amma 65+ yaşlıların vizitləri artır, təcili yardımı isə iki kiçik qrup yükləyir: astmalı uşaqlar və asılılıq müalicəsi alanlar.

**Müəllif:** Sabrina Sadıxova · [LinkedIn](https://www.linkedin.com/in/sabrina-sadikhova)
