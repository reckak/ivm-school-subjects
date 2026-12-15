# How Personality and Gender Shape Student Attitudes and Achievement: Using Interactive Visual Metaphors for Assessing Systemic Issues in Middle School Curricula

Data, code and supplementary material.

This repository contains the de-identified data, the analysis code, the analysis plan and the Supplementary Material for the article

> Kundrát, J., Rečka, K., & Hiris, E. (2026). *How personality and gender shape student attitudes and achievement: Using Interactive Visual Metaphors for assessing systemic issues in middle school curricula* [Manuscript submitted for publication]. Department of Psychology, Faculty of Arts, University of Ostrava.

The journal reference and the DOI of the article will be added when the article is published.

The repository is archived at Zenodo. To cite the data, the code or the Supplementary Material, please use

> Kundrát, J., Rečka, K., & Hiris, E. (2026). *Data, code and supplementary material for: How personality and gender shape student attitudes and achievement: Using Interactive Visual Metaphors for assessing systemic issues in middle school curricula* [Data set]. Zenodo. <https://doi.org/10.5281/zenodo.25217693>

This DOI always points to the latest archived version.

With it you can check every number, table and figure of the article, either from the posterior summaries that are bundled here (one to two minutes) or by estimating the models again (several hours).

## What the study is about

Three hundred students in Grades 6 to 9 of three Czech lower-secondary schools rated each of their school subjects with the IVM software. For every subject a student set four controls: the distance of the subject's name (liking), its size (importance), its temperature (relationship with the teacher) and its weight (difficulty). The data also contain the students' Big Five scale scores and their course grades. The analysis relates the four ratings and the course grades to gender, grade level and the Big Five traits with cross-classified Bayesian multilevel models.

## Contents

```
data/
  ivm_analysis.csv     analytic sample: one row per student and subject (3,458 rows, 300 students)
  ivm_analysis.rds     the same table for R
  codebook.csv         one row per variable
R/
  01_prepare.R         derives all analysis variables from the data file and checks them
  02_models.R          estimates the models (in stages; every fit is cached)
  03_outputs.R         posterior summaries, tables, numbers and figures
  04_manuscript_tables.R   all tables; Word document with Tables 1-5 and Figures 2-4 of the article
  supplement.qmd       Supplementary Material (Tables S1-S13, Figures S1-S6, amendments) as HTML
  supplement.css       its styles (screen and print)
  08_supplement_pdf.R  prints the Supplementary Material to PDF
  text/                the two texts of the Supplementary Material (introduction, amendments)
summaries/             bundled results, read-only (see "Bundled results")
supplement/
  supplement.html      the Supplementary Material of the article (opens in any browser; CSV of every table)
  supplement.pdf       the same as PDF
analysis_spec.md       analysis plan with its dated amendments
session_info.txt       R and package versions
LICENSE.md             licences (CC BY 4.0 for data and documents, MIT for code)
```

The scripts create three more folders when they run: `derived/` (analysis variables), `models/` (fitted models) and `output/` (tables, figures, Word document, PDF).

## The data

`data/ivm_analysis.csv` holds the analytic sample after the selection steps described in the article and in Section 1 of `analysis_spec.md`. `data/codebook.csv` describes the 16 columns. In short:

- `student`, `class`: random codes made for this file. They cannot be linked to the original records.
- `school`: A, B or C. The schools are not named.
- `grade_level`, `gender`, five Big Five scale scores (1 to 5).
- `subject` and the course `grade` in it (Czech scale, 1 = best, 5 = worst).
- `distance`, `size`, `temperature`, `weight`: the four ratings as the software stored them, on a scale from 0 to 1.

The file contains no names, no dates, no item responses of the personality questionnaire and no records of students outside the analytic sample. Everything else that the models use (ratings on the 1 to 5 scale, standardised traits, indicators of ratings at the ends of the scale or at the starting value of a control) is derived by `R/01_prepare.R`.

Two points about the ratings matter for anyone who reuses the data:

- The software stores the starting value of a control that a student did not move (size 0.189, temperature 0.5, weight 0.5, distance 0). Such a value can be a rating or no answer; the data do not tell the two apart. The article reports a sensitivity analysis without these ratings (Section 2.8 of the analysis plan).
- Size is not recorded on a linear scale. The analysis takes its square root before rescaling.

## How to reproduce the results

Run every command from the root folder of the package.

**Quick route: tables and figures from the bundled results (one to two minutes)**

```
Rscript R/01_prepare.R
Rscript --vanilla R/03_outputs.R
Rscript R/04_manuscript_tables.R
quarto render R/supplement.qmd
Rscript R/08_supplement_pdf.R    # optional
```

`01_prepare.R` takes a few seconds and stops with an error if a check fails (300 students, 3,458 rows, 23 classes, numbers of ratings at the starting values). When no fitted model is present, `03_outputs.R` uses the posterior summaries in `summaries/` and writes `output/tables.rds`, `output/numbers.rds`, CSV files and the figures (`output/figures/`). `04_manuscript_tables.R` writes Tables 1 to 5 and Figures 2 to 4 of the article to `output/tables_and_figures.docx`. `quarto render` builds the Supplementary Material from the same tables and figures and writes `R/supplement.html`; it needs Quarto 1.4 or later. `08_supplement_pdf.R` prints it to `output/supplement.pdf` with Microsoft Edge or Google Chrome in headless mode; this step is optional. The results can be compared with `supplement/`.

**Full route: estimate the models**

```
Rscript R/01_prepare.R
Rscript R/02_models.R freq      # frequentist checks and variance decomposition, about 8 minutes
Rscript R/02_models.R pilot     # main model for liking, about 9 minutes on 6 cores
Rscript R/02_models.R main      # the other four main models
Rscript R/02_models.R extra     # validity model and related descriptives
Rscript R/02_models.R sens      # sensitivity analyses S1 to S8
Rscript R/02_models.R s9        # sensitivity analysis S9 (ratings at a starting value)
Rscript --vanilla R/03_outputs.R
Rscript R/04_manuscript_tables.R
quarto render R/supplement.qmd
Rscript R/08_supplement_pdf.R    # optional
```

A single Gaussian model takes roughly 7 to 20 minutes and a model for course grades longer; the 39 Bayesian models together need several hours on a 12-core computer. The time each model took for the article is stored in `summaries/diagnostics/`. You can run any subset of the stages: `03_outputs.R` uses a freshly fitted model where there is one and the bundled summary otherwise. `sens` and `s9` accept model names, for example `Rscript R/02_models.R sens s4_liking`.

The scripts use all cores but one. Set the environment variable `N_CORES` to use fewer. Fitted models are large (70 to 100 MB each) and are therefore not part of this package.

## What to expect when you re-estimate

Seeds are fixed, but Markov chain Monte Carlo results still depend on the software versions and the operating system. Expect posterior medians to agree with the article to about the second decimal place. As a check, the main model for liking was estimated again from this package: its seven average effects differed from the reported ones by at most 0.0005 scale points, and no conclusion changed. The frequentist models reproduced the stored estimates to the fifth decimal place.

A Bayes factor close to a threshold of the decision rule (3 or 1/3) can fall on the other side in a new run. Where this matters, the article says so.

One model, `s8_grades`, was estimated with six chains for the article; the script estimates it with five.

## Software

- R 4.5 or later with the packages `tidyverse`, `brms`, `rstan`, `posterior`, `bayestestR`, `bayesplot`, `lme4`, `ordinal`, `psych`, `future`, `future.apply`, `lemon`, `scales`, `ragg`, `officer`, `flextable` and `xml2`; `svglite` is used for the figures when it is installed.
- A C++ toolchain for Stan (on Windows: Rtools).
- For the Supplementary Material: Quarto 1.4 or later (included in recent RStudio) and the R packages `knitr`, `rmarkdown`, `htmltools` and `base64enc`; for its PDF, Microsoft Edge or Google Chrome.
- The versions used for the article are listed in `session_info.txt`. The models were estimated with brms 2.23.0 and rstan 2.32.7 under R 4.5.1; the last sensitivity analysis (S9) with brms 2.24.1 under R 4.6.2.

If Stan models fail to compile with an error such as `'void_t' is not a member of 'std'`, your `rstan` is older than your `StanHeaders` and asks for an outdated C++ standard. Create a file with the line

```
CXX17FLAGS += -std=gnu++17
```

(and the same for `CXX14FLAGS` and `CXXFLAGS`), and point the environment variable `R_MAKEVARS_USER` to it before you start R.

## Bundled results

`summaries/` contains what `03_outputs.R` and `04_manuscript_tables.R` need when no model has been fitted:

- `models/`: posterior summaries of each of the 39 Bayesian models; `diagnostics/`: their convergence diagnostics and run times.
- `tables.rds` and `numbers.rds`: every table and every number reported in the article.
- `freq_summary.rds` and `extra/`: results of the frequentist models and of the additional analyses.

Three inputs cannot be computed from the public data and are always read from `summaries/`:

- `participant_flow.rds` and `flow_checks.rds`: how the analytic sample was selected from the raw records. The records that were not analysed are not shared.
- `old_analysis.rds`: the estimates of the originally submitted analysis, used for the table that compares the two analyses.

Class labels and school names in these files were replaced by the codes of the data file.

## Analysis plan

`analysis_spec.md` is the plan that was written before the models were estimated. Every later change is recorded in it with its date and reason, including the changes made after results had been seen (the rescaled priors of the model for course grades, the simplified decision rule and sensitivity analysis S9). References to files that are not shared were adapted to this package; nothing else was changed.

## Licence and contact

The data, the documentation and the Supplementary Material are licensed under CC BY 4.0, and the code in `R/` under the MIT License; see `LICENSE.md`.

Questions about the data or the code can be asked through the issue tracker of this repository.
