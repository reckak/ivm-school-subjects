# Analysis specification for the revision

Fixed on 2026-12-01, before any of the models below were estimated.
All code, comments, labels and outputs are in English.

## 0. Ground rules

- Project root: the root folder of the project (in this package: the package root). R: R 4.5.1 (`Rscript`).
- Never run `new_script.R` (it is a non-linear exploratory script; use it only as a source of code).
- Never modify the raw data, `new_script.R`, the saved fits and the figures of the submitted analysis (none of them is part of this package).
- Scripts live in `R/`, are saved as UTF-8, and run from the package root with `Rscript R/<file>.R`.
- Every script runs top to bottom in a clean session. No `setwd()`, no absolute paths, `set.seed(2026)`.
- Cores: `n_cores <- parallel::detectCores() - 1` at the top of each script; never use more than that in total.
- Estimated models are cached in `models/` and are never re-estimated when the cache is valid.
- Do not change the model specification. If something fails (divergences, singular fits, disagreement
  between lmer and brms, a check that does not hold), stop and report it.

## 1. Data (`01_data.R`; not shared, its derivations are repeated in `R/01_prepare.R` from `data/ivm_analysis.csv`)

Inputs: the school file (questionnaire and course grades) and the export of the IVM software (`na = c("", "NA")`); not shared. The public file `data/ivm_analysis.csv` holds the analytic sample after steps 1-7.
Reuse the preparation in `new_script.R` lines 1-203 and 719-755, with the changes listed here.

1. `full_join` the two files (by `id`, `sex`, `grade_class`); fill `grade` and `class` from `grade_class`.
   Drop `name_first`, `name_last` immediately.
2. Big Five scale scores `bfi_ext, bfi_agr, bfi_con, bfi_est, bfi_int` are in the file; set them to NA
   when more than 3 of the 50 `ipip_` items are missing.
3. Long format: one row per student x subject where both a course grade (`zn_*`) and IVM ratings exist.
   Rename the grade columns to ASCII early. Subject mapping (IVM column prefix -> code -> label):
   `cesky_jazyk` cj **Czech**; `anglictina`/`anglicky_jazyk` aj **Eng**; `dejepis` d **Hist**;
   `obcanska_vychova`/`vychova_k_obcanstvi` vko **Civ**; `zemepis` z **Geo**; `matematika` m **Math**;
   `prirodopis` pr **NatSci**; `fyzika` f **Phys**; `hudebni_vychova` hv **Mus**; `vytvarna_vychova` vv **Art**;
   `telocvik`/`tv_divky` tv **PE**; `informatika` inf **ICT**; `chemie` ch **Chem**.
   `subject` is a factor with the labels above in exactly this order.
4. Rescaling: `size <- sqrt(size)`; then each of distance, size, temperature, weight `* 4 + 1` (range 1-5).
   `grade_num <- 6 - grade` (5 = best). **`liking <- 6 - distance`** (the old script used `5 - distance`,
   which gave a 0-4 scale). Outcome names: `grade_num`, `liking`, `teacher` (temperature),
   `importance` (size), `difficulty` (weight).
5. For each student and each of the four ratings: if the SD across that student's subjects is 0, set that
   rating to NA for that student.
6. Exclude one grade-7 class of School B. `class <- paste(school, grade_class)`; `class_subject <- paste(class, subject)`.
7. Keep students with complete gender, grade level and all five Big Five scores.
8. Predictors (computed on the one-row-per-student table of the final sample, then merged to long):
   `fem` = -0.5 boys (sex 1), +0.5 girls (sex 2); `grd` = grade level minus 7.5;
   `ext, agr, con, est, int` = z-scores of the Big Five scale scores.
9. Extra columns: `student` (factor), `school`, `grade4` (ordered factor of the original Czech grade with
   4 and 5 merged, coded so that higher = better), `academic` (TRUE for the nine subjects other than
   Mus, Art, PE, ICT), `domain` (languages: Czech, Eng; stem: Math, Phys, Chem, NatSci, ICT;
   humanities: Hist, Civ, Geo; arts_pe: Mus, Art, PE), and `cens_<rating>` flags ("left"/"none"/"right")
   for ratings exactly at 1 or 5.

Checks that must hold (`stopifnot`): 300 students; 3,458 rows; 23 classes; 3 schools; no duplicated
student x subject; all outcomes within [1, 5]; 58 missing `importance`, no other missing outcomes;
rows per subject Czech 300, Eng 300, Hist 300, Civ 210, Geo 300, Math 300, NatSci 300, Phys 300,
Mus 252, Art 263, PE 263, ICT 207, Chem 163.

Outputs in `derived/` (`participant_flow.rds`: bundled in `summaries/`): `analysis_long.rds`, `analysis_students.rds`, `participant_flow.rds`
(IVM records, linked to school records, with grades, with complete Big Five, after class exclusion),
`descriptives.rds` (Table 1 sex x grade level; Table 2 n, M, SD, skewness; grade distribution by subject;
class sizes; students and classes per school; subject x school x grade-level availability).

## 2. Models (`R/02_models.R`)

brms with the rstan backend. Cache: `brm(file = "models/<name>", file_refit = "on_change")`.
Sampling: 6 chains, 1,000 warmup + 1,500 sampling each, `adapt_delta = 0.95`, `seed = 2026`.

### 2.1 Main models

Ratings (liking, teacher, importance, difficulty), all 13 subjects, Gaussian:

```r
bf(y ~ 0 + subject + fem + grd + ext + agr + con + est + int +
     (0 + fem + grd + ext + agr + con + est + int || subject) +
     (1 | student) + (1 | class) + (1 | class_subject),
   sigma ~ 0 + subject)
```

Course grades, nine academic subjects, cumulative probit:

```r
bf(grade4 | thres(gr = subject) ~ fem + grd + ext + agr + con + est + int +
     (0 + fem + grd + ext + agr + con + est + int || subject) +
     (1 | student) + (1 | class) + (1 | class_subject),
   family = cumulative("probit"))
```

Priors: the seven slopes `normal(0, 0.5)`; subject means `normal(3, 2)` (ratings); thresholds
`normal(0, 2)` (grades); SDs of the slopes across subjects half-`normal(0, 0.3)`; SDs of the student,
class and class_subject intercepts half-`normal(0, 1)`; log-sigma coefficients `normal(0, 1)`.

File names: `main_liking`, `main_teacher`, `main_importance`, `main_difficulty`, `main_grades`.

### 2.2 Order of work

1. Frequentist cross-check, cached in `models/freq/`: for each rating
   `lmer(y ~ 0 + subject + subject:(fem + ... + int) ... )` re-expressed with sum contrasts so that the main
   effects are the unweighted means over subjects, with `(1 | student) + (1 | class) + (1 | class_subject)`;
   for grades the same with `ordinal::clmm` (probit link, nine subjects). Report singular fits.
2. Pilot: `main_liking`. Report wall time, R-hat, bulk and tail ESS, divergences, agreement of the average
   effects with lmer, and prior-versus-posterior for every SD parameter. **Stop here and report.**
3. Remaining four main models, one after another, chains in parallel.
4. Sensitivity set, two models at a time (5 chains each) via `future`.

### 2.3 Additional analyses

- Variance decomposition for all five outcomes: `y ~ 1 + (1 | subject) + (1 | student) + (1 | class) +
  (1 | class_subject)` (lmer; grades on the nine academic subjects, Gaussian).
- Validity of the ratings: within-student and between-student correlations of the four ratings and the
  grade (subject means removed first); and `main_validity`: grade (probit, nine subjects) regressed on the
  within-student and between-student components of the four ratings plus the seven covariates, with
  `(0 + within components || subject) + (1 | student) + (1 | class) + (1 | class_subject)`.
- Gender gap in liking and importance by school and subject (raw means, n).

### 2.4 Sensitivity set (fixed in advance)

| Code | Change relative to the main model | Outcomes |
|---|---|---|
| S1 | Gaussian instead of probit (`grade_num`, `sigma ~ 0 + subject`) | grades |
| S2 | slope-SD prior half-normal(0, 0.5) | all five |
| S3 | `+ (1 | student:domain)` | all five |
| S4 | censored Gaussian (`y | cens(cens_y)`) | difficulty, teacher |
| S5 | `+ (0 + fem | class_subject)` | liking, importance |
| S6 | prior SD of the slopes 0.25 / 0.5 / 1 for the Bayes factors (analytic, no refit) | all five |
| S7 | `+ school` as a fixed effect | all five |

File names `s1_grades`, `s2_liking`, ... .

### 2.5 Convergence criteria (amendment of 2026-12-01, made after `main_liking` and `main_teacher` were sampled and before any other model; no estimate was used to set it)

A model is accepted when: max R-hat < 1.01; no divergent transitions (a model with divergences at
`adapt_delta = 0.95` is re-estimated once at 0.99); bulk and tail ESS >= 1,000 for every reported
quantity (average effects, subject-specific effects, SDs of the slopes across subjects, student and
class_subject SDs); bulk and tail ESS >= 400 for the SD of the class intercepts, a nuisance parameter
that sits near zero. Max-treedepth hits are recorded but are not a criterion.

### 2.6 Amendments of 2026-12-01 made after the first fit of `main_grades` (stated openly because they were made after seeing that fit)

1. **Longer chains for the probit models.** `main_grades` at 6 x 1,500 draws failed rule 2.5 on one
   parameter (SD of the class intercepts: R-hat 1.014, bulk ESS 731). All probit models
   (`main_grades`, `main_validity`, `s2_grades`, `s3_grades`, `s7_grades`, `s8_grades`) therefore use
   1,000 warmup + 3,000 sampling iterations per chain. Nothing else changes; rule 2.5 is not relaxed.
2. **Added sensitivity model S8 (grades only): priors rescaled to the latent scale.** The slope prior
   `normal(0, 0.5)` was chosen for outcomes on a 1-5 scale with a total SD of about 1.2. In the probit
   model the residual SD is fixed at 1 and the student intercept SD is about 1.9, so the total latent SD
   is about 2.3 and the same prior is roughly twice as tight in standardized terms. The first fit showed
   it is not weakly informative there: the average gender effect was 0.59 against 0.83 in the
   frequentist fit, a difference that matches the shrinkage expected from this prior. The main model
   keeps the pre-specified priors. `s8_grades` doubles every scale prior: slopes `normal(0, 1)`,
   slope SDs half-`normal(0, 0.6)`, other SDs half-`normal(0, 2)`, thresholds `normal(0, 4)`.
   Both are reported side by side, and the choice of which to present as primary is left to the authors.
3. **Outcome of amendments 1 and 2 (recorded 2026-12-01, evening).** With 3,000 sampling iterations
   `main_grades` had one divergent transition at `adapt_delta = 0.95` and was re-estimated once at 0.99,
   as rule 2.5 prescribes; it then passed (max R-hat 1.008, no divergences). `s8_grades` passed at 0.95.
   Both lead to the same reading of the 95% HPDIs; the estimates of `s8_grades` agree with the
   frequentist fit (gender 0.76 versus 0.83, against 0.59 under the pre-specified prior).
4. **Sensitivity variants on the rescaled prior (added 2026-12-01 after seeing both grade fits).** So that
   the sensitivity table is complete whichever grades model the authors present as primary, three more
   probit models repeat S2, S3 and S7 with the S8 priors: `s8s2_grades` (S8 priors, slope-SD prior
   half-`normal(0, 1.0)`), `s8s3_grades` (S8 priors, `+ (1 | student:domain)`), `s8s7_grades` (S8 priors,
   `+ school`). They are estimated last, with the settings of amendment 1. S6 is applied to every model
   relative to its own slope prior (half, same, double the prior SD).
5. **S4 extended to all four ratings (added 2026-12-01 after seeing the posterior predictive checks of the
   main models).** The checks show observed mass piled up at the upper end of the scale that the Gaussian
   models do not reproduce, most clearly for liking. The censored Gaussian model, pre-specified for
   difficulty and teacher relationship only, is therefore also estimated for liking and importance
   (`s4_liking`, `s4_importance`).
6. **Effect size for grades in percentage points.** The population-averaged change in the probability of
   the top grade (Section 3) assumes normally distributed student intercepts and reproduces the observed
   share of top grades only to within 3-5 percentage points. The reported effect size is therefore the
   sample-averaged contrast: for every student x subject row, the model-implied probability of the top
   grade with the predictor set 0.5 above versus 0.5 below (gender: girl versus boy), keeping the row's
   other predictors and the estimated student, class and class_subject intercepts; averaged over rows
   within a subject and then over the nine subjects. The population-averaged version is kept as a check.
7. **Primary model for course grades (decision of the authors, 2026-12-01).** `s8_grades` (priors rescaled
   to the latent scale) is presented as the primary model for course grades; `main_grades` (priors fixed in
   advance) is reported as a sensitivity analysis. The manuscript states that the rescaling was made after
   the first fit.

### 2.7 Amendments of 2026-12-02 made after the first run of the sensitivity set (sampler settings only; no model, prior or criterion is changed)

1. **Initial values for the censored models (S4).** With the default random initial values on (-2, 2)
   every chain of `s4_teacher` and `s4_difficulty` failed to initialise at both `adapt_delta` values: a
   small initial residual SD combined with a predicted mean near zero gives a log-likelihood of minus
   infinity for the observations censored at 5. The four S4 models are therefore started from random
   initial values on (-0.5, 0.5) (`init = 0.5`), which keeps the chains dispersed; only if this still
   fails are all chains started at zero (`init = 0`). The files left by the failed runs contain no draws
   and are replaced.
2. **Longer chains for five sensitivity models that narrowly missed rule 2.5.** `s1_grades` (SD of the
   class intercepts: R-hat 1.014, tail ESS 367), `s3_liking` (SD of student:domain: R-hat 1.020),
   `s3_teacher` (SD of the grade-level slope: R-hat 1.012, bulk ESS 883), `s5_liking` (SD of the gender
   slope across class_subject: tail ESS 780) and `s7_teacher` (SD of the grade-level slope: bulk ESS 884)
   are re-estimated once with 1,000 warmup + 3,000 sampling iterations per chain, the setting of
   amendment 2.6.1 (`s3_teacher` at `adapt_delta = 0.99`, where its first run ended). Rule 2.5 is not
   relaxed. A model that still misses it is not estimated a third time: its estimates are shown in the
   sensitivity table and marked as not meeting the convergence criteria.
3. **Outcome of the first run (recorded 2026-12-02).** Seventeen of the 24 sensitivity fits met rule 2.5
   (including `s8_grades` and the three composite variants), five missed it narrowly (item 2) and two
   could not be initialised (item 1). In none of the five did a reported average effect fail on R-hat or
   on the sign and width of its interval; the failures concern standard deviations that sit near zero.
4. **State of the re-estimation (recorded 2026-12-02, 01:10).** The job for items 1 and 2 was started at
   00:51 and stopped at 01:10 at the authors' request, to be continued later. `s1_grades` had finished and
   meets rule 2.5 (5 x 3,000 draws, `adapt_delta = 0.95`, max R-hat 1.007, no divergences). Still to be
   estimated with the same command: `s3_liking`, `s3_teacher`, `s5_liking`, `s7_teacher`, `s4_teacher`,
   `s4_difficulty`, `s4_liking`, `s4_importance`. In a timing test `init = 0.5` also failed to initialise
   `s4_teacher` and `s4_difficulty`, so the S4 models fall back to `init = 0`, as item 1 provides. The
   diagnostics of the first runs of the five models of item 2 are kept in
   the internal logs (not part of this package).
5. **Outcome of the re-estimation (recorded 2026-12-02, 16:00).** The remaining eight models were
   estimated between 13:57 and 16:00. The four re-estimated models of item 2 (`s3_liking`, `s3_teacher`,
   `s5_liking`, `s7_teacher`) now meet rule 2.5; `s7_teacher` had one divergence at
   `adapt_delta = 0.95` and was refitted once at 0.99, as rule 2.5 provides. No posterior median of an
   average effect differs from the first run by more than 0.003. All four S4 models failed to
   initialise with `init = 0.5` and were started at zero (`init = 0`). `s4_difficulty`, `s4_liking` and
   `s4_importance` meet rule 2.5. `s4_teacher` misses it on one parameter (SD of the grade-level slope
   across subjects: bulk ESS 811, required 1,000; max R-hat 1.006, no divergences). As item 2 lays
   down, it is not estimated again: its estimates are shown in the sensitivity table and marked as not
   meeting the convergence criteria. Of the 26 sensitivity fits (the 24 of item 3 and the S4 models for
   liking and importance of amendment 2.6.5), all but `s4_teacher` meet rule 2.5.

### 2.8 Amendment of 2026-12-14: sensitivity analysis S9, ratings left at the starting value of a control (post hoc)

This analysis was not part of the set fixed in advance. It was added after all results above had been
seen, when the authors confirmed the starting values of the four controls of the IVM software. The
software stores the starting value of a control that the student did not move, so a stored starting
value may be a non-response. S9 tests whether such values affect the results.

Starting values (raw scale of the IVM software, as in `data/ivm_analysis.csv`; exact match): size 0.189 (importance), temperature 0.5
(teacher relationship), weight 0.5 (difficulty), distance 0 (liking = 5 after rescaling).

- **S9a.** Importance, teacher relationship and difficulty are set to missing where their own control is
  at its starting value. Liking is set to missing only where the distance is 0 and all three other
  controls are at their starting values as well (a subject that was not touched at all).
- **S9b.** As S9a, and liking is additionally set to missing in every row with distance 0. This is a
  deliberately strict bound: distance 0 is also the genuine maximum of liking, so S9b removes real
  top ratings (unevenly across subjects) and can bias the estimates, not only make them less precise.

Flags are computed by `01c_default_flags.R` (not shared; repeated in `R/01_prepare.R`) and stored in `derived/default_flags.rds`;
`analysis_long.rds` is not changed. Expected numbers of ratings removed in the analytic sample
(from `summaries/flow_checks.rds`): importance 260, teacher relationship 100, difficulty 175,
liking 1 (S9a) and 256 (S9b).

Models (stage `s9` of `02_models.R`): `s9a_liking`, `s9a_teacher`, `s9a_importance`, `s9a_difficulty`,
`s9b_liking`, each with the formula, priors and sampler settings of its main model (Section 2.1);
`s9a_validity` and `s9b_validity` with the specification of `main_validity` (Section 2.3), the
within- and between-student components being recomputed from the modified ratings. Fitted like the
sensitivity set (two models at a time, five chains each). Rule 2.5 applies; as in 2.7, a model that
misses it is re-estimated once and then shown and marked.

Who leaves a control at its starting value: for each control, `lme4::glmer(at_start ~ fem + grd + ext +
agr + con + est + int + (1 | student) + (1 | subject), family = binomial)` on the 3,458 rows of the
analytic sample (for size additionally without the five students whose size value is constant).
Reported as odds ratios with 95% Wald intervals; cached in `models/freq/`.

Reported: average effects, Bayes factors and labels next to the main models (format of the sensitivity
table), the coefficients of the validity model, and the numbers of ratings removed by subject.

Software (recorded 2026-12-14). All models up to 2026-12-02 were estimated with R 4.5.1, brms 2.23.0,
rstan 2.32.7 and StanHeaders 2.32.10. By 2026-12-14 the package library of the computer had been
updated, and the S9 models were estimated with R 4.6.2, brms 2.24.1, rstan 2.32.7 and StanHeaders
2.39.1.1 (lme4 2.1.0 for the logistic models). To compile Stan models with this combination the C++
standard was set to C++17 for the session (`-std=gnu++17` in a Makevars file given by
`R_MAKEVARS_USER`); no model, prior or sampler setting is affected. `s9a_liking` differs from
`main_liking` by one observation and therefore also serves as a check that the two software versions
give the same results. The summaries (`03_outputs.R`) are computed with R 4.6.2 from the stored fits.
In the validity models a student-by-subject row drops out when any of its four ratings is missing,
because the model contains the within-student components of all four ratings.

Outcome of the first run (recorded 2026-12-14, 23:00). The seven S9 models were estimated between 22:14
and 22:55. Rows used: `s9a_liking` 3,457, `s9a_teacher` 3,358, `s9a_importance` 3,140, `s9a_difficulty`
3,283, `s9b_liking` 3,202, `s9a_validity` 2,126, `s9b_validity` 2,034, as expected from the flags. No model
had a divergent transition; the largest R-hat was 1.006. Five models met rule 2.5. Two missed it narrowly
on the effective sample size of one reported quantity (`s9a_teacher`: bulk ESS 866; `s9a_importance`: tail
ESS 944) and are re-estimated once with 1,000 warmup + 3,000 sampling iterations per chain, the setting
used for the same purpose in Section 2.7 (sampler setting only). The average effects of `s9a_liking`
agree with those of `main_liking` to within 0.002 scale points, so the two software versions give the
same results.

Outcome of the re-estimation (recorded 2026-12-14, 23:25). `s9a_teacher` and `s9a_importance` were
re-estimated between 22:56 and 23:18 with 5 x 3,000 sampling iterations and now meet rule 2.5 (max R-hat
1.003 in both, no divergences, smallest ESS of a reported quantity 1,598 and 2,190). All seven S9 models
are therefore accepted. In the first, shorter run the Bayes factor of the gender difference in importance
under S9a was 2.76; in the accepted run it is 3.005, on the threshold of the decision rule. The report
says so and does not treat the resulting label as a change.

## 3. Quantities reported (`R/03_outputs.R`)

- Subject-specific effect of predictor p in subject j: population-level slope + subject deviation.
- **Average effect**: per posterior draw, the unweighted mean of the subject-specific effects over the
  subjects in the model. Also reported for the ratings over the nine academic subjects only.
- Heterogeneity: SD of the slopes across subjects (model parameter), median and 95% HPDI.
- Point estimate = posterior median; intervals = 95% HPDI (99% HPDI additionally for the figures).
- Probability of direction for every effect.
- Bayes factor BF10 for the average effects only: Savage-Dickey, posterior density at 0 from a normal
  approximation, prior density at 0 for the same quantity,
  `integrate` over tau ~ half-normal(0, 0.3) of `dnorm(0, 0, sqrt(0.5^2 + tau^2 / K))`, K = number of
  subjects. Reported to two decimals, capped as "> 100".
- Decision rule for the average effects: **supported** = 95% HPDI excludes 0 and BF10 > 3;
  **tentative** = 95% HPDI excludes 0 and 1/3 <= BF10 <= 3; **evidence for no effect** = BF10 < 1/3;
  **inconclusive** otherwise.
  **Amended on 2026-12-14 (after the results had been seen): three labels instead of four.**
  **supported** = 95% HPDI excludes 0 and BF10 > 3; **evidence for no effect** = BF10 < 1/3;
  **inconclusive** = everything else. The thresholds are unchanged; the label "tentative" is dropped and
  the effects that carried it (95% HPDI excludes 0, 1/3 <= BF10 <= 3) are now inconclusive. Tables mark
  an inconclusive effect whose 95% HPDI excludes 0. Reason: in the submitted manuscript, effects with a
  95% HPDI that excluded 0 and BF10 = 1.24 and 1.98 were called inconclusive and were not interpreted,
  and Reviewer 2 (comment 3) called this reading appropriate and asked for it to be applied
  consistently. A separate label for the same pattern would depart from it. The change is conservative:
  it moves effects out of a category that invited interpretation (in the primary models: gender and
  liking, gender and importance, Conscientiousness and difficulty, Conscientiousness and course grades,
  and three effects with BF10 < 1) and moves none into "supported".
- Effect sizes: ratings - coefficient divided by the pooled within-subject SD of the outcome
  (gender = standardized mean difference, traits = SD change per 1 SD of the trait); grades - latent SD
  units and the change in the probability of the top grade.
- Diagnostics per model: max R-hat, min bulk and tail ESS, number of divergences, Bayesian R2
  (marginal and conditional), posterior predictive checks by subject.
- Old-versus-new table of the average effects (old values from the saved fits of the submitted analysis; bundled in `summaries/old_analysis.rds`).

Summaries are cached in `output/summaries/` (bundled copies in `summaries/`). Figures are saved as SVG in `output/figures/`:
average effects 32 x 15 cm, subject-specific effects 30 x 36 cm, in the style of the original
`plots/avg.png` and `plots/hpd.png` (plot code in `new_script.R` lines 1269-1339 and 1363-1450).
