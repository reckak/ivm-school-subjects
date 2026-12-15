# Step 1: data preparation (analysis_spec.md, Section 1, and the starting-value flags of Section 2.8)
# Run from the package root: Rscript R/01_prepare.R
#
# Reads data/ivm_analysis.csv (one row per student x subject of the analytic sample, raw slider
# values on the 0-1 scale of the IVM software) and derives every variable the models use:
#   - the four ratings on the 1-5 scale (square root of size before rescaling; liking = 6 - distance),
#     with a rating set to missing for a student whose rating does not vary across subjects
#     (this applies to the importance ratings of five students),
#   - the predictors fem, grd and the z-scores of the Big Five scale scores (one row per student),
#   - grade_num, grade4, academic, domain, class_subject and the cens_<rating> flags,
#   - the flags for ratings left at the starting value of a control (S9, Section 2.8).
# The original data steps that select the sample (linking of the records, exclusion of one class,
# complete Big Five scores) were applied before the public file was written; the participant flow
# is bundled in summaries/participant_flow.rds.
# Writes derived/analysis_long.rds, derived/analysis_students.rds, derived/descriptives.rds,
# derived/default_flags.rds and derived/default_flags_by_subject.rds.

suppressPackageStartupMessages(library(tidyverse))

set.seed(2026)

dir.create("derived", showWarnings = FALSE, recursive = TRUE)

subject_labels <- c(cj = "Czech", aj = "Eng", d = "Hist", vko = "Civ", z = "Geo",
                    m = "Math", pr = "NatSci", f = "Phys", hv = "Mus", vv = "Art",
                    tv = "PE", inf = "ICT", ch = "Chem")
bfi <- c("bfi_ext", "bfi_agr", "bfi_con", "bfi_est", "bfi_int")
outcomes <- c("grade_num", "liking", "teacher", "importance", "difficulty")
ratings <- c("liking", "teacher", "importance", "difficulty")

# 1. Read ---------------------------------------------------------------------------------------

raw <- read_csv("data/ivm_analysis.csv", na = "",
                col_types = cols(student = "c", school = "c", class = "c", grade_level = "i", gender = "c",
                                 subject = "c", grade = "i", .default = "d"))
stopifnot(identical(names(raw), c("student", "school", "class", "grade_level", "gender", bfi, "subject",
                                  "grade", "distance", "size", "temperature", "weight")),
          all(raw$subject %in% subject_labels), all(raw$gender %in% c("boy", "girl")))

# In the derived files `grade` is the grade level (6-9) and `grade_cz` the Czech course grade (1-5)
df_long <- raw %>%
  transmute(student, school = paste("School", school), class, sex = if_else(gender == "girl", 2, 1),
            grade_cz = as.double(grade), grade = as.double(grade_level), across(all_of(bfi)),
            code = names(subject_labels)[match(subject, subject_labels)],
            subject = factor(subject, levels = subject_labels),
            distance, size, temperature, weight)

# Starting-value flags on the raw scale (Section 2.8; exact match as dplyr::near):
# size 0.189 (importance), temperature 0.5 (teacher), weight 0.5 (difficulty), distance 0 (liking 5)
start_values <- c(size = 0.189, temperature = 0.5, weight = 0.5, distance = 0)
size_mode <- as.numeric(names(which.max(table(df_long$size))))   # the starting size is the most frequent size
stopifnot(near(size_mode, start_values[["size"]]))
raw_flags <- df_long %>%
  transmute(student, subject,
            def_importance = near(size, start_values[["size"]]),
            def_teacher = near(temperature, start_values[["temperature"]]),
            def_difficulty = near(weight, start_values[["weight"]]),
            dist0 = near(distance, start_values[["distance"]]),
            all_default = def_importance & def_teacher & def_difficulty)

# 4. Rescaling ----------------------------------------------------------------------------------

df_long <- df_long %>%
  mutate(size = sqrt(size),
         across(c(distance, size, temperature, weight), ~ .x * 4 + 1),
         grade_num = 6 - grade_cz,
         liking = 6 - distance) %>%
  rename(teacher = temperature, importance = size, difficulty = weight) %>%
  select(-distance)

# 5. Zero within-student variance of a rating -> NA for that student ----------------------------

df_long <- df_long %>%
  group_by(student) %>%
  mutate(across(all_of(ratings), ~ if (isTRUE(sd(.x, na.rm = TRUE) == 0)) NA_real_ else .x)) %>%
  ungroup()

# 6. Class identifiers --------------------------------------------------------------------------

df_long <- df_long %>% mutate(class_subject = paste(class, subject))

# 8. Predictors on the one-row-per-student table ------------------------------------------------

students <- df_long %>%
  distinct(student, sex, school, grade, class, across(all_of(bfi))) %>%
  mutate(fem = sex - 1.5,
         grd = grade - 7.5,
         ext = as.double(scale(bfi_ext)),
         agr = as.double(scale(bfi_agr)),
         con = as.double(scale(bfi_con)),
         est = as.double(scale(bfi_est)),
         int = as.double(scale(bfi_int)))

stopifnot(!anyDuplicated(students$student))

# 9. Extra columns ------------------------------------------------------------------------------

censor <- function(x) case_when(x == 1 ~ "left", x == 5 ~ "right", !is.na(x) ~ "none")

df_long <- df_long %>%
  left_join(students %>% select(student, fem, grd, ext, agr, con, est, int), by = "student") %>%
  mutate(student = factor(student),
         grade4 = factor(5 - pmin(grade_cz, 4), levels = 1:4, ordered = TRUE),
         academic = !subject %in% c("Mus", "Art", "PE", "ICT"),
         domain = case_when(subject %in% c("Czech", "Eng") ~ "languages",
                            subject %in% c("Math", "Phys", "Chem", "NatSci", "ICT") ~ "stem",
                            subject %in% c("Hist", "Civ", "Geo") ~ "humanities",
                            subject %in% c("Mus", "Art", "PE") ~ "arts_pe"),
         across(all_of(ratings), censor, .names = "cens_{.col}")) %>%
  select(student, school, class, class_subject, subject, code, academic, domain,
         sex, grade, all_of(bfi), fem, grd, ext, agr, con, est, int,
         grade_cz, grade4, all_of(outcomes), starts_with("cens_"))

students <- students %>%
  mutate(student = factor(student, levels = levels(df_long$student)))

# Checks ----------------------------------------------------------------------------------------

rows_per_subject <- c(Czech = 300L, Eng = 300L, Hist = 300L, Civ = 210L, Geo = 300L,
                      Math = 300L, NatSci = 300L, Phys = 300L, Mus = 252L, Art = 263L,
                      PE = 263L, ICT = 207L, Chem = 163L)
n_missing <- colSums(is.na(df_long[outcomes]))

stopifnot(
  n_distinct(df_long$student) == 300,
  nrow(df_long) == 3458,
  n_distinct(df_long$class) == 23,
  n_distinct(df_long$school) == 3,
  !anyDuplicated(df_long[c("student", "subject")]),
  all(df_long[outcomes] >= 1 & df_long[outcomes] <= 5, na.rm = TRUE),
  n_missing[["importance"]] == 58,
  sum(n_missing) == 58,
  n_distinct(df_long$student[is.na(df_long$importance)]) == 5,
  identical(c(table(df_long$subject)), rows_per_subject[levels(df_long$subject)]),
  !anyNA(df_long$domain),
  # each class belongs to one school and one grade level
  nrow(distinct(df_long, class, school, grade)) == 23
)

# Starting-value flags (Section 2.8) ------------------------------------------------------------

flag_vars <- c("def_importance", "def_teacher", "def_difficulty", "dist0", "all_default")
flags <- raw_flags %>%
  mutate(student = factor(student, levels = levels(df_long$student)))
stopifnot(nrow(flags) == 3458, !anyNA(flags[flag_vars]),
          identical(paste(flags$student, flags$subject), paste(df_long$student, df_long$subject)))

# Ratings removed: non-missing in the analytic data and flagged
removed <- bind_cols(flags, df_long %>% select(all_of(ratings))) %>%
  transmute(subject,
            importance = !is.na(importance) & def_importance,
            teacher = !is.na(teacher) & def_teacher,
            difficulty = !is.na(difficulty) & def_difficulty,
            liking_s9a = !is.na(liking) & dist0 & all_default,
            liking_s9b = !is.na(liking) & dist0)
by_subject <- removed %>%
  group_by(subject) %>%
  summarise(n_rows = n(), across(c(importance, teacher, difficulty, liking_s9a, liking_s9b), sum),
            .groups = "drop") %>%
  mutate(subject = as.character(subject))
by_subject <- bind_rows(
  by_subject,
  summarise(by_subject, subject = "Total", across(-subject, sum))
)
totals <- by_subject %>% filter(subject == "Total")

# Expected numbers of ratings removed (Section 2.8)
stopifnot(totals$importance == 260, totals$teacher == 100, totals$difficulty == 175,
          totals$liking_s9a == 1, totals$liking_s9b == 256)

# Descriptives ----------------------------------------------------------------------------------

table1 <- students %>%
  count(sex = factor(sex, levels = 1:2, labels = c("boys", "girls")), grade) %>%
  pivot_wider(names_from = grade, values_from = n, values_fill = 0)

describe_vars <- function(data, vars) {
  data %>%
    pivot_longer(all_of(vars), names_to = "variable") %>%
    mutate(variable = factor(variable, levels = vars)) %>%
    group_by(variable) %>%
    summarise(n = sum(!is.na(value)),
              M = mean(value, na.rm = TRUE),
              SD = sd(value, na.rm = TRUE),
              skewness = psych::skew(value, na.rm = TRUE))
}

table2 <- bind_rows(
  describe_vars(df_long, outcomes) %>% mutate(level = "student x subject"),
  describe_vars(students, bfi) %>% mutate(level = "student")
)

descriptives <- list(
  table1 = table1,
  table2 = table2,
  grade_distribution = df_long %>% count(subject, grade_cz) %>%
    pivot_wider(names_from = grade_cz, values_from = n, values_fill = 0),
  class_sizes = students %>% count(school, class),
  schools = students %>% group_by(school) %>%
    summarise(students = n(), classes = n_distinct(class)),
  availability = df_long %>% count(subject, school, grade) %>%
    pivot_wider(names_from = c(school, grade), values_from = n, values_fill = 0)
)

# Outputs ---------------------------------------------------------------------------------------

saveRDS(df_long, "derived/analysis_long.rds")
saveRDS(students, "derived/analysis_students.rds")
saveRDS(descriptives, "derived/descriptives.rds")
saveRDS(flags %>% select(student, subject, all_of(flag_vars)), "derived/default_flags.rds")
saveRDS(by_subject, "derived/default_flags_by_subject.rds")

cat("Rows:", nrow(df_long), "| students:", n_distinct(df_long$student), "| classes:", n_distinct(df_long$class),
    "| schools:", n_distinct(df_long$school), "\n")
cat("\nRatings at the starting value of their control (removed under S9a / S9b), by subject:\n")
print(as.data.frame(by_subject), row.names = FALSE)
iwalk(descriptives, ~ { cat("\n##", .y, "\n"); print(.x, n = Inf, width = Inf) })
cat("\nAll checks passed. Wrote derived/analysis_long.rds, analysis_students.rds, descriptives.rds,",
    "default_flags.rds, default_flags_by_subject.rds\n")
