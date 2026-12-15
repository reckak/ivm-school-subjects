# Step 3: posterior summaries, tables and figures (analysis_spec.md, Section 3)
#
# Run from the package root:  Rscript --vanilla R/03_outputs.R
#
# - Reads the fits in models/ written by R/02_models.R (read-only), never estimates a Stan model
#   and works single-threaded. Writes the per-model summaries to output/summaries/, the tables to
#   output/tables.rds, output/numbers.rds and output/*.csv, and the figures to output/figures/.
# - Without fitted models (models/ empty or absent) the posterior summaries bundled with the package
#   (summaries/models/, summaries/diagnostics/) are used instead, model by model; likewise the
#   bundled frequentist and additional results in summaries/ when R/02_models.R has not written
#   its own (models/freq/, models/extra/). Some inputs cannot be computed from the public data and
#   are always read from summaries/ (participant flow, record-linkage checks, submitted analysis).
# - A fit is only used when its diagnostics file in models/diagnostics/ exists and is at least
#   as new as the fit (otherwise the fit may still be being written or re-estimated).
# - Summaries of a model are recomputed only when its fit file is newer than the cached summary
#   (or when SUMMARY_VERSION below changes). Run the script again to pick up new fits.
# - Environment variable PREVIEW_DIR (optional): also write PNG copies of the figures there.

suppressPackageStartupMessages({
  library(tidyverse)
  library(brms)
  library(posterior)
})

# ---- SWITCH: primary course-grade model ------------------------------------------------------
# "s8_grades" (priors rescaled to the latent probit metric, analysis_spec.md 2.6) or "main_grades"
# (pre-specified priors). Decides which grade model feeds Table 4, avg.svg, hpd.svg, the effect
# sizes and the old-versus-new comparison; the other one is always reported next to it.
# Run R/04_manuscript_tables.R again after changing it.
primary_grades <- "s8_grades"
stopifnot(primary_grades %in% c("s8_grades", "main_grades"))
alternative_grades <- setdiff(c("main_grades", "s8_grades"), primary_grades)

set.seed(2026)
options(mc.cores = 1, width = 160)   # single-threaded: other jobs use the remaining cores
Sys.setenv(OMP_NUM_THREADS = "1")

SUMMARY_VERSION <- 11  # bump to force recomputation of all per-model summaries

dir.create("output/summaries", showWarnings = FALSE, recursive = TRUE)
dir.create("output/figures", showWarnings = FALSE, recursive = TRUE)
preview_dir <- Sys.getenv("PREVIEW_DIR")
if (nzchar(preview_dir)) dir.create(preview_dir, showWarnings = FALSE, recursive = TRUE)

cat("03_outputs.R | started", format(Sys.time()), "\n")

# =====================================================================================
# Constants and labels
# =====================================================================================

covars <- c("fem", "grd", "ext", "agr", "con", "est", "int")
ratings <- c("liking", "teacher", "importance", "difficulty")
outcomes <- c("grades", ratings)   # display order (as in the manuscript)

predictor_labels <- c(fem = "Gender (girls − boys)", grd = "Grade level", ext = "Extraversion",
                      agr = "Agreeableness", con = "Conscientiousness",
                      est = "Emotional stability", int = "Intellect")
outcome_labels <- c(grades = "Course grades", liking = "Liking", teacher = "Teacher relationship",
                    importance = "Importance", difficulty = "Difficulty")
subjects_all <- c("Czech", "Eng", "Hist", "Civ", "Geo", "Math", "NatSci", "Phys",
                  "Mus", "Art", "PE", "ICT", "Chem")
subjects_academic <- setdiff(subjects_all, c("Mus", "Art", "PE", "ICT"))
trait_raw <- c(ext = "bfi_ext", agr = "bfi_agr", con = "bfi_con", est = "bfi_est", int = "bfi_int")

# Model registry: every fit this script knows about ---------------------------------------
registry <- bind_rows(
  tibble(name = paste0("main_", outcomes), outcome = outcomes, variant = "main"),
  tibble(name = "s1_grades", outcome = "grades", variant = "s1"),
  tibble(name = paste0("s2_", outcomes), outcome = outcomes, variant = "s2"),
  tibble(name = paste0("s3_", outcomes), outcome = outcomes, variant = "s3"),
  tibble(name = paste0("s4_", c("teacher", "difficulty")), outcome = c("teacher", "difficulty"), variant = "s4"),
  tibble(name = paste0("s4_", c("liking", "importance")), outcome = c("liking", "importance"), variant = "s4"),
  tibble(name = paste0("s5_", c("liking", "importance")), outcome = c("liking", "importance"), variant = "s5"),
  tibble(name = paste0("s7_", outcomes), outcome = outcomes, variant = "s7"),
  tibble(name = "s8_grades", outcome = "grades", variant = "s8"),
  tibble(name = c("s8s2_grades", "s8s3_grades", "s8s7_grades"), outcome = "grades",
         variant = c("s8s2", "s8s3", "s8s7")),
  tibble(name = "main_validity", outcome = "grades", variant = "validity"),
  # S9 (analysis_spec.md 2.8): ratings left at the starting value of their control set to missing
  tibble(name = paste0("s9a_", ratings), outcome = ratings, variant = "s9a"),
  tibble(name = "s9b_liking", outcome = "liking", variant = "s9b"),
  tibble(name = c("s9a_validity", "s9b_validity"), outcome = "grades",
         variant = c("s9a_validity", "s9b_validity"))
) %>%
  mutate(probit = outcome == "grades" & variant != "s1")
s9_names <- c(paste0("s9a_", ratings), "s9b_liking", "s9a_validity", "s9b_validity")

# Validity models (main_validity and its S9 versions) share one summary branch
validity_variants <- c("validity", "s9a_validity", "s9b_validity")
is_validity <- function(variant) variant %in% validity_variants

variant_labels <- c(
  main = "Main model",
  s1 = "S1: Gaussian instead of probit (grades, nine subjects)",
  s2 = "S2: slope-SD prior half-normal(0, 0.5)",
  s3 = "S3: + (1 | student:domain)",
  s4 = "S4: censored Gaussian",
  s5 = "S5: + (0 + fem | class_subject)",
  s7 = "S7: + school as a fixed effect",
  s8 = "S8: all scale priors doubled (grades)",
  s8s2 = "S8 + S2: S8 priors, slope-SD prior half-normal(0, 1.0)",
  s8s3 = "S8 + S3: S8 priors, + (1 | student:domain)",
  s8s7 = "S8 + S7: S8 priors, + school",
  validity = "Validity model",
  s9a = "S9a: ratings at the starting value of their control set to missing",
  s9b = "S9b: S9a and liking set to missing at distance 0",
  s9a_validity = "Validity model, S9a: ratings at the starting value of their control set to missing",
  s9b_validity = "Validity model, S9b: S9a and liking set to missing at distance 0"
)

# Prior scales (as R/02_models.R, prior_scales()): slopes, slope SDs across subjects,
# other SDs, thresholds. S2 widens the slope SDs; S8 doubles every scale; the s8s* variants
# (analysis_spec.md 2.6, item 4) use the S8 scales, s8s2 with a slope-SD prior of 1.0.
# The S9 variants (s9a, s9b and the S9 validity models) use the main scales.
prior_scales <- function(variant = "main") {
  s <- list(slope = 0.5, slope_sd = 0.3, other_sd = 1, threshold = 2)
  if (variant == "s2") s$slope_sd <- 0.5
  if (variant %in% c("s8", "s8s2", "s8s3", "s8s7")) s <- map(s, ~ 2 * .x)
  if (variant == "s8s2") s$slope_sd <- 1.0
  s
}

# Baseline model of each sensitivity variant (for the sensitivity table and s9_n);
# s9a/s9b rating models: main_<outcome>; validity models: main_validity
baseline_of <- function(name, variant, outcome) {
  ifelse(is_validity(variant), "main_validity",
         ifelse(variant %in% c("s8s2", "s8s3", "s8s7"), "s8_grades",
                ifelse(variant == "main", name, paste0("main_", outcome))))
}

# =====================================================================================
# Helpers
# =====================================================================================

# HPDI exactly as in R/02_models.R
hpdi <- function(x, ci = 0.95) {
  h <- bayestestR::hdi(x, ci = ci)
  c(lower = h$CI_low, upper = h$CI_high)
}

p_direction <- function(x) max(mean(x > 0), mean(x < 0))

# Summary of one vector of draws
summ <- function(x, hpd99 = TRUE) {
  h95 <- hpdi(x, 0.95)
  out <- c(median = median(x), mean = mean(x), sd = sd(x),
           lower95 = h95[["lower"]], upper95 = h95[["upper"]])
  if (hpd99) {
    h99 <- hpdi(x, 0.99)
    out <- c(out, lower99 = h99[["lower"]], upper99 = h99[["upper"]])
  }
  c(out, pd = p_direction(x))
}
summ_tbl <- function(x, ...) as_tibble_row(as.list(summ(x, ...)))

# Prior median and equal-tailed 95% range of a half-normal(0, s) (as in 02_models.R)
half_normal_summary <- function(s) {
  c(prior_median = s * qnorm(0.75), prior_lower = s * qnorm(0.5125), prior_upper = s * qnorm(0.9875))
}

# Prior density at 0 of an average over K subject-specific effects:
# average = b + mean of K deviations, b ~ N(0, s_b), deviations ~ N(0, tau), tau ~ half-N(0, s_tau)
# => integrate over tau of dnorm(0, 0, sqrt(s_b^2 + tau^2 / K)). K = Inf: plain N(0, s_b).
prior_density0 <- function(s_b, s_tau, K) {
  if (is.infinite(K)) return(dnorm(0, 0, s_b))
  integrate(function(t) 2 * dnorm(t, 0, s_tau) * dnorm(0, 0, sqrt(s_b^2 + t^2 / K)),
            lower = 0, upper = Inf, rel.tol = 1e-10)$value
}

# Savage-Dickey BF10 with a normal approximation of the posterior
bf10 <- function(mean, sd, s_b, s_tau, K) {
  prior_density0(s_b, s_tau, K) / dnorm(0, mean, sd)
}

# Decision rule (Section 3, as amended on 2026-12-14: three labels; the former label "tentative",
# 95% HPDI excludes 0 and 1/3 <= BF10 <= 3, is now part of "inconclusive")
decide <- function(lower, upper, bf) {
  excludes0 <- lower > 0 | upper < 0
  case_when(excludes0 & bf > 3 ~ "supported",
            bf < 1/3 ~ "evidence for no effect",
            TRUE ~ "inconclusive")
}

# Number formatting: two decimals, true minus sign
fnum <- function(x, digits = 2) {
  out <- formatC(round(x, digits), format = "f", digits = digits)
  out <- sub("^-", "−", out)
  out[out %in% c("−0.00", "−0.000")] <- sub("−", "", out[out %in% c("−0.00", "−0.000")])
  ifelse(is.na(x), NA_character_, out)
}
fbf <- function(bf) ifelse(is.na(bf), NA_character_, ifelse(bf > 100, "> 100", fnum(bf)))
fci <- function(lo, hi, digits = 2) ifelse(is.na(lo), NA_character_,
                                           paste0("[", fnum(lo, digits), ", ", fnum(hi, digits), "]"))
fp <- function(x, digits = 3) sub("^0\\.", ".", formatC(x, format = "f", digits = digits))  # no leading zero
# Correlations, APA style: two decimals, no leading zero, true minus sign (".24", "−.29")
fr <- function(x) ifelse(is.na(x), NA_character_,
                         sub("^-", "−", sub("^-\\.00$", ".00",sub("^(-?)0\\.", "\\1.", formatC(round(x, 2), format = "f", digits = 2)))))

# Pooled within-subject SD of an outcome (pooled over subjects, df-weighted)
pooled_within_sd <- function(y, subject) {
  ok <- !is.na(y)
  y <- y[ok]; subject <- droplevels(factor(subject[ok]))
  v <- tapply(y, subject, var); n <- tapply(y, subject, length)
  keep <- n > 1
  sqrt(sum((n[keep] - 1) * v[keep]) / sum(n[keep] - 1))
}

# Figure saving: SVG (svglite when installed), optional PNG preview
save_fig <- function(plot, name, width, height) {
  file <- file.path("output/figures", paste0(name, ".svg"))
  # svglite when it is installed and works with the running R (a build for another R version
  # fails with a graphics API mismatch); otherwise the cairo SVG device of base R
  ok <- requireNamespace("svglite", quietly = TRUE) &&
    !inherits(try(ggsave(file, plot, width = width, height = height, units = "cm",
                         device = svglite::svglite), silent = TRUE), "try-error")
  if (!ok) {
    try(grDevices::dev.off(), silent = TRUE)
    ggsave(file, plot, width = width, height = height, units = "cm", device = grDevices::svg)
  }
  if (nzchar(preview_dir)) {
    ggsave(file.path(preview_dir, paste0(name, ".png")), plot, width = width, height = height,
           units = "cm", dpi = 110, device = if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png")
  }
  # 300-dpi PNG for the Word tables document (R/04_manuscript_tables.R embeds avg and hpd)
  dir.create("output/figures/png", showWarnings = FALSE, recursive = TRUE)
  png_file <- file.path("output/figures/png", paste0(name, ".png"))
  ok_png <- requireNamespace("ragg", quietly = TRUE) &&
    !inherits(try(ggsave(png_file, plot, width = width, height = height, units = "cm", dpi = 300,
                         device = ragg::agg_png), silent = TRUE), "try-error")
  if (!ok_png) {
    try(grDevices::dev.off(), silent = TRUE)
    ggsave(png_file, plot, width = width, height = height, units = "cm", dpi = 300,
           device = function(filename, ...) grDevices::png(filename, ..., type = "cairo"))
  }
  invisible(file)
}

# Inputs bundled with the package (summaries/): used where R/02_models.R has not written its own
# file. Without a fitted model in models/, the bundled posterior summary and diagnostics are used.
bundled_summary_file <- function(name) file.path("summaries/models", paste0(name, ".rds"))
diag_dir <- function(name) {
  if (file.exists(file.path("models", paste0(name, ".rds")))) "models/diagnostics" else "summaries/diagnostics"
}
own_or_bundled <- function(own, bundled) if (file.exists(own)) own else bundled

# Status of a fit: usable only when the diagnostics file exists and is not older than the fit
fit_status <- function(name) {
  fit_file <- file.path("models", paste0(name, ".rds"))
  diag_file <- file.path("models/diagnostics", paste0(name, ".rds"))
  if (!file.exists(fit_file)) {
    # no fitted model in models/: the posterior summary bundled with the package is used
    return(if (file.exists(bundled_summary_file(name))) "available" else "pending: not estimated yet")
  }
  if (!file.exists(diag_file)) return("pending: fit present, diagnostics not written yet")
  if (file.mtime(diag_file) < file.mtime(fit_file)) return("pending: fit newer than its diagnostics (being re-estimated?)")
  # S9 models, fitted while this script may run: the diagnostics file must be readable, and a fit
  # with divergences below adapt_delta 0.99 is about to be re-estimated at 0.99 (rule 2.5), so it
  # is not used yet. (Not applied to the older models, whose status is unchanged.)
  if (name %in% s9_names) {
    dg <- tryCatch(readRDS(diag_file), error = function(e) NULL)
    if (is.null(dg)) return("pending: diagnostics file could not be read")
    if (isTRUE(dg$n_divergent > 0) && isTRUE(dg$adapt_delta < 0.99))
      return("pending: divergences at adapt_delta < 0.99, refit at 0.99 expected")
  }
  "available"
}

# Wall time of the stored fit (timing files: <name>_timing_<delta>[_iter<iter>].rds)
read_timing <- function(name, delta, iter) {
  files <- list.files(diag_dir(name), pattern = paste0("^", name, "_timing_"), full.names = TRUE)
  if (!length(files)) return(NULL)
  tag <- sub("\\.rds$", "", sub(paste0("^", name, "_timing_"), "", basename(files)))
  want <- c(sprintf("%s_iter%d", delta, iter), if (iter == 2500) as.character(delta))
  hit <- files[match(want, tag)]
  hit <- hit[!is.na(hit)]
  if (!length(hit)) return(NULL)
  readRDS(hit[1])
}

# =====================================================================================
# Data
# =====================================================================================

d_long <- readRDS("derived/analysis_long.rds") %>%
  mutate(subject = factor(as.character(subject), levels = subjects_all))
d_students <- readRDS("derived/analysis_students.rds")
descriptives <- readRDS("derived/descriptives.rds")
# Participant flow: computed from the raw records, which are not shared (cannot be recomputed
# from the public data); bundled
participant_flow <- readRDS("summaries/participant_flow.rds")

# School labels: the public data carry the anonymised labels School A-C already, so the
# anonymisation helpers of the original script are identities here.
anonymise_schools <- function(x) x
anonymise_df <- function(d) d

# Pooled within-subject SD of each rating (effect-size denominator, Section 3)
within_sd <- tibble(outcome = ratings,
                    sd_within = map_dbl(ratings, ~ pooled_within_sd(d_long[[.x]], d_long$subject)),
                    sd_total = map_dbl(ratings, ~ sd(d_long[[.x]], na.rm = TRUE)))
within_sd <- bind_rows(within_sd,
                       tibble(outcome = "grade_num (nine subjects)",
                              sd_within = with(filter(d_long, academic), pooled_within_sd(grade_num, subject)),
                              sd_total = sd(d_long$grade_num[d_long$academic])))

# Observed share of the top grade (Czech grade 1) per academic subject
observed_top <- d_long %>%
  filter(academic) %>%
  group_by(subject = as.character(subject)) %>%
  summarise(n = n(), observed_top = mean(grade4 == "4"), .groups = "drop")

# =====================================================================================
# Per-model summaries (cached in output/summaries/<name>.rds; bundled copies in summaries/models/)
# =====================================================================================

summarise_fit <- function(fit, row) {
  name <- row$name; outcome <- row$outcome; variant <- row$variant
  scales <- prior_scales(if (is_validity(variant)) "main" else variant)
  probit <- row$probit
  dm <- as_draws_matrix(fit)
  vars <- colnames(dm)
  n_draws <- nrow(dm)
  data <- fit$data
  subj_levels <- levels(factor(data$subject))
  cf <- coef(fit, summary = FALSE)$subject                    # draws x subjects x terms
  subj <- dimnames(cf)[[2]]
  varying <- dimnames(ranef(fit, summary = FALSE)$subject)[[3]]
  effect_terms <- if (is_validity(variant)) c(paste0(ratings, "_w"), paste0(ratings, "_b"), covars) else covars
  out <- list(name = name, outcome = outcome, variant = variant, n_draws = n_draws,
              subjects = subj, n_obs = nrow(data), version = SUMMARY_VERSION)

  # ---- Effects: subject-specific (population slope + subject deviation) and averages -------
  sd_vars_g <- c("sd_student__Intercept", "sd_class__Intercept", "sd_class_subject__Intercept")
  avg_draws <- list()
  eff <- list()
  for (p in effect_terms) {
    m <- cf[, , p, drop = TRUE]                                 # draws x subjects
    is_varying <- p %in% varying
    if (is_varying) {
      eff[[length(eff) + 1]] <- map_dfr(subj, ~ summ_tbl(m[, .x]) %>% mutate(subject = .x, scope = "subject"))
    }
    a_all <- rowMeans(m)
    avg_draws[[paste0(p, "|all")]] <- a_all
    eff[[length(eff) + 1]] <- summ_tbl(a_all) %>%
      mutate(subject = if (is_varying) "Average" else "Population (not varying)",
             scope = if (is_varying) "average_all" else "population", K = if (is_varying) length(subj) else Inf)
    if (length(subj) == 13 && is_varying) {
      a_ac <- rowMeans(m[, subjects_academic])
      avg_draws[[paste0(p, "|academic")]] <- a_ac
      eff[[length(eff) + 1]] <- summ_tbl(a_ac) %>%
        mutate(subject = "Average (9 academic)", scope = "average_academic", K = 9)
    }
    eff <- map(eff, ~ if (!"predictor" %in% names(.x)) mutate(.x, predictor = p) else .x)
  }
  effects <- bind_rows(eff) %>%
    mutate(model = name, outcome = outcome, variant = variant, .before = 1) %>%
    relocate(predictor, subject, scope, .after = variant)

  # ---- Bayes factors and decision for the averages ----------------------------------------
  effects <- effects %>%
    mutate(bf10 = pmap_dbl(list(mean, sd, K), function(mu, s, K) {
             if (is.na(K)) NA_real_ else bf10(mu, s, scales$slope, scales$slope_sd, K)
           }),
           decision = if_else(is.na(bf10), NA_character_, decide(lower95, upper95, bf10)))

  # ---- S6: analytic re-weighting of the BF under other slope priors (main models only) ----
  # Approximation: the prior of the average effect is taken as normal with variance
  # s_b^2 + s_tau^2 / K (E[tau^2] = s_tau^2 under the half-normal), the posterior as normal
  # (mean, SD of the draws). The normal likelihood is backed out by precision subtraction
  # (likelihood precision = 1/sd^2 - 1/prior variance) and combined with each alternative prior.
  # S6 is applied to every model relative to its own slope prior: half, same, double its SD
  # (analysis_spec.md 2.6, item 4).
  s6 <- NULL
  if (!is_validity(variant)) {
    s6 <- effects %>%
      filter(scope %in% c("average_all", "average_academic")) %>%
      select(model, outcome, predictor, scope, K, mean, sd) %>%
      crossing(tibble(s6_level = c("half", "same", "double"), s_b_alt = scales$slope * c(0.5, 1, 2))) %>%
      mutate(v0 = scales$slope^2 + scales$slope_sd^2 / K,
             lik_prec = 1 / sd^2 - 1 / v0,
             lik_mean = (mean / sd^2) / lik_prec,
             v_alt = s_b_alt^2 + scales$slope_sd^2 / K,
             post_prec = lik_prec + 1 / v_alt,
             post_mean = lik_mean * lik_prec / post_prec,
             post_sd = sqrt(1 / post_prec),
             bf10 = if_else(lik_prec > 0, dnorm(0, 0, sqrt(v_alt)) / dnorm(0, post_mean, post_sd), NA_real_))
  }

  # ---- SD parameters versus prior ----------------------------------------------------------
  sd_vars <- grep("^sd_", vars, value = TRUE)
  sds <- map_dfr(sd_vars, function(v) {
    s <- if (grepl("^sd_subject__", v)) scales$slope_sd else scales$other_sd
    summ_tbl(dm[, v], hpd99 = FALSE) %>% mutate(parameter = v, prior_scale = s) %>%
      bind_cols(as_tibble_row(as.list(half_normal_summary(s))))
  })
  sigma_vars <- grep("^b_sigma_subject", vars, value = TRUE)
  sigmas <- map_dfr(sigma_vars, function(v) {
    summ_tbl(exp(dm[, v]), hpd99 = FALSE) %>%
      mutate(parameter = paste0("sigma_", sub("^b_sigma_subject", "", v)), prior_scale = NA_real_,
             # prior: log-sigma coefficient ~ N(0, 1) => sigma ~ lognormal(0, 1)
             prior_median = 1, prior_lower = exp(qnorm(0.025)), prior_upper = exp(qnorm(0.975)))
  })
  out$sds <- bind_rows(sds, sigmas) %>% mutate(model = name, .before = 1) %>% relocate(parameter, .after = model)
  thin <- seq(1, n_draws, length.out = min(n_draws, 3000))
  out$sd_draws <- as_tibble(map(set_names(grep("^sd_subject__", vars, value = TRUE)), ~ as.numeric(dm[thin, .x])))

  # Variant-specific parameters (school coefficients, extra SDs)
  spec_vars <- c(grep("^b_school", vars, value = TRUE),
                 grep("^sd_(student:domain|class_subject__fem)", vars, value = TRUE))
  out$specific <- map_dfr(spec_vars, ~ summ_tbl(dm[, .x], hpd99 = FALSE) %>% mutate(parameter = .x)) %>%
    { if (nrow(.)) mutate(., model = name, .before = 1) else . }

  # ---- Effect sizes (Section 3) --------------------------------------------------------------
  es <- list()
  if (!probit && !is_validity(variant)) {
    y <- if (outcome == "grades") data$grade_num else data[[outcome]]
    sdw <- pooled_within_sd(y, data$subject)
    out$sd_within <- sdw
    for (k in names(avg_draws)) {
      es[[k]] <- summ_tbl(avg_draws[[k]] / sdw, hpd99 = FALSE) %>%
        mutate(predictor = sub("\\|.*", "", k), scope = paste0("average_", sub(".*\\|", "", k)),
               measure = "coefficient / pooled within-subject SD")
    }
  }
  if (probit && !is_validity(variant)) {
    tot_var <- 1 + rowSums(as.matrix(dm[, sd_vars_g])^2)
    D <- sqrt(tot_var)
    thr_top <- sapply(subj, function(s) as.numeric(dm[, sprintf("b_Intercept[%s,3]", s)]))   # draws x subjects
    for (p in covars) {
      es[[paste0(p, "_latent")]] <- summ_tbl(avg_draws[[paste0(p, "|all")]] / D, hpd99 = FALSE) %>%
        mutate(predictor = p, scope = "average_all", measure = "latent SD units")
      bj <- cf[, , p]
      ptop <- (pnorm((0.5 * bj - thr_top) / D) - pnorm((-0.5 * bj - thr_top) / D))
      es[[paste0(p, "_ptop")]] <- summ_tbl(rowMeans(ptop), hpd99 = FALSE) %>%
        mutate(predictor = p, scope = "average_all",
               measure = "change in P(top grade), +0.5 vs −0.5 (population-averaged)")
    }
    base <- pnorm(-thr_top / D)
    out$ptop_baseline <- map_dfr(subj, ~ summ_tbl(base[, .x], hpd99 = FALSE) %>% mutate(subject = .x)) %>%
      left_join(observed_top, by = "subject") %>% mutate(model = name, .before = 1)
    out$latent_total_sd <- summ_tbl(D, hpd99 = FALSE)

    # Check of the threshold parameterisation against posterior_epred: P(grade4 = 4) for one
    # subject at fem = +0.5 (other predictors 0), group intercepts at zero, subject slopes kept.
    ids <- 1:200
    nd <- tibble(subject = subj[1], fem = 0.5, grd = 0, ext = 0, agr = 0, con = 0, est = 0, int = 0)
    # S7 models also need a school: the reference school, whose coefficient is zero
    if ("school" %in% names(data)) nd$school <- levels(factor(data$school))[1]
    ep <- posterior_epred(fit, newdata = nd, draw_ids = ids,
                          re_formula = ~ (0 + fem + grd + ext + agr + con + est + int || subject))
    p_ep <- ep[, 1, 4]
    p_manual <- pnorm(0.5 * cf[ids, subj[1], "fem"] - thr_top[ids, subj[1]])
    out$threshold_check <- tibble(subject = subj[1], max_abs_diff = max(abs(p_ep - p_manual)),
                                  ok = max(abs(p_ep - p_manual)) < 1e-6)

    # Sample-averaged change in P(top grade) (analysis_spec.md 2.6, item 6) ---------------------
    # Per draw (thinned to <= 3,000 evenly spaced draws) and per data row: full linear predictor
    # eta including all group-level terms; P_top = pnorm(eta - top threshold of the row's subject).
    # Contrast for predictor p with subject-specific coefficient b:
    #   pnorm(eta + (x_hi - x) b - thr) - pnorm(eta + (x_lo - x) b - thr),
    #   gender: x_hi = +0.5, x_lo = -0.5; grade level and traits: x_hi/lo = x +/- 0.5.
    # Averaged over rows within a subject, then unweighted mean over subjects.
    ids_s <- unique(round(seq(1, n_draws, length.out = min(n_draws, 3000))))
    eta <- posterior_linpred(fit, draw_ids = ids_s)                # draws x rows, re_formula = NULL
    # check of eta against a hand-built linear predictor on a handful of rows
    chk_rows <- unique(round(seq(1, nrow(data), length.out = 6)))
    chk_draws <- seq_len(min(50, length(ids_s)))
    s_idx <- match(as.character(data$subject[chk_rows]), subj)
    re_groups <- ranef(fit, summary = FALSE)                        # draws x levels x terms, per group
    hand <-sapply(seq_along(chk_rows), function(k) {
      r <- chk_rows[k]
      v <- rowSums(sapply(covars, function(p) data[[p]][r] * cf[ids_s[chk_draws], s_idx[k], p]))
      school_var <- paste0("b_school", data$school[r])
      if ("school" %in% names(data) && school_var %in% vars) v <- v + as.numeric(dm[ids_s[chk_draws], school_var])
      for (g in setdiff(names(re_groups), "subject")) {
        re <- re_groups[[g]]
        lev <- if (grepl(":", g)) do.call(paste, c(lapply(strsplit(g, ":")[[1]], function(z) as.character(data[[z]][r])), sep = "_"))
               else as.character(data[[g]][r])
        v <- v + re[ids_s[chk_draws], lev, "Intercept"]
      }
      v
    })
    rm(re_groups)
    lp_diff <- max(abs(eta[chk_draws, chk_rows] - hand))
    out$linpred_check <- tibble(rows = length(chk_rows), draws = length(chk_draws), max_abs_diff = lp_diff,
                                ok = lp_diff < 1e-6)

    row_subj <- as.character(data$subject)
    ps_draws <- list(); share_s <- list()
    for (s in subj) {
      rr <- which(row_subj == s)
      e <- eta[, rr, drop = FALSE]
      thr <- as.numeric(dm[ids_s, sprintf("b_Intercept[%s,3]", s)])
      share_s[[s]] <- rowMeans(pnorm(e - thr))
      for (p in covars) {
        x <- data[[p]][rr]
        d_hi <- if (p == "fem") 0.5 - x else rep(0.5, length(rr))
        d_lo <- if (p == "fem") -0.5 - x else rep(-0.5, length(rr))
        b <- cf[ids_s, s, p]
        ps_draws[[p]] <- cbind(ps_draws[[p]],
                               rowMeans(pnorm(e - thr + outer(b, d_hi)) - pnorm(e - thr + outer(b, d_lo))))
      }
    }
    rm(eta)
    ptop_sample_subject <- list()
    for (p in covars) {
      colnames(ps_draws[[p]]) <- subj
      a <- rowMeans(ps_draws[[p]])
      es[[paste0(p, "_ptop_sample")]] <- summ_tbl(a, hpd99 = FALSE) %>%
        mutate(predictor = p, scope = "average_all",
               measure = "change in P(top grade), sample-averaged contrast (rows, then subjects)")
      ptop_sample_subject[[p]] <- bind_rows(
        map_dfr(subj, ~ summ_tbl(ps_draws[[p]][, .x], hpd99 = FALSE) %>% mutate(subject = .x)),
        summ_tbl(a, hpd99 = FALSE) %>% mutate(subject = "Average")) %>%
        mutate(predictor = p)
    }
    out$ptop_sample <- bind_rows(ptop_sample_subject) %>% mutate(model = name, .before = 1) %>%
      relocate(predictor, subject, .after = model)
    out$ptop_baseline <- out$ptop_baseline %>%
      mutate(share_sample = map_dbl(subject, ~ median(share_s[[.x]])),
             share_sample_lower = map_dbl(subject, ~ hpdi(share_s[[.x]])[["lower"]]),
             share_sample_upper = map_dbl(subject, ~ hpdi(share_s[[.x]])[["upper"]]))
  }
  out$effect_sizes <- bind_rows(es) %>% { if (nrow(.)) mutate(., model = name, .before = 1) else . }

  # ---- Variance explained per subject (Section 3 of the brief) -------------------------------
  if (!is_validity(variant)) {
    S <- rowSums(as.matrix(dm[, sd_vars_g])^2)
    r2 <- map(subj, function(s) {
      rows <- which(as.character(data$subject) == s)
      X <- as.matrix(data[rows, covars])
      B <- cf[, s, covars]                                         # draws x 7
      lin <- X %*% t(B)                                            # rows x draws
      n <- nrow(lin)
      v <- (colSums(lin^2) - n * colMeans(lin)^2) / (n - 1)
      sig2 <- if (probit) 1 else exp(2 * as.numeric(dm[, paste0("b_sigma_subject", s)]))
      # probit: model-implied share of the top grade at the observed predictor values
      # (population-averaged over the intercepts), to compare with the observed share
      share <- if (probit) {
        thr <- as.numeric(dm[, sprintf("b_Intercept[%s,3]", s)])
        D <- sqrt(1 + S)
        colMeans(pnorm(sweep(sweep(lin, 2, thr), 2, D, "/")))
      } else NULL
      list(pred = v / (v + S + sig2), clus = (v + S) / (v + S + sig2), share = share)
    }) %>% set_names(subj)
    if (probit && !is.null(out$ptop_baseline)) {
      out$ptop_baseline <- out$ptop_baseline %>%
        mutate(share_at_observed_x = map_dbl(subject, ~ median(r2[[.x]]$share)),
               share_at_observed_x_lower = map_dbl(subject, ~ hpdi(r2[[.x]]$share)[["lower"]]),
               share_at_observed_x_upper = map_dbl(subject, ~ hpdi(r2[[.x]]$share)[["upper"]]))
    }
    r2_tbl <- bind_rows(
      map_dfr(subj, ~ bind_rows(summ_tbl(r2[[.x]]$pred, hpd99 = FALSE) %>% mutate(measure = "R2_predictors"),
                                summ_tbl(r2[[.x]]$clus, hpd99 = FALSE) %>% mutate(measure = "R2_with_clusters")) %>%
                mutate(subject = .x)),
      summ_tbl(rowMeans(sapply(r2, `[[`, "pred")), hpd99 = FALSE) %>% mutate(measure = "R2_predictors", subject = "Mean over subjects"),
      summ_tbl(rowMeans(sapply(r2, `[[`, "clus")), hpd99 = FALSE) %>% mutate(measure = "R2_with_clusters", subject = "Mean over subjects")
    )
    out$r2 <- r2_tbl %>% mutate(model = name, .before = 1)
  }

  out$effects <- effects
  out$s6 <- s6
  out$avg_draws_thin <- as_tibble(map(avg_draws, ~ .x[thin]))
  out
}

# Posterior predictive checks by subject (main models; modest number of draws)
# The replicated data are cached in the summary; the figure is drawn in the figures section.
make_ppc_data <- function(fit, row) {
  data <- fit$data
  set.seed(2026)
  if (row$probit) {
    list(type = "bars", y = as.integer(data$grade4), yrep = posterior_predict(fit, ndraws = 100),
         group = as.character(data$subject))
  } else {
    list(type = "dens", y = data[[row$outcome]], yrep = posterior_predict(fit, ndraws = 40),
         group = as.character(data$subject))
  }
}

plot_ppc <- function(ppc, outcome) {
  grp <- factor(ppc$group, levels = intersect(subjects_all, unique(ppc$group)))
  if (ppc$type == "bars") {
    p <- bayesplot::ppc_bars_grouped(ppc$y, ppc$yrep, group = grp, freq = FALSE, prob = 0.95) +
      labs(x = "Course grade (1 = worst, 4 = best; Czech grades 4 and 5 merged)", y = "Proportion")
  } else {
    # densities on a coarse grid (keeps the SVG small): 40 replications per subject
    dens <- function(x) { d <- density(x, from = 1, to = 5, n = 96, bw = "nrd0"); tibble(x = d$x, density = d$y) }
    obs <- map_dfr(levels(grp), ~ dens(ppc$y[grp == .x]) %>% mutate(subject = .x))
    rep <- map_dfr(seq_len(nrow(ppc$yrep)), function(r) {
      map_dfr(levels(grp), ~ dens(ppc$yrep[r, grp == .x]) %>% mutate(subject = .x)) %>% mutate(draw = r)
    })
    obs$subject <- factor(obs$subject, levels = levels(grp)); rep$subject <- factor(rep$subject, levels = levels(grp))
    p <- ggplot() +
      geom_line(data = rep, aes(x, density, group = draw, colour = "Replicated (40 posterior draws)"),
                linewidth = 0.25, alpha = 0.5) +
      geom_line(data = obs, aes(x, density, colour = "Observed"), linewidth = 0.9) +
      facet_wrap(~ subject, ncol = 5, scales = "free_y") +
      scale_colour_manual(values = c("Observed" = "#08306B", "Replicated (40 posterior draws)" = "#9ECAE1")) +
      labs(x = paste0(outcome_labels[[outcome]], " (1–5 scale)"), y = "Density", colour = NULL) +
      theme_bw(base_size = 10) + theme(panel.grid = element_blank(), strip.background = element_rect(fill = "grey88"))
  }
  # no title inside the image (APA 7): number, title and note are text next to the figure
  p + theme(legend.position = "top")
}

summary_file <- function(name) file.path("output/summaries", paste0(name, ".rds"))

model_status <- registry %>% mutate(status = map_chr(name, fit_status))
summaries <- list()
for (i in seq_len(nrow(registry))) {
  row <- registry[i, ]
  if (model_status$status[i] != "available") next
  fit_file <- file.path("models", paste0(row$name, ".rds"))
  sfile <- summary_file(row$name)
  if (!file.exists(fit_file)) {             # no fit: bundled summary (see fit_status())
    summaries[[row$name]] <- readRDS(bundled_summary_file(row$name))
    next
  }
  if (file.exists(sfile)) {
    cached <- tryCatch(readRDS(sfile), error = function(e) NULL)
    if (!is.null(cached) && identical(cached$version, SUMMARY_VERSION) &&
        file.mtime(sfile) > file.mtime(fit_file)) {
      summaries[[row$name]] <- cached
      next
    }
  }
  cat("Summarising", row$name, "...\n")
  fit <- tryCatch(readRDS(fit_file), error = function(e) { cat("  read error:", conditionMessage(e), "\n"); NULL })
  if (is.null(fit)) { model_status$status[i] <- "pending: fit could not be read"; next }
  t0 <- Sys.time()
  s <- tryCatch(summarise_fit(fit, row), error = function(e) { cat("  error:", conditionMessage(e), "\n"); NULL })
  if (is.null(s)) { model_status$status[i] <- "error while summarising"; rm(fit); gc(verbose = FALSE); next }
  s$fit_mtime <- file.mtime(fit_file)
  s$chains <- nchains(fit)
  s$iter_total <- fit$fit@sim$iter
  s$warmup <- fit$fit@sim$warmup
  if (row$variant == "main" || row$name == "s8_grades") {
    s$ppc <- tryCatch(make_ppc_data(fit, row), error = function(e) { cat("  PPC error:", conditionMessage(e), "\n"); NULL })
  }
  saveRDS(s, sfile)
  summaries[[row$name]] <- s
  cat(sprintf("  done in %.0f s\n", as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  rm(fit); gc(verbose = FALSE)
}
saveRDS(model_status, "output/model_status.rds")
available <- names(summaries)

# =====================================================================================
# Combined tables from the per-model summaries
# =====================================================================================

effects_all <- map_dfr(summaries, "effects") %>%
  # the label is always derived from the current rule, also for summaries cached before a rule change
  mutate(decision = if_else(is.na(bf10), NA_character_, decide(lower95, upper95, bf10)))
avg_effects <- effects_all %>% filter(scope %in% c("average_all", "average_academic", "population"))
sds_all <- map_dfr(summaries, "sds")
effect_sizes <- map_dfr(summaries, "effect_sizes")
r2_all <- map_dfr(summaries, "r2")
s6_table <- map_dfr(summaries, "s6")
specific_all <- map_dfr(summaries, "specific")
ptop_baseline <- map_dfr(summaries, "ptop_baseline")
threshold_check <- map_dfr(summaries, ~ if (!is.null(.x$threshold_check)) mutate(.x$threshold_check, model = .x$name))
ptop_sample <- map_dfr(summaries, "ptop_sample")       # sample-averaged ΔP(top) per subject and average
linpred_check <- map_dfr(summaries, ~ if (!is.null(.x$linpred_check)) mutate(.x$linpred_check, model = .x$name))

# ---- Diagnostics table --------------------------------------------------------------------------
diagnostics <- map_dfr(available, function(nm) {
  dg <- tryCatch(readRDS(file.path(diag_dir(nm), paste0(nm, ".rds"))), error = function(e) NULL)
  if (is.null(dg)) { cat("  diagnostics of", nm, "could not be read; row skipped\n"); return(NULL) }
  s <- summaries[[nm]]
  iter <- if (!is.null(dg$iter)) dg$iter else s$iter_total
  tm <- read_timing(nm, dg$adapt_delta, iter)
  tibble(model = nm, adapt_delta = dg$adapt_delta, chains = s$chains,
         iterations = sprintf("%d warmup + %d sampling", s$warmup, iter - s$warmup),
         draws = s$n_draws, n_obs = dg$n_obs, max_rhat = dg$max_rhat,
         min_ess_bulk_reported = dg$reported_min_ess_bulk, min_ess_tail_reported = dg$reported_min_ess_tail,
         sd_class_ess_bulk = if (length(dg$sd_class_ess_bulk)) dg$sd_class_ess_bulk else NA_real_,
         sd_class_ess_tail = if (length(dg$sd_class_ess_tail)) dg$sd_class_ess_tail else NA_real_,
         min_ess_bulk_all = dg$min_ess_bulk, divergences = dg$n_divergent, treedepth_hits = dg$n_max_treedepth,
         wall_time_s = if (is.null(tm)) NA_real_ else tm$total_s,
         sampling_wall_s = if (is.null(tm)) NA_real_ else tm$sampling_wall_s,
         cores = if (is.null(tm) || is.null(tm$cores)) NA_real_ else tm$cores,
         accepted = if (isTRUE(dg$accepted)) "yes" else "no")
})

# ---- Heterogeneity and other SDs -----------------------------------------------------------------
heterogeneity <- sds_all %>%
  mutate(type = case_when(grepl("^sd_subject__", parameter) ~ "slope SD across subjects",
                          grepl("^sigma_", parameter) ~ "residual SD",
                          TRUE ~ "intercept SD"),
         predictor = if_else(grepl("^sd_subject__", parameter), sub("^sd_subject__", "", parameter), NA_character_),
         term = case_when(grepl("^sd_subject__", parameter) ~ sub("^sd_subject__", "", parameter),
                          grepl("^sigma_", parameter) ~ sub("^sigma_", "", parameter),
                          TRUE ~ sub("__Intercept$", "", sub("^sd_", "", parameter))))

# ---- Main results table (Table 4 analogue) --------------------------------------------------------
# main_names = the primary set (switch at the top); candidate_names = both grade models + ratings
main_names <- c(primary_grades, paste0("main_", ratings))
candidate_names <- c("main_grades", "s8_grades", paste0("main_", ratings))
main_table_all <- avg_effects %>%
  filter(model %in% candidate_names, scope == "average_all") %>%
  left_join(effect_sizes %>% filter(scope == "average_all",
                                    measure %in% c("coefficient / pooled within-subject SD", "latent SD units")) %>%
              select(model, predictor, es_median = median, es_lower = lower95, es_upper = upper95, es_measure = measure),
            by = c("model", "predictor")) %>%
  # ptop_* = sample-averaged change in P(top grade) (reported effect size, spec 2.6 item 6);
  # ptop_pop_* = population-averaged version (kept as a check)
  left_join(effect_sizes %>% filter(grepl("P\\(top", measure), grepl("sample-averaged", measure)) %>%
              select(model, predictor, ptop_median = median, ptop_lower = lower95, ptop_upper = upper95),
            by = c("model", "predictor")) %>%
  left_join(effect_sizes %>% filter(grepl("P\\(top", measure), grepl("population-averaged", measure)) %>%
              select(model, predictor, ptop_pop_median = median, ptop_pop_lower = lower95, ptop_pop_upper = upper95),
            by = c("model", "predictor")) %>%
  left_join(heterogeneity %>% filter(type == "slope SD across subjects") %>%
              select(model, predictor, het_median = median, het_lower = lower95, het_upper = upper95),
            by = c("model", "predictor")) %>%
  mutate(outcome = factor(outcome, levels = outcomes), predictor = factor(predictor, levels = covars)) %>%
  arrange(outcome, predictor) %>%
  mutate(outcome = as.character(outcome), predictor = as.character(predictor),
         primary = model %in% main_names)
main_table <- main_table_all %>% filter(primary)

# Side-by-side comparison of the two candidate grade models, with the clmm estimates
freq_summary <- readRDS(own_or_bundled("models/freq/freq_summary.rds", "summaries/freq_summary.rds"))
grades_comparison <- main_table_all %>%
  filter(outcome == "grades") %>%
  select(model, predictor, median, sd, lower95, upper95, pd, bf10, decision, es_median, es_lower, es_upper,
         ptop_median, ptop_lower, ptop_upper, ptop_pop_median, ptop_pop_lower, ptop_pop_upper,
         het_median, het_lower, het_upper) %>%
  mutate(role = if_else(model == primary_grades, "primary", "alternative"),
         prior = if_else(model == "s8_grades", "rescaled: slopes N(0, 1), slope SDs half-N(0, 0.6)",
                         "pre-specified: slopes N(0, 0.5), slope SDs half-N(0, 0.3)")) %>%
  left_join(freq_summary$effects %>% filter(outcome == "grades") %>%
              select(predictor, clmm_estimate = estimate, clmm_se = se, clmm_z = z), by = "predictor")

main_table_academic <- avg_effects %>%
  filter(model %in% main_names, scope == "average_academic") %>%
  left_join(effect_sizes %>% filter(scope == "average_academic") %>%
              select(model, predictor, es_median = median, es_lower = lower95, es_upper = upper95),
            by = c("model", "predictor"))

r2_main <- r2_all %>% filter(model %in% main_names)

# =====================================================================================
# Submitted analysis (blavaan fits)
# =====================================================================================

# The fits of the submitted analysis are not part of this package. The average effects and model
# settings that the original script extracted from them are bundled (precomputed; they cannot be
# recomputed from the public data) in summaries/old_analysis.rds.
old_bundle <- readRDS("summaries/old_analysis.rds")
old_available <- TRUE
old_effects <- old_bundle$old_effects
old_constraints <- old_bundle$old_constraints

# Published Table 4, as published (B [95% HPDI], BF10) ----------------------------------------------
published <- tribble(
  ~outcome, ~predictor, ~pub_b, ~pub_lower, ~pub_upper, ~pub_bf,
  "grades", "fem", 0.23, 0.18, 0.29, ">1000",
  "grades", "grd", -0.03, -0.06, -0.01, "0.46",
  "grades", "ext", -0.05, -0.08, -0.01, "0.95",
  "grades", "agr", -0.15, -0.20, -0.11, ">1000",
  "grades", "con", 0.13, 0.08, 0.17, ">1000",
  "grades", "est", 0.02, -0.02, 0.06, "0.06",
  "grades", "int", 0.29, 0.24, 0.35, ">1000",
  "liking", "fem", -0.14, -0.23, -0.06, "14.79",
  "liking", "grd", -0.03, -0.07, 0.01, "0.14",
  "liking", "ext", -0.04, -0.09, 0.01, "0.15",
  "liking", "agr", 0.02, -0.06, 0.09, "0.08",
  "liking", "con", 0.17, 0.10, 0.24, ">1000",
  "liking", "est", -0.02, -0.08, 0.03, "0.08",
  "liking", "int", 0.18, 0.10, 0.27, ">1000",
  "teacher", "fem", 0.03, -0.06, 0.12, "0.11",
  "teacher", "grd", -0.06, -0.10, -0.02, "9.43",
  "teacher", "ext", 0.06, 0.00, 0.11, "0.48",
  "teacher", "agr", -0.02, -0.09, 0.07, "0.08",
  "teacher", "con", 0.18, 0.11, 0.25, ">1000",
  "teacher", "est", 0.02, -0.05, 0.07, "0.07",
  "teacher", "int", 0.04, -0.04, 0.12, "0.13",
  "importance", "fem", -0.10, -0.17, -0.04, "10.20",
  "importance", "grd", -0.06, -0.08, -0.03, "58.33",
  "importance", "ext", 0.00, -0.04, 0.04, "0.04",
  "importance", "agr", -0.01, -0.08, 0.03, "0.07",
  "importance", "con", 0.12, 0.06, 0.17, "599.29",
  "importance", "est", -0.06, -0.10, -0.02, "1.24",
  "importance", "int", 0.10, 0.04, 0.16, "21.89",
  "difficulty", "fem", -0.08, -0.16, 0.01, "0.54",
  "difficulty", "grd", -0.04, -0.08, -0.01, "0.41",
  "difficulty", "ext", -0.04, -0.09, 0.01, "0.25",
  "difficulty", "agr", 0.05, -0.02, 0.12, "0.18",
  "difficulty", "con", -0.14, -0.20, -0.07, "250.04",
  "difficulty", "est", -0.09, -0.15, -0.04, "14.20",
  "difficulty", "int", -0.10, -0.18, -0.03, "1.98"
) %>%
  # approximate z from the published interval (normal approximation: SD = width / 3.92)
  mutate(pub_z_approx = pub_b / ((pub_upper - pub_lower) / (2 * qnorm(0.975))))
published_model_info <- tribble(
  ~outcome, ~pub_wiggle_sd, ~pub_r2, ~pub_ppp,
  "grades", "0.10", ".093", ".521",
  "liking", ".25", ".075", ".222",
  "teacher", ".10", ".032", ".301",
  "importance", ".10", ".047", ".315",
  "difficulty", ".15", ".043", ".345"
)

# ---- Old-versus-new comparison ----------------------------------------------------------------
freq_effects <- freq_summary$effects %>% rename(freq_estimate = estimate, freq_se = se, freq_z = z)

# rows: the primary new model per outcome, the alternative grade model and the S1 bridge (grades)
new_for_comparison <- avg_effects %>%
  filter(scope == "average_all", model %in% c(candidate_names, "s1_grades")) %>%
  transmute(outcome, predictor, new_model = model, new_median = median, new_mean = mean, new_sd = sd,
            new_lower95 = lower95, new_upper95 = upper95, new_z = mean / sd, new_bf10 = bf10, new_decision = decision)
new_rows <- bind_rows(
  tibble(outcome = ratings, new_model = paste0("main_", ratings), role = "primary"),
  tibble(outcome = "grades", new_model = c(primary_grades, alternative_grades, "s1_grades"),
         role = c("primary", "alternative grades model", "S1 bridge (Gaussian, nine subjects)"))
)

old_vs_new <- published %>%
  left_join(if (!is.null(old_effects)) old_effects else tibble(outcome = character(), predictor = character()),
            by = c("outcome", "predictor")) %>%
  left_join(freq_effects, by = c("outcome", "predictor")) %>%
  left_join(new_rows, by = "outcome", relationship = "many-to-many") %>%
  left_join(new_for_comparison, by = c("outcome", "predictor", "new_model")) %>%
  mutate(outcome = factor(outcome, levels = outcomes), predictor = factor(predictor, levels = covars),
         role = factor(role, levels = c("primary", "alternative grades model", "S1 bridge (Gaussian, nine subjects)"))) %>%
  arrange(outcome, predictor, role) %>%
  mutate(across(c(outcome, predictor, role), as.character))

# =====================================================================================
# Sensitivity summary
# =====================================================================================

# Every sensitivity model next to its baseline (main_<outcome>; s8_grades for the s8s* variants).
# Both candidate grade models appear as row blocks; `primary` marks the one selected by the switch.
sens_registry <- registry %>% filter(!is_validity(variant))
avg_all_only <- avg_effects %>% filter(scope == "average_all") %>%
  select(model, predictor, median, lower95, upper95, bf10, decision)
sensitivity <- sens_registry %>%
  left_join(model_status %>% select(name, status), by = "name") %>%
  mutate(baseline = baseline_of(name, variant, outcome),
         primary = name %in% main_names) %>%
  crossing(predictor = covars) %>%
  left_join(avg_all_only %>% rename(name = model), by = c("name", "predictor")) %>%
  left_join(avg_all_only %>% rename(baseline = model, base_median = median, base_lower95 = lower95,
                                    base_upper95 = upper95, base_bf10 = bf10, base_decision = decision),
            by = c("baseline", "predictor")) %>%
  mutate(changed_decision = if_else(!is.na(decision) & !is.na(base_decision) & name != baseline,
                                    decision != base_decision, NA)) %>%
  mutate(outcome = factor(outcome, levels = outcomes), predictor = factor(predictor, levels = covars),
         variant = factor(variant, levels = c("main", "s1", "s2", "s3", "s4", "s5", "s7", "s9a", "s9b",
                                                "s8", "s8s2", "s8s3", "s8s7"))) %>%
  arrange(outcome, variant, predictor) %>%
  mutate(across(c(outcome, predictor, variant), as.character))

sensitivity_specific <- bind_rows(
  specific_all,
  heterogeneity %>% filter(model %in% c("s2_grades", "s2_liking", "s2_teacher", "s2_importance", "s2_difficulty",
                                        "s8_grades", "s8s2_grades"), type == "slope SD across subjects") %>%
    select(model, parameter, median, lower95, upper95),
  heterogeneity %>% filter(model %in% c("s8_grades", "s8s2_grades", "s8s3_grades", "s8s7_grades"), type == "intercept SD") %>%
    select(model, parameter, median, lower95, upper95)
) %>% distinct(model, parameter, .keep_all = TRUE)

# =====================================================================================
# Additional analyses
# =====================================================================================

variance_decomposition <- freq_summary$variance_decomposition %>%
  mutate(component = recode(component, Residual = "residual"),
         component = factor(component, levels = c("subject", "student", "class", "class_subject", "residual"))) %>%
  arrange(factor(outcome, levels = outcomes), component) %>%
  mutate(component = as.character(component))

validity_correlations <- readRDS(own_or_bundled("models/extra/validity_correlations.rds", "summaries/extra/validity_correlations.rds"))

validity <- NULL
if ("main_validity" %in% available) {
  validity <- effects_all %>% filter(model == "main_validity")
}

# ---- S9 (analysis_spec.md 2.8): ratings left at the starting value of a control ---------------
s9_rating_cols <- c("importance", "teacher", "difficulty", "liking_s9a", "liking_s9b")
s9_outcome_of <- c(importance = "importance", teacher = "teacher", difficulty = "difficulty",
                   liking_s9a = "liking", liking_s9b = "liking")

# Ratings removed per subject and in total; percentages of the non-missing ratings of the outcome
s9_removed <- NULL
if (file.exists("derived/default_flags_by_subject.rds")) {
  s9_flags_by_subject <- readRDS("derived/default_flags_by_subject.rds")
  s9_nonmissing <- bind_rows(
    d_long %>% group_by(subject = as.character(subject)) %>%
      summarise(across(all_of(ratings), ~ sum(!is.na(.x)), .names = "nm_{.col}"), .groups = "drop"),
    d_long %>% summarise(across(all_of(ratings), ~ sum(!is.na(.x)), .names = "nm_{.col}")) %>%
      mutate(subject = "Total")
  )
  s9_removed <- s9_flags_by_subject %>%
    mutate(subject = as.character(subject)) %>%
    left_join(s9_nonmissing, by = "subject")
  for (k in s9_rating_cols) {
    s9_removed[[paste0("pct_", k)]] <- 100 * s9_removed[[k]] / s9_removed[[paste0("nm_", s9_outcome_of[[k]])]]
  }
  s9_removed <- s9_removed %>%
    rename_with(~ paste0("nonmissing_", sub("^nm_", "", .x)), starts_with("nm_")) %>%
    select(subject, n_rows, all_of(s9_rating_cols), starts_with("pct_"), starts_with("nonmissing_")) %>%
    mutate(subject = factor(subject, levels = c(subjects_all, "Total"))) %>%
    arrange(subject) %>% mutate(subject = as.character(subject))
  stopifnot(all(s9_removed$subject %in% c(subjects_all, "Total")))
}

# Logistic models of who leaves a control at its starting value (02_models.R, stage s9)
s9_control_labels <- c(
  def_importance = "Size (importance)",
  def_importance_excl5 = "Size (importance), without the five students with a constant size",
  def_teacher = "Temperature (teacher relationship)",
  def_difficulty = "Weight (difficulty)",
  dist0 = "Distance 0 (liking)")
s9_default_models <- NULL
default_flag_file <- own_or_bundled("models/extra/default_flag_models.rds", "summaries/extra/default_flag_models.rds")
if (file.exists(default_flag_file)) {
  s9_default_models <- readRDS(default_flag_file) %>%
    mutate(control = unname(coalesce(s9_control_labels[model], model)), .after = model) %>%
    mutate(term_label = unname(coalesce(c("(Intercept)" = "Intercept", predictor_labels)[term], term)),
           .after = term)
}

# Average effects of the validity models: main and S9 versions (same quantities as `validity`)
s9_validity_models <- c("main_validity", "s9a_validity", "s9b_validity")
s9_validity <- avg_effects %>%
  filter(model %in% s9_validity_models, scope %in% c("average_all", "average_academic", "population")) %>%
  mutate(n_obs = map_dbl(model, ~ summaries[[.x]]$n_obs)) %>%
  select(model, predictor, scope, median, lower95, upper95, pd, bf10, decision, n_obs) %>%
  mutate(model = factor(model, levels = s9_validity_models)) %>%
  arrange(model) %>% mutate(model = as.character(model))

# Rows used by each S9 model and its baseline
n_obs_of <- function(nm) if (nm %in% available) summaries[[nm]]$n_obs else NA_real_
s9_n <- registry %>% filter(name %in% s9_names) %>%
  left_join(model_status %>% select(name, status), by = "name") %>%
  transmute(model = name, baseline = baseline_of(name, variant, outcome), status,
            n_obs = map_dbl(model, n_obs_of), n_obs_baseline = map_dbl(baseline, n_obs_of),
            n_removed = n_obs_baseline - n_obs)

gender_gap_file <- own_or_bundled("models/extra/gender_gap.rds", "summaries/extra/gender_gap.rds")
gender_gap <- if (file.exists(gender_gap_file)) readRDS(gender_gap_file) else NULL
if (!is.null(gender_gap)) gender_gap <- anonymise_df(gender_gap) %>% arrange(outcome, school, subject)

# Descriptives by subject (13 subjects): n, mean, SD of the course grade (grade_num, 5 = best) and
# the four ratings; share of top grades (Czech grade 1)
desc_by_subject <- map_dfr(c("grades", ratings), function(o) {
  y <- if (o == "grades") "grade_num" else o
  d_long %>% filter(!is.na(.data[[y]])) %>% group_by(subject) %>%
    summarise(n = n(), mean = mean(.data[[y]]), sd = sd(.data[[y]]),
              top = if (o == "grades") mean(grade_cz == 1) else NA_real_, .groups = "drop") %>%
    mutate(outcome = o, subject = as.character(subject), .before = 1)
})

# Prior-versus-posterior table for the SD parameters of the five main models
prior_posterior <- heterogeneity %>% filter(model %in% candidate_names)

# Student-level correlations: the seven predictors, the mean course grade (nine academic subjects)
# and the mean of each rating (all subjects); grade and ratings centred on the subject mean
# before averaging within student. Pearson, n = 300 students.
student_means <- bind_rows(
  d_long %>% filter(academic, !is.na(grade_num)) %>% group_by(subject) %>%
    mutate(value = grade_num - mean(grade_num)) %>% ungroup() %>% transmute(student, variable = "grade", value),
  map_dfr(ratings, function(r) d_long %>% filter(!is.na(.data[[r]])) %>% group_by(subject) %>%
            mutate(value = .data[[r]] - mean(.data[[r]])) %>% ungroup() %>% transmute(student, variable = r, value))
) %>%
  group_by(student, variable) %>% summarise(value = mean(value), .groups = "drop") %>%
  pivot_wider(names_from = variable, values_from = value)
student_cor_data <- d_students %>% select(student, all_of(covars)) %>%
  left_join(student_means, by = "student") %>% select(all_of(c(covars, "grade", ratings)))
student_cor_vars <- c(covars, "grade", ratings)
student_correlations <- list(
  r = cor(student_cor_data[student_cor_vars], use = "pairwise.complete.obs"),
  n = crossprod(!is.na(as.matrix(student_cor_data[student_cor_vars]))),
  n_students = nrow(student_cor_data)
)

# Share of ratings at the ends of the scale (exactly 1 = "left", exactly 5 = "right")
scale_ends <- map_dfr(ratings, function(r) {
  cc <- paste0("cens_", r)
  d <- d_long %>% filter(!is.na(.data[[r]]))
  bind_rows(d %>% group_by(subject = as.character(subject)), d %>% mutate(subject = "All subjects") %>% group_by(subject)) %>%
    summarise(n = n(), lower = mean(.data[[cc]] == "left"), upper = mean(.data[[cc]] == "right"), .groups = "drop") %>%
    mutate(rating = r, .before = 1)
}) %>%
  mutate(subject = factor(subject, levels = c(subjects_all, "All subjects"))) %>%
  arrange(rating, subject) %>% mutate(subject = as.character(subject))
# consistency check of the flags against the values (reported on the console)
scale_end_flags_ok <- all(map_lgl(ratings, function(r) {
  d <- d_long %>% filter(!is.na(.data[[r]]))
  all((d[[paste0("cens_", r)]] == "left") == (abs(d[[r]] - 1) < 1e-9)) &&
    all((d[[paste0("cens_", r)]] == "right") == (abs(d[[r]] - 5) < 1e-9))
}))
if (!scale_end_flags_ok) cat("WARNING: cens_<rating> flags do not match the values 1 / 5 exactly.\n")

# =====================================================================================
# Figures
# =====================================================================================

sig_levels <- c("Negative – 99%", "Negative – 95%", "Includes 0", "Positive – 95%", "Positive – 99%")
sig_colours <- c("#A50F15", "#FCAE91", "grey60", "#BDD7E7", "#08519C")
classify_sig <- function(est, l95, u95, l99, u99) {
  factor(case_when(u99 < 0 ~ sig_levels[1], l99 > 0 ~ sig_levels[5], u95 < 0 ~ sig_levels[2],
                   l95 > 0 ~ sig_levels[4], TRUE ~ sig_levels[3]), levels = sig_levels)
}
grade_model_label <- if (primary_grades == "s8_grades") "priors rescaled to the latent metric, s8_grades" else
  "pre-specified priors, main_grades"
theme_rev <- theme_bw(base_size = 11) +
  theme(legend.position = "top", strip.background = element_rect(fill = "grey88"),
        panel.grid = element_blank(), axis.text.x = element_text(size = 8))

# ---- avg.svg ----------------------------------------------------------------------------------
avg_plot_data <- main_table %>%
  mutate(outcome_lab = factor(outcome_labels[outcome], levels = outcome_labels[outcomes]),
         predictor_lab = fct_rev(factor(predictor_labels[predictor], levels = predictor_labels)),
         sig = classify_sig(median, lower95, upper95, lower99, upper99),
         sign = factor(if_else(median < 0, "Negative", "Positive"), levels = c("Negative", "Positive")),
         bf_lab = paste0("BF ", fbf(bf10)))
if (nrow(avg_plot_data)) {
  lim_r <- max(abs(unlist(avg_plot_data %>% filter(outcome != "grades") %>% select(lower99, upper99)))) * 1.08
  lim_g <- max(abs(unlist(avg_plot_data %>% filter(outcome == "grades") %>% select(lower99, upper99))), 0.1) * 1.08
  blank <- tibble(outcome_lab = factor(outcome_labels[outcomes], levels = outcome_labels[outcomes]),
                  lim = if_else(outcomes == "grades", lim_g, lim_r)) %>%
    { bind_rows(mutate(., x = -lim), mutate(., x = lim)) }
  # BF labels: kept clear of the zero line. The label goes to the side of zero that holds the larger part of
  # the 95% HPDI; its inner edge is anchored (hjust 0 or 1) at least `gap` away from zero and otherwise placed so
  # that the label sits centred above the median. Half-width of the label in data units is approximated from the
  # number of characters (about 0.78 mm per character at size 3) and a panel width of about 55 mm (figure 32 cm).
  avg_plot_data <- avg_plot_data %>%
    mutate(lim = if_else(outcome == "grades", lim_g, lim_r),
           mm = 2.2 * lim / 55,
           bf_side = if_else(lower95 + upper95 < 0, -1, 1),
           bf_x = bf_side * pmax(1 * mm, bf_side * median - 0.78 * nchar(bf_lab) * mm),
           bf_hjust = if_else(bf_side < 0, 1, 0))
  p_avg <- ggplot(avg_plot_data, aes(x = median, y = predictor_lab)) +
    geom_blank(data = blank, aes(x = x), inherit.aes = FALSE) +
    geom_vline(xintercept = 0, colour = "grey50", linetype = "11", linewidth = 0.3) +
    geom_linerange(aes(xmin = lower99, xmax = upper99, colour = sig), linewidth = 0.8) +
    geom_linerange(aes(xmin = lower95, xmax = upper95, colour = sig), linewidth = 2, show.legend = FALSE) +
    geom_point(aes(fill = sign), shape = 23, size = 2.8, colour = "white", stroke = 0.3) +
    geom_text(aes(x = bf_x, label = bf_lab, hjust = bf_hjust), nudge_y = 0.36, size = 3, colour = "black") +
    facet_wrap(~ outcome_lab, nrow = 1, scales = "free_x") +
    scale_colour_manual(values = setNames(sig_colours, sig_levels), drop = FALSE) +
    scale_fill_manual(values = c(Negative = "#A50F15", Positive = "#08519C"), drop = FALSE) +
    scale_x_continuous(breaks = scales::breaks_pretty(n = 5), labels = function(x) fnum(x, 1)) +
    labs(x = "Average effect over subjects: posterior median with 95% (thick) and 99% (thin) HPDI",
         y = NULL, colour = "Interval", fill = "Posterior median") +
    guides(colour = guide_legend(nrow = 1, override.aes = list(linewidth = 3)),
           fill = guide_legend(nrow = 1, override.aes = list(size = 4))) +
    theme_rev
  save_fig(p_avg, "avg", 32, 15)
}

# ---- hpd.svg ----------------------------------------------------------------------------------
hpd_data <- effects_all %>%
  filter(model %in% main_names, scope %in% c("subject", "average_all")) %>%
  mutate(subject = if_else(scope == "average_all", "Average", subject))
if (nrow(hpd_data)) {
  y_levels <- c(subjects_all, "Average")
  missing_rows <- crossing(model = "main_grades", outcome = "grades", predictor = covars,
                           subject = setdiff(subjects_all, subjects_academic))
  hpd_plot_data <- hpd_data %>%
    mutate(sig = classify_sig(median, lower95, upper95, lower99, upper99),
           sign = factor(if_else(median < 0, "Negative", "Positive"), levels = c("Negative", "Positive")))
  facetise <- function(d) d %>%
    mutate(outcome_lab = factor(outcome_labels[outcome], levels = outcome_labels[outcomes]),
           predictor_lab = factor(predictor_labels[predictor], levels = predictor_labels),
           subject = factor(subject, levels = y_levels))
  hpd_plot_data <- facetise(hpd_plot_data)
  missing_rows <- facetise(missing_rows)
  # grey band behind the four subjects that are not in the course-grade model
  band <- distinct(missing_rows, outcome_lab, predictor_lab) %>%
    mutate(ymin = min(match(setdiff(subjects_all, subjects_academic), y_levels)) - 0.5,
           ymax = max(match(setdiff(subjects_all, subjects_academic), y_levels)) + 0.5)
  # "not modelled" label: left-aligned, starting just to the right of the zero line of the
  # Course grades column. Its width is approximated as a share of the panel width (label about
  # 1.3 cm, panel about 5 cm); when the room to the right of zero is too small, the column is
  # widened on the right by an invisible point (at most 15% of its range), otherwise the label is
  # placed to the left of the zero line (right-aligned).
  grade_rng <- range(c(0, unlist(hpd_plot_data %>% filter(outcome == "grades") %>% select(lower99, upper99))))
  grade_w <- diff(grade_rng)
  label_share <- 0.30                                     # label width / panel width (conservative)
  label_gap <- 0.025 * grade_w * 1.1                      # gap between zero line and label
  # room from zero to the right panel edge (default 5% expansion): hi + 0.05 (hi - lo);
  # needed: gap + label_share * 1.1 (hi - lo); smallest hi that fits
  lo <- grade_rng[1]; k <- label_share * 1.1 - 0.05
  hi_ext <- max(grade_rng[2], (label_gap - k * lo) / (1 - k))
  label_side <- if (hi_ext - grade_rng[2] <= 0.15 * grade_w) "right" else "left"
  if (label_side == "left") hi_ext <- grade_rng[2]
  label_x <- if (label_side == "right") label_gap else -label_gap
  label_hjust <- if (label_side == "right") 0 else 1
  grade_ext <- distinct(missing_rows, outcome_lab, predictor_lab) %>% mutate(x = hi_ext, subject = factor("Average", levels = y_levels))
  cat("hpd 'not modelled' label: side =", label_side, "; grade x range", fnum(grade_rng[1], 3), "to", fnum(grade_rng[2], 3),
      "; extended to", fnum(hi_ext, 3), "\n")
  p_hpd <- ggplot(hpd_plot_data, aes(x = median, y = subject)) +
    geom_blank() +
    geom_blank(data = grade_ext, aes(x = x, y = subject), inherit.aes = FALSE) +
    geom_rect(data = band, aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax), inherit.aes = FALSE,
              fill = "grey94") +
    geom_hline(yintercept = 13.5, colour = "grey75", linewidth = 0.3) +
    geom_vline(xintercept = 0, colour = "black", linetype = "11", linewidth = 0.2) +
    geom_linerange(aes(xmin = lower99, xmax = upper99, colour = sig), linewidth = 0.45) +
    geom_linerange(aes(xmin = lower95, xmax = upper95, colour = sig), linewidth = 1.1, show.legend = FALSE) +
    geom_point(aes(fill = sign), shape = 23, size = 1.3, colour = "transparent") +
    geom_text(data = missing_rows, aes(x = label_x, y = subject, label = "not modelled"), inherit.aes = FALSE,
              hjust = label_hjust, size = 2.1, colour = "grey55", fontface = "italic") +
    lemon::facet_rep_grid(predictor_lab ~ outcome_lab, repeat.tick.labels = "y", scales = "free_x") +
    scale_y_discrete(drop = FALSE) +
    scale_colour_manual(values = setNames(sig_colours, sig_levels), drop = FALSE) +
    scale_fill_manual(values = c(Negative = "#A50F15", Positive = "#08519C"), drop = FALSE) +
    scale_x_continuous(breaks = scales::breaks_pretty(n = 5), labels = function(x) fnum(x, 1)) +
    labs(x = "Subject-specific effect: posterior median with 95% (thick) and 99% (thin) HPDI",
         y = "School subject", colour = "Interval", fill = "Posterior median") +
    guides(colour = guide_legend(nrow = 1, override.aes = list(linewidth = 3)),
           fill = guide_legend(nrow = 1, override.aes = list(size = 4))) +
    theme_rev + theme(axis.text.y = element_text(size = 7), strip.text.y = element_text(size = 9))
  save_fig(p_hpd, "hpd", 30, 36)
}

# ---- sd_prior_posterior.svg ------------------------------------------------------------------
sd_draws_long <- map_dfr(intersect(main_names, available), function(nm) {
  summaries[[nm]]$sd_draws %>% pivot_longer(everything(), names_to = "parameter") %>%
    mutate(model = nm, outcome = summaries[[nm]]$outcome)
})
if (nrow(sd_draws_long)) {
  sd_draws_long <- sd_draws_long %>%
    mutate(predictor = sub("^sd_subject__", "", parameter),
           outcome_lab = factor(outcome_labels[outcome], levels = outcome_labels[outcomes]),
           predictor_lab = factor(predictor_labels[predictor], levels = predictor_labels))
  # prior of each model's slope SDs (0.3 for the pre-specified priors, 0.6 for s8_grades)
  prior_sd_of <- function(o) prior_scales(registry$variant[registry$name == main_names[match(o, outcomes)]])$slope_sd
  prior_curve <- crossing(x = seq(0, 1, length.out = 301), outcome = outcomes,
                          predictor_lab = factor(predictor_labels, levels = predictor_labels)) %>%
    mutate(s = map_dbl(outcome, prior_sd_of), density = 2 * dnorm(x, 0, s),
           outcome_lab = factor(outcome_labels[outcome], levels = outcome_labels[outcomes]))
  prior_note <- paste0("Prior: half-normal(0, s); s = ", prior_sd_of("grades"), " for course grades, 0.3 for the ratings")
  p_sd <- ggplot(sd_draws_long, aes(x = value)) +
    geom_density(aes(fill = "Posterior"), colour = NA, alpha = 0.6, bounds = c(0, Inf), n = 128) +
    geom_line(data = prior_curve, aes(x = x, y = density, linetype = prior_note), colour = "black") +
    lemon::facet_rep_grid(predictor_lab ~ outcome_lab, scales = "free_y", repeat.tick.labels = FALSE) +
    scale_fill_manual(values = c(Posterior = "#6BAED6")) +
    coord_cartesian(xlim = c(0, 1)) +
    labs(x = "SD of the slope across subjects", y = "Density", fill = NULL, linetype = NULL) +
    theme_rev + theme(strip.text.y = element_text(size = 8), axis.text.y = element_blank(), axis.ticks.y = element_blank())
  save_fig(p_sd, "sd_prior_posterior", 30, 30)
}

# ---- variance_decomposition.svg ---------------------------------------------------------------
component_labels <- c(subject = "Subject", student = "Student", class = "Class",
                      class_subject = "Class × subject", residual = "Residual (student × subject)")
vd_label_min <- 0.04   # segments below this share are not labelled (listed in the figure note instead)
p_vd <- variance_decomposition %>%
  mutate(outcome_lab = fct_rev(factor(unname(outcome_labels[outcome]), levels = unname(outcome_labels[outcomes]))),
         component_lab = factor(unname(component_labels[as.character(component)]), levels = rev(unname(component_labels)))) %>%
  ggplot(aes(x = share, y = outcome_lab, fill = component_lab)) +
  geom_col(width = 0.65, colour = "white", linewidth = 0.3) +
  geom_text(aes(label = if_else(share >= vd_label_min, paste0(round(100 * share), "%"), ""), colour = component == "subject"),
            position = position_stack(vjust = 0.5), size = 3, show.legend = FALSE) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "black"), guide = "none") +   # white labels on the dark segment
  scale_x_continuous(labels = scales::percent, expand = c(0, 0)) +
  scale_fill_manual(values = setNames(c("#08519C", "#6BAED6", "#C6DBEF", "#FCAE91", "grey85"), unname(component_labels)),
                    breaks = unname(component_labels), name = NULL) +
  labs(x = "Share of the total variance", y = NULL, fill = NULL) +
  theme_rev +
  theme(legend.title = element_blank(), plot.margin = margin(5.5, 20, 5.5, 5.5))
save_fig(p_vd, "variance_decomposition", 22, 10)

# ---- old_vs_new.svg ---------------------------------------------------------------------------
ovn_long <- old_vs_new %>%
  filter(role == "primary") %>%
  transmute(outcome, predictor,
            `Published (approx. z from HPDI)` = pub_z_approx,
            `Old fits (fit_list)` = if ("old_z" %in% names(.)) old_z else NA_real_,
            `Frequentist (lmer / clmm)` = freq_z,
            `New Bayesian model` = new_z) %>%
  pivot_longer(-c(outcome, predictor), names_to = "source", values_to = "z") %>%
  filter(!is.na(z)) %>%
  mutate(source = factor(source, levels = c("Published (approx. z from HPDI)", "Old fits (fit_list)",
                                            "Frequentist (lmer / clmm)", "New Bayesian model")),
         outcome_lab = factor(outcome_labels[outcome], levels = outcome_labels[outcomes]),
         predictor_lab = fct_rev(factor(predictor_labels[predictor], levels = predictor_labels)))
if (nrow(ovn_long)) {
  # small vertical offsets so that the sources do not overlap
  ovn_long <- ovn_long %>%
    mutate(y = as.numeric(predictor_lab) + c(0.24, 0.08, -0.08, -0.24)[as.integer(source)])
  seg <- ovn_long %>% group_by(outcome_lab, predictor_lab) %>%
    summarise(zmin = min(z), zmax = max(z), .groups = "drop")
  p_ovn <- ggplot(ovn_long, aes(x = z, y = y)) +
    annotate("rect", xmin = -1.96, xmax = 1.96, ymin = -Inf, ymax = Inf, fill = "grey93") +
    geom_vline(xintercept = 0, colour = "grey50", linewidth = 0.3) +
    geom_segment(data = seg, aes(x = zmin, xend = zmax, y = as.numeric(predictor_lab), yend = as.numeric(predictor_lab)),
                 inherit.aes = FALSE, colour = "grey75", linewidth = 0.4) +
    geom_point(aes(colour = source, shape = source), size = 2.4, stroke = 0.9) +
    scale_y_continuous(breaks = seq_along(levels(ovn_long$predictor_lab)), labels = levels(ovn_long$predictor_lab),
                       expand = expansion(add = 0.4)) +
    facet_wrap(~ outcome_lab, nrow = 1) +
    scale_colour_manual(values = c("#FB6A4A", "#A50F15", "grey40", "#08519C"), drop = FALSE) +
    scale_shape_manual(values = c(1, 16, 4, 18), drop = FALSE) +
    labs(x = "Average effect divided by its posterior SD (or SE): z", y = NULL, colour = NULL, shape = NULL) +
    guides(colour = guide_legend(nrow = 1)) +
    theme_rev
  save_fig(p_ovn, "old_vs_new", 32, 13)
}

# ---- gender_gap.svg (supplementary) -------------------------------------------------------------
if (!is.null(gender_gap)) {
  gg <- gender_gap %>%
    mutate(subject = factor(subject, levels = rev(subjects_all)),
           outcome_lab = factor(outcome_labels[outcome], levels = outcome_labels[outcomes]),
           n_min = pmin(n_boys, n_girls))
  p_gg <- ggplot(gg, aes(x = gap, y = subject, colour = school, shape = school)) +
    geom_vline(xintercept = 0, colour = "grey50", linetype = "11") +
    geom_point(aes(size = n_min), alpha = 0.85) +
    facet_wrap(~ outcome_lab, nrow = 1) +
    scale_size_area(max_size = 4, breaks = c(5, 20, 50, 90)) +
    scale_colour_manual(values = c("#08519C", "#A50F15", "#41AB5D")) +
    labs(x = "Raw mean difference, girls − boys (1–5 scale)", y = NULL, colour = "School", shape = "School",
         size = "n (smaller group)") +
    theme_rev
  save_fig(p_gg, "gender_gap", 24, 14)
}

# ---- ppc_<outcome>.svg ------------------------------------------------------------------------
for (nm in intersect(main_names, available)) {
  if (!is.null(summaries[[nm]]$ppc)) {
    save_fig(plot_ppc(summaries[[nm]]$ppc, summaries[[nm]]$outcome), paste0("ppc_", summaries[[nm]]$outcome), 30, 22)
  }
}

# =====================================================================================
# numbers: every number that might be quoted in the text
# =====================================================================================

num <- list()
add_num <- function(id, description, value, formatted = fnum(value)) {
  num[[length(num) + 1]] <<- tibble(id = id, description = description, value = as.numeric(value),
                                    formatted = as.character(formatted))
}
# sample
walk2(participant_flow$step, participant_flow$n, ~ add_num(paste0("flow.", .x), paste("Participant flow:", .x), .y, as.character(.y)))
# origin of the unlinked records and importance ratings at the starting size: computed from the
# raw records, which are not shared (cannot be recomputed from the public data); bundled
if (file.exists("summaries/flow_checks.rds")) {
  pwalk(readRDS("summaries/flow_checks.rds"),
        function(id, description, value, formatted) add_num(id, description, value, formatted))
}
add_num("sample.students", "Students in the analysis sample", nrow(d_students), as.character(nrow(d_students)))
add_num("sample.rows", "Student x subject rows", nrow(d_long), format(nrow(d_long), big.mark = ","))
add_num("sample.rows_grades", "Student x subject rows in the grade models (nine subjects)", sum(d_long$academic),
        format(sum(d_long$academic), big.mark = ","))
add_num("sample.classes", "Classes", n_distinct(d_long$class), as.character(n_distinct(d_long$class)))
add_num("sample.schools", "Schools", n_distinct(d_long$school), as.character(n_distinct(d_long$school)))
add_num("sample.girls", "Girls", sum(d_students$fem > 0), as.character(sum(d_students$fem > 0)))
add_num("sample.boys", "Boys", sum(d_students$fem < 0), as.character(sum(d_students$fem < 0)))
pwalk(within_sd, function(outcome, sd_within, sd_total) {
  add_num(paste0("sd_within.", outcome), paste("Pooled within-subject SD of", outcome), sd_within)
  add_num(paste0("sd_total.", outcome), paste("Total SD of", outcome), sd_total)
})
# average effects of all available models
pwalk(avg_effects, function(model, predictor, scope, median, sd, lower95, upper95, pd, bf10, decision, ...) {
  sc <- c(average_all = "avg", average_academic = "avg9", population = "pop")[[scope]]
  base <- paste(model, predictor, sc, sep = ".")
  d <- paste0(model, ", ", predictor, ", ", scope, ": ")
  add_num(paste0(base, ".median"), paste0(d, "posterior median"), median)
  add_num(paste0(base, ".sd"), paste0(d, "posterior SD"), sd)
  add_num(paste0(base, ".lower95"), paste0(d, "95% HPDI lower"), lower95)
  add_num(paste0(base, ".upper95"), paste0(d, "95% HPDI upper"), upper95)
  add_num(paste0(base, ".ci95"), paste0(d, "95% HPDI"), NA, fci(lower95, upper95))
  add_num(paste0(base, ".pd"), paste0(d, "probability of direction"), pd, fnum(pd, 3))
  add_num(paste0(base, ".bf10"), paste0(d, "BF10"), bf10, fbf(bf10))
  add_num(paste0(base, ".decision"), paste0(d, "decision"), NA, decision)
})
pwalk(effect_sizes, function(model, predictor, scope, measure, median, lower95, upper95, ...) {
  m <- case_when(grepl("pooled", measure) ~ "es", grepl("latent", measure) ~ "es_latent",
                 grepl("sample-averaged", measure) ~ "ptop_sample", TRUE ~ "ptop")
  sc <- c(average_all = "avg", average_academic = "avg9")[[scope]]
  base <- paste(model, predictor, sc, m, sep = ".")
  add_num(paste0(base, ".median"), paste(model, predictor, scope, measure, "median"), median)
  add_num(paste0(base, ".ci95"), paste(model, predictor, scope, measure, "95% HPDI"), NA, fci(lower95, upper95))
})
pwalk(heterogeneity, function(model, parameter, median, lower95, upper95, prior_median, prior_lower, prior_upper, ...) {
  add_num(paste(model, parameter, "median", sep = "."), paste(model, parameter, "posterior median"), median)
  add_num(paste(model, parameter, "ci95", sep = "."), paste(model, parameter, "95% HPDI"), NA, fci(lower95, upper95))
  add_num(paste(model, parameter, "prior_median", sep = "."), paste(model, parameter, "prior median"), prior_median)
})
pwalk(r2_all %>% filter(subject == "Mean over subjects"), function(model, measure, median, lower95, upper95, ...) {
  add_num(paste(model, measure, "median", sep = "."), paste(model, measure, "mean over subjects, median"), median, fnum(median, 3))
  add_num(paste(model, measure, "ci95", sep = "."), paste(model, measure, "95% HPDI"), NA, fci(lower95, upper95, 3))
})
pwalk(diagnostics, function(model, max_rhat, min_ess_bulk_reported, min_ess_tail_reported, divergences, wall_time_s, accepted, ...) {
  add_num(paste0(model, ".max_rhat"), paste(model, "max R-hat"), max_rhat, fnum(max_rhat, 3))
  add_num(paste0(model, ".min_ess_bulk"), paste(model, "min bulk ESS, reported quantities"), min_ess_bulk_reported, format(round(min_ess_bulk_reported), big.mark = ","))
  add_num(paste0(model, ".min_ess_tail"), paste(model, "min tail ESS, reported quantities"), min_ess_tail_reported, format(round(min_ess_tail_reported), big.mark = ","))
  add_num(paste0(model, ".divergences"), paste(model, "divergent transitions"), divergences, as.character(divergences))
  add_num(paste0(model, ".wall_min"), paste(model, "wall time (minutes)"), wall_time_s / 60, fnum(wall_time_s / 60, 0))
})
pwalk(s6_table, function(model, predictor, scope, s6_level, s_b_alt, bf10, ...) {
  sc <- c(average_all = "avg", average_academic = "avg9")[[scope]]
  add_num(sprintf("%s.%s.%s.s6_bf10_%s", model, predictor, sc, s6_level),
          sprintf("%s, %s, %s: BF10 with slope prior SD %s (%s of the model's own prior; S6, analytic)",
                  model, predictor, scope, s_b_alt, s6_level), bf10, fbf(bf10))
})
pwalk(variance_decomposition, function(outcome, component, share, ...) {
  add_num(paste("vd", outcome, component, sep = "."), paste("Variance share of", component, "for", outcome), share,
          paste0(round(100 * share, 1), "%"))
})
if (!is.null(old_effects)) pwalk(old_effects, function(outcome, predictor, old_mean, old_sd, old_z, old_mean_per_sd, ...) {
  add_num(paste("old", outcome, predictor, "mean", sep = "."), paste("Old fit, average effect (mean),", outcome, predictor), old_mean)
  add_num(paste("old", outcome, predictor, "z", sep = "."), paste("Old fit, z,", outcome, predictor), old_z)
  add_num(paste("old", outcome, predictor, "mean_per_sd", sep = "."), paste("Old fit, average effect per 1 SD,", outcome, predictor), old_mean_per_sd)
})
if (nrow(ptop_baseline)) pwalk(ptop_baseline, function(model, subject, median, observed_top, ...) {
  add_num(paste(model, "ptop_baseline", subject, sep = "."), paste(model, "baseline P(top grade),", subject), median, fnum(median, 3))
  add_num(paste("observed_top", subject, sep = "."), paste("Observed share of top grade,", subject), observed_top, fnum(observed_top, 3))
})
# sample-averaged ΔP(top) (spec 2.6 item 6): pd of the average, per-subject contrasts, and the
# model-implied shares of the top grade (sample-averaged and population-averaged)
if (nrow(ptop_sample)) pwalk(ptop_sample, function(model, predictor, subject, median, lower95, upper95, pd, ...) {
  if (subject == "Average") {
    add_num(paste(model, predictor, "avg.ptop_sample.pd", sep = "."),
            paste(model, predictor, "sample-averaged change in P(top grade), probability of direction"), pd, fnum(pd, 3))
  } else {
    base <- paste(model, predictor, subject, "ptop_sample", sep = ".")
    add_num(paste0(base, ".median"), paste(model, predictor, subject, "sample-averaged change in P(top grade), median"), median)
    add_num(paste0(base, ".ci95"), paste(model, predictor, subject, "sample-averaged change in P(top grade), 95% HPDI"), NA, fci(lower95, upper95))
  }
})
if (nrow(ptop_baseline) && "share_sample" %in% names(ptop_baseline)) {
  pwalk(ptop_baseline %>% filter(!is.na(share_sample)), function(model, subject, share_sample, share_sample_lower, share_sample_upper,
                                                                 share_at_observed_x, ...) {
    add_num(paste(model, "share_sample", subject, sep = "."), paste(model, "model-implied share of top grade, sample-averaged,", subject),
            share_sample, fnum(share_sample, 3))
    add_num(paste(model, "share_sample", subject, "ci95", sep = "."), paste(model, "model-implied share of top grade, sample-averaged, 95% HPDI,", subject),
            NA, fci(share_sample_lower, share_sample_upper, 3))
    add_num(paste(model, "share_population", subject, sep = "."), paste(model, "model-implied share of top grade, population-averaged at observed predictors,", subject),
            share_at_observed_x, fnum(share_at_observed_x, 3))
  })
  pwalk(ptop_baseline %>% filter(!is.na(share_sample)) %>% group_by(model) %>%
          summarise(gap_sample = max(abs(share_sample - observed_top)),
                    gap_population = max(abs(share_at_observed_x - observed_top)), .groups = "drop"),
        function(model, gap_sample, gap_population) {
          add_num(paste(model, "share_sample.max_gap", sep = "."),
                  paste(model, "largest absolute gap between sample-averaged model-implied and observed share of top grade (over subjects)"),
                  gap_sample, fnum(gap_sample, 3))
          add_num(paste(model, "share_population.max_gap", sep = "."),
                  paste(model, "largest absolute gap between population-averaged model-implied and observed share of top grade (over subjects)"),
                  gap_population, fnum(gap_population, 3))
        })
}
# student-level correlations (n = 300): predictors with the mean grade; trait intercorrelations
# ids cor_student.<a>.<b> for all pairs, a before b in the order of student_cor_vars
local({
  r <- student_correlations$r
  v <- student_cor_vars
  for (i in seq_along(v)) for (j in seq_along(v)) if (i < j) {
    add_num(paste("cor_student", v[i], v[j], sep = "."),
            paste("Student-level correlation of", v[i], "and", v[j],
                  "(n = 300; grade and ratings: subject-centred student means)"),
            r[v[i], v[j]], fr(r[v[i], v[j]]))
  }
})
# within-/between-student correlations of the ratings and grades (Table 5 and its nine-subject version):
# cor_within13 / cor_between13 (13 subjects), cor_within9 / cor_between9 (nine academic subjects)
local({
  v <- c("liking", "teacher", "importance", "difficulty", "grade")
  sets <- list(within13 = validity_correlations$all_subjects$within, between13 = validity_correlations$all_subjects$between,
               within9 = validity_correlations$academic$within, between9 = validity_correlations$academic$between)
  for (nm in names(sets)) {
    m <- sets[[nm]]
    dimnames(m) <- list(v, v)       # stored as <rating>_w / _b, grade last (same order)
    for (i in seq_along(v)) for (j in seq_along(v)) if (i < j) {
      add_num(paste0("cor_", nm, ".", v[i], ".", v[j]), paste("Correlation", nm, "of", v[i], "and", v[j]),
              m[i, j], fr(m[i, j]))
    }
  }
})
# subject-specific effects of every available model: <model>.<pred>.subj.<Subject>.median / .ci95,
# and the smallest / largest subject-specific median: <model>.<pred>.subj_min / .subj_max
subject_effects <- effects_all %>% filter(scope == "subject")
pwalk(subject_effects, function(model, predictor, subject, median, lower95, upper95, ...) {
  base <- paste(model, predictor, "subj", subject, sep = ".")
  add_num(paste0(base, ".median"), paste0(model, ", ", predictor, ", subject-specific effect in ", subject, ": posterior median"), median)
  add_num(paste0(base, ".ci95"), paste0(model, ", ", predictor, ", subject-specific effect in ", subject, ": 95% HPDI"), NA, fci(lower95, upper95))
})
pwalk(subject_effects %>% group_by(model, predictor) %>% summarise(mn = min(median), mx = max(median), .groups = "drop"),
      function(model, predictor, mn, mx) {
        add_num(paste(model, predictor, "subj_min", sep = "."), paste(model, predictor, "smallest subject-specific median"), mn)
        add_num(paste(model, predictor, "subj_max", sep = "."), paste(model, predictor, "largest subject-specific median"), mx)
      })
walk(summaries, ~ add_num(paste0(.x$name, ".n_obs"), paste(.x$name, "number of observations in the model"),
                          .x$n_obs, format(.x$n_obs, big.mark = ",")))
# descriptives by subject: desc.<outcome>.<Subject>.mean / .sd / .n; desc.grades.<Subject>.top
pwalk(desc_by_subject, function(outcome, subject, n, mean, sd, top, ...) {
  base <- paste("desc", outcome, subject, sep = ".")
  add_num(paste0(base, ".mean"), paste("Mean of", outcome, "in", subject), mean)
  add_num(paste0(base, ".sd"), paste("SD of", outcome, "in", subject), sd)
  add_num(paste0(base, ".n"), paste("Observations of", outcome, "in", subject), n, as.character(n))
  if (outcome == "grades") add_num(paste0(base, ".top"), paste("Share of top grades (Czech 1) in", subject), top,
                                   paste0(round(100 * top), "%"))
})
# further sample numbers
local({
  pct1 <- function(x) paste0(formatC(100 * x, format = "f", digits = 1), "%")
  cs <- d_students %>% count(class)
  add_num("sample.class_size_mean", "Students per class (analytic sample), mean", mean(cs$n))
  add_num("sample.class_size_sd", "Students per class (analytic sample), SD", sd(cs$n))
  add_num("sample.class_size_min", "Students per class (analytic sample), minimum", min(cs$n), as.character(min(cs$n)))
  add_num("sample.class_size_max", "Students per class (analytic sample), maximum", max(cs$n), as.character(max(cs$n)))
  for (g in 6:9) {
    k <- sum(d_students$grade == g)
    add_num(paste0("sample.grade", g), paste("Students in grade", g), k, as.character(k))
    add_num(paste0("sample.grade", g, "_pct"), paste("Percentage of students in grade", g), k / nrow(d_students), pct1(k / nrow(d_students)))
  }
  add_num("sample.girls_pct", "Percentage of girls", mean(d_students$fem > 0), pct1(mean(d_students$fem > 0)))
  add_num("sample.boys_pct", "Percentage of boys", mean(d_students$fem < 0), pct1(mean(d_students$fem < 0)))
  ns <- d_long %>% count(student)
  add_num("sample.subjects_min", "Subjects per student, minimum", min(ns$n), as.character(min(ns$n)))
  add_num("sample.subjects_max", "Subjects per student, maximum", max(ns$n), as.character(max(ns$n)))
  k <- sum(!is.na(d_long$importance))
  add_num("sample.rows_importance", "Student x subject rows with a non-missing importance rating", k, format(k, big.mark = ","))
  k <- n_distinct(d_long$student[is.na(d_long$importance)])
  add_num("sample.students_no_importance",
          "Students whose importance ratings were set to missing (no variation across subjects; data step 1.5)", k, as.character(k))
  k <- sum(is.na(d_long$importance))
  add_num("sample.rows_no_importance", "Student x subject rows with importance set to missing", k, format(k, big.mark = ","))
})
# gender gap by (anonymised) school: gap.<outcome>.<A|B|C>.<Subject>.gap / .n_boys / .n_girls
if (!is.null(gender_gap)) pwalk(gender_gap, function(outcome, school, subject, gap, n_boys, n_girls, ...) {
  base <- paste("gap", outcome, sub("^School ", "", school), as.character(subject), sep = ".")
  add_num(paste0(base, ".gap"), paste("Raw gender gap (girls − boys),", outcome, school, subject), gap,
          ifelse(gap > 0, paste0("+", fnum(gap)), fnum(gap)))
  add_num(paste0(base, ".n_boys"), paste("Boys,", outcome, school, subject), n_boys, as.character(n_boys))
  add_num(paste0(base, ".n_girls"), paste("Girls,", outcome, school, subject), n_girls, as.character(n_girls))
})
# share of ratings at the ends of the scale, all subjects
pwalk(scale_ends %>% filter(subject == "All subjects"), function(rating, lower, upper, ...) {
  add_num(paste("scale_end", rating, "lower", sep = "."), paste("Share of", rating, "ratings exactly at 1 (all subjects)"),
          lower, paste0(formatC(100 * lower, format = "f", digits = 1), "%"))
  add_num(paste("scale_end", rating, "upper", sep = "."), paste("Share of", rating, "ratings exactly at 5 (all subjects)"),
          upper, paste0(formatC(100 * upper, format = "f", digits = 1), "%"))
})
# S9 (analysis_spec.md 2.8). Average effects of the S9 models get the usual <model>.<pred>.<scope>.*
# ids above (from avg_effects); here: ratings removed, rows used and the logistic models.
local({
  pct1 <- function(x) paste0(formatC(100 * x, format = "f", digits = 1), "%")
  if (!is.null(s9_removed)) {
    tot <- s9_removed %>% filter(subject == "Total")
    for (k in s9_rating_cols) {
      add_num(paste0("s9.removed.", k), paste("S9: ratings removed in total,", k), tot[[k]],
              format(tot[[k]], big.mark = ","))
      sh <- tot[[paste0("pct_", k)]] / 100
      add_num(paste0("s9.removed_share.", k),
              paste("S9: ratings removed as a share of the non-missing", s9_outcome_of[[k]], "ratings,", k), sh, pct1(sh))
    }
    by_subj <- s9_removed %>% filter(subject != "Total") %>% mutate(share = pct_liking_s9b / 100)
    i_min <- which.min(by_subj$share); i_max <- which.max(by_subj$share)
    add_num("s9.liking_s9b.share_min", "S9b: smallest share of liking ratings removed (distance 0) in a subject",
            by_subj$share[i_min], paste0(pct1(by_subj$share[i_min]), " (", by_subj$subject[i_min], ")"))
    add_num("s9.liking_s9b.share_max", "S9b: largest share of liking ratings removed (distance 0) in a subject",
            by_subj$share[i_max], paste0(pct1(by_subj$share[i_max]), " (", by_subj$subject[i_max], ")"))
  }
  for (nm in intersect(c(s9_names, "main_validity"), available)) {
    k <- summaries[[nm]]$n_obs
    add_num(paste0("s9.n.", nm), paste(nm, "number of rows used by the model"), k, format(k, big.mark = ","))
  }
  if (!is.null(s9_default_models)) {
    pwalk(s9_default_models %>% filter(term != "(Intercept)"), function(model, term, OR, OR_lower, OR_upper, ...) {
      add_num(paste("s9.or", model, term, sep = "."),
              paste0("Logistic model ", model, " (starting value of the control): odds ratio of ", term, " with 95% Wald CI"),
              OR, paste0("OR = ", fnum(OR), ", 95% CI ", fci(OR_lower, OR_upper)))
    })
    pwalk(distinct(s9_default_models, model, n_events, n_rows), function(model, n_events, n_rows) {
      add_num(paste0("s9.events.", model), paste("Logistic model", model, ": rows at the starting value (events) of",
                                                 n_rows, "rows"), n_events, format(n_events, big.mark = ","))
    })
  }
})
numbers <- bind_rows(num) %>% distinct(id, .keep_all = TRUE)
# Aliases for the primary grade model (switch at the top): "primary_grades.<...>" mirrors
# "<primary_grades>.<...>", so the prose does not change when the switch is flipped.
numbers <- bind_rows(
  numbers,
  numbers %>% filter(startsWith(id, paste0(primary_grades, "."))) %>%
    mutate(id = sub(paste0("^", primary_grades, "\\."), "primary_grades.", id),
           description = paste0(description, " [primary grade model = ", primary_grades, "]")),
  tibble(id = "primary_grades.name", description = "Model used as the primary course-grade model",
         value = NA_real_, formatted = primary_grades)
)
numbers <- anonymise_df(numbers)
saveRDS(numbers, "output/numbers.rds")
write_csv(numbers, "output/numbers.csv")

# =====================================================================================
# Save all tables for the report
# =====================================================================================

# Figure titles and notes, printed under the figures by the report and the Word document
# (the figures themselves carry no caption). note = reader-facing; report_extra = optional
# sentence for the internal report only.
top_nonacademic <- desc_by_subject %>%
  filter(outcome == "grades", subject %in% setdiff(subjects_all, subjects_academic)) %>% pull(top)
top_min <- round(100 * min(top_nonacademic)); top_max <- round(100 * max(top_nonacademic))
grade_model_sentence <- paste0("Course-grade model: ", grade_model_label, ".")
# note of the variance-decomposition figure: the model, the class variances at zero, and the
# segments too small to carry a label (generated from the data)
vd_class_zero <- variance_decomposition %>% filter(component == "class", share < 0.001) %>%
  mutate(o = match(outcome, outcomes)) %>% arrange(o) %>% pull(outcome)
vd_small <- variance_decomposition %>% filter(share < vd_label_min) %>%
  mutate(o = match(outcome, outcomes), k = match(component, names(component_labels))) %>% arrange(o, k)
vd_note <- paste0(
  "Percentage of the total variance at each level, from intercept-only linear mixed models with crossed random ",
  "intercepts for subject, student, class, and class × subject. Course grades: 1 to 5 scale (5 = best) in the nine ",
  "academic subjects; ratings: 1 to 5 scale in 13 subjects. Class × subject (the students of one class in one subject) ",
  "serves as a proxy for the teacher.",
  if (length(vd_class_zero)) paste0(" The class variance of ", paste(tolower(outcome_labels[vd_class_zero]), collapse = " and "),
                                    " was estimated at or near zero.") else "",
  if (nrow(vd_small)) paste0(" Segments below ", round(100 * vd_label_min), "% are not labelled: ",
                             paste0(tolower(component_labels[vd_small$component]), ", ", tolower(outcome_labels[vd_small$outcome]),
                                    " ", formatC(100 * vd_small$share, format = "f", digits = 1), "%", collapse = "; "), ".") else "")
figure_notes <- tribble(
  ~figure, ~title, ~note, ~report_extra,
  "avg",
  "Average Effects of Gender, Grade Level, and the Big Five Traits on Course Grades and the Four Ratings",
  paste("Points are posterior medians of the average effect, that is, the unweighted mean of the subject-specific",
        "effects over the subjects in the model. Thick lines are 95% and thin lines 99% highest posterior density",
        "intervals. The numbers next to the estimates are Bayes factors (BF10). The ratings were analysed on their",
        "1–5 scale in 13 subjects. Course grades were analysed with a cumulative probit model in nine academic",
        "subjects; their coefficients are on the latent scale and have their own x axis. Gender is the difference",
        "between girls and boys, grade level the change per school year, and each personality trait the change per",
        "standard deviation of the trait."),
  grade_model_sentence,
  "hpd",
  "Subject-Specific Effects of Gender, Grade Level, and the Big Five Traits on Course Grades and the Four Ratings",
  paste0("Points are posterior medians of the subject-specific effects (the average effect plus the deviation of the ",
         "subject). Thick lines are 95% and thin lines 99% highest posterior density intervals; intervals that exclude ",
         "zero are coloured (red = negative, blue = positive; darker shades = the 99% interval also excludes zero). ",
         "Average = unweighted mean over the subjects in the model. The ratings are on their 1–5 scale. Course grades ",
         "were analysed with a cumulative probit model; their coefficients are on the latent scale and have their own ",
         "x axis. Course grades were not modelled in Music, Art, Physical Education, and Information and Computer ",
         "Technology (\"not modelled\"), because between ", top_min, "% and ", top_max, "% of the students received ",
         "the top grade in these subjects, so that the grades carry almost no information about differences between ",
         "students. Czech = Czech Language; Eng = English; Hist = History; Civ = Civic Education; Geo = Geography; ",
         "Math = Mathematics; NatSci = Natural Sciences; Phys = Physics; Mus = Music; Art = Art; PE = Physical ",
         "Education; ICT = Information and Computer Technology; Chem = Chemistry."),
  grade_model_sentence,
  "variance_decomposition",
  "Proportion of Variance in Course Grades and the Four Ratings at Each Level",
  vd_note,
  "",
  "old_vs_new",
  "Average Effects Divided by Their Uncertainty (z) in the Submitted and the New Analysis",
  paste("The grey band marks |z| < 1.96. Published z values are approximated as B divided by the width of the 95%",
        "interval over 3.92. z values can be compared between the linear model for grades in the submitted analysis",
        "and the probit model in the new analysis; raw coefficients cannot."),
  "",
  "gender_gap",
  "Raw Gender Gap (Girls − Boys) by School and Subject",
  "Point size shows the size of the smaller gender group.",
  "",
  "sd_prior_posterior",
  "Posterior of the SD of Each Slope Across Subjects Against Its Half-Normal Prior",
  paste("The blue areas show the posterior and the lines the half-normal prior: scale 0.3 for the ratings and the",
        "grade model's own scale for course grades (primary grade model)."),
  ""
)

tables <- list(
  created = Sys.time(),
  primary_grades = primary_grades,
  alternative_grades = alternative_grades,
  model_status = model_status,
  main_table_all = main_table_all,
  grades_comparison = grades_comparison,
  effects = effects_all,
  avg_effects = avg_effects,
  main_table = main_table,
  main_table_academic = main_table_academic,
  effect_sizes = effect_sizes,
  within_sd = within_sd,
  ptop_baseline = ptop_baseline,
  threshold_check = threshold_check,
  heterogeneity = heterogeneity,
  prior_posterior = prior_posterior,
  r2 = r2_all,
  diagnostics = diagnostics,
  s6 = s6_table,
  sensitivity = sensitivity,
  sensitivity_specific = sensitivity_specific,
  published = published,
  published_model_info = published_model_info,
  old_effects = old_effects,
  old_constraints = old_constraints,
  old_vs_new = old_vs_new,
  freq_effects = freq_effects,
  freq_checks = freq_summary$checks,
  variance_decomposition = variance_decomposition,
  validity_correlations = validity_correlations,
  validity = validity,
  gender_gap = gender_gap,
  descriptives = descriptives,
  participant_flow = participant_flow,
  ptop_sample = ptop_sample,
  linpred_check = linpred_check,
  student_correlations = student_correlations,
  scale_ends = scale_ends,
  desc_by_subject = desc_by_subject,
  figure_notes = figure_notes,
  s9_removed = s9_removed,
  s9_default_models = s9_default_models,
  s9_validity = s9_validity,
  s9_n = s9_n
)
# school labels (identity here: the public data carry School A-C)
anonymise_all <- function(x) {
  if (is.data.frame(x)) anonymise_df(x)
  else if (is.list(x) && !is.object(x)) map(x, anonymise_all)
  else if (is.character(x)) anonymise_schools(x)
  else x
}
tables <- anonymise_all(tables)
tables$descriptives$schools <- tables$descriptives$schools %>% arrange(school)
tables$descriptives$availability <- tables$descriptives$availability %>%
  select(subject, sort(setdiff(names(.), "subject")))
saveRDS(tables, "output/tables.rds")
for (nm in c("effects", "main_table", "effect_sizes", "heterogeneity", "r2", "diagnostics", "s6",
             "sensitivity", "old_vs_new", "variance_decomposition")) {
  if (!is.null(tables[[nm]]) && nrow(tables[[nm]])) write_csv(tables[[nm]], file.path("output", paste0(nm, ".csv")))
}

# =====================================================================================
# Console report
# =====================================================================================

cat("\n## Model status\n"); print(model_status %>% select(name, status), n = Inf)
missing <- model_status %>% filter(status != "available")
if (nrow(missing)) cat("\nStill missing / pending:", paste(missing$name, collapse = ", "), "\n")
cat("\n## Average effects, main models\n")
print(main_table %>% select(model, predictor, median, lower95, upper95, pd, bf10, decision) %>%
        mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf)
if (nrow(threshold_check)) { cat("\n## Threshold check (posterior_epred vs manual)\n"); print(threshold_check) }
cat("\n## S9: rows used\n"); print(s9_n, n = Inf, width = Inf)
s9_cmp <- sensitivity %>% filter(variant %in% c("s9a", "s9b"), status == "available")
if (nrow(s9_cmp)) {
  cat("\n## S9 versus main: average effects\n")
  print(s9_cmp %>% select(name, predictor, median, lower95, upper95, bf10, decision,
                          base_median, base_lower95, base_upper95, base_bf10, base_decision, changed_decision) %>%
          mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf, width = Inf)
}
cat("\n03_outputs.R | finished", format(Sys.time()), "\n")
