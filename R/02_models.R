# Step 2: models (analysis_spec.md, Section 2)
# Run from the package root with one stage name:
#   Rscript R/02_models.R freq    # Section 2.2 step 1 + variance decomposition (2.3)
#   Rscript R/02_models.R pilot   # main_liking
#   Rscript R/02_models.R main    # the other four main models
#   Rscript R/02_models.R extra   # Section 2.3: validity correlations, main_validity, gender gap
#   Rscript R/02_models.R sens    # Section 2.4: S1-S5, S7; Section 2.6: S8, then s8s2/s8s3/s8s7
#   Rscript R/02_models.R sens s8_grades   # only the named sensitivity model(s)
#   Rscript R/02_models.R s9      # Section 2.8: S9 (starting values), logistic models first
#   Rscript R/02_models.R s9 s9a_liking    # only the named S9 model(s)
# Convergence rule: Section 2.5. Probit models use 3,000 sampling iterations (Section 2.6).
# Every estimated model is cached in models/; a second run of a stage re-estimates nothing.
# Frequentist fits and summaries are cached as .rds files; delete a file to force a refit.

suppressPackageStartupMessages({
  library(tidyverse)
  library(lme4)
  library(brms)
})

set.seed(2026)
# At most all cores but one; set the environment variable N_CORES to use fewer
n_cores <- max(1, min(parallel::detectCores() - 1, as.integer(Sys.getenv("N_CORES", "1000"))))

stage <- commandArgs(trailingOnly = TRUE)[1]
stages <- c("freq", "pilot", "main", "extra", "sens", "s9")
if (is.na(stage) || !stage %in% stages) {
  stop("Usage: Rscript R/02_models.R <", paste(stages, collapse = "|"), ">")
}
cat("Stage:", stage, "| started", format(Sys.time()), "| n_cores =", n_cores, "\n")

dir.create("models/freq", showWarnings = FALSE, recursive = TRUE)
dir.create("models/diagnostics", showWarnings = FALSE, recursive = TRUE)
dir.create("models/extra", showWarnings = FALSE, recursive = TRUE)

# Data ---------------------------------------------------------------------------

covars <- c("fem", "grd", "ext", "agr", "con", "est", "int")
ratings <- c("liking", "teacher", "importance", "difficulty")
outcomes <- c(ratings, "grades")

d_long <- readRDS("derived/analysis_long.rds") %>%
  mutate(subject = factor(as.character(subject), levels = levels(subject)))  # drop names attribute

# Course grades: nine academic subjects only (unused subject levels dropped)
d_academic <- d_long %>%
  filter(academic) %>%
  mutate(subject = droplevels(subject))

# Sampler settings (Section 2) -----------------------------------------------------

n_chains <- 6
n_warmup <- 1000
n_sampling <- 1500          # Gaussian models
n_sampling_probit <- 3000   # all probit models (Section 2.6, point 1)
adapt_delta <- 0.95

# Formulas (Section 2.1, 2.4) --------------------------------------------------------

slope_terms <- paste(covars, collapse = " + ")
random_terms <- c(sprintf("(0 + %s || subject)", slope_terms),
                  "(1 | student)", "(1 | class)", "(1 | class_subject)")

# variant: "main", "s1" (Gaussian grades), "s2" (slope-SD prior 0.5), "s3" (+ student:domain),
#          "s4" (censored Gaussian), "s5" (+ fem slope by class_subject), "s7" (+ school),
#          "s8" (grades: all scale priors doubled; same formula as main).
# Composite variants (Section 2.6, point 4) combine codes: "s8s2", "s8s3", "s8s7" = S2, S3, S7
# on the S8 prior scales.
variant_parts <- function(variant) regmatches(variant, gregexpr("s[0-9]", variant))[[1]]

make_formula <- function(outcome, variant = "main") {
  parts <- variant_parts(variant)
  probit <- outcome == "grades" && !"s1" %in% parts
  y <- if (outcome == "grades") "grade_num" else outcome
  lhs <- case_when(probit ~ "grade4 | thres(gr = subject)",
                   "s4" %in% parts ~ sprintf("%s | cens(cens_%s)", y, y),
                   TRUE ~ y)
  fixed <- if (probit) slope_terms else paste("0 + subject +", slope_terms)
  if ("s7" %in% parts) fixed <- paste(fixed, "+ school")
  extra_random <- c(if ("s3" %in% parts) "(1 | student:domain)",
                    if ("s5" %in% parts) "(0 + fem | class_subject)")
  f <- as.formula(paste(lhs, "~", paste(c(fixed, random_terms, extra_random), collapse = " + ")))
  if (probit) bf(f, family = cumulative("probit")) else bf(f, sigma ~ 0 + subject, family = gaussian())
}

# Priors (Section 2.1) ----------------------------------------------------------------
# All priors are proper. Class-level b = the seven slopes; the subject means (ratings and S1)
# are overridden by coef. SDs: slopes across subjects by group = "subject"; all other SDs
# (student, class, class_subject) by the class-level sd prior. brms bounds SDs at 0 (half-normal).

# Prior scales: slopes, slope SDs across subjects, other SDs, thresholds.
# S2 widens the slope SDs; S8 (Section 2.6, point 2) doubles every scale, applied after S2
# (so "s8s2" has slope-SD prior 1.0).
prior_scales <- function(variant = "main") {
  parts <- variant_parts(variant)
  s <- list(slope = 0.5, slope_sd = 0.3, other_sd = 1, threshold = 2)
  if ("s2" %in% parts) s$slope_sd <- 0.5
  if ("s8" %in% parts) s <- map(s, ~ 2 * .x)
  s
}

make_prior <- function(outcome, variant = "main", data) {
  probit <- outcome == "grades" && !"s1" %in% variant_parts(variant)
  s <- prior_scales(variant)
  p <- set_prior(sprintf("normal(0, %s)", s$slope), class = "b") +
    set_prior(sprintf("normal(0, %s)", s$slope_sd), class = "sd", group = "subject") +
    set_prior(sprintf("normal(0, %s)", s$other_sd), class = "sd")
  if (probit) {
    p + set_prior(sprintf("normal(0, %s)", s$threshold), class = "Intercept")
  } else {
    p + set_prior("normal(3, 2)", class = "b", coef = paste0("subject", levels(data$subject))) +
      set_prior("normal(0, 1)", class = "b", dpar = "sigma")
  }
}

# Model specification: formula, data, prior, sampling iterations and the prior scales
# (the latter are used to print prior-versus-posterior for the SD parameters) -----------
make_model <- function(outcome, variant = "main") {
  data <- if (outcome == "grades") d_academic else d_long
  probit <- outcome == "grades" && !"s1" %in% variant_parts(variant)
  list(formula = make_formula(outcome, variant),
       data = data,
       prior = make_prior(outcome, variant, data),
       n_sampling = if (probit) n_sampling_probit else n_sampling,
       scales = prior_scales(variant))
}

# Stop if any parameter is left with a flat or default prior; optionally print the table.
# A row with an empty prior inherits from its class-level row (same class/dpar), first within
# the same group, then the class-wide row; the prior that applies must be non-empty and user-set.
check_prior <- function(spec, show = FALSE) {
  vp <- as.data.frame(validate_prior(spec$prior, spec$formula, data = spec$data))
  effective <- function(i) {
    r <- vp[i, ]
    same <- vp$class == r$class & vp$dpar == r$dpar & vp$resp == r$resp & vp$nlpar == r$nlpar
    candidates <- c(i,
                    which(same & vp$group == r$group & vp$coef == ""),
                    which(same & vp$group == "" & vp$coef == ""))
    hit <- candidates[vp$prior[candidates] != ""][1]
    if (is.na(hit)) c(prior = "", source = "default") else c(prior = vp$prior[hit], source = vp$source[hit])
  }
  eff <- t(sapply(seq_len(nrow(vp)), effective))
  vp$effective_prior <- eff[, "prior"]
  vp$effective_source <- eff[, "source"]
  if (show) print(vp[, c("class", "coef", "group", "dpar", "lb", "prior", "effective_prior", "effective_source")])
  bad <- vp$effective_prior == "" | vp$effective_source != "user"
  if (any(bad)) {
    print(vp[bad, ])
    stop("Flat or default prior left in the model")
  }
  invisible(vp)
}

# Cores this script may use: n_cores (set at the top). The original analysis also left cores
# free for other jobs running on the same computer; this does not affect the results.
available_cores <- function() n_cores

# Fit (or load from cache) one brms model --------------------------------------------
# adapt_delta is part of the cache decision: a cached fit stored at another delta is refitted.
# With keep_higher_delta = TRUE, a cached fit at a higher delta (a 0.99 refit made under the
# convergence rule) is kept. Timing of fresh fits is saved next to the diagnostics.

stored_delta <- function(fit) fit$fit@stan_args[[1]]$control$adapt_delta
stored_iter <- function(fit) fit$fit@stan_args[[1]]$iter

# adapt_delta and the number of iterations are both part of the cache decision. A cached fit
# with a different number of iterations is always refitted, starting again from `delta`.
# `init`: NULL = Stan's default random initial values on (-2, 2); a number r = random values
# on (-r, r); 0 = all chains start at zero (Section 2.7, point 1).
fit_model <- function(name, spec, chains = n_chains, cores = min(chains, n_cores),
                      delta = adapt_delta, keep_higher_delta = FALSE, init = NULL,
                      model_dir = "models") {
  file <- file.path(model_dir, name)
  rds <- paste0(file, ".rds")
  iter <- n_warmup + spec$n_sampling
  refit <- "on_change"
  if (file.exists(rds)) {
    old <- readRDS(rds)
    if (old$fit@mode != 0 || !identical(stored_iter(old), iter)) {
      # no draws (sampling failed) or a different number of iterations
      refit <- "always"
    } else {
      if (keep_higher_delta && stored_delta(old) > delta) delta <- stored_delta(old)
      if (stored_delta(old) != delta) refit <- "always"
    }
    rm(old)
  }
  mtime_before <- file.mtime(rds)
  t0 <- Sys.time()
  fit <- brm(spec$formula, data = spec$data, prior = spec$prior,
             chains = chains, cores = cores, iter = iter, warmup = n_warmup,
             control = list(adapt_delta = delta), seed = 2026, backend = "rstan",
             init = init, file = file, file_refit = refit, refresh = 0)
  if (fit$fit@mode == 0 && (is.na(mtime_before) || file.mtime(rds) > mtime_before)) {
    total <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    chain_times <- rstan::get_elapsed_time(fit$fit)
    sampling_wall <- max(rowSums(chain_times))
    timing <- list(total_s = total, sampling_wall_s = sampling_wall,
                   compile_and_overhead_s = total - sampling_wall, chain_times = chain_times,
                   cores = cores, chains = chains, adapt_delta = delta, iter = iter,
                   init = if (is.null(init)) "default (-2, 2)" else as.character(init))
    saveRDS(timing, file.path(model_dir, "diagnostics",
                              sprintf("%s_timing_%s_iter%d.rds", name, delta, iter)))
  }
  fit
}

# Convergence rule (Section 2.5): fit at 0.95; with any divergence refit once at 0.99.
# Returns the fit and its diagnostics; stops the stage if the stored fit fails the rule.
# spec$start_delta (default 0.95) and spec$init / spec$init_fallback come from the per-model
# sampler settings of Section 2.7. If sampling fails to initialise with spec$init, the model is
# refitted once with spec$init_fallback.
fit_with_rule <- function(name, spec, chains = n_chains, cores = min(chains, n_cores),
                          model_dir = "models", stop_on_failure = TRUE) {
  start_delta <- if (is.null(spec$start_delta)) 0.95 else spec$start_delta
  init <- spec$init
  fit <- fit_model(name, spec, chains = chains, cores = cores, delta = start_delta,
                   keep_higher_delta = TRUE, init = init, model_dir = model_dir)
  if (fit$fit@mode != 0 && !is.null(spec$init_fallback)) {
    cat(sprintf("\n%s: sampling failed with init = %s -> refit with init = %s\n",
                name, format(init), format(spec$init_fallback)))
    init <- spec$init_fallback
    fit <- fit_model(name, spec, chains = chains, cores = cores, delta = start_delta,
                     init = init, model_dir = model_dir)
  }
  if (fit$fit@mode != 0) stop(name, ": sampling failed, the fit contains no draws")
  dg <- diagnose(fit, name, scales = spec$scales, model_dir = model_dir)
  if (dg$n_divergent > 0 && dg$adapt_delta < 0.99) {
    cat(sprintf("\n%s: %d divergences at adapt_delta %.2f -> refit at 0.99\n",
                name, dg$n_divergent, dg$adapt_delta))
    fit <- fit_model(name, spec, chains = chains, cores = cores, delta = 0.99, init = init,
                     model_dir = model_dir)
    dg <- diagnose(fit, name, scales = spec$scales, model_dir = model_dir)
  }
  if (!dg$accepted && stop_on_failure) {
    print_diagnostics(dg, model_dir = model_dir)
    stop(name, " fails the convergence rule of Section 2.5")
  }
  list(fit = fit, diagnostics = dg)
}

# Diagnostics and key summaries of a brms fit -----------------------------------------
# Cached in models/diagnostics/<name>.rds, recomputed when the model file is newer.

hpdi <- function(x, ci = 0.95) {
  h <- bayestestR::hdi(x, ci = ci)
  c(lower = h$CI_low, upper = h$CI_high)
}

summarise_draws_vec <- function(x) {
  c(median = median(x), sd = sd(x), q2.5 = unname(quantile(x, 0.025)),
    q97.5 = unname(quantile(x, 0.975)), hpdi_lower = hpdi(x)[["lower"]],
    hpdi_upper = hpdi(x)[["upper"]])
}

# Prior median and equal-tailed 95% interval of a half-normal(0, s)
half_normal_summary <- function(s) {
  c(prior_median = s * qnorm(0.75), prior_q2.5 = s * qnorm(0.5125), prior_q97.5 = s * qnorm(0.9875))
}

diagnose <- function(fit, name, scales = prior_scales(), model_dir = "models") {
  diag_file <- file.path(model_dir, "diagnostics", paste0(name, ".rds"))
  model_file <- file.path(model_dir, paste0(name, ".rds"))
  if (file.exists(diag_file) && file.mtime(diag_file) > file.mtime(model_file)) {
    dg <- readRDS(diag_file)
    if (!is.null(dg$sd_class_rhat)) return(dg)  # diagnostics from older script versions are recomputed
  }
  draws <- posterior::as_draws_array(fit)
  conv <- posterior::summarise_draws(draws, "rhat", "ess_bulk", "ess_tail")
  np <- nuts_params(fit)
  max_td <- fit$fit@stan_args[[1]]$control$max_treedepth
  if (is.null(max_td)) max_td <- 10
  n_ch <- nchains(fit)

  # Average effects: per draw, unweighted mean over subjects of the subject-specific slopes
  # (for slopes that do not vary by subject this equals the population-level slope)
  cf <- coef(fit, summary = FALSE)$subject
  varying <- dimnames(ranef(fit, summary = FALSE)$subject)[[3]]
  avg_terms <- union(intersect(covars, dimnames(cf)[[3]]), varying)
  avg <- map_dfr(avg_terms, ~ c(predictor = .x, summarise_draws_vec(rowMeans(cf[, , .x])))) %>%
    mutate(across(-predictor, as.numeric))

  # ESS and R-hat of the reported quantities, computed on their own draws (draws are
  # stored chain after chain, so a draws vector reshapes to iterations x chains)
  conv_vec <- function(x) {
    m <- matrix(x, ncol = n_ch)
    c(rhat = posterior::rhat(m), ess_bulk = posterior::ess_bulk(m), ess_tail = posterior::ess_tail(m))
  }
  dm <- as_draws_matrix(fit)
  reported <- c(
    set_names(map(avg_terms, ~ rowMeans(cf[, , .x])), paste0("average_", avg_terms)),
    unlist(map(varying, function(v) set_names(map(dimnames(cf)[[2]], ~ cf[, .x, v]),
                                               paste0("subject_", v, "_", dimnames(cf)[[2]]))),
           recursive = FALSE),
    map(set_names(grep("^sd_(subject|student|class_subject)__", colnames(dm), value = TRUE)),
        ~ as.numeric(dm[, .x])),
    # population-level slopes (not subject means, thresholds, log-sigma or school terms)
    map(set_names(grep("^b_(?!sigma_|subject|Intercept|school)", colnames(dm), perl = TRUE, value = TRUE)),
        ~ as.numeric(dm[, .x]))
  )
  conv_reported <- map_dfr(reported, conv_vec, .id = "quantity")
  conv_class <- conv %>% filter(variable == "sd_class__Intercept")

  # SD parameters versus their priors
  sd_vars <- grep("^sd_", colnames(dm), value = TRUE)
  sds <- map_dfr(sd_vars, function(v) {
    s <- if (grepl("^sd_subject__", v)) scales$slope_sd else scales$other_sd
    c(parameter = v, summarise_draws_vec(dm[, v]), half_normal_summary(s))
  }) %>%
    mutate(across(-parameter, as.numeric))

  # Residual SDs on the natural scale (Gaussian models)
  sigma_vars <- grep("^b_sigma_", colnames(dm), value = TRUE)
  sigmas <- map_dfr(sigma_vars, ~ c(parameter = sub("^b_sigma_subject", "", .x),
                                    summarise_draws_vec(exp(dm[, .x]))))
  if (nrow(sigmas) > 0) sigmas <- mutate(sigmas, across(-parameter, as.numeric))

  out <- list(
    name = name,
    adapt_delta = stored_delta(fit),
    iter = stored_iter(fit),
    chains = n_ch,
    n_obs = nobs(fit),
    sd_class_rhat = conv_class$rhat,
    max_rhat = max(c(conv$rhat, conv_reported$rhat), na.rm = TRUE),
    min_ess_bulk = min(conv$ess_bulk, na.rm = TRUE),
    min_ess_tail = min(conv$ess_tail, na.rm = TRUE),
    reported_min_ess_bulk = min(conv_reported$ess_bulk),
    reported_min_ess_tail = min(conv_reported$ess_tail),
    reported_worst = conv_reported %>% arrange(pmin(ess_bulk, ess_tail)) %>% head(5),
    sd_class_ess_bulk = conv_class$ess_bulk,
    sd_class_ess_tail = conv_class$ess_tail,
    # student-level parameters are left out of this listing so no student identifiers are printed
    worst = conv %>% filter(!grepl("^r_student", variable)) %>% arrange(desc(rhat)) %>% head(5),
    init = fit$fit@stan_args[[1]]$init,
    init_r = fit$fit@stan_args[[1]]$init_r,
    n_divergent = sum(np$Value[np$Parameter == "divergent__"]),
    n_max_treedepth = sum(np$Value[np$Parameter == "treedepth__"] >= max_td),
    average_effects = avg,
    sd_parameters = sds,
    sigma = sigmas
  )
  # Convergence rule (Section 2.5)
  out$accepted <- out$max_rhat < 1.01 && out$n_divergent == 0 &&
    out$reported_min_ess_bulk >= 1000 && out$reported_min_ess_tail >= 1000 &&
    (length(out$sd_class_ess_bulk) == 0 ||
       (out$sd_class_ess_bulk >= 400 && out$sd_class_ess_tail >= 400))
  saveRDS(out, diag_file)
  out
}

print_diagnostics <- function(dg, model_dir = "models") {
  cat("\n==== Diagnostics:", dg$name, "====\n")
  cat(sprintf("Stored fit: adapt_delta %.2f | %d chains x %d iterations (%d warmup) | N = %d | init %s (init_r %s)\n",
              dg$adapt_delta, dg$chains, dg$iter, n_warmup, dg$n_obs,
              format(dg$init), format(dg$init_r)))
  # Every fit of this model made so far (file name: <name>_timing_<delta>[_iter<iter>].rds)
  timing_files <- list.files(file.path(model_dir, "diagnostics"),
                             pattern = paste0("^", dg$name, "_timing_"), full.names = TRUE)
  for (timing_file in timing_files) {
    tm <- readRDS(timing_file)
    cat(sprintf("Wall time (%s): total %.0f s; sampling (slowest chain) %.0f s; compilation + overhead %.0f s; cores %s\n",
                sub(".*_timing_", "", sub("\\.rds$", "", timing_file)),
                tm$total_s, tm$sampling_wall_s, tm$compile_and_overhead_s,
                if (is.null(tm$cores)) "6" else tm$cores))
  }
  cat(sprintf("max R-hat %.4f | divergences %d | max treedepth hits %d\n",
              dg$max_rhat, dg$n_divergent, dg$n_max_treedepth))
  cat(sprintf("Reported quantities: min bulk ESS %.0f | min tail ESS %.0f\n",
              dg$reported_min_ess_bulk, dg$reported_min_ess_tail))
  if (length(dg$sd_class_ess_bulk)) {
    cat(sprintf("sd_class: R-hat %.4f | bulk ESS %.0f | tail ESS %.0f\n",
                dg$sd_class_rhat, dg$sd_class_ess_bulk, dg$sd_class_ess_tail))
  }
  cat(sprintf("All parameters: min bulk ESS %.0f | min tail ESS %.0f\n", dg$min_ess_bulk, dg$min_ess_tail))
  cat("Convergence rule (Section 2.5):", if (dg$accepted) "ACCEPTED" else "FAILED", "\n")
  cat("\nReported quantities with the lowest ESS:\n"); print(dg$reported_worst)
  cat("\nParameters with the highest R-hat:\n"); print(dg$worst)
  cat("\nAverage effects:\n"); print(as.data.frame(dg$average_effects), digits = 3)
  cat("\nSD parameters versus prior:\n"); print(as.data.frame(dg$sd_parameters), digits = 3)
  if (nrow(dg$sigma) > 0) {
    cat("\nResidual SD by subject (natural scale):\n"); print(as.data.frame(dg$sigma), digits = 3)
  }
}

run_main_model <- function(outcome) {
  name <- paste0("main_", outcome)
  spec <- make_model(outcome)
  check_prior(spec, show = TRUE)
  res <- fit_with_rule(name, spec, cores = min(n_chains, available_cores()), stop_on_failure = FALSE)
  print(prior_summary(res$fit))
  print_diagnostics(res$diagnostics)
  invisible(res$diagnostics$accepted)
}

# One-line summary of the rule's numbers, used to list failing models at the end of a stage
rule_line <- function(dg) {
  sprintf("%s: adapt_delta %.2f | max R-hat %.4f | divergences %d | reported min ESS bulk %.0f / tail %.0f | sd_class R-hat %.4f, ESS bulk %.0f / tail %.0f",
          dg$name, dg$adapt_delta, dg$max_rhat, dg$n_divergent, dg$reported_min_ess_bulk,
          dg$reported_min_ess_tail, dg$sd_class_rhat, dg$sd_class_ess_bulk, dg$sd_class_ess_tail)
}

# Small cache helper for non-brms objects
cached <- function(path, expr) {
  if (file.exists(path)) return(readRDS(path))
  value <- expr
  saveRDS(value, path)
  value
}

# Validity model helpers for stage s9 (Section 2.8). They replicate, line for line, the code of
# the extra stage (decompose, validity_spec, validity_coefs), which is left unchanged so that the
# cached main_validity fit is not affected.
decompose_within_between <- function(data, vars) {
  data %>%
    group_by(subject) %>%
    mutate(across(all_of(vars), ~ .x - mean(.x, na.rm = TRUE))) %>%
    group_by(student) %>%
    mutate(across(all_of(vars), ~ mean(.x, na.rm = TRUE), .names = "{.col}_b"),
           across(all_of(vars), ~ .x - mean(.x, na.rm = TRUE), .names = "{.col}_w")) %>%
    ungroup()
}

make_validity_spec <- function(d_validity) {
  within_terms <- paste(paste0(ratings, "_w"), collapse = " + ")
  between_terms <- paste(paste0(ratings, "_b"), collapse = " + ")
  list(
    formula = bf(as.formula(sprintf(
      "grade4 | thres(gr = subject) ~ %s + %s + %s + (0 + %s || subject) + (1 | student) + (1 | class) + (1 | class_subject)",
      within_terms, between_terms, slope_terms, within_terms), env = globalenv()),
      family = cumulative("probit")),
    data = d_validity,
    prior = make_prior("grades", "main", d_validity),
    n_sampling = n_sampling_probit,
    scales = prior_scales("main")
  )
}

validity_coefficients <- function(fit_validity) {
  dm <- as_draws_matrix(fit_validity)
  cf <- coef(fit_validity, summary = FALSE)$subject
  components <- c(paste0(ratings, "_w"), paste0(ratings, "_b"))
  bind_rows(
    map_dfr(components, ~ c(term = .x, type = "population", summarise_draws_vec(dm[, paste0("b_", .x)]))),
    map_dfr(paste0(ratings, "_w"), ~ c(term = .x, type = "average over subjects",
                                       summarise_draws_vec(rowMeans(cf[, , .x]))))
  ) %>%
    mutate(across(-c(term, type), as.numeric))
}

# =====================================================================================
# Stage freq: frequentist cross-check (Section 2.2, step 1) and variance decomposition
# =====================================================================================

if (stage == "freq") {
  library(ordinal)

  freq_formula <- function(y) {
    as.formula(sprintf("%s ~ subject * (%s) + (1 | student) + (1 | class) + (1 | class_subject)",
                       y, slope_terms))
  }
  with_sum_contrasts <- function(data) {
    contrasts(data$subject) <- contr.sum(nlevels(data$subject))
    data
  }

  freq_fits <- list()
  for (y in ratings) {
    freq_fits[[y]] <- cached(file.path("models/freq", paste0("lmer_", y, ".rds")),
                             lmer(freq_formula(y), data = with_sum_contrasts(d_long)))
  }
  freq_fits$grades <- cached("models/freq/clmm_grades.rds",
                             clmm(freq_formula("grade4"), data = with_sum_contrasts(d_academic),
                                  link = "probit",
                                  # default nlminb limit (150 iterations) stops short of convergence
                                  control = clmm.control(iter.max = 2000, eval.max = 4000)))

  # Average effects (main effects under sum contrasts) and fit checks
  freq_effects <- imap_dfr(freq_fits, function(fit, y) {
    cf <- coef(summary(fit))
    tibble(outcome = y, predictor = covars, estimate = cf[covars, 1], se = cf[covars, 2],
           z = cf[covars, 1] / cf[covars, 2])
  })
  lmer_convergence <- function(fit) {
    msgs <- unlist(c(fit@optinfo$conv$lme4$messages, fit@optinfo$warnings))
    if (length(msgs)) paste(msgs, collapse = "; ") else "ok"
  }
  freq_checks <- imap_dfr(freq_fits, function(fit, y) {
    if (inherits(fit, "merMod")) {
      tibble(outcome = y, singular = isSingular(fit), convergence = lmer_convergence(fit))
    } else {
      vc <- unlist(lapply(VarCorr(fit), as.numeric))
      tibble(outcome = y, singular = any(vc < 1e-6),
             convergence = sprintf("nlminb code %s (%s); iterations %s; max|gradient| %.2g; condHess %.3g",
                                   fit$optRes$convergence, fit$optRes$message, fit$optRes$iterations,
                                   max(abs(fit$gradient)), summary(fit)$condHess))
    }
  })
  freq_re <- imap_dfr(freq_fits, function(fit, y) {
    vc <- if (inherits(fit, "merMod")) as_tibble(as.data.frame(VarCorr(fit))) %>% select(group = grp, sd = sdcor)
          else tibble(group = names(VarCorr(fit)), sd = sqrt(unlist(lapply(VarCorr(fit), as.numeric))))
    mutate(vc, outcome = y, .before = 1)
  })

  # Variance decomposition (Section 2.3): ratings on all subjects, grades (Gaussian) on nine
  vd_formula <- function(y) as.formula(sprintf(
    "%s ~ 1 + (1 | subject) + (1 | student) + (1 | class) + (1 | class_subject)", y))
  vd_fits <- list()
  for (y in ratings) {
    vd_fits[[y]] <- cached(file.path("models/freq", paste0("vd_", y, ".rds")),
                           lmer(vd_formula(y), data = d_long))
  }
  vd_fits$grades <- cached("models/freq/vd_grades.rds", lmer(vd_formula("grade_num"), data = d_academic))

  variance_decomposition <- imap_dfr(vd_fits, function(fit, y) {
    as_tibble(as.data.frame(VarCorr(fit))) %>%
      transmute(outcome = y, component = grp, variance = vcov, share = vcov / sum(vcov),
                singular = isSingular(fit), convergence = lmer_convergence(fit))
  })

  freq_summary <- list(effects = freq_effects, checks = freq_checks, random_sds = freq_re,
                       variance_decomposition = variance_decomposition)
  saveRDS(freq_summary, "models/freq/freq_summary.rds")

  cat("\n## Average effects (main effects under sum contrasts; z = estimate / SE)\n")
  print(freq_effects, n = Inf)
  cat("\n## Fit checks\n"); print(freq_checks, width = Inf)
  cat("\n## Random-effect SDs\n"); print(freq_re, n = Inf)
  cat("\n## Variance decomposition\n"); print(variance_decomposition, n = Inf, width = Inf)
}

# =====================================================================================
# Stage pilot: main_liking (Section 2.2, step 2)
# =====================================================================================

if (stage == "pilot") {
  run_main_model("liking")
  if (file.exists("models/freq/freq_summary.rds")) {
    cat("\n## lmer average effects for liking (for comparison)\n")
    print(readRDS("models/freq/freq_summary.rds")$effects %>% filter(outcome == "liking"))
  }
}

# =====================================================================================
# Stage main: the other four main models, one after another, chains in parallel
# =====================================================================================

if (stage == "main") {
  main_outcomes <- c("teacher", "importance", "difficulty", "grades")
  accepted <- map_lgl(main_outcomes, run_main_model)
  if (!all(accepted)) {
    failed <- paste0("main_", main_outcomes[!accepted])
    cat("\n## Models failing the convergence rule (Section 2.5)\n")
    walk(failed, ~ cat(rule_line(readRDS(file.path("models/diagnostics", paste0(.x, ".rds")))), "\n"))
    stop("Failing the convergence rule of Section 2.5: ", paste(failed, collapse = ", "))
  }
}

# =====================================================================================
# Stage extra: Section 2.3
# =====================================================================================

if (stage == "extra") {
  # Within- and between-student components after removing subject means.
  # between = student mean of the subject-centred value; within = centred value - between.
  decompose <- function(data, vars) {
    data %>%
      group_by(subject) %>%
      mutate(across(all_of(vars), ~ .x - mean(.x, na.rm = TRUE))) %>%
      group_by(student) %>%
      mutate(across(all_of(vars), ~ mean(.x, na.rm = TRUE), .names = "{.col}_b"),
             across(all_of(vars), ~ .x - mean(.x, na.rm = TRUE), .names = "{.col}_w")) %>%
      ungroup()
  }

  # Correlations, all 13 subjects and the nine academic subjects
  validity_vars <- c(ratings, "grade_num")
  validity_correlations <- cached("models/extra/validity_correlations.rds", {
    map(list(all_subjects = d_long, academic = d_academic), function(data) {
      dec <- decompose(data, validity_vars)
      list(within = cor(dec[paste0(validity_vars, "_w")], use = "pairwise.complete.obs"),
           between = cor(dec %>% select(student, all_of(paste0(validity_vars, "_b"))) %>%
                           distinct() %>% select(-student),
                         use = "pairwise.complete.obs"))
    })
  })
  cat("\n## Within- and between-student correlations\n"); print(validity_correlations, digits = 2)

  # main_validity: grade (probit, nine subjects) on within and between rating components
  d_validity <- decompose(d_academic, ratings)
  within_terms <- paste(paste0(ratings, "_w"), collapse = " + ")
  between_terms <- paste(paste0(ratings, "_b"), collapse = " + ")
  validity_spec <- list(
    formula = bf(as.formula(sprintf(
      "grade4 | thres(gr = subject) ~ %s + %s + %s + (0 + %s || subject) + (1 | student) + (1 | class) + (1 | class_subject)",
      within_terms, between_terms, slope_terms, within_terms)),
      family = cumulative("probit")),
    data = d_validity,
    prior = make_prior("grades", "main", d_validity),
    n_sampling = n_sampling_probit,
    scales = prior_scales("main")
  )
  check_prior(validity_spec, show = TRUE)
  res_validity <- fit_with_rule("main_validity", validity_spec, cores = min(n_chains, available_cores()),
                                stop_on_failure = FALSE)
  fit_validity <- res_validity$fit
  print_diagnostics(res_validity$diagnostics)
  if (!res_validity$diagnostics$accepted) {
    cat("\n## main_validity FAILS the convergence rule (Section 2.5):",
        rule_line(res_validity$diagnostics), "\n")
  }
  print(summary(fit_validity))

  # Within and between components: population-level coefficient and, for the within
  # components, the unweighted mean over subjects of the subject-specific coefficients
  # (recomputed on every run from the cached fit, so it always matches the stored model)
  dm <- as_draws_matrix(fit_validity)
  cf <- coef(fit_validity, summary = FALSE)$subject
  components <- c(paste0(ratings, "_w"), paste0(ratings, "_b"))
  validity_coefs <- bind_rows(
    map_dfr(components, ~ c(term = .x, type = "population", summarise_draws_vec(dm[, paste0("b_", .x)]))),
    map_dfr(paste0(ratings, "_w"), ~ c(term = .x, type = "average over subjects",
                                       summarise_draws_vec(rowMeans(cf[, , .x]))))
  ) %>%
    mutate(across(-c(term, type), as.numeric))
  saveRDS(validity_coefs, "models/extra/validity_coefficients.rds")
  cat("\n## main_validity: rating components\n"); print(as.data.frame(validity_coefs), digits = 3)

  # Gender gap in liking and importance by school and subject (raw means, n)
  gender_gap <- cached("models/extra/gender_gap.rds", {
    d_long %>%
      pivot_longer(c(liking, importance), names_to = "outcome") %>%
      filter(!is.na(value)) %>%
      mutate(gender = if_else(fem > 0, "girls", "boys")) %>%
      group_by(outcome, school, subject, gender) %>%
      summarise(mean = mean(value), n = n(), .groups = "drop") %>%
      pivot_wider(names_from = gender, values_from = c(mean, n)) %>%
      mutate(gap = mean_girls - mean_boys)
  })
  cat("\n## Gender gap (girls - boys) by school and subject\n"); print(gender_gap, n = Inf, width = Inf)
}

# =====================================================================================
# Stage sens: Section 2.4 (S1-S5, S7) and Section 2.6 (S8, S4 for all four ratings, composite
# variants), two models at a time with 5 chains each. Optional model names after the stage name
# fit only those models (e.g. Rscript R/02_models.R sens s4_liking s4_teacher).
# s8_grades was fitted ahead of the rest with 6 chains; the cache keeps that fit.
# =====================================================================================

if (stage == "sens") {
  sens_jobs <- c(
    list(list(name = "s1_grades", outcome = "grades", variant = "s1")),
    map(outcomes, ~ list(name = paste0("s2_", .x), outcome = .x, variant = "s2")),
    map(outcomes, ~ list(name = paste0("s3_", .x), outcome = .x, variant = "s3")),
    # S4: pre-specified for difficulty and teacher; liking and importance added (Section 2.6, point 5)
    map(c("difficulty", "teacher", "liking", "importance"),
        ~ list(name = paste0("s4_", .x), outcome = .x, variant = "s4")),
    map(c("liking", "importance"), ~ list(name = paste0("s5_", .x), outcome = .x, variant = "s5")),
    map(outcomes, ~ list(name = paste0("s7_", .x), outcome = .x, variant = "s7")),
    list(list(name = "s8_grades", outcome = "grades", variant = "s8")),
    # Section 2.6, point 4: estimated last, after all models above have finished
    map(c("s8s2", "s8s3", "s8s7"),
        ~ list(name = paste0(.x, "_grades"), outcome = "grades", variant = .x, phase = 2))
  )
  only <- commandArgs(trailingOnly = TRUE)[-1]
  if (length(only)) {
    stopifnot(all(only %in% map_chr(sens_jobs, "name")))
    sens_jobs <- keep(sens_jobs, ~ .x$name %in% only)
  }
  for (job in sens_jobs) {
    cat("\n== Priors:", job$name, "==\n")
    check_prior(make_model(job$outcome, job$variant), show = TRUE)
  }

  # Per-model sampler settings (Section 2.7; sampler settings only, the models are unchanged):
  # S4 starts from random initial values on (-0.5, 0.5), falling back to zero if that fails;
  # five models that narrowly missed rule 2.5 are re-estimated once with 3,000 sampling
  # iterations, s3_teacher directly at adapt_delta 0.99.
  sens_sampler <- c(
    set_names(rep(list(list(init = 0.5, init_fallback = 0)), 4),
              paste0("s4_", c("difficulty", "teacher", "liking", "importance"))),
    set_names(rep(list(list(n_sampling = 3000)), 4),
              c("s1_grades", "s3_liking", "s5_liking", "s7_teacher")),
    list(s3_teacher = list(n_sampling = 3000, start_delta = 0.99))
  )
  make_sens_model <- function(job) {
    settings <- sens_sampler[[job$name]]
    modifyList(make_model(job$outcome, job$variant), if (is.null(settings)) list() else settings)
  }

  # Fit one sensitivity model under the convergence rule (Section 2.5). Errors are caught so
  # that one failing model does not stop the others.
  fit_sens <- function(job, chains, cores, model_dir) {
    tryCatch({
      res <- fit_with_rule(job$name, make_sens_model(job),
                           chains = chains, cores = cores, model_dir = model_dir,
                           stop_on_failure = FALSE)
      if (res$diagnostics$accepted) "accepted" else "failed rule"
    }, error = function(e) paste("error:", conditionMessage(e)))
  }

  # Two models at a time with 5 chains each when n_cores allows it (10 cores), otherwise one at
  # a time; each model uses at most n_cores / n_workers cores (seeds are fixed per model).
  sens_chains <- 5
  n_workers <- max(1, min(2, n_cores %/% sens_chains))
  # Phase 1: Sections 2.4, S4 and S8; phase 2 (composite variants) starts only after phase 1
  # has finished completely.
  model_dir <- normalizePath("models")
  phase <- map_dbl(sens_jobs, ~ if (is.null(.x$phase)) 1 else .x$phase)
  sens_status <- character(length(sens_jobs))
  future::plan(future::multisession, workers = n_workers)
  for (ph in sort(unique(phase))) {
    cat("\n== Sensitivity phase", ph, "started", format(Sys.time()), "==\n")
    sens_status[phase == ph] <- unlist(future.apply::future_lapply(sens_jobs[phase == ph], function(job) {
      fit_sens(job, sens_chains, max(1, min(sens_chains, floor(available_cores() / n_workers))), model_dir)
    }, future.seed = TRUE, future.scheduling = Inf, future.packages = c("brms", "tidyverse")))
  }
  future::plan(future::sequential)

  for (i in seq_along(sens_jobs)) {
    job <- sens_jobs[[i]]
    rds <- file.path("models", paste0(job$name, ".rds"))
    if (!file.exists(rds)) next
    fit <- readRDS(rds)
    if (fit$fit@mode != 0) next  # sampling failed: no draws
    print_diagnostics(diagnose(fit, job$name, scales = prior_scales(job$variant)))
    if ("s4" %in% variant_parts(job$variant)) {
      cat("Censoring of the observations used (cens_", job$outcome, "):\n", sep = "")
      print(table(fit$data[[paste0("cens_", job$outcome)]]))
    }
  }

  # Models that failed the rule (with the rule's numbers) or did not finish
  cat("\n## Sensitivity models: status\n")
  print(tibble(model = map_chr(sens_jobs, "name"), status = sens_status), n = Inf)
  not_ok <- which(sens_status != "accepted")
  for (i in not_ok) {
    diag_file <- file.path("models/diagnostics", paste0(sens_jobs[[i]]$name, ".rds"))
    if (sens_status[i] == "failed rule") cat(rule_line(readRDS(diag_file)), "\n")
  }
  if (length(not_ok)) {
    stop("Not accepted: ", paste(map_chr(sens_jobs[not_ok], "name"), collapse = ", "))
  }
}

# =====================================================================================
# Stage s9: Section 2.8 (post hoc). Ratings left at the starting value of a control.
# Logistic models for the flags first (lme4, cached in models/freq/), then the seven brms models,
# two at a time with 5 chains each, as the sensitivity set. Optional model names after the stage
# name fit only those brms models (e.g. Rscript R/02_models.R s9 s9a_liking).
# =====================================================================================

if (stage == "s9") {
  cat("Versions: ", R.version.string, " | brms ", format(packageVersion("brms")),
      " | rstan ", format(packageVersion("rstan")), " | StanHeaders ", format(packageVersion("StanHeaders")),
      " | lme4 ", format(packageVersion("lme4")), "\n", sep = "")

  flag_vars <- c("def_importance", "def_teacher", "def_difficulty", "dist0", "all_default")
  flags <- readRDS("derived/default_flags.rds") %>%
    mutate(subject = factor(as.character(subject), levels = levels(d_long$subject)))
  stopifnot(identical(levels(flags$student), levels(d_long$student)))
  d_flags <- d_long %>% left_join(flags, by = c("student", "subject"))
  stopifnot(nrow(d_flags) == 3458, !anyNA(d_flags[flag_vars]))

  # S9a: own control at its starting value -> NA; liking only for untouched subjects.
  # S9b: S9a plus liking NA at every distance 0.
  d_s9a <- d_flags %>%
    mutate(importance = if_else(def_importance, NA_real_, importance),
           teacher = if_else(def_teacher, NA_real_, teacher),
           difficulty = if_else(def_difficulty, NA_real_, difficulty),
           liking = if_else(dist0 & all_default, NA_real_, liking))
  d_s9b <- d_s9a %>% mutate(liking = if_else(dist0, NA_real_, liking))
  s9_data <- list(s9a = d_s9a, s9b = d_s9b)

  removed <- imap_dfr(s9_data, ~ tibble(set = .y, outcome = ratings,
                                        removed = map_int(ratings, function(r) sum(is.na(.x[[r]]) & !is.na(d_long[[r]]))),
                                        non_missing = map_int(ratings, function(r) sum(!is.na(.x[[r]])))))
  cat("\n## Ratings removed relative to analysis_long\n"); print(removed)
  expected <- readRDS("derived/default_flags_by_subject.rds") %>% filter(subject == "Total")
  n_removed <- function(s, o) removed$removed[removed$set == s & removed$outcome == o]
  stopifnot(n_removed("s9a", "importance") == expected$importance,
            n_removed("s9a", "teacher") == expected$teacher,
            n_removed("s9a", "difficulty") == expected$difficulty,
            n_removed("s9a", "liking") == expected$liking_s9a,
            n_removed("s9b", "liking") == expected$liking_s9b,
            n_removed("s9b", "importance") == expected$importance)

  # ---- Logistic models: who leaves a control at its starting value ----------------------
  no_importance <- d_long %>%
    group_by(student) %>%
    summarise(all_na = all(is.na(importance)), .groups = "drop") %>%
    filter(all_na) %>%
    pull(student)
  stopifnot(length(no_importance) == 5)

  fit_flag_model <- function(flag, data) {
    f <- as.formula(sprintf("%s ~ %s + (1 | student) + (1 | subject)", flag, slope_terms))
    warns <- character()
    fit <- withCallingHandlers(
      glmer(f, data = data, family = binomial, nAGQ = 1,
            control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      })
    list(fit = fit, warnings = warns)   # warnings are kept and reported below
  }
  flag_jobs <- list(
    def_importance = list(flag = "def_importance", data = d_flags),
    def_importance_excl5 = list(flag = "def_importance", data = filter(d_flags, !student %in% no_importance)),
    def_teacher = list(flag = "def_teacher", data = d_flags),
    def_difficulty = list(flag = "def_difficulty", data = d_flags),
    dist0 = list(flag = "dist0", data = d_flags)
  )
  flag_fits <- imap(flag_jobs, ~ cached(file.path("models/freq", paste0("glmer_", .y, ".rds")),
                                        fit_flag_model(.x$flag, .x$data)))

  z975 <- qnorm(0.975)
  default_flag_models <- imap_dfr(flag_fits, function(m, model) {
    fit <- m$fit
    cf <- coef(summary(fit))
    re <- as.data.frame(VarCorr(fit))
    msgs <- unique(c(unlist(fit@optinfo$conv$lme4$messages), m$warnings))
    tibble(model = model, flag = flag_jobs[[model]]$flag, term = rownames(cf),
           estimate = cf[, 1], se = cf[, 2],
           OR = exp(cf[, 1]), OR_lower = exp(cf[, 1] - z975 * cf[, 2]),
           OR_upper = exp(cf[, 1] + z975 * cf[, 2]),
           z = cf[, 3], p = cf[, 4],
           n_rows = nobs(fit), n_events = sum(fit@resp$y), n_students = lme4::ngrps(fit)[["student"]],
           sd_student = re$sdcor[re$grp == "student"], sd_subject = re$sdcor[re$grp == "subject"],
           singular = isSingular(fit), convergence_warning = length(msgs) > 0,
           warnings = if (length(msgs)) paste(msgs, collapse = "; ") else "")
  })
  saveRDS(default_flag_models, "models/extra/default_flag_models.rds")
  cat("\n## Logistic models for the starting-value flags (odds ratios, 95% Wald intervals)\n")
  print(as.data.frame(default_flag_models %>%
                        select(model, term, estimate, se, OR, OR_lower, OR_upper, z, p)), digits = 3)
  cat("\n## Logistic models: fit information\n")
  print(as.data.frame(default_flag_models %>%
                        distinct(model, n_rows, n_events, n_students, sd_student, sd_subject,
                                 singular, convergence_warning, warnings)), digits = 3)

  # ---- brms models ----------------------------------------------------------------------
  s9_jobs <- list(
    list(name = "s9a_validity", set = "s9a", outcome = "validity"),
    list(name = "s9b_validity", set = "s9b", outcome = "validity"),
    list(name = "s9a_liking", set = "s9a", outcome = "liking"),
    list(name = "s9a_teacher", set = "s9a", outcome = "teacher"),
    list(name = "s9a_importance", set = "s9a", outcome = "importance"),
    list(name = "s9a_difficulty", set = "s9a", outcome = "difficulty"),
    list(name = "s9b_liking", set = "s9b", outcome = "liking")
  )
  only <- commandArgs(trailingOnly = TRUE)[-1]
  if (length(only)) {
    stopifnot(all(only %in% map_chr(s9_jobs, "name")))
    s9_jobs <- keep(s9_jobs, ~ .x$name %in% only)
  }

  # Main-model specification; only the data differ (validity: nine academic subjects of the
  # modified data, components recomputed from the modified ratings)
  # Sampler settings only (Section 2.8, as in Section 2.7): two models narrowly missed rule 2.5 at
  # 5 x 1,500 draws (s9a_teacher: bulk ESS 866; s9a_importance: tail ESS 944) and are re-estimated
  # once with 3,000 sampling iterations per chain. The models are unchanged.
  s9_sampler <- list(s9a_teacher = list(n_sampling = 3000), s9a_importance = list(n_sampling = 3000))
  make_s9_model <- function(job) {
    data <- s9_data[[job$set]]
    if (job$outcome == "validity") {
      d_ac <- data %>% filter(academic) %>% mutate(subject = droplevels(subject))
      make_validity_spec(decompose_within_between(d_ac, ratings))
    } else {
      spec <- make_model(job$outcome)
      spec$data <- data
      spec$prior <- make_prior(job$outcome, "main", data)
      modifyList(spec, if (is.null(s9_sampler[[job$name]])) list() else s9_sampler[[job$name]])
    }
  }
  for (job in s9_jobs) {
    cat("\n== Priors:", job$name, "==\n")
    check_prior(make_s9_model(job), show = TRUE)
  }

  fit_s9 <- function(job, chains, cores, model_dir) {
    tryCatch({
      res <- fit_with_rule(job$name, make_s9_model(job), chains = chains, cores = cores,
                           model_dir = model_dir, stop_on_failure = FALSE)
      if (res$diagnostics$accepted) "accepted" else "failed rule"
    }, error = function(e) paste("error:", conditionMessage(e)))
  }

  s9_chains <- 5
  n_workers <- max(1, min(2, n_cores %/% s9_chains))
  model_dir <- normalizePath("models")
  cat("\n== S9 brms models started", format(Sys.time()), "==\n")
  future::plan(future::multisession, workers = n_workers)
  s9_status <- unlist(future.apply::future_lapply(s9_jobs, function(job) {
    fit_s9(job, s9_chains, max(1, min(s9_chains, floor(available_cores() / n_workers))), model_dir)
  }, future.seed = TRUE, future.scheduling = Inf, future.packages = c("brms", "tidyverse")))
  future::plan(future::sequential)
  cat("\n== S9 brms models finished", format(Sys.time()), "==\n")

  # Diagnostics, rows used, wall time; validity coefficients
  s9_info <- list()
  for (i in seq_along(s9_jobs)) {
    job <- s9_jobs[[i]]
    rds <- file.path("models", paste0(job$name, ".rds"))
    if (!file.exists(rds)) next
    fit <- readRDS(rds)
    if (fit$fit@mode != 0) next
    dg <- diagnose(fit, job$name, scales = prior_scales("main"))
    print_diagnostics(dg)
    timing <- file.path("models/diagnostics",
                        sprintf("%s_timing_%s_iter%d.rds", job$name, dg$adapt_delta, dg$iter))
    s9_info[[job$name]] <- tibble(
      model = job$name, rows_used = nobs(fit), adapt_delta = dg$adapt_delta, iter = dg$iter,
      wall_s = if (file.exists(timing)) readRDS(timing)$total_s else NA_real_,
      max_rhat = dg$max_rhat, divergences = dg$n_divergent,
      min_ess_bulk = dg$reported_min_ess_bulk, min_ess_tail = dg$reported_min_ess_tail,
      sd_class_ess_bulk = dg$sd_class_ess_bulk, sd_class_ess_tail = dg$sd_class_ess_tail,
      accepted = dg$accepted)
    if (job$outcome == "validity") {
      vc <- validity_coefficients(fit)
      saveRDS(vc, file.path("models/extra", paste0("validity_coefficients_", job$set, ".rds")))
      cat("\n##", job$name, ": rating components\n"); print(as.data.frame(vc), digits = 3)
    }
  }

  cat("\n## S9 models: status\n")
  print(tibble(model = map_chr(s9_jobs, "name"), status = s9_status), n = Inf)
  if (length(s9_info)) {
    cat("\n## S9 models: rows used and diagnostics\n")
    print(as.data.frame(bind_rows(s9_info)), digits = 4)
  }

  # Average effects next to the main models (posterior median and equal-tailed 95% interval)
  cat("\n## Average effects: S9 versus main model\n")
  for (job in keep(s9_jobs, ~ .x$outcome != "validity")) {
    f_s9 <- file.path("models/diagnostics", paste0(job$name, ".rds"))
    f_main <- file.path("models/diagnostics", paste0("main_", job$outcome, ".rds"))
    if (!file.exists(f_s9) || !file.exists(f_main)) next
    cmp <- full_join(readRDS(f_main)$average_effects %>% select(predictor, main_median = median, main_q2.5 = q2.5, main_q97.5 = q97.5),
                     readRDS(f_s9)$average_effects %>% select(predictor, s9_median = median, s9_q2.5 = q2.5, s9_q97.5 = q97.5),
                     by = "predictor")
    cat("\n", job$name, " vs main_", job$outcome, "\n", sep = ""); print(as.data.frame(cmp), digits = 3)
  }
  cat("\n## Validity: within components, average over subjects (median, 95% interval)\n")
  vfiles <- c(main = "models/extra/validity_coefficients.rds",
              s9a = "models/extra/validity_coefficients_s9a.rds",
              s9b = "models/extra/validity_coefficients_s9b.rds")
  vcmp <- imap_dfr(vfiles[file.exists(vfiles)], ~ readRDS(.x) %>% mutate(model = .y)) %>%
    filter(type == "average over subjects") %>%
    select(model, term, median, q2.5, q97.5)
  print(as.data.frame(vcmp), digits = 3)

  not_ok <- which(s9_status != "accepted")
  for (i in not_ok) {
    diag_file <- file.path("models/diagnostics", paste0(s9_jobs[[i]]$name, ".rds"))
    if (s9_status[i] == "failed rule") cat(rule_line(readRDS(diag_file)), "\n")
  }
  if (length(not_ok)) {
    stop("Not accepted: ", paste(map_chr(s9_jobs[not_ok], "name"), collapse = ", "))
  }
}

cat("\nStage", stage, "finished", format(Sys.time()), "\n")
