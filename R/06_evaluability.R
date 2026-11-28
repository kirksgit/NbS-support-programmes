# =============================================================================
# 06_evaluability.R  |  STAGE 1 -- MODELLING EVALUABILITY
# Documentation is not a nuisance. Whether a programme CAN be assessed is itself
# an accountability outcome, and conditioning Stage-2 on evaluability without
# modelling it would confuse opacity with poor design.
# =============================================================================

suppressPackageStartupMessages({ library(sandwich); library(lmtest); library(broom) })

## Country-clustered robust SEs (city clustering is not feasible, since more than
## 99% of cities contribute a single programme). The separation guard sits inside
## tidy_cl, so every call applies it, and each row records its covariance and
## cluster count.
##
## `separation_limit` is the threshold is_separated() uses (|b| > 8). A coefficient
## past it, or with an SE at the signature of a zero cell, is marked non-estimable
## and its inference blanked. is_separated() is defined here because run_all.R
## sources 07_fitness_models.R later; 07 defines it identically.
if (!exists("is_separated")) {
  is_separated <- function(m) {
    fv <- fitted(m)
    any(abs(stats::coef(m)) > 8, na.rm = TRUE) || any(fv < 1e-8 | fv > 1 - 1e-8)
  }
}

tidy_cl <- function(model, cluster, label, separation_limit = 8) {
  V  <- sandwich::vcovCL(model, cluster = cluster, type = "HC0")
  ct <- lmtest::coeftest(model, vcov. = V)
  tibble(model = label,
         term = rownames(ct), estimate = ct[, 1], std.error = ct[, 2],
         statistic = ct[, 3], p.value = ct[, 4]) %>%
    mutate(or = exp(estimate),
           or_lo = exp(estimate - 1.96 * std.error),
           or_hi = exp(estimate + 1.96 * std.error),
           covariance = "cluster-robust (HC0)",
           n_clusters = dplyr::n_distinct(cluster),
           ## Non-estimable when the estimate passes the limit or the SE is
           ## collapsed, non-finite or exploded. The Firth correction at the fitting
           ## step makes the covariance identifiable, and this guard is the backstop
           ## that keeps a non-finite SE from being reported as an interval.
           non_estimable = !is.finite(estimate) | abs(estimate) > separation_limit |
                           !is.finite(std.error) |
                           (is.finite(std.error) & std.error < 1e-4) |
                           (is.finite(std.error) & std.error > separation_limit),
           separation_flag = non_estimable,
           across(c(estimate, std.error, statistic, p.value, or, or_lo, or_hi),
                  ~ ifelse(non_estimable, NA_real_, .x)))
}


D <- A %>%
  mutate(prog_age_c = ifelse(is.na(prog_age), stats::median(prog_age, na.rm = TRUE), prog_age),
         prog_age_missing = as.integer(is.na(prog_age)),
         lead_body     = factor(lead_body),
         delivery_arch = factor(delivery_arch),
         ## pooled versions used throughout Stage 1 and Stage 2: sparse regions
         ## and delivery forms produce quasi-separation in binary models
         region_mod = { r <- as.character(region); tb <- table(r)
                        r[r %in% names(tb)[tb < 25]] <- "Other regions"
                        stats::relevel(factor(r), ref = "North America") },
         delivery_arch3 = case_when(
           delivery_arch %in% c("Coordinated (named office)", "Multi-department",
                                "Multi-department + partners") ~ "Coordinated/multi-department",
           delivery_arch == "Partnered delivery"               ~ "Partnered delivery",
           TRUE                                                ~ "Single body"),
         delivery_arch3 = stats::relevel(factor(delivery_arch3), ref = "Single body"))

ev_outcomes <- c(ev_eco = "Ecological-functional", ev_access = "Tenure & authority access",
                 ev_tech = "Technical enablement", ev_admin = "Administrative")

eval_models <- list(); eval_tab <- list()
for (o in names(ev_outcomes)) {
  d <- D %>% filter(!is.na(.data[[o]]))
  if (length(unique(d[[o]])) < 2 || min(table(d[[o]])) < CFG$min_events) {
    msg("  [skip] %s: outcome too rare to model (min cell = %d)",
        ev_outcomes[[o]], min(table(d[[o]])))
    next
  }
  f <- as.formula(paste(o, "~ pop_log + doc_depth + prog_age_c + prog_age_missing +",
                        "lead_body + delivery_arch3 + n_measures + region_mod"))
  m <- glm(f, data = d, family = binomial())
  ## SEPARATED MODELS ARE FIRTH-CORRECTED, as in 07_fitness_models.R. A separated
  ## model's cluster-robust covariance is near-singular, so its SEs would depend on
  ## the linear algebra library rather than the data (std.error NaN against 2.46
  ## between OpenBLAS and reference LAPACK). Bias reduction makes the variance
  ## identifiable.
  if (is_separated(m) && requireNamespace("brglm2", quietly = TRUE)) {
    .mb <- try(suppressWarnings(
      glm(f, data = d, family = binomial(), method = brglm2::brglmFit,
          type = "AS_mean", maxit = 1000, slowit = 0.5)), silent = TRUE)
    if (!inherits(.mb, "try-error") && isTRUE(.mb$converged)) {
      m <- .mb
      msg("  %s: separation detected -- Firth-corrected (brglm2)", ev_outcomes[[o]])
    } else {
      msg("  %s: separation detected and bias reduction did NOT converge -- inference blanked",
          ev_outcomes[[o]])
    }
  }
  eval_models[[o]] <- m
  eval_tab[[o]] <- tidy_cl(m, cluster = d$country, label = ev_outcomes[[o]]) %>%
    mutate(n = nobs(m), outcome = o)
}
## If every outcome falls below CFG$min_events there are no models, which means
## indeterminacy is too rare to model. The table is then written empty with its
## schema.
if (length(eval_tab)) {
  eval_out <- bind_rows(eval_tab) %>% group_by(model) %>%
    mutate(p_bh = bh(p.value)) %>% ungroup()
} else {
  msg("  NOTE  every evaluability outcome fell below the %d-event floor -- no model is estimable on this corpus; emitting the empty table with its schema",
      CFG$min_events)
  eval_out <- tibble(model = character(0), term = character(0), estimate = numeric(0),
                     std.error = numeric(0), statistic = numeric(0), p.value = numeric(0),
                     or = numeric(0), or_lo = numeric(0), or_hi = numeric(0),
                     covariance = character(0), n_clusters = integer(0),
                     n = integer(0), outcome = character(0), p_bh = numeric(0))
}
save_tab(eval_out, "06_stage1_evaluability_models")

## Descriptive companion: documentation coverage by country and by lead body
doc_cov <- D %>%
  group_by(country) %>%
  summarise(n = n(),
            median_urls = stats::median(n_url_unique),
            mean_notstated = mean(notstated_share),
            mean_inferred  = mean(inferred_share),
            pct_evaluable_all = 100 * mean(n_domains_evaluable == 5), .groups = "drop") %>%
  arrange(desc(n))
save_tab(doc_cov, "06_documentation_coverage_by_country")

msg("Stage-1 evaluability models fitted for %d domains.", length(eval_models))
