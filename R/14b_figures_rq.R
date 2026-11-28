# =============================================================================
# 14b_figures_rq.R  |  PART B -- ANSWERING THE RESEARCH QUESTIONS
#
#   B1  fit profiles with the sub-components each verdict is built from
#       (the verdict layer is paper figure 4)
#   B2  the core determinant: tenure and built form against access (adjusted)
#   B3  regions and countries, every unit shown
#   B4  the city level: city types, and the few real multi-programme portfolios
#   B5  programme architectures, with their world distribution
#   B6  context requirement profiles on the built-form x tenure frame
#   B7  justice: distribution, recognition, procedure (three evidence states)
#   B8  do weaknesses cluster? polarisation, signed phi, benchmark against
#       independence
#
# Conventions: verdicts are drawn exactly as 05_fitness.R emits them; every term
# labelled with its framework level; no composite index anywhere; all units shown in
# full.
# =============================================================================

suppressPackageStartupMessages({
  library(ggplot2); library(patchwork); library(scales); library(forcats)
})
FGB <- M %>% left_join(config_signatures, by = "case_id") %>% add_city_typology()
## Carry D3a's own rule inputs into the figure frame. The technical-element flags,
## the provisions each element is an OR over, the A-5 land-use flags and the D4b
## reporting fields live on A (05_fitness.R) but not on M, so they are joined
## explicitly rather than recomputed, and their presence is asserted here rather
## than surfacing later as an NA stratum.
.el_want <- c("spec_element", "adv_element", "guid_element", "est_element",
              "r_standards", "cost_design", "i_advice", "s_guides",
              "s_helpdesk", "x_workshops",
              "lu_highrise", "lu_mixed", "lu_lowrise", "lu_industrial", "lu_other",
              "f_me_published")
.el_need <- intersect(setdiff(.el_want, names(FGB)), names(A))
if (length(.el_need))
  FGB <- FGB %>% left_join(A %>% select(case_id, all_of(.el_need)), by = "case_id")
.el_missing <- setdiff(.el_want, names(FGB))
if (length(.el_missing))
  stop(sprintf("figure frame is missing rule inputs: %s -- they exist on neither M nor A",
               paste(.el_missing, collapse = ", ")))

# =============================================================================
# B1 | FIT PROFILES AND THEIR SUB-COMPONENTS
# =============================================================================
## ---- ONE UNIT PER DOMAIN. Each unit shows (i) applicability,
## (ii) the verdict among evaluable records, (iii) the constituent provisions as
## diverging evidence rows, so each verdict is shown by its provisions.
zero <- function(x) rep(0L, length(x))  # 'never explicitly absent' placeholder
mkrow <- function(dom, out) FGB %>% transmute(case_id, country = country_mod, domain = dom,
                                              outcome = as.character(out))
## Verdicts are read straight from the fit columns 05_fitness.R emits.
overall <- bind_rows(
  mkrow("D1 Ecological-functional",                   FGB$fit_D1),
  mkrow("D2 Tenure & authority access",                   FGB$fit_D2),
  mkrow("D3a Technical enablement",                   FGB$fit_D3a),
  mkrow("D3b Financial accessibility",                FGB$fit_D3b),
  mkrow("D3c Administrative access",                  FGB$fit_D3c),
  mkrow("D4a Maintenance responsibility and support", FGB$fit_D4a),
  mkrow("D4b Monitoring, feedback and review",        FGB$fit_D4b))
DOMS <- c("D1 Ecological-functional", "D2 Tenure & authority access",
          "D3a Technical enablement", "D3b Financial accessibility",
          "D3c Administrative access",
          "D4a Maintenance responsibility and support",
          "D4b Monitoring, feedback and review")
save_tab(overall %>% count(domain, outcome), "14_b1_domain_states")

## constituent provisions per domain (present / explicitly absent shares)
bin_row <- function(pres, abs01, label, dom, keep = TRUE) {
  keep <- rep_len(keep, length(pres)) & !is.na(pres)
  tibble(domain = dom, item = label,
         present = mean(pres[keep] == 1, na.rm = TRUE),
         absent  = mean(abs01[keep] == 1, na.rm = TRUE),
         n = sum(keep))
}
tern_row <- function(x, label, dom) {
  t <- as.character(x)
  tibble(domain = dom, item = label,
         present = mean(t %in% c("yes", "partial"), na.rm = TRUE),
         absent  = mean(t == "no", na.rm = TRUE),
         n = sum(!is.na(t)))
}
bin_row <- function(pres, abs01, label, dom, keep = TRUE) {
  keep <- rep_len(keep, length(pres)) & !is.na(pres)
  tibble(domain = dom, item = label,
         present = mean(pres[keep] == 1, na.rm = TRUE),
         absent  = mean(abs01[keep] == 1, na.rm = TRUE),
         n = sum(keep))
}
zero <- function(v) as.integer(!is.na(v) & v == 0) * 0L  # explicit-absent unknown -> 0

## D3a components among programmes that REQUIRE each provision (union over the
## measures supported, from the same 03b matrix the fit test uses)
reqmat <- utils::read.csv(file.path(CFG$out_tab, "03b_technical_requirement_matrix.csv"))
need_of <- function(p_col) {
  need_vars <- reqmat$measure_var[reqmat[[p_col]] == "required"]
  need_vars <- intersect(need_vars, names(FGB))
  as.integer(rowSums(FGB[, need_vars, drop = FALSE] == 1, na.rm = TRUE) > 0)
}
prov_row <- function(p, p_col, label) {
  keep <- need_of(p_col) == 1
  st <- as.character(FGB[[paste0("prov_", p)]])
  tibble(domain = "D3a Technical enablement",
         item = sprintf("%s (where required)", label),
         present = mean(st[keep] %in% c("yes", "partial"), na.rm = TRUE),
         absent  = mean(st[keep] == "no", na.rm = TRUE),
         n = sum(keep))
}

sub <- bind_rows(
  bin_row(FGB$obj_stated, zero(FGB$obj_stated), "Objectives explicitly stated (B-5)", "D1 Ecological-functional"),
  bin_row(FGB$measures_documented, zero(FGB$measures_documented), "Supported measures documented (E-1..E-7)", "D1 Ecological-functional"),
  bin_row(as.integer(FGB$eco_fit == "Documented fit"), as.integer(FGB$eco_fit == "Confirmed misfit"),
          "Every stated objective matched by a plausible measure", "D1 Ecological-functional",
          keep = FGB$eco_fit != "Indeterminate"),
  bin_row(FGB$el_home, FGB$ex_home, "Homeowners eligible (C-8)", "D2 Tenure & authority access"),
  bin_row(FGB$controller_incl,
          as.integer(FGB$ex_land == 1 | FGB$ex_coop == 1 | FGB$ex_socho == 1),
          "A property controller eligible: landlord, co-op or social housing (C-9/11/15)", "D2 Tenure & authority access"),
  bin_row(FGB$el_tenant_direct, FGB$ex_tenant, "Tenants (in their own right) (C-10)", "D2 Tenure & authority access"),
  bin_row(FGB$el_tenant_cond, zero(FGB$el_tenant_cond), "Tenants (with landlord permission) (C-10)", "D2 Tenure & authority access"),
  bin_row(FGB$tenant_pathway, zero(FGB$tenant_pathway), "A documented tenant pathway (D-7/G-2)", "D2 Tenure & authority access"),
  prov_row("P1", "P1_specification",   "Technical standards or funded design (C-5/E-21)"),
  prov_row("P2", "P2_site_assessment", "Site assessment or professional design (E-13/E-21)"),
  prov_row("P3", "P3_regulatory",      "Permit fast-track or fee waiver (C-6/C-7)"),
  prov_row("P4", "P4_guidance",        "Applicant or housing-type guidance (D-8/E-13)"),
  prov_row("P5", "P5_establishment",   "Establishment or maintenance support (E-15..E-18)"),
  tern_row(FGB$guide_state %>% recode("documented present" = "yes", "documented absent" = "no",
                                      "not documented" = "not_stated"),
           "Step-by-step applicant guide (D-1)", "D3c Administrative access"),
  tern_row(FGB$forms_state %>% recode("documented present" = "yes", "documented absent" = "no",
                                      "not documented" = "not_stated"),
           "Application forms accessible (D-3)", "D3c Administrative access"),
  bin_row(as.integer(FGB$n_channels >= 2), zero(FGB$n_channels), "Two or more application channels (D-4)", "D3c Administrative access"),
  bin_row(FGB$p_timeline, zero(FGB$p_timeline), "Decision timelines stated (D-2)", "D3c Administrative access"),
  bin_row(FGB$p_multiling, zero(FGB$p_multiling), "Materials in more than one language (D-5)", "D3c Administrative access"),
  ## D3b provision rows are restricted to programmes that explicitly target
  ## financially constrained applicants (fin_scope).
  bin_row(as.integer(FGB$prefinancing_required == 0), as.integer(FGB$prefinancing_required == 1),
          "Payment without applicant pre-financing (E-22)", "D3b Financial accessibility",
          keep = FGB$fin_scope == 1),
  bin_row(as.integer(FGB$i_inkind == 1 | FGB$i_discount == 1),
          zero(FGB$i_inkind),
          "In-kind or discounted route avoiding cash outlay (E-11)", "D3b Financial accessibility",
          keep = FGB$fin_scope == 1),
  bin_row(FGB$st_resp_named, zero(FGB$st_resp_named), "Maintenance responsibility named (F-5)", "D4a Maintenance responsibility and support"),
  bin_row(FGB$s_condition, zero(FGB$s_condition), "Maintenance a binding condition (E-17)", "D4a Maintenance responsibility and support"),
  ## This bar reads st_support, any entry in E-15, E-16 or E-18 including an
  ## informational guide, and is labelled as such, since D4a documented fit requires
  ## material support and the two measure different things.
  bin_row(FGB$st_support, zero(FGB$st_support),
          "Any maintenance support named, incl. guidance only (E-15/16/18)",
          "D4a Maintenance responsibility and support"),
  bin_row(FGB$mon_indicators, FGB$f_me_absent, "Indicators or results published (F-1/F-2)", "D4b Monitoring, feedback and review"),
  bin_row(FGB$f_review, FGB$f_review_absent, "Periodic programme review (F-3)", "D4b Monitoring, feedback and review"),
  bin_row(FGB$f_feedback, zero(FGB$f_feedback), "A named feedback channel (F-4)", "D4b Monitoring, feedback and review")
) %>%
  mutate(domain = factor(domain, levels = c(
    "D1 Ecological-functional", "D2 Tenure & authority access", "D3a Technical enablement",
    "D3b Financial accessibility", "D3c Administrative access",
    "D4a Maintenance responsibility and support", "D4b Monitoring, feedback and review")))
save_tab(sub, "14_b1_subcomponents")


## B1a: one compact stacked panel carrying applicability AND verdict for all
## seven components, so the reader gets the whole judgement layer at a glance.
STATE3 <- c("Evaluable" = PAL$softblue, "Indeterminate" = PAL$indet,
            "Not applicable" = PAL$na)
appl <- overall %>%
  mutate(state = case_when(outcome == "Not applicable" ~ "Not applicable",
                           outcome == "Indeterminate"       ~ "Indeterminate",
                           TRUE                             ~ "Evaluable")) %>%
  count(domain, state) %>% group_by(domain) %>% mutate(p = n / sum(n)) %>% ungroup() %>%
  mutate(state = factor(state, levels = names(STATE3)), strip = "Can it be assessed?")
## Panel a keeps Indeterminate, so it is the marginal of the flow panels. Not
## applicable stays out, since those records are not in the test (the applicability
## strip reports them).
verd <- overall %>%
  filter(outcome != "Not applicable") %>%
  count(domain, outcome) %>% group_by(domain) %>%
  mutate(p = n / sum(n), n_eval = sum(n[outcome != "Indeterminate"]),
         n_in_test = sum(n)) %>% ungroup() %>%
  mutate(outcome = factor(outcome, levels = names(PAL_FIT)),
         strip = "Verdict among records the test applies to")
## PARTIAL IS NOT ONE STATE. The strip splits each component's partial band into
## "one requirement met, the other missing" and "both present, one incomplete",
## which decides whether the shortfall is a gap or a depth problem. Counts, not a
## new verdict.
part_split <- FGB %>%
  dplyr::transmute(
    D2   = dplyr::case_when(!grepl("^Partial", fit_D2)  ~ NA_character_,
                            TRUE                        ~ "One step short of the requirement"),
    D3a  = dplyr::case_when(!grepl("^Partial", fit_D3a) ~ NA_character_,
                            coalesce(spec_element,0L) + coalesce(adv_element,0L) +
                              coalesce(guid_element,0L) + coalesce(est_element,0L) >= 2
                                                        ~ "Both present, one incomplete",
                            TRUE                        ~ "One requirement met, other missing"),
    D3c  = dplyr::case_when(!grepl("^Partial", fit_D3c) ~ NA_character_,
                            d3c_know_part == 1 & d3c_lodge_part == 1
                                                        ~ "Both present, one incomplete",
                            TRUE                        ~ "One requirement met, other missing"),
    D4a  = dplyr::case_when(!grepl("^Partial", fit_D4a) ~ NA_character_,
                            grepl("^Responsibility \\+", as.character(steward_config))
                                                        ~ "Both present, one incomplete",
                            TRUE                        ~ "One requirement met, other missing"),
    D4b  = dplyr::case_when(!grepl("^Partial", fit_D4b) ~ NA_character_,
                            coalesce(d4b_web,0L) == 1   ~ "Both present, one incomplete",
                            TRUE                        ~ "One requirement met, other missing")) %>%
  tidyr::pivot_longer(dplyr::everything(), names_to = "d", values_to = "kind") %>%
  dplyr::filter(!is.na(kind)) %>%
  dplyr::count(d, kind)
save_tab(part_split, "14_b1a_partial_composition")

dom_lab <- verd %>% distinct(domain, n_eval, n_in_test) %>%
  mutate(dlab = sprintf("%s  (n in test = %d; evaluable = %d)", domain, n_in_test, n_eval))
lab_of <- setNames(dom_lab$dlab, dom_lab$domain)
ord_lab <- unname(lab_of[DOMS])


## B1b: the diverging small multiples, one chart with one shared axis faceted by
## domain, so each verdict is seen being assembled from its provisions.
sub2 <- sub %>%
  mutate(domain = factor(domain, levels = DOMS),
         item = str_wrap(sprintf("%s  [n=%d]", item, n), 46)) %>%
  group_by(domain) %>% mutate(item = reorder_within(item, present, domain)) %>% ungroup()
p_b1b <- ggplot(sub2, aes(y = item)) +
  geom_segment(aes(x = -1, xend = 1, yend = item), colour = "grey94", linewidth = 3.2) +
  geom_segment(aes(x = 0, xend = -absent, yend = item), colour = PAL$misfit,
               linewidth = 2.1, lineend = "round") +
  geom_segment(aes(x = 0, xend = present, yend = item), colour = PAL$fit,
               linewidth = 2.1, lineend = "round") +
  geom_text(aes(x = present, label = percent(present, 1)), hjust = -.16, size = 1.95,
            colour = "grey30") +
  geom_text(aes(x = -absent, label = ifelse(absent > .02, percent(absent, 1), "")),
            hjust = 1.16, size = 1.95, colour = "grey30") +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = .35) +
  facet_wrap(~ domain, scales = "free_y", ncol = 2,
             labeller = labeller(domain = label_wrap_gen(46))) +
  scale_y_reordered() +
  scale_x_continuous(labels = function(z) percent(abs(z), 1), limits = c(-1, 1),
                     breaks = c(-.5, 0, .5, 1)) +
  labs(title = "a. The provisions each verdict is built from, on one shared scale",
       subtitle = WRAP("Rightwards (blue) = provision documented present. Leftwards (red) = documented explicitly absent. The grey remainder is silence, which never becomes misfit. Same axis in every panel, so provisions are comparable across domains."),
       x = "Explicitly absent   <-   |   ->   documented present", y = NULL) +
  theme_nbs(7) + theme(panel.spacing.x = unit(10, "pt"))



## Figure 6 in this module = the verdict layer (a) with the misfit anatomy as flow
## panels (b-e); it is paper figure 4. The constituent-provision small multiples are
## figS05_provisions.
figS5 <- p_b1b + plot_annotation(
  title = "Figure S5. The provisions each verdict is built from, on one shared scale",
  theme = TITLE())
save_fig(figS5, "figS05_provisions", 16, 13)


## =============================================================================
## B1c-B1f  |  THE FOUR DOMAIN CHAINS, SHOWN AS FLOWS
##
## Every axis carries the coded categories and every stratum is a single provision,
## never a pairing: a programme documenting two provisions contributes one flow per
## provision, so each provision's own prevalence is read. Unused factor levels are
## dropped on every axis, so an absent category leaves no empty gap.
## =============================================================================

## ONE SCALE FOR THE WHOLE FIGURE. The flows use PAL_FIT verbatim, the five-state
## scale in its order, learned once in panel a and re-read everywhere. "No provision
## documented" is not a sixth state; it resolves to Confirmed misfit in
## 05_fitness.R.
VERDICT_FILL <- PAL_FIT[c("Documented fit", "Partial fit", "Confirmed misfit",
                          "Indeterminate", "Not applicable")]
VERDICT_LEV  <- names(VERDICT_FILL)
V_INDET <- "Indeterminate"
## A record's component verdict is its flow colour, so panel a is the marginal of
## the sankey rather than an independent calculation that can drift from it.
fit_of <- function(x) {
  x <- as.character(x)
  bad <- setdiff(unique(x[!is.na(x)]), VERDICT_LEV)
  if (length(bad)) stop(sprintf("flow verdict off-scale: %s", paste(bad, collapse=" | ")))
  ifelse(is.na(x), V_INDET, x)
}

DEMAND_LEV <- c("High demand\n(building-integrated)",
                "Medium demand\n(ground-modifying)",
                "Low demand\n(standardised)")
demand_class_of <- function(d) factor(case_when(
    d$m_greenroof == 1 | d$m_facade == 1 ~ DEMAND_LEV[1],
    d$m_raingard == 1 | d$m_pond == 1 | d$m_infiltr == 1 | d$m_depave == 1 |
      d$m_trees == 1                     ~ DEMAND_LEV[2],
    TRUE                                 ~ DEMAND_LEV[3]), levels = DEMAND_LEV)

## droplevels only applies to factors; a character axis (e.g. the space column,
## built inline) would error, so coerce first and drop unused levels after.
mk_flow <- function(d, axes, verdict_col = "verdict") {
  d %>% mutate(across(all_of(axes), ~ droplevels(as.factor(.x)))) %>%
    count(!!!rlang::syms(c(axes, verdict_col)), name = "n") %>%
    mutate(alluv = row_number(),
           verdict = factor(.data[[verdict_col]], levels = VERDICT_LEV))
}


## ---- B1c: D1 ecological-functional ------------------------------------------
HAZ_VARS  <- c(Floods = "hx_flood", Heat = "hx_heat",
               Drought = "hx_drought", `Biodiversity loss` = "obj_biodiv")
## NO PAIRED FUNCTIONS. Retention and infiltration are distinct hydrological
## mechanisms (holding water vs passing it into the soil) and cooling and shading
## distinct thermal ones (evapotranspiration vs interception), so each is its own
## stratum with its own delivering measures, and a hazard requiring two functions
## contributes one flow per function. Functions are ordered alphabetically.
##
## THE FUNCTION MAP IS DERIVED FROM THE D1 RULE, so the panel is never stricter than
## fit_D1: every measure fn_match (05_fitness.R) credits for a hazard's objective
## appears under at least one function of that hazard (rainwater harvesting,
## greywater reuse and soil amendment included; a rain barrel retains runoff, so it
## sits under Retention as well as Capture and storage), and drought carries a
## second function, soil-moisture retention, through planting, turf replacement,
## soil amendment and infiltration. A check below enforces the coverage.
HAZ_FUNC <- list(
  Floods              = c("Infiltration", "Retention"),
  Heat                = c("Cooling", "Shading"),
  Drought             = c("Capture and storage", "Soil-moisture retention"),
  `Biodiversity loss` = c("Habitat"))
FUNC_MEASURES <- list(
  `Capture and storage`     = c("m_barrel","m_rainharv","m_greywater","m_disconn"),
  `Soil-moisture retention` = c("m_planting","m_turf","m_soil","m_infiltr"),
  Cooling                   = c("m_trees","m_greenroof","m_facade","m_planting","m_depave","m_turf"),
  Habitat                   = c("m_planting","m_pond","m_raingard","m_trees","m_facade","m_turf","m_greenroof"),
  Infiltration              = c("m_infiltr","m_depave","m_raingard","m_disconn","m_soil","m_turf"),
  Retention                 = c("m_raingard","m_pond","m_greenroof","m_barrel","m_rainharv"),
  Shading                   = c("m_trees","m_facade","m_greenroof"))

## The rule's own objective -> measure map, restated here ONLY to be checked
## against: if a hazard's functions ever stop covering it, the build must stop.
.RULE_HAZ_MEAS <- list(
  Floods              = c("m_greenroof","m_raingard","m_depave","m_barrel","m_infiltr",
                          "m_disconn","m_rainharv","m_turf","m_soil"),
  Heat                = c("m_trees","m_greenroof","m_facade","m_depave","m_planting","m_turf"),
  Drought             = c("m_barrel","m_greywater","m_planting","m_infiltr","m_turf",
                          "m_rainharv","m_soil"),
  `Biodiversity loss` = c("m_raingard","m_trees","m_greenroof","m_facade","m_planting","m_turf"))
for (.hz in names(.RULE_HAZ_MEAS)) {
  .covered <- unique(unlist(FUNC_MEASURES[HAZ_FUNC[[.hz]]]))
  .gap <- setdiff(.RULE_HAZ_MEAS[[.hz]], .covered)
  if (length(.gap))
    stop(sprintf(paste("figure 6 panel a is stricter than fit_D1: hazard '%s' credits",
                       "%s in the rule but no function of that hazard lists them.",
                       "Add the measure to a function, or add a function."),
                 .hz, paste(.gap, collapse = ", ")))
}
msg("Figure 6 panel a: function map covers every rule-credited measure for all %d hazards",
    length(.RULE_HAZ_MEAS))
MEAS_LAB <- setNames(MEASURES$measure, MEASURES$var)
## Three measures the D1 rule credits are not in the harmonised MEASURES taxonomy.
## They are coded fields with real records, so they are labelled here rather than
## dropped.
MEAS_LAB <- c(MEAS_LAB,
              m_rainharv  = "Rainwater harvesting systems",
              m_greywater = "Greywater reuse",
              m_soil      = "Soil amendment / compost")

## NO_DELIVERING is the stratum for a documented hazard with no crediting measure
## anywhere in the portfolio, kept so the misfit flows have somewhere to terminate;
## it is the absence itself, not a cluster of unnamed measures. Where the portfolio
## holds measures that do not deliver the required function, the flow ends at those
## named measures and the misfit is carried by colour; only a portfolio with no
## coded measure gets a "(none named)" stratum.
NO_DELIVERING <- "(hazard documented, no crediting measure supported)"
ALL_MEAS <- intersect(names(MEAS_LAB), names(FGB))
## HAZARD-LEVEL COVERAGE, computed once. For each hazard, is the record answered by
## any measure under any of that hazard's functions? That is the question fit_D1
## asks, so an uncovered branch of a covered hazard emits no path, and only a hazard
## with no crediting measure anywhere produces a residual.
.haz_covered <- lapply(names(HAZ_VARS), function(hz) {
  v <- HAZ_VARS[[hz]]
  if (!v %in% names(FGB)) return(logical(0))
  sub <- FGB[which(FGB[[v]] == 1), , drop = FALSE]
  if (!nrow(sub)) return(logical(0))
  mv <- intersect(unique(unlist(FUNC_MEASURES[HAZ_FUNC[[hz]]])), names(sub))
  if (!length(mv)) return(rep(FALSE, nrow(sub)))
  m <- as.matrix(sub[, mv, drop = FALSE]); m[is.na(m)] <- 0
  rowSums(m == 1) > 0
})
names(.haz_covered) <- names(HAZ_VARS)
msg("Figure 6 panel a: hazard-level coverage -- %s",
    paste(sprintf("%s %d/%d uncovered", names(.haz_covered),
                  vapply(.haz_covered, function(x) sum(!x), integer(1)),
                  vapply(.haz_covered, length, integer(1))), collapse = "; "))

d1 <- purrr::imap_dfr(HAZ_VARS, function(v, hz) {
  if (!v %in% names(FGB)) return(NULL)
  sub <- FGB[which(FGB[[v]] == 1), , drop = FALSE]
  if (!nrow(sub)) return(NULL)
  purrr::map_dfr(HAZ_FUNC[[hz]], function(fn) {
    mv <- intersect(FUNC_MEASURES[[fn]], names(sub))
    purrr::map_dfr(seq_len(nrow(sub)), function(i) {
      ## TWO FACTS, TWO CHANNELS. Colour is the record's own D1 verdict (eco_fit),
      ## the value panel a bars on, so this panel decomposes that bar. eco_fit is
      ## computed on objectives matched while this chain runs hazard exposure ->
      ## function -> measure, so a pair-level gap inside a fit record is carried by
      ## the third axis: an unmet pair terminates at a named absence rather than
      ## being recoloured.
      vd  <- fit_of(sub$fit_D1[i])
      hit <- mv[which(as.numeric(sub[i, mv]) == 1)]
      ## fit_D1 credits a hazard's objective when any crediting measure is present,
      ## so `.covered` is consulted per record per hazard (see `.haz_covered`): if
      ## the hazard is covered by any of its functions, an uncovered function branch
      ## emits no path, and only a hazard with no crediting measure anywhere stays,
      ## named and coloured by its own verdict.
      if (length(hit)) {
        tibble(hazard = hz, `function` = fn,
               measure = unname(MEAS_LAB[hit]), verdict = vd)
      } else if (isTRUE(.haz_covered[[hz]][i])) {
        tibble()          # hazard IS answered, via another of its functions
      } else {
        tibble(hazard = hz, `function` = fn,
               measure = NO_DELIVERING, verdict = vd)
      }
    })
  })
})
## ---- ② size-sorted strata so the panel is not a wall of straight lines:
## Every axis is ordered by total flow, largest at the top. The middle axis
## alternates the size ranks (1,3,5,...,6,4,2) so the sankey weaves instead of
## running parallel.
by_mix <- function(x, w = NULL) {
  x <- as.character(x)
  if (is.null(w) || length(w) == 1) w <- rep(1, length(x))
  lv <- names(sort(tapply(w, x, sum), decreasing = TRUE))
  idx <- order(c(seq(1, length(lv), by = 2), rev(seq(2, length(lv), by = 2))))
  factor(x, levels = lv[idx])
}
by_size <- function(x, w = NULL) {
  x <- as.character(x)
  if (is.null(w) || length(w) == 1) w <- rep(1, length(x))
  lv <- names(sort(tapply(w, x, sum), decreasing = TRUE))
  factor(x, levels = lv)
}
n_or_one <- function(d) if ("n" %in% names(d)) d$n else rep(1, nrow(d))
d1 <- d1 %>%
  mutate(## HAZARD ORDER SET ON REVIEW: heat, floods, biodiversity loss, drought.
         hazard = factor(as.character(hazard), levels = c(
           "Heat", "Floods", "Biodiversity loss", "Drought")),
         ## Display order puts retention and capture first so no hazard's two
         ## functions sit adjacent and the ribbons cross; any function not named
         ## here is appended rather than dropped, so it cannot render as an NA
         ## stratum.
         `function` = factor(as.character(`function`), levels = {
           .pref <- c("Retention", "Capture and storage", "Cooling", "Shading",
                      "Habitat", "Infiltration")
           .all  <- names(FUNC_MEASURES)
           c(intersect(.pref, .all), setdiff(.all, .pref))
         }),
         measure = by_size(measure))
fl_d1 <- mk_flow(d1, c("hazard", "function", "measure"))
save_tab(fl_d1, "14_b1c_d1_hazard_function_measure_fit")

## No flow stage may carry an NA level: a factor-level list that misses a category
## renders it as an "NA" node, which reads as a real category, so it is caught at
## build time.
for (.nm in c("fl_d1")) {
  .f <- get(.nm)
  .bad <- names(.f)[vapply(.f, function(col) any(is.na(col)), logical(1))]
  if (length(.bad))
    stop(sprintf("%s has NA levels in stage(s): %s -- a factor level list is stale",
                 .nm, paste(.bad, collapse = ", ")))
}


## ---- B1d: D2 spatial-institutional ------------------------------------------
## THE AXIS IS ABOUT OWNERSHIP. D2 asks one question, must the applicant own the
## property, so the route axis is ordered on that single dimension, from a route
## only owners can use to one a tenant can use alone. Landlords, co-operatives and
## social-housing providers sit on the owner side: they are property controllers who
## act for others, not tenants.
OWNER_ROUTE <- c(
  "Owner-restricted pathway"      = "Homeowner only",
  "Permission-dependent pathway"  = "Tenant, with the owner's consent",
  "Controller/collective pathway" = "Property controller (landlord, co-op, social housing)",
  "Direct tenant/broad pathway"   = "Tenant, in their own right",
  "Confirmed misfit"              = "Controller route explicitly closed",
  "Indeterminate"                 = "Not documented")
ROUTE_LEV <- c("Homeowner only",
               "Property controller (landlord, co-op, social housing)",
               "Tenant, with the owner's consent", "Tenant, in their own right",
               "Controller route explicitly closed", "Not documented")

## Actor classes: each is one coded variable, listed individually with its codebook
## label. C-8 "Homeowners" occupy the property; C-9 "Landlords" own property they
## let to others; C-11 covers co-operatives and homeowner associations.
ACTORS <- c(el_home = "Homeowners (C-8)",
            el_land = "Landlords (C-9)",
            el_tenant_direct = "Tenants, in their own right (C-10)",
            el_tenant_cond = "Tenants, with owner consent (C-10)",
            el_coop = "Co-operatives / homeowner associations (C-11)",
            el_socho = "Social-housing providers (C-15)",
            el_school = "Schools", el_ngo = "NGOs / community organisations",
            el_sme = "Businesses / SMEs", el_inform = "Informal groups (C-16)")
d2 <- purrr::imap_dfr(ACTORS, function(lab, v) {
  if (!v %in% names(FGB)) return(NULL)
  sub <- FGB[which(FGB[[v]] == 1), , drop = FALSE]
  if (!nrow(sub)) return(NULL)
  tibble(
    ## The panel runs D2's three blocks in order: the city's renter context, who the
    ## programme admits, and what that context requires of the route.
    space = factor(dplyr::case_when(
      sub$d2_band == "Renter-majority"  ~ "Renter-majority city (>=55% renting)",
      sub$d2_band == "Mixed tenure"     ~ "Mixed-tenure city (35-55%)",
      sub$d2_band == "Owner-dominated"  ~ "Owner-dominated city (<35%)",
      TRUE                              ~ "Tenure not verified"),
      levels = c("Renter-majority city (>=55% renting)", "Mixed-tenure city (35-55%)",
                 "Owner-dominated city (<35%)", "Tenure not verified")),
    actor = lab,
    route = unname(OWNER_ROUTE[as.character(sub$access_route)]),
    ## Verdict = the record's own D2 component verdict (access_fit).
    verdict  = fit_of(sub$fit_D2))
}) %>%
  mutate(actor = factor(actor, levels = unname(ACTORS)),
         route = factor(route, levels = ROUTE_LEV))
d2 <- d2 %>% mutate(space = by_size(space, n_or_one(d2)), actor = by_mix(actor, n_or_one(d2)),
                     route = by_size(route, n_or_one(d2)))
fl_d2 <- mk_flow(d2, c("space", "actor", "route"))
save_tab(fl_d2, "14_b1d_d2_space_actor_route_flows")

## ---- B1e: D3 implementation support -----------------------------------------
## The technical provision axis names the specific provisions coded, one flow per
## provision. Advice comes first: it is the most prevalent provision and the entry point an
## applicant meets before any standard applies.
TECH_PROV <- c(i_advice    = "Technical advice or consultation (E-13)",
               r_standards = "Technical standards or specifications (C-5)",
               x_workshops = "Workshops or training (E-14)")
## A "No technical provision documented" column keeps records with no technical
## provision in the panel, so it accounts for the same records as panel a.
TECH_PROV <- c(TECH_PROV, .none = "No technical provision documented")
## The chain opens on the measures, in the vocabulary of fig04_measures: measure ->
## demand class the measure creates -> technical provision documented -> verdict,
## the rule's own direction. Each element is listed once and a ribbon passes through
## every element a programme documents, so node width reads as how many programmes
## document it. Panel a (D1) and this panel use the same measure names. MEAS_D3A is
## a label map only; fit_D3a is decided by tech_demand against the documented
## technical provisions, and the three measures outside the harmonised taxonomy take
## the Low demand class from 03_architecture.R.
MEAS_D3A <- c(m_greenroof = "Green roofs",       m_facade   = "Green facades",
              m_raingard  = "Rain gardens",      m_depave   = "Depaving / permeable",
              m_trees     = "Trees (pits)",      m_barrel   = "Rain barrels / cisterns",
              m_infiltr   = "Infiltration systems",
              m_disconn   = "Downspout disconnection (to a vegetated or infiltrating receiver)",
              m_planting  = "Native / drought planting", m_turf = "Turf replacement",
              m_pond      = "Garden ponds and swales",
              m_rainharv  = "Rainwater harvesting systems",
              m_greywater = "Greywater reuse",
              m_soil      = "Soil amendment / compost")
## THE UNDERLYING PROVISIONS, NOT THE RULE'S OR-COMPOSITES. spec_element is
## technical standards (C-5) OR city-funded design (E-21), which mostly occur apart,
## and est_element shares s_guides with guid_element, so each provision is listed
## once in its own right and a ribbon passes through every one a programme
## documents. fit_D3a still reads the composites; the panel shows what they are made
## of.
ELEM_D3A <- c(r_standards = "Technical standards or specifications (C-5)",
              cost_design = "City-funded or subsidised design (E-21)",
              i_advice    = "Technical advice or consultation (E-13)",
              s_guides    = "Installation guidance (E-18)",
              s_helpdesk  = "Helpdesk or named contact (E-18)",
              x_workshops = "Workshops or training (E-14)")

## Every record with a D3a verdict belongs here -- "Not applicable" is a verdict
## the framework issues (no measure carries a technical demand), not an
## exclusion.
.d3rows <- FGB[!is.na(FGB$fit_D3a), , drop = FALSE]
d3 <- purrr::map_dfr(seq_len(nrow(.d3rows)), function(i) {
  r  <- .d3rows[i, , drop = FALSE]
  mv <- intersect(names(MEAS_D3A), names(r))
  mh <- mv[which(!is.na(as.numeric(unlist(r[mv], use.names = FALSE))) &
                  as.numeric(unlist(r[mv], use.names = FALSE)) == 1)]
  ev <- intersect(names(ELEM_D3A), names(r))
  eh <- ev[which(!is.na(as.numeric(unlist(r[ev], use.names = FALSE))) &
                  as.numeric(unlist(r[ev], use.names = FALSE)) == 1)]
  ## Every documented measure and element gets its own path. A record with no
  ## documented measure or element keeps an explicit, named node.
  ms <- if (length(mh)) unname(MEAS_D3A[mh]) else "No measure documented"
  es <- if (length(eh)) unname(ELEM_D3A[eh]) else "No technical provision documented"
  tidyr::expand_grid(measure = ms, provision = es) %>%
    ## Use the panel-local helper, not the raw tech_demand column, which holds the
    ## unwrapped label and would fall outside DEMAND_LEV.
    mutate(demand  = as.character(demand_class_of(r)),
           verdict = fit_of(r$fit_D3a))
}) %>%
  ## "Not applicable" records carry no demand class, which is why the test does not
  ## arise for them. Coerce to character first, then relevel.
  mutate(demand = as.character(demand),
         demand = ifelse(is.na(demand) | demand == "NA",
                         "No technical demand (test not applicable)", demand),
         demand = factor(demand, levels = c(as.character(DEMAND_LEV),
                                            "No technical demand (test not applicable)")),
         measure = by_size(measure, n_or_one(.)),
         provision = by_size(provision, n_or_one(.)))
fl_d3 <- mk_flow(d3, c("measure", "demand", "provision"))
save_tab(fl_d3, "14_b1e_d3_support_flows")

## ---- B1f: D4 maintenance support --------------------------------------------
## SUPPORT AND VERIFICATION AXES ARE INDIVIDUAL PROVISIONS. E-18 codes four
## non-financial support types (guides, site visits, helpdesk, inspection reminders)
## and there are two funding routes, so every documented support is its own stratum
## with no residual "other". Every label names the coded field it reads.
.duty_of <- function(d) dplyr::case_when(
  d$s_respons == "Applicant/participant" ~ "Applicant or participant (F-5)",
  d$s_respons == "Shared"                ~ "Shared: applicant and programme body (F-5)",
  d$s_respons == "City/utility"          ~ "City or utility retains it (F-5)",
  TRUE                                   ~ "F-5 not stated: transfer cannot be established")

## Labels state the tier each provision belongs to, since the tier is what the rule
## reads: material support carries capacity to the duty-holder, informational
## support tells them what to do and leaves the doing with them. Ordered material
## first, strongest to weakest.
MAINT_SUP <- c(s_maintgrant = "Dedicated maintenance grant (E-15) -- material",
               s_maintcost  = "Maintenance costs covered (E-16) -- material",
               s_sitevisit  = "Site visits (E-18) -- material",
               s_reminders  = "Inspection reminders (E-18) -- material",
               s_guides     = "Maintenance guides (E-18) -- informational",
               s_helpdesk   = "Helpdesk (E-18) -- informational")
## The chain runs on the D4a rule's inputs: the support tier, whether maintenance is
## a binding condition (E-17) and who bears the duty (F-5). Verification (F-1 to
## F-4) decides D4b, panel g, not D4a.
.tier_of <- function(dd) dplyr::case_when(
  dd$st_support_tier == "Material support"          ~ "Material: carries capacity to the duty-holder",
  dd$st_support_tier == "Informational support only" ~ "Informational only: instruction, not capacity",
  TRUE                                               ~ "No support documented")
d4 <- purrr::map_dfr(names(MAINT_SUP), function(sv) {
  if (!sv %in% names(FGB)) return(NULL)
  sub <- FGB[which(FGB[[sv]] == 1), , drop = FALSE]
  if (!nrow(sub)) return(NULL)
  tibble(duty = .duty_of(sub), binding = .tier_of(sub),
         support = unname(MAINT_SUP[sv]),
         verdict = fit_of(sub$fit_D4a))
})
.sup_cols <- intersect(names(MAINT_SUP), names(FGB))
.nosup_idx <- which(rowSums(as.matrix(FGB[, .sup_cols]) == 1, na.rm = TRUE) == 0)
no_sup <- if (length(.nosup_idx)) {
  ns <- FGB[.nosup_idx, , drop = FALSE]
  tibble(duty = .duty_of(ns), binding = .tier_of(ns),
         support = "No maintenance support documented",
         verdict = fit_of(ns$fit_D4a))
} else tibble()

d4 <- bind_rows(d4, no_sup) %>%
  mutate(duty = factor(duty, levels = c(
           "Applicant or participant (F-5)", "Shared: applicant and programme body (F-5)",
           "City or utility retains it (F-5)",
           "F-5 not stated: transfer cannot be established")),
         binding = factor(binding, levels = c(
           "Material: carries capacity to the duty-holder",
           "Informational only: instruction, not capacity",
           "No support documented")),
         support = factor(support, levels = c(unname(MAINT_SUP),
                                              "No maintenance support documented")))
d4 <- d4 %>% mutate(duty = by_size(duty, n_or_one(d4)),
                    binding = by_size(binding, n_or_one(d4)),
                    support = by_size(support, n_or_one(d4)))
## Support first and the duty-holder last, next to the verdict their transfer
## produced: what capacity the programme puts on the table, whether the duty is
## enforceable, and onto whom it lands.
fl_d4 <- mk_flow(d4, c("support", "binding", "duty"))
save_tab(fl_d4, "14_b1f_d4_maintenance_flows")

## A structural check at the end of this file asserts every flow object exists, so a
## missing section stops the build early.
## ---- B1g: D3b financial accessibility ---------------------------------------
## Chain: how the money is paid -> what alternative exists -> whether the programme
## also declares it targets financially constrained applicants. The verdict is
## fit_D3b, so this panel decomposes the bar panel a shows. The third axis carries
## what the colour cannot: a programme that names low-income applicants and still
## demands the full cost up front contradicts its own stated target.
PAYMENT_LAB <- c("Reimbursement"    = "Reimbursement after install",
                 "Upfront/vendor"   = "Upfront or paid to vendor",
                 "Milestone"        = "Milestone payments",
                 "Fiscal credit"    = "Fiscal credit or bill reduction",
                 "Not stated"       = "Payment timing not stated")
## The alternative axis is multi-response, one path per documented mechanism, as on
## the D2 actor axis, so a programme documenting both contributes to each stratum
## and the axis carries more paths than records; the panel says so. "None
## documented" states the coded state.
ALT_MECH <- c(i_inkind   = "Goods supplied free of charge (E-8/E-11/E-25)",
              i_discount = "Discounted or subsidised purchase, applicant still buys (E-11)")
d3b <- dplyr::bind_rows(
  purrr::imap_dfr(ALT_MECH, function(lab, v) {
    sub <- FGB[which(coalesce(as.integer(FGB[[v]]), 0L) == 1), , drop = FALSE]
    if (!nrow(sub)) return(NULL)
    dplyr::mutate(sub, .alt = lab)
  }),
  dplyr::mutate(FGB[which(coalesce(as.integer(FGB$i_inkind), 0L) != 1 &
                          coalesce(as.integer(FGB$i_discount), 0L) != 1), , drop = FALSE],
                .alt = "None documented")
) %>%
  transmute(
    payment = unname(ifelse(is.na(as.character(disbursement)), "Payment timing not stated",
                            PAYMENT_LAB[as.character(disbursement)])),
    alternative = .alt,
    target = case_when(
      ## Low-income or equity zones and vulnerable populations are separate G-4
      ## categories naming different populations, so they are separate strata.
      fin_scope == 1 & equity_targeted == 1 &
        equity_target == "Low-income/equity zones"       ~ "Low-income or equity zones (G-4)",
      fin_scope == 1 & equity_targeted == 1 &
        equity_target == "Vulnerable populations"        ~ "Vulnerable populations (G-4)",
      fin_scope == 1 & equity_targeted == 1              ~ "Equity target, population not specified (G-4)",
      ## Every record in this stratum is here because social-housing providers are
      ## eligible (C-15), so the label says so.
    fin_scope == 1                        ~ "Social-housing eligibility (C-15)",
      TRUE                                  ~ "None documented"),
    verdict = fit_of(fit_D3b))
## NO FILTER. Records whose payment timing is not stated stay in the panel with
## "Payment timing not stated" as their first stratum, so every D3b verdict in panel
## a appears here.
d3b <- d3b %>% mutate(payment = by_size(payment, n_or_one(d3b)),
                      alternative = by_mix(alternative, n_or_one(d3b)),
                      target = by_size(target, n_or_one(d3b)))
fl_d3b <- mk_flow(d3b, c("payment", "alternative", "target"))
save_tab(fl_d3b, "14_b1g_d3b_financial_flows")

## ---- B1h: D3c administrative access -----------------------------------------
## Chain: application channels (D-4) -> applicant guide (D-1) -> accessible forms
## (D-3) -> verdict, the applicant's own sequence, with fit_D3c's two inputs
## (d3c_know, d3c_lodge) as the deciding stages. Partial labels carry the codebook
## definition: D-1 partial is "some guidance but incomplete or for professionals
## only" and D-3 partial "some but not all key forms available".
##
## THE CHANNEL STAGE NAMES THE CHANNELS. D-4 is a multi-select with six coded
## options, so each is its own stratum and a ribbon passes through every channel a
## programme documents. A record with no parsed channel reads "Not stated" or is
## empty, the same state (silence), so they are one stratum, which can never read as
## a documented absence.
D3C_CH <- c(ch_online     = "Online form (D-4)",
            ch_paper      = "Paper or mail (D-4)",
            ch_inperson   = "In person (D-4)",
            ch_email      = "Email (D-4)",
            ch_thirdparty = "Third-party portal (D-4)",
            ## "Other" channels are specified in free text, mostly telephone or
            ## telephone-assisted registration, submission via a city-designated
            ## contractor, or an electronic delivery address.
            ch_other      = "Other channels (e.g., telephone)")
.ch_cols <- intersect(names(D3C_CH), names(FGB))
.chmat <- as.matrix(FGB[, .ch_cols]); .chmat[is.na(.chmat)] <- 0
## The same explicit-denial test the rule uses, so node labels can separate "the
## documents say No" from "the documents say nothing". no1() returns 1 only for a
## coded "No", never for "Not stated", which is the predicate fit_D3c's misfit
## branch reads.
.d1_no <- coalesce(no1(raw$v_D1)[match(FGB$case_id, A$case_id)], 0L)
.d3_no <- coalesce(no1(raw$v_D3)[match(FGB$case_id, A$case_id)], 0L)
## a record with no parsed channel
.NOCH_LAB <- "Channel not enumerated"
d3c <- purrr::map_dfr(seq_len(nrow(FGB)), function(i) {
  hit <- .ch_cols[which(.chmat[i, ] == 1)]
  ## The label states that this is silence and not an input to the verdict. D-4 has
  ## no "No" option in the codebook, so these records carry an unenumerated channel
  ## list, never a statement that there is no way in, and fit_D3c reads D-1 and D-3,
  ## not D-4. Many of these records document a full guide or fully accessible forms,
  ## so they reach fit or partial on the fields the test asks about.
  ch  <- if (length(hit)) unname(D3C_CH[hit]) else .NOCH_LAB
  tibble(channel = ch,
         ## DENIAL SPLIT FROM SILENCE in both stages, since the rule treats them
         ## oppositely (a denial can be a misfit, silence never can), so each red or
         ## amber ribbon is traceable to its node.
         knowing = dplyr::case_when(
           FGB$d3c_know[i]      == 1 ~ "Complete step-by-step guide for residents (D-1)",
           FGB$d3c_know_part[i] == 1 ~ "Guide exists but incomplete, or written for professionals not residents (D-1)",
           .d1_no[i]            == 1 ~ "Documents state there is NO applicant guide (D-1 = No)",
           TRUE                      ~ "No applicant guide mentioned either way (D-1 not stated)"),
         lodging = dplyr::case_when(
           FGB$d3c_lodge[i]      == 1 ~ "All key forms available (D-3: application, evidence, claim)",
           FGB$d3c_lodge_part[i] == 1 ~ "Some key forms available, not all (D-3: application, evidence, claim)",
           .d3_no[i]             == 1 ~ "Documents state forms are NOT accessible (D-3 = No)",
           TRUE                       ~ "No accessible forms mentioned either way (D-3 not stated)"),
         verdict = fit_of(FGB$fit_D3c[i]))
})
d3c <- d3c %>% mutate(channel = by_size(channel, n_or_one(d3c)),
                      knowing = by_size(knowing, n_or_one(d3c)),
                      lodging = by_size(lodging, n_or_one(d3c)))
fl_d3c <- mk_flow(d3c, c("channel", "knowing", "lodging"))
save_tab(fl_d3c, "14_b1h_d3c_admin_flows")

## ---- B1i: D4b monitoring and review -----------------------------------------
## Chain: what is reported -> whether a review closes the loop -> whether anyone can
## respond. Individual provisions, no paired categories.
##
## Each stage declares the coded fields it reads, and 16_verify.R fails the build if
## any field appears twice.
D4B_STAGE_FIELDS <- list(
  reporting = c("F-1", "F-2"),
  review    = c("F-3"),
  response  = c("F-4"))

d4b <- FGB %>%
  transmute(
    reporting = case_when(
      ## Indicators and reports are listed individually. F-1 counts only specific
      ## measurable indicators (m2 installed, litres retained) and F-2 names the
      ## vehicle, so each is its own node and a programme documenting both
      ## contributes a path from each, the multi-response treatment the measure and
      ## actor stages use. The case_when assigns one label per record, so the
      ## both-case is expanded into two rows below.
      mon_indicators == 1 ~ "Measurable indicators (F-1: m2 installed, litres retained)",
      mon_webpage == 1    ~ "Programme webpage summary (F-2)",
      ## The reporting stage reads only its own fields (F-1 and F-2) and splits
      ## "nothing published" by what the documents say, since the distinction is the
      ## D4b rule: a programme that states it does not report publicly (F-2 "Not
      ## publicly reported") has made a documented denial, labelled STATED, while
      ## documents silent on every reporting provision are labelled SILENT. F-3 is
      ## read once, in the review stage; the verdict emerges from the combination
      ## across stages.
      d4b_not_reported == 1  ~ "No public reporting -- STATED (F-2)",
      coalesce(f_me_absent, 0L) == 1
                             ~ "No indicators published -- STATED (F-1 = No)",
      TRUE                   ~ "Reporting not documented -- SILENT (F-1/F-2)"),
    .also_report = as.integer(mon_indicators == 1 & f_me_published == 1),
    ## The review stage separates denial from silence for the same reason.
    review = dplyr::case_when(
      f_review %in% 1                       ~ "Periodic programme review (F-3)",
      coalesce(f_review_absent, 0L) == 1    ~ "Documents state there is NO periodic review (F-3 = No)",
      TRUE                                  ~ "No review mentioned either way (F-3 not stated)"),
    ## The response stage is not split: F-4 has no "No" option in the codebook, so
    ## there is no denial to separate, and the label says the channel is named or
    ## not stated.
    response = ifelse(f_feedback %in% 1, "Named feedback channel (F-4)",
                      "No feedback channel named (F-4 not stated)"),
    verdict = fit_of(fit_D4b))
## the both-case is expanded, not collapsed
d4b <- bind_rows(
  d4b %>% select(-.also_report),
  d4b %>% filter(.also_report == 1) %>%
    mutate(reporting = "Formal published report (F-2)") %>% select(-.also_report))
d4b <- d4b %>% mutate(## AXIS ORDER SET ON REVIEW: indicators first, formal
                      ## Order: indicators, report, webpage, then the two "nothing
                      ## published" levels. A level list that misses a label sends
                      ## those records to NA without an error, so the guard below
                      ## asserts every observed label has a level.
                      reporting = factor(as.character(reporting), levels = c(
                        "Measurable indicators (F-1: m2 installed, litres retained)",
                        "Formal published report (F-2)",
                        "Programme webpage summary (F-2)",
                        "No indicators published -- STATED (F-1 = No)",
                        "No public reporting -- STATED (F-2)",
                        "Reporting not documented -- SILENT (F-1/F-2)")),
                      review = by_mix(review, n_or_one(d4b)),
                      response = factor(as.character(response), levels = c(
                        "No feedback channel named (F-4 not stated)",
                        "Named feedback channel (F-4)")))
fl_d4b <- mk_flow(d4b, c("reporting", "review", "response"))
save_tab(fl_d4b, "14_b1i_d4b_monitoring_flows")

## ---------------------------------------------------------------------------
## STRUCTURAL GUARD: every panel's flow frame and plot object must exist by the time
## the figure is assembled, so a missing section stops the build here.
.expect <- c("fl_d1","fl_d2","fl_d3","fl_d3b","fl_d3c","fl_d4","fl_d4b")
.missing <- .expect[!vapply(.expect, exists, logical(1))]
if (length(.missing))
  stop(sprintf(paste("figure 6 is incomplete: %s not built. A section of",
                     "14b_figures_rq.R has been deleted or renamed."),
               paste(.missing, collapse = ", ")))
msg("Figure 6: all %d flow frames and panels present", length(.expect))


## All seven components have a chain, in framework order: b D1 | c D2 | d D3a | e
## D3b | f D3c | g D4a | h D4b
## =============================================================================
## TAUTOLOGY GUARD: an axis must not be the verdict under another name. An axis with
## the same number of strata as the verdict and a one-to-one mapping duplicates the
## colour channel and is forbidden. A strict refinement is allowed (D2's
## ownership-route axis has six strata mapping onto four verdicts, so it says which
## fit route a record takes); where the mapping is deterministic but finer, the
## guard records it so the caption can say so.
## =============================================================================
.axis_vs_verdict <- function(d, ax) {
  tb <- table(as.character(d[[ax]]), as.character(d$verdict))
  det <- all(rowSums(tb > 0) <= 1)              # axis determines verdict
  bij <- det && nrow(tb) == ncol(tb) && all(colSums(tb > 0) <= 1)
  list(det = det, bij = bij, k_axis = nrow(tb), k_verdict = ncol(tb))
}
.taut_check <- function(d, axes, label) {
  purrr::map_dfr(axes, function(a) {
    r <- .axis_vs_verdict(d, a)
    if (isTRUE(r$bij))
      stop(sprintf("[tautology] %s axis '%s' is a one-to-one relabel of the verdict (%d strata, %d verdicts) -- it duplicates the colour channel",
                   label, a, r$k_axis, r$k_verdict))
    tibble(panel = label, axis = a, determines_verdict = r$det,
           n_strata = r$k_axis, n_verdicts = r$k_verdict)
  })
}
.taut_rows <- bind_rows(
  .taut_check(d1,  c("hazard","function","measure"),        "D1"),
  .taut_check(d2,  c("space","actor","route"),              "D2"),
  .taut_check(d3,  c("measure","demand","provision"),        "D3a"),
  .taut_check(d3b, c("payment","alternative","target"),     "D3b"),
  .taut_check(d3c, c("channel","knowing","lodging"),         "D3c"),
  .taut_check(d4,  c("duty","binding","support"),           "D4a"),
  .taut_check(d4b, c("reporting","review","response"),      "D4b"))
save_tab(.taut_rows, "14_b1_axis_verdict_independence")
msg("Tautology guard: no axis is a one-to-one relabel; %d axis(es) determine their verdict (declared in caption)",
    sum(.taut_rows$determines_verdict))

## =============================================================================
## RECONCILIATION GUARD, run on every build. For each of the seven components, the
## set of verdicts in its flow panel must equal the set panel a shows, and every
## record with a determinate verdict (fit / partial / misfit) must be represented in
## its panel. Anything else stops the build.
## =============================================================================
.rec_spec <- list(
  list(dom = "D1 Ecological-functional",                   fl = fl_d1,  rec = FALSE),
  list(dom = "D2 Tenure & authority access",                   fl = fl_d2,  rec = FALSE),
  list(dom = "D3a Technical enablement",                   fl = fl_d3,  rec = FALSE),
  ## rec = FALSE: the alternative stage is multi-response (a programme documenting a
  ## free-goods route and a discounted purchase contributes a path from each), so
  ## path units exceed programmes, as for D1, D2, D3a, D3c and D4b. The
  ## class-coverage and no-extra-verdict tests still apply.
  list(dom = "D3b Financial accessibility",                fl = fl_d3b, rec = FALSE),
  ## rec = FALSE: each application channel is named (D-4 is a multi-select), so a
  ## programme documenting three channels contributes three paths. The
  ## class-coverage and no-extra-verdict tests still apply.
  list(dom = "D3c Administrative access",                  fl = fl_d3c, rec = FALSE),
  list(dom = "D4a Maintenance responsibility and support", fl = fl_d4,  rec = FALSE),
  ## rec = FALSE: the reporting stage is multi-response (indicators and a formal
  ## report each contribute a path), so path units exceed programmes. No verdict may
  ## appear in the flow that panel a lacks, and no determinate verdict of panel a
  ## may be missing from it.
  list(dom = "D4b Monitoring, feedback and review",        fl = fl_d4b, rec = FALSE))
.det <- c("Documented fit", "Partial fit", "Confirmed misfit")
.rec_rows <- purrr::map_dfr(.rec_spec, function(z) {
  a_v <- overall %>% filter(domain == z$dom) %>% count(outcome, name = "records")
  f_v <- z$fl %>% count(verdict, wt = n, name = "flow_units")
  only_f <- setdiff(f_v$verdict[f_v$flow_units > 0], a_v$outcome[a_v$records > 0])
  only_a <- setdiff(a_v$outcome[a_v$records > 0 & a_v$outcome %in% .det],
                    f_v$verdict[f_v$flow_units > 0])
  if (length(only_f))
    stop(sprintf("[reconcile] %s: verdict(s) in the flow that panel a does not carry: %s",
                 z$dom, paste(only_f, collapse = " | ")))
  if (length(only_a))
    stop(sprintf("[reconcile] %s: determinate verdict(s) in panel a with no flow: %s",
                 z$dom, paste(only_a, collapse = " | ")))
  ## Every verdict class panel a shows must appear in the flow panel, Indeterminate
  ## included.
  .missing_class <- setdiff(a_v$outcome[a_v$records > 0], f_v$verdict)
  if (length(.missing_class))
    stop(sprintf("[reconcile] %s: panel a shows verdict class(es) absent from its flow panel: %s",
                 z$dom, paste(.missing_class, collapse = "; ")))
  ## record-unit panels must match panel a exactly, count for count
  if (isTRUE(z$rec)) {
    j <- full_join(a_v, f_v, by = c("outcome" = "verdict")) %>%
      mutate(records = coalesce(records, 0L), flow_units = coalesce(flow_units, 0)) %>%
      filter(outcome %in% .det, records != flow_units)
    if (nrow(j))
      stop(sprintf("[reconcile] %s is a record-unit panel but its counts differ from panel a: %s",
                   z$dom, paste(sprintf("%s a=%d flow=%g", j$outcome, j$records, j$flow_units),
                                collapse = "; ")))
  }
  tibble(domain = z$dom, unit = ifelse(z$rec, "records", "pairs"),
         panel_a_records = sum(a_v$records), flow_units = sum(f_v$flow_units))
})
save_tab(.rec_rows, "14_b1_reconciliation")
msg("Reconciliation guard: all 7 components agree with panel a (%s record-unit panels count-exact)",
    sum(.rec_rows$unit == "records"))




# =============================================================================
# B2 | THE CORE DETERMINANT: TENURE AND BUILT FORM AGAINST ACCESS
# =============================================================================
## a: owner-restriction across the built-form x tenure frame (the frame again)
acc_eval <- FGB %>% filter(access_fit != "Indeterminate",
                           built_form != "Unknown", tenure_class != "Unknown")
cellA <- acc_eval %>% group_by(built_form, tenure_class) %>%
  summarise(n = n(),
            p_restrict = mean(access_route %in% c("Owner-restricted pathway", "Confirmed misfit")),
            .groups = "drop")
n_rm_owner <- acc_eval %>%
  filter(tenure_class == "Renter-majority",
         access_route %in% c("Owner-restricted pathway", "Confirmed misfit")) %>% nrow()

cellA <- acc_eval %>% group_by(built_form, tenure_class) %>%
  summarise(n = n(),
            p_restrict = mean(access_route %in% c("Owner-restricted pathway", "Confirmed misfit")),
            .groups = "drop")
n_rm_owner <- acc_eval %>%
  filter(tenure_class == "Renter-majority",
         access_route %in% c("Owner-restricted pathway", "Confirmed misfit")) %>% nrow()


p_b2a <- ggplot(cellA, aes(tenure_class, built_form, fill = p_restrict)) +
  geom_tile(colour = "white", linewidth = 1) +
  geom_text(aes(label = sprintf("%s\nn=%d", percent(p_restrict, 1), n)),
            size = 2.6, lineheight = .9, colour = PAL$ink) +
  scale_fill_gradient(low = "white", high = PAL$misfit, labels = percent_format(),
                      name = "Share owner-restricted", limits = c(0, .8)) +
  labs(title = "b. Who can act, across the frame",
       ## wrapped to the half-width column the panel occupies, since sprintf() does
       ## no wrapping
       subtitle = WRAP(sprintf("Share of evaluable programmes whose only route runs through property owners. %d programmes in renter-majority cities are still owner-restricted -- eligibility without authority over the intervention space.", n_rm_owner), 92),
       x = "Tenure (Context: who can authorise)", y = "Built form (Context: how measures fit)") +
  theme_nbs(8.5)

## b: adjusted predicted probability of an OPEN route by renter share,
##    building-integrated vs not (the pre-registered core interaction)
d2 <- FGB %>%
  filter(access_fit != "Indeterminate") %>%
  mutate(route_open = as.integer(access_route %in% c("Direct tenant/broad pathway",
                                                     "Controller/collective pathway")),
         bldg_integrated = as.integer(m_greenroof == 1 | m_facade == 1),
         pop_c = as.numeric(scale(log10(pmax(pop, 1e3)))),
         density_c2 = as.numeric(scale(log10(pmax(density, 10))))) %>%
  filter(!is.na(renter_pct), !is.na(route_open))
d2 <- d2 %>% mutate(lead_body = droplevels(factor(lead_body)),
                    region_mod = droplevels(factor(region_mod)))
m_b2 <- glm(route_open ~ renter_pct * bldg_integrated + density_c2 + pop_c + lead_body + region_mod,
            data = d2, family = binomial())
Vcl <- sandwich::vcovCL(m_b2, cluster = d2$country_mod)
nd <- tidyr::crossing(renter_pct = seq(10, 80, 2), bldg_integrated = c(0L, 1L)) %>%
  mutate(density_c2 = 0, pop_c = 0,
         lead_body = factor(names(sort(table(d2$lead_body), decreasing = TRUE))[1],
                            levels = levels(droplevels(factor(d2$lead_body)))),
         region_mod = factor(names(sort(table(d2$region_mod), decreasing = TRUE))[1],
                             levels = levels(droplevels(factor(d2$region_mod)))))
Xn <- model.matrix(delete.response(terms(m_b2)), nd)
eta <- as.vector(Xn %*% coef(m_b2)); se <- sqrt(rowSums((Xn %*% Vcl) * Xn))
nd <- nd %>% mutate(p = plogis(eta), lo = plogis(eta - 1.96 * se), hi = plogis(eta + 1.96 * se),
                    grp = ifelse(bldg_integrated == 1,
                                 "Building-integrated portfolio (green roofs or facades, E-1/E-2)",
                                 "No building-integrated measures"))
save_tab(nd, "14_b2_predicted_open_route")

p_b2b <- ggplot(nd, aes(renter_pct, p, colour = grp, fill = grp)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = .15, colour = NA) +
  geom_line(linewidth = .9) +
  geom_rug(data = d2 %>% distinct(city, .keep_all = TRUE), aes(x = renter_pct),
           inherit.aes = FALSE, alpha = .12, length = unit(2.2, "mm")) +
  scale_colour_manual(values = c(PAL$misfit, PAL$grey) %>%
                        setNames(c("Building-integrated portfolio (green roofs or facades, E-1/E-2)",
                                   "No building-integrated measures")), name = NULL) +
  scale_fill_manual(values = c(PAL$misfit, PAL$grey) %>%
                      setNames(c("Building-integrated portfolio (green roofs or facades, E-1/E-2)",
                                 "No building-integrated measures")), name = NULL) +
  scale_x_continuous(labels = function(z) paste0(z, "%")) +
  scale_y_continuous(labels = percent_format(), limits = c(0, 1)) +
  labs(title = "b. A route beyond owners remains incomplete where renter tenure makes it most necessary",
       subtitle = WRAP("Adjusted probability that a programme offers a direct-tenant or controller/collective route, by renter share (Context: % of households renting). Country-clustered 95% bands; density, population, lead body and region held at typical values. Rug: observed cities."),
       x = "Renter share of households (Context: tenure)",
       y = "P(open access route)  (Fit: Domain 2)") +
  theme_nbs(8.5) + theme(legend.position = "bottom") +
  guides(colour = guide_legend(nrow = 2), fill = guide_legend(nrow = 2))

## c: the full pre-registered interaction family, BH-corrected. Five pre-registered
## context-adaptation tests, each as an average marginal effect on the probability
## scale (country-clustered CI). A test that is not estimable at its true n is
## declared as such rather than dropped.
  ame_of <- function(d, f, moderator, cluster) {
    d <- d %>% filter(complete.cases(across(all_of(all.vars(f)))))
    if (nrow(d) < 60 || length(unique(d[[all.vars(f)[1]]])) < 2) return(NULL)
    m <- glm(f, data = d, family = binomial())
    V <- tryCatch(sandwich::vcovCL(m, cluster = d[[cluster]]), error = function(e) vcov(m))
    b <- coef(m); tn <- moderator
    if (!tn %in% names(b) || is.na(b[tn])) return(NULL)
    ## THE COUNTERFACTUAL MOVES THE DESIGN MATRIX. For four of the five tests the
    ## moderator is an interaction term ("renter_hi:bldgI", "demand_hi:multi_dept",
    ## "maint_hi:recur", "haz_any:dens_hi"), and model.matrix() rebuilds an
    ## interaction from its parent columns, so setting a data-frame column of that
    ## name would change nothing. X is built once from the fitted model, copied, and
    ## the moderator column itself set to 1 and 0, which is correct for a plain
    ## column and an interaction column alike.
    X  <- model.matrix(delete.response(terms(m)), d, xlev = m$xlevels)
    if (!tn %in% colnames(X)) return(NULL)
    X1 <- X; X0 <- X
    X1[, tn] <- 1; X0[, tn] <- 0
    keep <- names(b)[!is.na(b)]
    eta1 <- X1[, keep] %*% b[keep]; eta0 <- X0[, keep] %*% b[keep]
    ame <- mean(plogis(eta1) - plogis(eta0))
    g <- colMeans((dlogis(eta1)[, 1] * X1[, keep]) - (dlogis(eta0)[, 1] * X0[, keep]))
    se <- sqrt(as.numeric(t(g) %*% V[keep, keep] %*% g))
    tibble(ame = ame, lo = ame - 1.96 * se, hi = ame + 1.96 * se, n = nrow(d))
  }
  T2 <- FGB %>% mutate(
    y_open = ifelse(access_fit == "Indeterminate", NA,
                    as.integer(access_route %in% c("Direct tenant/broad pathway",
                                                   "Controller/collective pathway"))),
    renter_hi = as.integer(renter_pct >= 55), bldgI = as.integer(m_greenroof == 1 | m_facade == 1),
    y_tech = ifelse(is.na(requirement_match), NA, as.integer(requirement_match >= .75)),
    demand_hi = as.integer(tech_demand == "High (building-integrated)"),
    multi_dept = as.integer(delivery_arch %in% c("Multi-department + partners", "Partnered delivery")),
    y_nopre = as.integer(prefinancing_required == 0),
    targeted = as.integer(equity_targeted == 1 | fin_scope == 1),
    y_post = as.integer(st_support == 1),
    maint_hi = as.integer(maint_demand == "High"),
    recur = as.integer(funding_horizon == "Recurring annual"),
    y_target = as.integer(spatial_target %in% c("Watershed/sewershed", "Priority zones",
                                                "Equity/vulnerability zones")),
    haz_any = as.integer(hx_flood == 1 | hx_coastal == 1 | hx_heat == 1 | hx_drought == 1),
    dens_hi = as.integer(density > stats::median(density, na.rm = TRUE)),
    pop_c = as.numeric(scale(log10(pmax(pop, 1e3)))),
    region_mod = droplevels(factor(region_mod)))
  tests <- list(
    list(lab = "Hazard exposure x density -> spatial targeting (D1)",
         f = y_target ~ haz_any * dens_hi + region_mod + pop_c, mod = "haz_any:dens_hi"),
    list(lab = "Renter share x building-integrated portfolio -> route beyond owners (D2)",
         f = y_open ~ renter_hi * bldgI + region_mod + pop_c, mod = "renter_hi:bldgI"),
    list(lab = "Technical demand x delivery architecture -> requirements met (D3a)",
         f = y_tech ~ demand_hi * multi_dept + region_mod + pop_c, mod = "demand_hi:multi_dept"),
    list(lab = "Constrained target group x cost -> payment without pre-financing (D3b)",
         f = y_nopre ~ targeted + region_mod + pop_c, mod = "targeted", note_n = sum(FGB$fin_scope == 1, na.rm = TRUE)),
    list(lab = "Maintenance demand x funding horizon -> post-installation support (D4a)",
         f = y_post ~ maint_hi * recur + region_mod + pop_c, mod = "maint_hi:recur"))
  ame_tab <- purrr::map_dfr(tests, function(tt) {
    r <- tryCatch(ame_of(T2, tt$f, tt$mod, "country_mod"), error = function(e) NULL)
    ## A figure must not print a placeholder for a number it can compute: where a
    ## test carries no note_n, fall back to the model frame's own row count and say
    ## which n is reported.
    if (is.null(r)) tibble(lab = tt$lab, ame = NA, lo = NA, hi = NA, n = NA,
                           status = if (is.null(tt$note_n))
                                      sprintf("Not estimable (model frame n = %d)", nrow(T2))
                                    else
                                      sprintf("Not estimable at the fit test's n = %d", tt$note_n))
    else r %>% mutate(lab = tt$lab, status = "estimated")
  })
  save_tab(ame_tab, "14_b2_context_adaptation_ames")
  p_b2c <- ame_tab %>%
    mutate(lab = factor(str_wrap(lab, 48), levels = rev(str_wrap(sapply(tests, `[[`, "lab"), 48)))) %>%
    ggplot(aes(ame, lab)) +
    geom_vline(xintercept = 0, linetype = "22", colour = "grey45") +
    geom_errorbarh(aes(xmin = lo, xmax = hi), height = .16, colour = "grey40", na.rm = TRUE) +
    geom_point(size = 2.6, colour = PAL$deep, na.rm = TRUE) +
    geom_text(aes(x = 0, label = ifelse(is.na(ame), status, "")), size = 2.2,
              colour = "grey35", fontface = "italic", na.rm = TRUE) +
    geom_text(aes(label = ifelse(is.na(ame), "", sprintf("  n=%d", n))),
              hjust = -.35, vjust = -1, size = 1.9, colour = "grey40", na.rm = TRUE) +
    scale_x_continuous(labels = function(z) sprintf("%+.0f pp", 100 * z)) +
    labs(title = "c. The five pre-registered context-adaptation tests, on the probability scale",
         subtitle = WRAP("Average marginal effect of the context condition (or its interaction with design) on the provision it should trigger; country-clustered 95% intervals. None of the estimable interactions survives BH correction: design does not systematically adapt where the demand is greatest."),
         x = "Adjusted probability difference", y = NULL) +
    theme_nbs(7.6)

  
## figS13_context_access: the implementation context (A4b, built in 14a) joined with
## the access divide, the descriptive foundation for D2. The frame counts and the
## adaptation tests are figS04_access_supplements.
fig5 <- (p_a4b | p_b2b) + plot_layout(widths = c(1.35, 1)) +
  plot_annotation(title = "Figure S13. What each context faces, and the access divide renter tenure creates (descriptive foundation for D2)",
                  theme = TITLE())
## Both panels are descriptive foundations for D2: the hazard profile per context is
## restated in fig04_measures, and the renter-share gradient is the unadjusted form
## of the adjusted model.
save_fig(fig5, "figS13_context_access", 17, 8.5)
## figS04_access_supplements holds the frame counts, the owner-restriction map and
## the pre-registered adaptation tests.
figS4 <- (p_a4a | p_b2a) / p_b2c + plot_layout(heights = c(1, 1.05)) +
  plot_annotation(title = "Figure S4. The implementation-context frame: cell counts, owner restriction, and the pre-registered adaptation tests",
                  theme = TITLE())
save_fig(figS4, "figS04_access_supplements", 16, 13.5)

# =============================================================================
# B3 | REGIONS AND COUNTRIES -- ALL UNITS
# =============================================================================
## All seven framework components, using the same verdicts as the fit layer and the
## flow figures. Regions appear once and the seven components sit side by side as
## narrow columns, so a row reads as a regional fit profile.
dom7 <- tribble(
  ~key,   ~lab,
  "d1",   "D1\nEcological-\nfunctional",
  ## D2 is titled by what it tests, tenure band and route authority. "Spatial"
  ## means only the unscored targeting variable (B-7/G-4), so it is not used here.
  "d2",   "D2\nTenure &\nauthority",
  "d3a",  "D3a\nTechnical\nenablement",
  "d3b",  "D3b\nFinancial\naccessibility",
  "d3c",  "D3c\nAdministrative\naccess",
  "d4a",  "D4a\nMaintenance\nsupport",
  "d4b",  "D4b\nMonitoring\nand review")
## ONE THRESHOLD ACROSS THE PANELS. A seven-domain comparison where some rows
## count "Documented fit OR Partial fit" and others documented fit only is not
## comparable, so every row reads the canonical DOCUMENTED FIT, matching the
## verdict figure and the reporting table.
reg_dat <- FGB %>% mutate(
  d1  = ifelse(fit_D1  == "Indeterminate", NA, as.integer(fit_D1  == "Documented fit")),
  d2  = ifelse(fit_D2  == "Indeterminate", NA, as.integer(fit_D2  == "Documented fit")),
  d3a = ifelse(fit_D3a %in% c("Indeterminate","Not applicable"), NA,
               as.integer(fit_D3a == "Documented fit")),
  d3b = ifelse(fit_D3b %in% c("Indeterminate","Not applicable"), NA,
               as.integer(fit_D3b == "Documented fit")),
  ## The canonical verdict, not admin_profile, the provision-counting construct,
  ## which gives a different rate the framework does not compute.
  d3c = ifelse(fit_D3c == "Indeterminate", NA,
               as.integer(fit_D3c == "Documented fit")),
  ## The same holds for D4a and D4b: provision flags (st_support, mon_indicators,
  ## f_review) would give rates that bypass the verdict, so both read the canonical
  ## verdict, and 16_verify.R asserts at source level that no figure derives a D4a
  ## or D4b signal from those constructs.
  d4a = ifelse(fit_D4a == "Indeterminate", NA,
               as.integer(fit_D4a == "Documented fit")),
  d4b = ifelse(fit_D4b == "Indeterminate", NA,
               as.integer(fit_D4b == "Documented fit")))

reg_sum <- purrr::map_dfr(dom7$key, function(k) {
  reg_dat %>% filter(!is.na(.data[[k]])) %>%
    group_by(region_mod) %>%
    summarise(prog = mean(.data[[k]]), n = n(), n_country = n_distinct(country),
              cstd = mean(tapply(.data[[k]], country, mean)), .groups = "drop") %>%
    mutate(key = k)
}) %>% left_join(dom7, by = "key") %>%
  mutate(lab = factor(lab, levels = dom7$lab))
save_tab(reg_sum, "14_b3_region_domains")

REG_N <- reg_sum %>% group_by(region_mod) %>%
  summarise(n_rec = max(n), n_ctry = max(n_country), .groups = "drop")
ref_n <- REG_N %>%
  transmute(region_mod, region_lab = sprintf("%s (%d rec, %d countries)", region_mod, n_rec, n_ctry))
REG_ORD <- reg_sum %>% filter(key == "d2") %>% arrange(prog) %>% pull(region_mod)
p_b3a <- reg_sum %>%
  left_join(ref_n, by = "region_mod") %>%
  mutate(region_lab = factor(region_lab,
                             levels = unique(region_lab[order(match(region_mod, REG_ORD))]))) %>%
  ggplot(aes(y = region_lab)) +
  geom_segment(aes(x = prog, xend = cstd, yend = region_lab), colour = "grey70", linewidth = .6) +
  geom_point(aes(x = prog, colour = "Programme-weighted"), size = 2.1) +
  geom_point(aes(x = cstd, colour = "Country-standardised"), size = 2.1) +
  facet_wrap(~ lab, nrow = 1) +
  scale_colour_manual(values = c("Programme-weighted" = PAL$blue,
                                 "Country-standardised" = PAL$teal), name = NULL) +
  scale_x_continuous(labels = percent_format(), limits = c(0, 1),
                     breaks = c(0, .5, 1)) +
  labs(title = "a. All seven fit components across every region",
       subtitle = WRAP("Fit or partial fit among evaluable records, the same verdicts as figure 6; region rows appear once and hold their order across all seven columns, so a row reads as a regional fit profile. The segment is the within-region country-composition effect."),
       x = "Share of evaluable records with documented or partial fit", y = NULL) +
  theme_nbs(7.6) + theme(legend.position = "bottom", panel.spacing.x = unit(4, "pt"))

## b: EVERY country on every component, empirical-Bayes shrunk toward the corpus
## mean, one fixed row order, all SEVEN components as narrow columns.
shrink7 <- purrr::map_dfr(dom7$key, function(k) {
  d <- reg_dat %>% filter(!is.na(.data[[k]]))
  cc <- d %>% group_by(country_mod, region_mod) %>%
    summarise(x = sum(.data[[k]]), n = n(), .groups = "drop")
  m0 <- mean(d[[k]]); v0 <- max(var(cc$x / cc$n) - mean((cc$x/cc$n)*(1-cc$x/cc$n)/cc$n), 1e-4)
  a0 <- m0 * (m0*(1-m0)/v0 - 1); b0 <- (1-m0) * (m0*(1-m0)/v0 - 1)
  cc %>% mutate(p_shrunk = (x + a0) / (n + a0 + b0),
                lo = qbeta(.025, x + a0, n - x + b0), hi = qbeta(.975, x + a0, n - x + b0),
                key = k)
}) %>% left_join(dom7, by = "key") %>%
  mutate(lab = factor(lab, levels = dom7$lab))
save_tab(shrink7, "14_b3_country_shrunk")

CTY_N <- shrink7 %>% group_by(country_mod, region_mod) %>%
  summarise(n_rec = max(n), .groups = "drop") %>%
  arrange(region_mod, desc(n_rec)) %>%
  mutate(clab = sprintf("%s (%d records)", country_mod, n_rec))
## CTY_N groups by country_mod and region_mod, so "Other (pooled)" has one label row
## per region it appears in; the join uses both keys, so the pooled category is
## drawn once per country-region cell.
p_b3b <- shrink7 %>%
  left_join(CTY_N %>% select(country_mod, region_mod, clab),
            by = c("country_mod", "region_mod")) %>%
  mutate(clab = factor(clab, levels = rev(CTY_N$clab)),
         pale = n < 5) %>%
  ggplot(aes(p_shrunk, clab, colour = region_mod, alpha = pale)) +
  geom_linerange(aes(xmin = lo, xmax = hi), linewidth = .45, colour = "grey78") +
  geom_point(size = 1.7) +
  geom_vline(data = shrink7 %>% group_by(lab) %>% summarise(m = weighted.mean(p_shrunk, n)),
             aes(xintercept = m), linetype = "22", colour = "grey45", linewidth = .3) +
  facet_wrap(~ lab, nrow = 1) +
  scale_colour_manual(values = PAL_REGION, name = NULL) +
  scale_alpha_manual(values = c(`TRUE` = .45, `FALSE` = 1), guide = "none") +
  scale_x_continuous(labels = percent_format(), limits = c(0, 1), breaks = c(0, .5, 1)) +
  labs(title = "b. Every country on every component, one fixed order",
       subtitle = WRAP("Empirical-Bayes shrinkage toward the corpus mean (dashed); 95% posterior intervals; under-five-record countries pale. Same verdict definitions as panel a."),
       x = "Shrunk share of evaluable records with documented or partial fit", y = NULL) +
  theme_nbs(7.4) + theme(legend.position = "bottom", panel.spacing.x = unit(4, "pt"))

fig_b3 <- p_b3a / p_b3b + plot_layout(heights = c(1, 1.6)) +
  plot_annotation(title = "Figure S14. The regional and national landscape, every unit shown (RQ2)",
                  theme = TITLE())
save_fig(fig_b3, "figS14_regions_countries", 16.5, 16)

# =============================================================================
# B4 | THE CITY LEVEL
#   a: ADJUSTED outcome surface over the implementation-context frame
#   b: matched city contrasts -- similar context, different architecture
#   c: the US multi-programme portfolios, explicitly caveated as exploratory
# =============================================================================
## a: adjusted predictions per frame cell (region + log population held at
## typical values; country-clustered CIs), replacing raw cell percentages
frame_dat <- FGB %>% filter(built_form != "Unknown", tenure_class != "Unknown") %>%
  mutate(open = ifelse(access_fit == "Indeterminate", NA,
                       as.integer(access_route %in% c("Direct tenant/broad pathway",
                                                      "Controller/collective pathway"))),
         req  = ifelse(is.na(requirement_match), NA, as.integer(requirement_match >= .75)),
         post = as.integer(st_support == 1),
         mon  = as.integer(mon_indicators == 1 | f_review == 1),
         pop_c = as.numeric(scale(log10(pmax(pop, 1e3)))),
         region_mod = droplevels(factor(region_mod)))
dom4 <- tribble(
  ~key, ~lab,
  "open",  "Route beyond owners: tenant or property-controller pathway (D2)",
  "req",   "Measure-specific technical requirements met (D3a)",
  "post",  "Post-installation maintenance support (D4a)",
  "mon",   "Monitoring, feedback or review documented (D4b)")
adj_cell <- purrr::map_dfr(dom4$key, function(k) {
  d <- frame_dat %>% filter(!is.na(.data[[k]])) %>%
    mutate(y = .data[[k]], built_form = droplevels(built_form),
           tenure_class = droplevels(tenure_class))
  m <- glm(y ~ built_form * tenure_class + region_mod + pop_c, data = d, family = binomial())
  V <- sandwich::vcovCL(m, cluster = d$country_mod)
  nd <- tidyr::crossing(built_form = levels(d$built_form),
                        tenure_class = levels(d$tenure_class)) %>%
    mutate(region_mod = factor(names(sort(table(d$region_mod), decreasing = TRUE))[1],
                               levels = levels(d$region_mod)), pop_c = 0)
  X <- model.matrix(delete.response(terms(m)), nd, xlev = m$xlevels)
  eta <- as.vector(X %*% coef(m)); se <- sqrt(rowSums((X %*% V) * X))
  nd %>% mutate(p = plogis(eta), lo = plogis(eta - 1.96 * se), hi = plogis(eta + 1.96 * se),
                key = k) %>%
    left_join(d %>% count(built_form, tenure_class), by = c("built_form", "tenure_class"))
}) %>% left_join(dom4, by = "key")
save_tab(adj_cell, "14_b4_adjusted_frame_outcomes")

p_b4a <- adj_cell %>%
  mutate(built_form = factor(built_form, levels = c("Dispersed", "Intermediate", "Compact / vertical"))) %>%
  ggplot(aes(tenure_class, built_form, fill = p)) +
  geom_tile(colour = "white", linewidth = .9) +
  geom_text(aes(label = sprintf("%s\n[%s-%s] n=%d", percent(p, 1), percent(lo, 1), percent(hi, 1), n)),
            size = 1.95, lineheight = .92, colour = PAL$ink) +
  facet_wrap(~ lab, ncol = 2) +
  scale_fill_seq("Adjusted probability", labels = percent_format(), limits = c(0, 1)) +
  labs(title = "a. Adjusted programme expectations across urban implementation contexts",
       ## The n printed here is the model frame, which drops records whose D2
       ## outcome is Indeterminate, so a cell can differ by a few from the
       ## descriptive panel; the subtitle says so.
       subtitle = WRAP("Model-based probabilities over the implementation-context frame (region and population held typical; country-clustered 95% intervals in brackets). A context-stratified programme result -- expectations for a context, not a determinate per-city verdict. n is the MODEL FRAME for each cell -- complete cases on the modelled outcome -- so it is one or two lower than the descriptive cell size where a record's verdict is Indeterminate."),
       x = "Tenure (Context)", y = "Built form (Context)") +
  theme_nbs(7.8)

## b: matched city contrasts. Within three context groups, the model-adjusted
## extremes on the route-beyond-owners outcome: similar context, different
## architecture. glm() drops rows with a missing predictor, so residuals are joined
## on the model's own row names, aligning each to its record; rows the model dropped
## get NA.
.fit_b2 <- tibble::tibble(.rn = names(stats::fitted(m_b2)),
                          .fitted = as.numeric(stats::fitted(m_b2)))
res_dat <- d2 %>% mutate(.rn = rownames(d2)) %>%
  left_join(.fit_b2, by = ".rn") %>%
  mutate(resid = route_open - .fitted) %>%
  select(-.rn, -.fitted)
used_cities <- character(0)
pick_pair <- function(df, grp_lab) {
  ## keyed on the city group, not the name, so same-named cities in different
  ## states are different cities
  df <- df %>% mutate(.ck = paste(country_mod, city_group)) %>%
    filter(!is.na(resid), !.ck %in% used_cities) %>% distinct(.ck, .keep_all = TRUE)
  if (nrow(df) < 2) return(NULL)
  bind_rows(df %>% slice_max(resid, n = 1, with_ties = FALSE) %>% mutate(side = "Opens a route its context predicts it would not"),
            df %>% slice_min(resid, n = 1, with_ties = FALSE) %>% mutate(side = "Stays owner-bound despite the same context")) %>%
    mutate(group = grp_lab)
}
add_pair <- function(df, grp_lab) {
  p <- pick_pair(df, grp_lab)
  if (!is.null(p)) used_cities <<- c(used_cities, p$.ck)
  p
}
pairs_df <- bind_rows(
  add_pair(res_dat %>% filter(built_form == "Compact / vertical", tenure_class == "Renter-majority"),
            "Compact, renter-majority cities"),
  add_pair(res_dat %>% filter(built_form == "Dispersed", tenure_class == "Owner-dominated"),
            "Dispersed, owner-dominated cities"),
  add_pair(res_dat %>% filter(hazard_family == "Floods/stormwater (incl. coastal)"),
            "Water-exposed cities"))
if (!is.null(pairs_df) && nrow(pairs_df)) {
  prof_dims <- tribble(
    ~dim, ~val,
    "Building-integrated measures", quote(m_greenroof == 1 | m_facade == 1),
    "Controller route (C-9/11/15)", quote(controller_incl == 1),
    "Direct tenant route (C-10)",   quote(el_tenant_direct == 1),
    "Standards or advice (C-5/E-13)", quote(r_standards == 1 | i_advice == 1),
    "No pre-financing (E-22)",      quote(prefinancing_required == 0),
    "Maintenance support (E-15..18)", quote(st_support == 1),
    "Indicators or review (F-1/F-3)", quote(mon_indicators == 1 | f_review == 1))
  pair_prof <- purrr::map_dfr(seq_len(nrow(prof_dims)), function(i)
    pairs_df %>% rowwise() %>%
      mutate(dim = prof_dims$dim[i],
             on = isTRUE(eval(prof_dims$val[[i]],
                              envir = as.list(cur_data_all())))) %>%
      ungroup() %>% select(group, side, city, country_mod, renter_pct, dim, on))
  save_tab(pair_prof, "14_b4_matched_city_pairs")
  p_b4b <- pair_prof %>%
    mutate(city_lab = sprintf("%s, %s\n%s", city, country_mod, str_wrap(side, 30)),
           dim = factor(dim, levels = prof_dims$dim)) %>%
    ggplot(aes(dim, city_lab)) +
    geom_point(aes(colour = on, shape = on), size = 3.6) +
    facet_grid(group ~ ., scales = "free_y", labeller = labeller(group = label_wrap_gen(22))) +
    scale_colour_manual(values = c(`TRUE` = PAL$fit, `FALSE` = "grey72"),
                        labels = c(`TRUE` = "provision documented", `FALSE` = "not documented"),
                        name = NULL) +
    scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1), guide = "none") +
    labs(title = "a. Matched contrasts: similar context, different architecture",
         subtitle = WRAP("Within each context group, the model-adjusted extremes on the route-beyond-owners outcome (largest positive and negative residuals from the B2 model). The question the pair poses: why do comparable contexts produce different implementation pathways?"),
         x = NULL, y = NULL) +
    theme_nbs(7.6) +
    theme(axis.text.x = element_text(angle = 28, hjust = 1), legend.position = "bottom",
          strip.text.y = element_text(angle = 0))
} else p_b4b <- plot_spacer()

## b: the genuine multi-programme portfolios, one row per programme plus a bold
## combined-portfolio row, so complementarity and duplication are visible programme
## by programme. Cities are the city groups of 02_context.R, and a portfolio needs
## two or more distinct programmes, so a city with one programme recorded per
## district (Chicago, Toronto, Warsaw) is not one.
multi <- FGB %>%
  group_by(country_mod, city_group) %>%
  mutate(n_in_city = n_distinct(prog_family),
         parent_city = { .m <- which(norm_city(city) == city_group[1])
                         if (length(.m)) city[.m[1]] else tools::toTitleCase(city_group[1]) }) %>%
  ungroup() %>% filter(n_in_city >= 2) %>%
  mutate(city = parent_city)
if (nrow(multi)) {
  dims_def <- tribble(
    ~dim, ~val,
    "Roof or facade measures",        quote(m_greenroof == 1 | m_facade == 1),
    "Ground or subsurface measures",  quote(m_raingard == 1 | m_depave == 1 | m_infiltr == 1),
    "Storage or trees",               quote(m_barrel == 1 | m_trees == 1),
    "Controller route",               quote(controller_incl == 1),
    "Direct tenant route",            quote(el_tenant_direct == 1),
    "Financial instrument",           quote(i_grant == 1 | i_taxreb == 1),
    "Standards or advice",            quote(r_standards == 1 | i_advice == 1),
    "Maintenance support",            quote(st_support == 1),
    "Monitoring or review",           quote(mon_indicators == 1 | f_review == 1))
  prog_cov <- purrr::map_dfr(seq_len(nrow(dims_def)), function(i)
    multi %>% mutate(dim = dims_def$dim[i],
                     covered = purrr::map_lgl(seq_len(n()), function(r)
                       isTRUE(eval(dims_def$val[[i]], envir = as.list(cur_data_all()[r, ]))))) %>%
      select(country_mod, city, programme, dim, covered))
  comb <- prog_cov %>% group_by(country_mod, city, dim) %>%
    summarise(covered = any(covered), .groups = "drop") %>%
    mutate(programme = "COMBINED PORTFOLIO")
  metrics <- comb %>% group_by(country_mod, city) %>%
    summarise(complementarity = mean(covered), .groups = "drop") %>%
    left_join(prog_cov %>% distinct(country_mod, city, programme) %>% count(country_mod, city, name = "n_prog"),
              by = c("country_mod", "city")) %>%
    left_join(prog_cov %>% group_by(country_mod, city, dim) %>%
                summarise(k = sum(covered), .groups = "drop") %>%
                group_by(country_mod, city) %>%
                summarise(dup = sum(pmax(k - 1, 0)) / pmax(sum(k), 1), .groups = "drop"),
              by = c("country_mod", "city"))
  save_tab(bind_rows(prog_cov, comb) %>% left_join(metrics, by = c("country_mod", "city")),
           "14_b4_city_portfolios_programme_level")
  plot_dat <- bind_rows(prog_cov, comb) %>%
    left_join(metrics, by = c("country_mod", "city")) %>%
    mutate(city_lab = sprintf("%s, %s -- %d programmes | complementarity %s | duplication %s",
                              city, country_mod, n_prog,
                              percent(complementarity, 1), percent(dup, 1)),
           prog_lab = str_wrap(ifelse(is.na(programme) | programme == "", "(unnamed programme)",
                                      as.character(programme)), 34),
           is_comb = programme == "COMBINED PORTFOLIO",
           dim = factor(dim, levels = dims_def$dim)) %>%
    group_by(city_lab) %>%
    mutate(prog_lab = factor(prog_lab, levels = c("COMBINED PORTFOLIO",
                                                  sort(setdiff(unique(prog_lab), "COMBINED PORTFOLIO"))))) %>%
    ungroup()
  p_b4c <- ggplot(plot_dat, aes(dim, fct_rev(prog_lab))) +
    geom_point(aes(colour = interaction(covered, is_comb), shape = covered), size = 2.9) +
    facet_grid(city_lab ~ ., scales = "free_y", space = "free_y",
               labeller = labeller(city_lab = label_wrap_gen(38))) +
    scale_colour_manual(values = c("TRUE.FALSE" = PAL$fit, "FALSE.FALSE" = "grey75",
                                   "TRUE.TRUE" = PAL$deep, "FALSE.TRUE" = "grey60"),
                        labels = c("TRUE.FALSE" = "programme provides it",
                                   "FALSE.FALSE" = "programme does not",
                                   "TRUE.TRUE" = "covered by the combined portfolio",
                                   "FALSE.TRUE" = "gap the whole portfolio leaves"),
                        name = NULL) +
    scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1), guide = "none") +
    labs(title = "a. Inside each multi-programme city: what every programme itself provides",
         subtitle = WRAP("One row per PROGRAMME, its combined-portfolio row in dark blue above it. Complementarity = share of listed needs the portfolio covers; duplication = share of programme-provisions repeating a need another programme already covers. A US-only, mostly-pairs subset after transparent sub-unit normalisation (Chicago Lawn -> Chicago) -- exploratory, never a universal city score."),
         x = NULL, y = NULL) +
    theme_nbs(7.2) +
    theme(axis.text.x = element_text(angle = 28, hjust = 1), legend.position = "bottom",
          strip.text.y = element_text(angle = 0, size = 5.4), legend.text = element_text(size = 5.8))
} else p_b4c <- plot_spacer()

## B4 is the city portfolio evidence; the context-level expectation surface (B4a)
## sits with the context-to-design synthesis in B6.
fig_b4 <- p_b4c +
  plot_annotation(title = "Figure S7. Inside multi-programme cities: what each programme provides, and what the portfolio still leaves open (RQ3)",
                  theme = TITLE())
save_fig(fig_b4, "figS07_city_portfolios", 15, 9)
if (!inherits(p_b4b, "spacer")) {
  figS1 <- p_b4b + plot_annotation(
    title = "Figure S8. Matched city contrasts: similar context, different architecture",
    subtitle = "Model-residual extremes within context groups -- selected cases for the Results text, not a population figure.",
    theme = TITLE())
  save_fig(figS1, "figS08_matched_city_pairs", 12.5, 9)
}

# =============================================================================
# B5 | PROGRAMME ARCHITECTURES: THE THREE-CLASS MACRO SOLUTION, ITS
#      GEOGRAPHY, AND ITS JUSTICE PROFILE
# The three-class solution carries the highest average silhouette among the eligible
# solutions and is the only one whose classes all clear the 0.75 bootstrap Jaccard
# convention, so the architecture claims rest on it; the finer partition is in Part
# C as exploratory.
# =============================================================================
## B5a: the design space itself, MCA coordinates with the macro types drawn on, so
## the reader sees how separated and how overlapping the types are before reading
## any profile.
mca_dat <- tibble(d1 = coords[, 1], d2 = coords[, 2],
                  type = droplevels(M$typology_macro[documented_enough]))
p_b5a <- ggplot(mca_dat, aes(d1, d2, colour = type)) +
  geom_hline(yintercept = 0, colour = "grey88", linewidth = .3) +
  geom_vline(xintercept = 0, colour = "grey88", linewidth = .3) +
  geom_point(size = .8, alpha = .55, stroke = 0) +
  stat_ellipse(level = .68, linewidth = .55) +
  scale_colour_manual(values = PAL_TYPE, name = NULL,
                      labels = function(z) ifelse(z %in% names(TYPE_DESC),
                                                  sprintf("%s: %s", z, TYPE_DESC[z]), z),
                      guide = guide_legend(override.aes = list(size = 2.6, alpha = 1), nrow = 3)) +
  labs(title = "a. The programme-design space",
       subtitle = sprintf("MCA on design primitives only, documented subset (n = %d); fit outputs are never clustered on. Ellipses are 68%% concentration contours -- the overlap is the honest picture: these are broad macro-types, not tight archetypes.",
                          nrow(mca_dat)),
       x = "Dimension 1", y = "Dimension 2") +
  theme_nbs(7.6) + theme(legend.position = "bottom", legend.text = element_text(size = 5.8))

## B5b profile: every block uses the categories the paper established, the four
## specific hazards/objectives, the three technical-demand tiers, all six instrument
## families, every procedure field and every post-installation field.
arch_items <- tribble(
  ~item, ~block, ~val,
  ## Environmental orientation: "Hazards addressed" means B-6, what the programme
  ## says it tackles, not hx_* (A-7ii, the city's hazard exposure) or obj_biodiv (a
  ## programme objective). The typology is a design typology, so it is described by
  ## what programmes address, and all four rows come from B-6. Exposure is shown as
  ## context elsewhere, labelled as exposure.
  "Floods",                         "D1 Hazards addressed", quote(haz_storm == 1 | haz_coastal == 1),
  "Heat",                           "D1 Hazards addressed", quote(haz_heat == 1),
  "Drought",                        "D1 Hazards addressed", quote(haz_drought == 1),
  "Biodiversity loss",              "D1 Hazards addressed", quote(haz_biodiv == 1),
  ## Intervention portfolio: the three technical-demand tiers used everywhere else
  "High demand (building-integrated)", "D1 Measure portfolio", quote(m_greenroof == 1 | m_facade == 1),
  "Medium demand (ground-modifying)",  "D1 Measure portfolio", quote(m_raingard == 1 | m_depave == 1 | m_infiltr == 1 | m_pond == 1),
  "Low demand (standardised)",         "D1 Measure portfolio", quote(m_barrel == 1 | m_disconn == 1 | m_planting == 1 | m_turf == 1 | m_trees == 1),
  ## Eligible actors: the full C-block set
  "Homeowners (C-8)",               "D2 Eligible actors", quote(el_home == 1),
  "Landlords (C-9)",                "D2 Eligible actors", quote(el_land == 1),
  "Tenants directly (C-10)",        "D2 Eligible actors", quote(el_tenant_direct == 1),
  "Co-ops or HOAs (C-11)",          "D2 Eligible actors", quote(el_coop == 1),
  "Social housing (C-15)",          "D2 Eligible actors", quote(el_socho == 1),
  "Informal groups (C-16)",         "D2 Eligible actors", quote(el_inform == 1),
  ## Support instruments: all six families, each under the D3 component it belongs
  ## to (D3a technical enablement, D3b financial accessibility, D3c administrative
  ## access), the paper's own three relational tests.
  "Capital grant or loan",          "D3b Financial accessibility", quote(i_grant == 1),
  "Tax or fee rebate",              "D3b Financial accessibility", quote(i_taxreb == 1),
  "Material or in-kind provision",  "D3b Financial accessibility", quote(i_inkind == 1 | x_freematerials == 1),
  "Technical advice or standards",  "D3a Technical enablement",    quote(i_advice == 1 | r_standards == 1),
  "Regulatory support",             "D3a Technical enablement",    quote(r_fasttrack == 1 | r_feewaiver == 1),
  "Behavioural recognition",        "D3b Financial accessibility", quote(i_reward == 1),
  ## Procedure: the full D block
  "Applicant guide (D-1)",          "D3c Administrative access", quote(p_guide >= 1),
  "Decision timeline (D-2)",        "D3c Administrative access", quote(p_timeline == 1),
  "Accessible forms (D-3)",         "D3c Administrative access", quote(p_forms >= 1),
  "Two or more channels (D-4)",     "D3c Administrative access", quote(n_channels >= 2),
  "Multilingual materials (D-5)",   "D3c Administrative access", quote(p_multiling == 1),
  "Co-design (D-6)",                "D3c Administrative access", quote(p_codesign == 1),
  ## Post-installation: responsibility, support, monitoring
  "Responsibility named (F-5)",     "D4a Maintenance support", quote(st_resp_named == 1),
  "Maintenance support (E-15..18)", "D4a Maintenance support", quote(st_support == 1),
  "Binding condition (E-17)",       "D4a Maintenance support", quote(s_condition == 1),
  "Indicators published (F-1/F-2)", "D4b Monitoring and review", quote(mon_indicators == 1),
  "Periodic review (F-3)",          "D4b Monitoring and review", quote(f_review == 1),
  "Feedback channel (F-4)",         "D4b Monitoring and review", quote(f_feedback == 1))

prof <- purrr::map_dfr(seq_len(nrow(arch_items)), function(i) {
  FGB %>% group_by(typology_macro) %>%
    summarise(p = mean(eval(arch_items$val[[i]], envir = pick(everything())), na.rm = TRUE),
              .groups = "drop") %>%
    mutate(item = arch_items$item[i], block = arch_items$block[i])
})
cls_n <- FGB %>% count(typology_macro)
prof <- prof %>% left_join(cls_n, by = "typology_macro") %>%
  mutate(cls = sprintf("%s\n(n=%d)", as.character(typology_macro), n),
         item = factor(item, levels = rev(arch_items$item)),
         block = factor(block, levels = unique(arch_items$block)))
save_tab(prof, "14_b5_macro_profiles")

p_b5b <- ggplot(prof, aes(cls, item, fill = p)) +
  geom_tile(colour = "white", linewidth = .5) +
  geom_text(aes(label = percent(p, 1)), size = 2) +
  facet_grid(block ~ ., scales = "free_y", space = "free_y",
             labeller = labeller(block = label_wrap_gen(13))) +
  scale_fill_seq("Share in type", labels = percent_format(), limits = c(0, 1)) +
  labs(title = "b. What distinguishes the types, on the paper's own categories",
       subtitle = WRAP("Blocks carry the same D1-D4 domain names and the same categories used from figure A2 onwards -- the four hazards (floods, heat, drought, biodiversity loss), the three technical-demand tiers, the six instrument families, every administrative and maintenance-support field -- so one vocabulary runs through the whole paper. Neutral Type labels: the profile IS the description."),
       x = NULL, y = NULL) +
  theme_nbs(6.9) + theme(strip.text.y = element_text(angle = 0))

## c: where each architecture is found (world + enlarged regions)
if (HAS("maps")) {
  geoB <- FGB %>%
    mutate(ckey = tolower(iconv(city, to = "ASCII//TRANSLIT")),
           cmapped = unname(cmap[country])) %>%
    left_join(wc, by = c("ckey" = "ckey", "cmapped" = "country.etc"),
              relationship = "many-to-one") %>%
    filter(!is.na(lat))
  mac_cols <- PAL_TYPE[levels(FGB$typology_macro)]
  cls_map <- function(xlim, ylim, ps = 1.2) ggplot() +
    geom_polygon(data = world, aes(long, lat, group = group),
                 fill = "grey94", colour = "white", linewidth = .1) +
    geom_point(data = geoB, aes(long, lat, colour = typology_macro), size = ps,
               alpha = .8, stroke = 0) +
    scale_colour_manual(values = mac_cols, name = NULL,
                        labels = function(z) ifelse(z %in% names(TYPE_DESC),
                                                    sprintf("%s: %s", z, TYPE_DESC[z]), z),
                        guide = guide_legend(override.aes = list(size = 3.2), nrow = 4)) +
    coord_fixed(1.32, xlim = xlim, ylim = ylim, expand = FALSE) +
    theme_nbs(8) +
    theme(axis.text = element_blank(), axis.title = element_blank(),
          panel.grid = element_blank(),
          panel.background = element_rect(fill = "white", colour = NA))
  ## Same treatment as the corpus map: zoom the four regions where the corpus
  ## concentrates. Other regions are not zoomed, since their box would degenerate to
  ## world scale. A percentile trim stops one outlying city inflating a box.
  ZOOM_REGIONS <- c("North America", "Western Europe", "Central/Eastern Europe", "East Asia")
  rb <- geoB %>% filter(region_mod %in% ZOOM_REGIONS) %>% group_by(region_mod) %>%
    summarise(x0 = stats::quantile(long, .01, names = FALSE),
              x1 = stats::quantile(long, .99, names = FALSE),
              y0 = stats::quantile(lat,  .01, names = FALSE),
              y1 = stats::quantile(lat,  .99, names = FALSE),
              n = n(), .groups = "drop") %>%
    mutate(region_mod = factor(region_mod, levels = ZOOM_REGIONS)) %>%
    filter(!is.na(region_mod)) %>% arrange(region_mod) %>%
    mutate(padx = pmax((x1 - x0) * .10, 2), pady = pmax((y1 - y0) * .10, 2),
           x0 = x0 - padx, x1 = x1 + padx, y0 = y0 - pady, y1 = y1 + pady,
           idx = row_number()) %>%
    ## EQUAL SQUARE INSETS (same rule as the corpus map): under coord_fixed(1.32) a
    ## panel renders square only when dlon = 1.32 * dlat.
    mutate(cx = (x0 + x1) / 2, cy = (y0 + y1) / 2,
           dlat = pmax(y1 - y0, (x1 - x0) / 1.32), dlon = 1.32 * dlat,
           x0 = cx - dlon / 2, x1 = cx + dlon / 2,
           y0 = cy - dlat / 2, y1 = cy + dlat / 2)
  ## No dashed locator boxes (same rule as the corpus map): a numbered chip at the
  ## region's centroid links each region to its inset, which repeats the number and
  ## carries its own outline.
  p_map_w <- cls_map(c(-165, 178), c(-56, 76)) +
    geom_label(data = rb, aes(x = cx, y = cy, label = idx), inherit.aes = FALSE,
               size = 2.3, fontface = "bold", colour = "white", fill = PAL$ink,
               label.r = unit(4, "pt"), label.padding = unit(1.5, "pt"),
               label.size = 0) +
    labs(title = "c. Where each type is found",
         subtitle = WRAP("The four regions holding the corpus are enlarged below; class x country Cramer's V is reported in the figure subtitle -- the geography is partly national programme tradition."))
  p_map_reg <- lapply(seq_len(nrow(rb)), function(i) {
    b <- rb[i, ]
    cls_map(c(b$x0, b$x1), c(b$y0, b$y1), ps = 1.6) + guides(colour = "none") +
      labs(title = sprintf("%d \u2014 %s", b$idx, b$region_mod)) +
      ## each inset carries its own outline
      theme(plot.title = element_text(size = 6.8, face = "bold", colour = PAL$ink,
                                      margin = margin(b = 2.5)),
            panel.border = element_rect(fill = NA, colour = PAL$ink, linewidth = .45),
            plot.margin = margin(2, 3, 2, 3))
  })
  p_b5c <- (p_map_w / patchwork::wrap_plots(p_map_reg, nrow = 1, widths = rep(1, nrow(rb)))) +
    plot_layout(heights = c(1.5, 1), guides = "collect") &
    theme(legend.position = "bottom", legend.text = element_text(size = 5.6))
} else p_b5c <- plot_spacer()

## c: architecture across the implementation-context frame. The RQ3 finding is that
## types do not adapt to context, so the panel shows composition per frame cell with
## the chi-square association.
arch_ctx <- FGB %>%
  filter(built_form != "Unknown", tenure_class != "Unknown",
         typology_macro != "Opacity group") %>%
  mutate(cell = paste(built_form, tenure_class, sep = "\n"))
## droplevels() is load-bearing: typology_macro is a factor, so filtering out
## "Opacity group" keeps an empty level, which would give table() a zero column and
## chisq.test a NaN p. The assert below guarantees no empty margin.
.actab <- table(droplevels(factor(arch_ctx$cell)),
                droplevels(factor(arch_ctx$typology_macro)))
stopifnot(all(dim(.actab) > 1), all(rowSums(.actab) > 0), all(colSums(.actab) > 0))
chi <- suppressWarnings(chisq.test(.actab, simulate.p.value = TRUE, B = 2000))
stopifnot(is.finite(chi$p.value))
save_tab(arch_ctx %>% count(cell, typology_macro), "14_b5_architecture_by_context")
p_b5d <- arch_ctx %>%
  count(cell, typology_macro) %>%
  group_by(cell) %>% mutate(p = n / sum(n), n_cell = sum(n)) %>% ungroup() %>%
  mutate(cell_lab = sprintf("%s (n=%d)", cell, n_cell)) %>%
  ggplot(aes(p, fct_rev(cell_lab), fill = typology_macro)) +
  geom_col(width = .72, colour = "white", linewidth = .25) +
  scale_fill_manual(values = PAL_TYPE, name = NULL,
                    labels = function(z) ifelse(z %in% names(TYPE_DESC),
                                                sprintf("%s: %s", z, TYPE_DESC[z]), z)) +
  scale_x_continuous(labels = percent_format(), expand = c(0, 0)) +
  labs(title = "d. Architecture composition across the implementation-context frame",
       subtitle = sprintf("The composition barely moves across contexts (chi-square simulated p = %.2f): types are structured by national programme tradition, not by the urban contexts they should answer to.", chi$p.value),
       x = "Share of the cell's classified programmes", y = NULL) +
  theme_nbs(7.4) + theme(legend.position = "bottom", legend.text = element_text(size = 5.8)) +
  guides(fill = guide_legend(nrow = 4))

## Justice provisions by architecture form a standalone supplementary figure. Figure
## 9 panel b is built after `just` (the panel a specification), further down,
## because it is asserted against it: both panels must list the same fourteen
## provisions.


val_tab <- utils::read.csv(file.path(CFG$out_tab, "08_typology_validation.csv"))
## Reading order: design space -> where the types are -> what distinguishes them, so
## the two spatial panels sit together and the profile table closes the figure.
fig_b5 <- ((p_b5a | p_b5c) + plot_layout(widths = c(1, 1.15))) / p_b5b
fig_b5 <- fig_b5 + plot_layout(heights = c(1.15, 1)) +
  plot_annotation(
    title = "Figure 8. Recurring macro-architecture types: profile, geography, and the missing contextual adaptation (RQ3)",
    ## The figure states its own stability, read from 08_bootstrap_jaccard.
    subtitle = sprintf("Type 1: relatively more tenant-open, direct provision. Type 2: grant-dominant, broader technical and post-installation provision. Type 3: grant-dominant, weaker post-installation provision. On the documented subset; opacity reported separately. Class x region Cramer's V = %.2f, class x country V = %.2f (both p < 0.001) -- the geography is partly national tradition. The k = 3 macro-partition carries the architecture claims: %d of %d classes clear the 0.75 bootstrap-Jaccard convention (range %.2f-%.2f); finer partitions (figure 13) are exploratory.",
                       val_tab$cramers_v[val_tab$test == "class x region"],
                       val_tab$cramers_v[val_tab$test == "class x country"],
                       { .jj <- utils::read.csv(file.path(CFG$out_tab, "08_bootstrap_jaccard.csv"))
                         sum(.jj$jaccard[.jj$k == 3] >= 0.75) },
                       { .jj <- utils::read.csv(file.path(CFG$out_tab, "08_bootstrap_jaccard.csv"))
                         sum(.jj$k == 3) },
                       { .jj <- utils::read.csv(file.path(CFG$out_tab, "08_bootstrap_jaccard.csv"))
                         min(.jj$jaccard[.jj$k == 3]) },
                       { .jj <- utils::read.csv(file.path(CFG$out_tab, "08_bootstrap_jaccard.csv"))
                         max(.jj$jaccard[.jj$k == 3]) }),
    theme = TITLE())
save_fig(fig_b5, "fig08_architectures", 18, 19)

# =============================================================================
# B6 | CONTEXT REQUIREMENT PROFILES ON THE FRAME
# =============================================================================
## Adjusted deviations: each requirement is modelled (region + log population,
## country-clustered), and each column's deviation is prediction-at-cell minus
## prediction-at-baseline, starred when the country-clustered CI excludes zero.
Rq <- FGB %>% mutate(
  tenant_route = ifelse(access_fit == "Indeterminate", NA_integer_,
                        as.integer(access_route %in% c("Direct tenant/broad pathway",
                                                       "Controller/collective pathway",
                                                       "Permission-dependent pathway"))),
  ## the canonical verdict, as for d3c above
  admin_ok   = ifelse(fit_D3c == "Indeterminate", NA_integer_,
                      as.integer(fit_D3c == "Documented fit")),
  monitor_ok = ifelse(fit_D4b %in% c("Indeterminate", "Not applicable"), NA_integer_,
                      as.integer(fit_D4b == "Documented fit")),
  ctrl_fit = as.integer(access_fit == "Documented fit"),
  eco_ok   = ifelse(eco_fit == "Indeterminate", NA_integer_, as.integer(eco_fit == "Documented fit")),
  req_ok   = ifelse(is.na(requirement_match), NA_integer_, as.integer(requirement_match >= .75)),
  post_ok  = ifelse(steward_fit == "Indeterminate", NA_integer_, as.integer(steward_fit == "Documented fit")),
  pop_c = as.numeric(scale(log10(pmax(pop, 1e3)))))

REQ_DEF <- tribble(
  ~var, ~requirement, ~block,
  "ctrl_fit",     "Property-controller pathway (D2)",              "Authority and spatial control",
  "tenant_route", "Tenant or collective route (D2)",               "Authority and spatial control",
  "req_ok",       "Measure-specific technical requirements met (D3a)",              "Physical and technical setting",
  "admin_ok",     "Administrative guidance (D3c)",                 "Physical and technical setting",
  "eco_ok",       "Hazard-responsive portfolio (D1)",              "Environmental demand",
  "post_ok",      "Maintenance responsibility and support (D4a)",  "Post-installation and learning",
  "monitor_ok",   "Monitoring, feedback and review (D4b)",         "Post-installation and learning")

cell_frame <- Rq %>% filter(built_form != "Unknown", tenure_class != "Unknown") %>%
  mutate(cellv = paste(built_form, tenure_class, sep = " x "))
## HAZARD COLUMNS ARE MULTI-RESPONSE EXPOSURES, not an exclusive family: a city
## documented for both flood and heat contributes to both columns, which is what an
## exposure overlay means, and every hazard including biodiversity loss is testable.
HAZ_COLS <- c("Flood or stormwater exposure" = "hx_flood",
              "Heat exposure"                = "hx_heat",
              "Drought or water scarcity"    = "hx_drought",
              "Biodiversity-loss objective"  = "haz_biodiv")
## The eight-record floor applies per requirement row, not per cell, since each row
## drops records with no coded value on its own variable. Tiles under the floor
## render as "insuff. evidence", and a column is dropped only when none of its rows
## is estimable (below).
MIN_CELL_N <- 8
col_defs <- bind_rows(
  cell_frame %>% distinct(cellv) %>% mutate(type = "Frame cell"),
  tibble(cellv = names(HAZ_COLS), type = "Hazard overlay"))

adj_dev <- purrr::map_dfr(seq_len(nrow(REQ_DEF)), function(i) {
  v <- REQ_DEF$var[i]
  d <- Rq %>% filter(!is.na(.data[[v]])) %>%
    mutate(y = .data[[v]], region_mod = droplevels(factor(region_mod)))
  base_p <- mean(d$y)
  purrr::map_dfr(seq_len(nrow(col_defs)), function(j) {
    cc <- col_defs$cellv[j]
    dd <- if (col_defs$type[j] == "Frame cell") {
      d %>% filter(built_form != "Unknown", tenure_class != "Unknown",
                   paste(built_form, tenure_class, sep = " x ") == cc) } else {
      d %>% filter(.data[[unname(HAZ_COLS[cc])]] == 1) }
    if (nrow(dd) < MIN_CELL_N) return(tibble(cellv = cc, type = col_defs$type[j],
                                    requirement = REQ_DEF$requirement[i],
                                    block = REQ_DEF$block[i],
                                    dev = NA_real_, sig = NA, n = nrow(dd), baseline = base_p))
    dm2 <- d %>% mutate(inc = as.integer(case_id %in% dd$case_id))
    ## The adjusted logit is unidentified only when the outcome does not vary inside
    ## the context cell; that is a genuine limit and stays an empty tile. A lopsided
    ## outcome is still estimable and is not diverted to an unadjusted fallback.
    if (length(unique(dm2$y[dm2$inc == 1L])) < 2) {
      return(tibble(cellv = cc, type = col_defs$type[j],
                    requirement = REQ_DEF$requirement[i], block = REQ_DEF$block[i],
                    dev = NA_real_, sig = NA, n = nrow(dd), baseline = base_p))
    }
    m <- glm(y ~ inc + region_mod + pop_c, data = dm2, family = binomial())
    V <- try(sandwich::vcovCL(m, cluster = dm2$country_mod), silent = TRUE)
    se <- if (inherits(V, "try-error")) summary(m)$coefficients["inc", 2] else sqrt(diag(V))["inc"]
    b <- coef(m)["inc"]
    ## Average marginal effect of context membership, probability scale. na.rm is
    ## load-bearing: a record with a missing covariate predicts NA, and glm already
    ## drops those rows, so the AME averages over the same complete cases.
    ame <- mean(plogis(predict(m, newdata = dm2 %>% mutate(inc = 1L), type = "link")), na.rm = TRUE) -
           mean(plogis(predict(m, newdata = dm2 %>% mutate(inc = 0L), type = "link")), na.rm = TRUE)
    tibble(cellv = cc, type = col_defs$type[j], requirement = REQ_DEF$requirement[i],
           block = REQ_DEF$block[i], dev = 100 * ame,
           sig = abs(b / se) > 1.96, n = nrow(dd), baseline = base_p)
  })
})
## Columns that cannot support every row are reported, not silently dropped.
.incomplete <- adj_dev %>% group_by(cellv, type) %>%
  summarise(n_na = sum(is.na(dev)), n_max = max(n), .groups = "drop") %>%
  filter(n_na > 0)
if (nrow(.incomplete)) {
  msg("Figure 10: %d column(s) cannot support every requirement row at the %d-record floor: %s",
      nrow(.incomplete), MIN_CELL_N,
      paste(sprintf("%s (largest row n=%d, %d rows under floor)",
                    .incomplete$cellv, .incomplete$n_max, .incomplete$n_na), collapse = "; "))
  adj_dev_all <- adj_dev
  save_tab(adj_dev_all, "14_b6_adjusted_requirement_deviation_all_columns")
  ## Keep any column with at least one estimable requirement row and let the
  ## remaining tiles render as "insuff. evidence"; drop only columns with none. The
  ## floor is enforced per tile and the under-floor count is reported above.
  .keepable <- .incomplete %>% filter(n_na < nrow(REQ_DEF))
  .dropped  <- .incomplete %>% filter(n_na >= nrow(REQ_DEF))
  if (nrow(.dropped)) {
    msg("Figure 10: dropped %d column(s) with NO estimable requirement row: %s",
        nrow(.dropped), paste(.dropped$cellv, collapse = "; "))
    adj_dev <- adj_dev %>% filter(!cellv %in% .dropped$cellv)
  }
  if (nrow(.keepable)) {
    msg("Figure 10: retained %d column(s) with partial coverage; under-floor tiles drawn as insufficient evidence",
        nrow(.keepable))
  }
}
stopifnot(nrow(adj_dev) > 0, dplyr::n_distinct(adj_dev$cellv) > 0)
save_tab(adj_dev, "14_b6_adjusted_requirement_deviation")

col_n <- adj_dev %>% group_by(cellv, type) %>% summarise(n = max(n), .groups = "drop") %>%
  mutate(col_lab = sprintf("%s (n=%d)", str_wrap(cellv, 18), n))
p_b6a <- adj_dev %>%
  left_join(col_n %>% select(cellv, col_lab), by = "cellv") %>%
  mutate(requirement = factor(requirement, levels = rev(REQ_DEF$requirement)),
         block = factor(block, levels = unique(REQ_DEF$block)),
         col_lab = factor(col_lab, levels = unique(col_n$col_lab[order(desc(col_n$type == "Frame cell"), col_n$cellv)]))) %>%
  ggplot(aes(col_lab, requirement, fill = dev)) +
  geom_tile(colour = "white", linewidth = .5) +
  geom_text(aes(label = ifelse(is.na(dev), "insuff.\nevidence",
                               sprintf("%+.0f%s", dev, ifelse(sig, "*", "")))), size = 2.1) +
  facet_grid(block ~ type, scales = "free", space = "free",
             labeller = labeller(block = label_wrap_gen(16))) +
  scale_fill_div("Adjusted percentage points\nfrom corpus baseline") +
  labs(title = "b. Adjusted context deviations, by requirement block",
       ## The under-floor tiles named in the subtitle are counted from adj_dev, so
       ## the sentence matches the tiles.
       subtitle = WRAP(sprintf("Average marginal effect of sitting in each context, adjusted for region and city size with country-clustered errors; * = 95%% interval excludes zero. Hazard columns are multi-response exposures (a city documented for flood and heat enters both), so they overlap by construction and are read independently of one another; the frame cells are mutually exclusive. %d of %d tiles carry an estimate; the remaining %d are drawn as 'insufficient evidence' because the requirement does not vary at all inside that context cell, which leaves the adjusted model unidentified. That is a limit of the corpus, drawn rather than hidden.",
               sum(!is.na(adj_dev$dev)), nrow(adj_dev), sum(is.na(adj_dev$dev)))),
       x = NULL, y = NULL) +
  theme_nbs(7.2) +
  theme(axis.text.x = element_text(angle = 32, hjust = 1, size = 5.5),
        strip.text.y = element_text(angle = 0))

## The final context-to-design diagnostic: short requirements with a symbol grammar
## (filled = essential; half = context-dependent; open = generally recommended). A
## normative synthesis, so a matrix rather than a flow. Rows are grouped context
## modules (tenure, built form, hazards, cross-cutting last); each cell holds one
## short requirement plus its evidence source: E = empirically indicated by the
## adjusted deviations above, F = required by the framework, E+F = both.
## =============================================================================
## FIGURE 12 | WHAT EACH CONTEXT MUST ADD -- a prescription, not a rate table.
##
## Each cell names the specific provisions a programme must carry because of the
## context it sits in. Each requirement comes from a chain already in the pipeline,
## printed in panel c:
##
##   HAZARD context  -> HAZ_FUNC gives the ecological functions that hazard needs
##                   -> FUNC_MEASURES gives the measures delivering those functions
##                   -> the requirement matrix (03b) states which technical
##                      provisions those measures require (P1 specification,
##                      P2 site assessment, P3 regulatory, P4 guidance,
##                      P5 establishment)
##                   -> so a heat-exposed city requires cooling and shading
##                      measures, and those measures require site assessment and
##                      specification.
##
##   TENURE context  -> renter-majority cities require an eligibility route that
##                      does not terminate at the owner-occupier (C-9/C-10/C-11/
##                      C-15), the comparison the D2 test makes.
##
##   BUILT FORM      -> compact/vertical cities require building-integrated
##                      measures (E-1/E-2), which the requirement matrix classes
##                      HIGH demand: specification, site assessment and permit
##                      support are all required.
##
##   UNIVERSAL       -> D3b, D3c, D4a and D4b requirements arise for every
##                      programme (anyone must be able to afford it, navigate it,
##                      maintain it and see it checked). They are not
##                      context-derived, but the size of the gap is, and it is
##                      shown with that stated.
##
## Each cell carries the action and its evidence: how many comparable programmes
## already do this, hence how much of a departure it is.
## =============================================================================

## ---- the three axes a city knows about itself -------------------------------
## CITY_GRP / CITY_CTX are defined here because figures 11 and 11b both read them.
## Land use joins the context axes: A-5 carries the coded land-use classes
## (02_context.R), and a class is included only if it holds enough records to state
## a rate, under the same eight-record floor.
CITY_GRP <- c(tenure = "Who owns the housing", built = "How the city is built",
              landuse = "What the land is used for", hazard = "Which hazard it faces")
.lu_ok <- Rq %>%
  select(dplyr::any_of(c("lu_highrise","lu_mixed","lu_lowrise","lu_industrial","lu_other"))) %>%
  summarise(dplyr::across(dplyr::everything(), ~ sum(.x == 1, na.rm = TRUE)))
LU_MAP <- c(lu_highrise = "High-rise residential", lu_mixed = "Mixed-use",
            lu_lowrise = "Low-rise residential", lu_industrial = "Industrial / peri-urban",
            lu_other = "Other documented form")
## "Other [specify]" is excluded as a context: it is A-5's free-text residual,
## ranging from commercial or institutional use to mobile homes and vacant lots, so
## it names no shared implementation condition. The four defined classes are the
## contexts; the residual appears in the descriptive figure only.
.lu_pool <- setdiff(names(LU_MAP), "lu_other")
LU_KEEP <- .lu_pool[.lu_pool %in% names(.lu_ok) &
                    unlist(.lu_ok[1, .lu_pool[.lu_pool %in% names(.lu_ok)]]) >= 8]
CITY_CTX <- bind_rows(
  Rq %>% filter(tenure_class != "Unknown") %>% distinct(ctx = as.character(tenure_class)) %>%
    mutate(grp = CITY_GRP[["tenure"]]),
  Rq %>% filter(built_form != "Unknown") %>% distinct(ctx = as.character(built_form)) %>%
    mutate(grp = CITY_GRP[["built"]]),
  tibble(ctx = unname(LU_MAP[LU_KEEP]), grp = CITY_GRP[["landuse"]]),
  tibble(ctx = names(HAZ_COLS), grp = CITY_GRP[["hazard"]]))

## ---- the provision vocabulary: every named provision, with its codebook ref ----
PROV <- tribble(
  ~var,               ~prov,                                        ~comp,
  "el_tenant_direct", "Let tenants apply in their own right (C-10)",  "D2",
  "el_tenant_cond",   "Tenant route with owner consent (C-10)",       "D2",
  "el_land",          "Admit landlords / property owners (C-9)",      "D2",
  "el_coop",          "Admit co-ops and HOAs (C-11)",                 "D2",
  "el_socho",         "Admit social-housing providers (C-15)",        "D2",
  "spec_element",     "Publish measure specifications (P1)",          "D3a",
  "adv_element",      "Offer site assessment or design advice (P2)",  "D3a",
  "reg_element",      "Handle the permit route (P3)",                 "D3a",
  "guid_element",     "Publish installation guidance (P4)",           "D3a",
  "est_element",      "Support establishment / first season (P5)",     "D3a",
  "i_inkind",         "Supply the measure in kind (E-11)",            "D3b",
  "i_discount",       "Discount at point of sale (E-11)",             "D3b",
  "p_timeline",       "State the decision timeline (D-2)",            "D3c",
  "p_forms",          "Provide accessible application forms (D-3)",   "D3c",
  "p_multiling",      "Publish in more than one language (D-5)",      "D3c",
  "p_housetype",      "Guidance by housing type (D-8)",               "D3c",
  "r_feewaiver",      "Waive the permit fee (C-7)",                   "D3c",
  "s_maintgrant",     "Fund maintenance (E-15)",                      "D4a",
  "s_sitevisit",      "Offer a maintenance site visit (E-18)",        "D4a",
  "s_helpdesk",       "Run a maintenance helpdesk (E-18)",            "D4a",
  "s_reminders",      "Send inspection reminders (E-18)",             "D4a",
  "f_me_published",   "Publish outcome indicators (F-1/F-2)",         "D4b",
  "f_review",         "Review the programme periodically (F-3)",      "D4b")
PROV <- PROV %>% filter(var %in% names(Rq))

## ---- derive, per hazard, the technical provisions its measures require ---------
## Use the in-memory matrix built in 03b, the object the pipeline scored on, not a
## re-read of its export.
REQM <- REQUIREMENT_MATRIX
P_TO_VAR <- c(P1_specification = "spec_element", P2_site_assessment = "adv_element",
              P3_regulatory = "reg_element", P4_guidance = "guid_element",
              P5_establishment = "est_element")
haz_required <- function(hz) {
  fns  <- HAZ_FUNC[[hz]]
  meas <- unique(unlist(FUNC_MEASURES[fns]))
  rows <- REQM %>% filter(measure_var %in% meas)
  out <- purrr::imap_chr(P_TO_VAR, function(v, p) {
    if (!p %in% names(rows)) return(NA_character_)
    if (any(rows[[p]] == "required")) v else NA_character_
  })
  unname(out[!is.na(out)])
}
HAZ_LAB_SHORT <- c(`Flood or stormwater exposure` = "Floods", `Heat exposure` = "Heat",
                   `Drought or water scarcity` = "Drought",
                   `Biodiversity-loss objective` = "Biodiversity loss")

## ---- the requirement set for each context, with WHY -----------------------------
UNIVERSAL <- c("i_inkind", "i_discount", "p_timeline", "p_forms",
               "s_maintgrant", "s_sitevisit", "f_me_published", "f_review")
ctx_requires <- function(cc, gg) {
  if (gg == CITY_GRP[["hazard"]]) {
    hz <- unname(HAZ_LAB_SHORT[cc])
    tech <- haz_required(hz)
    fns <- paste(tolower(HAZ_FUNC[[hz]]), collapse = " and ")
    list(vars = c(tech, UNIVERSAL),
         why = setNames(c(rep(sprintf("%s requires %s measures, and those measures require it (requirement matrix)", cc, fns),
                              length(tech)),
                          rep("Required of every programme, whatever the context", length(UNIVERSAL))),
                        c(tech, UNIVERSAL)))
  } else if (gg == CITY_GRP[["tenure"]]) {
    rt <- if (cc == "Renter-majority") c("el_tenant_direct","el_tenant_cond","el_land","el_coop","el_socho")
          else if (cc == "Mixed tenure") c("el_tenant_cond","el_land","el_coop")
          else c("el_land","el_coop")
    rt <- intersect(rt, PROV$var)
    list(vars = c(rt, UNIVERSAL),
         why = setNames(c(rep(sprintf("%s: most residents are not owner-occupiers, so the route must reach past them (D2)", cc),
                              length(rt)),
                          rep("Required of every programme, whatever the context", length(UNIVERSAL))),
                        c(rt, UNIVERSAL)))
  } else if (gg == CITY_GRP[["landuse"]]) {
    ## WHAT LAND USE REQUIRES. Land use says what the parcels are for, which decides
    ## who controls them and what can be installed. The requirement in each class is
    ## derived from the framework's own chain, not from the observed rates, so the
    ## panel stays prescriptive.
    lu_req <- switch(cc,
      "High-rise residential" = list(
        v = c("el_coop","el_land","el_socho","spec_element","adv_element"),
        why = "High-rise stock: the resident almost never controls the surface, so the route must reach the building's controller, and roof or facade work carries HIGH technical demand"),
      ## p_forms and p_timeline are in UNIVERSAL and are not repeated here; the
      ## dedupe below guards against a var listed twice.
      "Mixed-use" = list(
        v = c("el_land","el_coop"),
        why = "Mixed-use parcels put commercial and residential owners in the same programme, so eligibility must admit non-residential property actors and the procedure must be legible to both"),
      "Low-rise residential" = list(
        v = c("guid_element","est_element","el_tenant_cond"),
        why = "Low-rise residential is where standardised ground-level measures sit: guidance and establishment support decide whether they survive, and renting households still need a route"),
      "Industrial / peri-urban" = list(
        v = c("el_land","spec_element","reg_element"),
        why = "Industrial and peri-urban parcels are owner-controlled and larger, so the requirement is technical specification and permitting rather than household outreach"),
      list(v = character(0), why = "No context-specific requirement derived for this class"))
    lv <- setdiff(intersect(lu_req$v, PROV$var), UNIVERSAL)
    list(vars = c(lv, UNIVERSAL),
         why = setNames(c(rep(lu_req$why, length(lv)),
                          rep("Required of every programme, whatever the context", length(UNIVERSAL))),
                        c(lv, UNIVERSAL)))
  } else {
    tech <- if (cc == "Compact / vertical") c("spec_element","adv_element","reg_element","guid_element","est_element")
            else if (cc == "Intermediate")  c("spec_element","adv_element","guid_element","est_element")
            else                            c("guid_element","est_element")
    tech <- intersect(tech, PROV$var)
    lab <- if (cc == "Compact / vertical")
             "Compact/vertical form pushes measures onto roofs and walls: HIGH technical demand, so this is required not optional"
           else if (cc == "Intermediate")
             "Mixed building stock spans demand classes, so the ground-modifying requirements apply"
           else "Dispersed form allows standardised ground-level measures: guidance and establishment still required"
    list(vars = c(tech, UNIVERSAL),
         why = setNames(c(rep(lab, length(tech)),
                          rep("Required of every programme, whatever the context", length(UNIVERSAL))),
                        c(tech, UNIVERSAL)))
  }
}

## ---- assemble: requirement x observed provision = the prescription --------------
## ONE CONTEXT FILTER, used by every loop over CITY_CTX, so a new axis is added in
## one place.
ctx_rows <- function(cc, gg) {
  if (gg == CITY_GRP[["built"]])   return(Rq %>% filter(as.character(built_form) == cc))
  if (gg == CITY_GRP[["tenure"]])  return(Rq %>% filter(as.character(tenure_class) == cc))
  if (gg == CITY_GRP[["landuse"]]) {
    ## A-5 is multi-select, so a record can sit in more than one land-use context,
    ## exactly as it can document more than one hazard.
    .v <- names(LU_MAP)[match(cc, unname(LU_MAP))]
    if (is.na(.v) || !.v %in% names(Rq))
      stop(sprintf("land-use context '%s' has no flag column in Rq", cc))
    return(Rq %>% filter(.data[[.v]] == 1))
  }
  if (gg == CITY_GRP[["hazard"]]) {
    .h <- unname(HAZ_COLS[cc])
    if (is.na(.h)) stop(sprintf("context '%s' is not a documented hazard", cc))
    return(Rq %>% filter(.data[[.h]] == 1))
  }
  stop(sprintf("context group '%s' has no filter branch (context '%s')", gg, cc))
}

ctx_rx <- function(cc, gg) {
  d <- ctx_rows(cc, gg)
  req <- ctx_requires(cc, gg)
  purrr::map_dfr(req$vars, function(v) {
    if (!v %in% names(d)) return(tibble())
    x <- d[[v]]; x <- x[!is.na(x)]
    tibble(ctx = cc, grp = gg, n_ctx = nrow(d), var = v,
           prov = PROV$prov[match(v, PROV$var)], comp = PROV$comp[match(v, PROV$var)],
           why = req$why[[v]],
           rate = if (length(x)) 100 * mean(x == 1) else NA_real_)
  })
}
RX <- purrr::map2_dfr(CITY_CTX$ctx, CITY_CTX$grp, ctx_rx) %>% filter(!is.na(rate))
## Report the per-context provision count before completion, so a ragged axis shows
## as data rather than only as a failed check.
.rxdiag <- RX %>% count(grp, ctx, name = "n_prov")
msg("Figure 11 requirement rows per context: %s",
    paste(sprintf("%s/%s=%d", substr(.rxdiag$grp, 1, 8), substr(.rxdiag$ctx, 1, 12), .rxdiag$n_prov),
          collapse = "; "))

## COMPLETE THE GRID WITHIN EACH AXIS. Requirements differ between contexts on the
## same axis (a renter-majority city requires more eligibility routes than an
## owner-dominated one), so every axis carries the union of its contexts'
## requirements, and a provision a context does not require is an explicit cell
## ("not required in this context") rather than a hole. Every column then carries
## the same rows, which the reconciliation check relies on.
RX <- RX %>% tidyr::complete(tidyr::nesting(grp, ctx, n_ctx),
                             tidyr::nesting(var, prov, comp)) %>%
  filter(!is.na(grp)) %>%
  group_by(grp) %>% filter(var %in% var[!is.na(rate)]) %>% ungroup() %>%
  mutate(
    ## THE ACTION, which is the point of the figure. A provision a context REQUIRES
    ## and almost no comparable programme carries is a build instruction; one most
    ## already carry is a verification step.
    action = case_when(
      is.na(rate) ~ "NOT REQUIRED in this context",
      rate <  10  ~ "BUILD FROM SCRATCH -- essentially no comparable programme does this",
      rate <  35  ~ "ADD IT -- a small minority do this, so expect no template",
      rate <  65  ~ "ADD IT -- roughly half do this, templates exist",
      rate <  90  ~ "CHECK YOU HAVE IT -- most comparable programmes do",
      TRUE        ~ "STANDARD -- nearly every comparable programme does this"),
    action = factor(action, levels = c(
      "BUILD FROM SCRATCH -- essentially no comparable programme does this",
      "ADD IT -- a small minority do this, so expect no template",
      "ADD IT -- roughly half do this, templates exist",
      "CHECK YOU HAVE IT -- most comparable programmes do",
      "STANDARD -- nearly every comparable programme does this",
      "NOT REQUIRED in this context")),
    cell_lab = ifelse(is.na(rate), "\u2014", sprintf("%.0f%%", rate)),
    grp = factor(grp, levels = unname(CITY_GRP)),
    ctx_lab = sprintf("%s (%d)", ctx, n_ctx))
save_tab(RX, "14_b6_city_prescriptions")
msg("Figure 11: %d contexts x %d provisions = %d cells (%d requirements, %d not-required); %d BUILD-FROM-SCRATCH",
    n_distinct(RX$ctx), n_distinct(RX$var), nrow(RX), sum(!is.na(RX$rate)), sum(is.na(RX$rate)),
    sum(grepl("^BUILD", as.character(RX$action))))

## PANEL A: the prescription sheet as three blocks, one per context axis, each
## carrying only the rows it requires (eligibility routes arise from tenure only,
## technical rows from built form and hazard), so every visible cell holds a value.
ACT_COL2 <- c("BUILD FROM SCRATCH -- essentially no comparable programme does this" = "#67001f",
              "ADD IT -- a small minority do this, so expect no template"           = "#c0392b",
              "ADD IT -- roughly half do this, templates exist"                     = "#f19c79",
              "CHECK YOU HAVE IT -- most comparable programmes do"                  = "#a7c5de",
              "STANDARD -- nearly every comparable programme does this"                         = "#dfe8ef",
              "NOT REQUIRED in this context"                                        = "#f4f4f2")
rx_block <- function(gg) {
  d <- RX %>% filter(grp == gg)
  ord <- d %>% distinct(comp, prov) %>% arrange(comp, prov)
  d <- d %>% mutate(prov = factor(prov, levels = rev(ord$prov)))
  ggplot(d, aes(ctx_lab, prov, fill = action)) +
    geom_tile(colour = "white", linewidth = .7) +
    geom_text(aes(label = cell_lab, colour = !is.na(rate) & rate < 35),
              size = 2.2, show.legend = FALSE) +
    facet_grid(comp ~ ., scales = "free_y", space = "free_y") +
    scale_fill_manual(values = ACT_COL2, name = NULL, drop = FALSE) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey35")) +
    labs(title = gg, x = NULL, y = NULL) +
    theme_nbs(7.4) +
    theme(plot.title = element_text(size = 8.2, face = "bold", colour = PAL$ink),
          axis.text.x = element_text(size = 6.3, angle = 26, hjust = 1),
          axis.text.y = element_text(size = 6.3),
          strip.text.y = element_text(angle = 0, size = 6.6, face = "bold"),
          panel.grid = element_blank(), legend.position = "bottom",
          legend.text = element_text(size = 6.2), legend.key.size = unit(8, "pt")) +
    guides(fill = guide_legend(nrow = 3, reverse = TRUE))
}
p_rx <- (rx_block(CITY_GRP[["tenure"]]) | rx_block(CITY_GRP[["built"]]) |
         rx_block(CITY_GRP[["landuse"]]) | rx_block(CITY_GRP[["hazard"]])) +
  plot_layout(widths = c(1, 1, 1.15, 1.3), guides = "collect") &
  theme(legend.position = "bottom")

## PANEL B: the two provisions DISTINCTIVELY weak in this context.
RX_BASE <- RX %>% filter(!is.na(rate)) %>% group_by(var) %>%
  summarise(xbase = mean(rate), .groups = "drop")
BRIEF <- RX %>% filter(!is.na(rate)) %>% left_join(RX_BASE, by = "var") %>%
  mutate(dev = rate - xbase) %>%
  group_by(grp, ctx, ctx_lab) %>% arrange(dev, .by_group = TRUE) %>% slice_head(n = 2) %>%
  summarise(brief = paste(sprintf("%s  %+.0f pts (%.0f%% here)", prov, dev, rate),
                          collapse = "   \u00b7   "), .groups = "drop") %>%
  mutate(ctx_lab = factor(ctx_lab, levels = rev(unique(RX$ctx_lab[order(RX$grp, RX$ctx)]))))
p_brief <- ggplot(BRIEF, aes(y = ctx_lab)) +
  geom_tile(aes(x = 0, fill = grp), width = .055, height = .8, show.legend = FALSE) +
  geom_text(aes(x = .045, label = brief), hjust = 0, size = 2.35, colour = PAL$ink) +
  ## Derived from CITY_GRP, one colour per group in CITY_GRP's order, so adding an
  ## axis needs no change here.
  scale_fill_manual(values = setNames(
    c("#2b6cb0", "#c05621", "#6b4c9a", "#2f855a")[seq_along(CITY_GRP)],
    unname(CITY_GRP))) +
  coord_cartesian(xlim = c(-.01, 1.05), expand = FALSE) +
  labs(title = "b. What each context is missing that other contexts are not",
       subtitle = WRAP("Provisions rare EVERYWHERE tell a city nothing about its own situation, so this ranks by the gap between the context's rate and the across-context average for the same provision. A large negative gap is a shortfall specific to this context -- something programmes elsewhere manage and programmes here do not."),
       x = NULL, y = NULL) +
  theme_nbs(7.4) +
  theme(axis.text.y = element_text(size = 6.6, hjust = 1), axis.text.x = element_blank(),
        panel.grid = element_blank(), plot.margin = margin(4, 6, 4, 4))

## PANEL C: the derivation behind panel a.
CHAIN <- tribble(
  ~step, ~txt,
  "Hazard  \u2192 measures \u2192 technical provisions",
  "A documented hazard requires ecological functions (retention, cooling, shading, capture, habitat); each function is delivered by specific measures; the requirement matrix states which technical provisions those measures require. Heat requires cooling and shading, delivered by trees, green roofs and facades \u2014 which require specification and site assessment.",
  "Tenure \u2192 eligibility route",
  "Where most residents are not owner-occupiers, a route that stops at the owner-occupier cannot reach them. Renter-majority contexts therefore require tenant, landlord, co-op and social-housing routes (C-9/C-10/C-11/C-15). This is the D2 fit test.",
  "Built form \u2192 technical demand class",
  "Compact and vertical stock pushes measures onto roofs and walls. The requirement matrix classes those as HIGH demand: specification, site assessment and permit handling are required, not optional.",
  "Universal requirements",
  "Affordability, a navigable procedure, maintenance support and a persistence check arise for every programme. Not context-derived \u2014 but the size of each gap is, which is why they appear in every column.")
## CHAIN has one row per derivation (step + txt columns).
p_chain <- ggplot(CHAIN %>% mutate(y = rev(seq_len(n())))) +
  geom_text(aes(0, y + .30, label = step), hjust = 0, size = 2.5,
            fontface = "bold", colour = PAL$ink) +
  geom_text(aes(0, y + .10, label = stringr::str_wrap(txt, 92)), hjust = 0, vjust = 1,
            size = 2.05, colour = "grey25", lineheight = 1.06) +
  coord_cartesian(xlim = c(-.01, 1), ylim = c(.30, nrow(CHAIN) + .60), expand = FALSE) +
  labs(title = "c. Where each requirement comes from") +
  theme_void() +
  theme(plot.title = element_text(size = 8, face = "bold", colour = PAL$ink, margin = margin(b = 5)),
        plot.margin = margin(4, 6, 4, 4))

fig12 <- p_rx / (p_brief | p_chain) +
  plot_layout(heights = c(1.75, 1), widths = c(1, 1)) +
  plot_annotation(
    title = "Figure S15. What a citizen-led NbS programme must provide in each urban context",
    subtitle = WRAP(paste0("A prescription, not a description. A city identifies its context -- who owns its housing, how it is built, which hazard it faces -- and reads down the column to see the specific provisions its programme is REQUIRED to carry, each one derived from the framework's own requirement chain (panel c) rather than recommended. The colour states how far that requirement sits from current practice among the ", nrow(A), " coded programmes: dark red provisions have essentially no working template anywhere in the corpus, so a city adopting them is not catching up with peers but going ahead of them. That distinction is the study's contribution to scaling: it separates gaps a city can close by copying a comparable programme from gaps the field has not solved at all.")),
    theme = TITLE())
save_fig(fig12, "figS15_city_requirement_sheet", 18, 19)



p_b5d_s <- p_b5d + labs(title = "b. Architecture composition across the implementation-context frame")
fig_b6 <- p_b4a / p_b5d_s + plot_layout(heights = c(1, .9)) +
  plot_annotation(title = "Figure S6. Context expectations and the composition null behind figures 11-12 (RQ3)",
                  theme = TITLE())
save_fig(fig_b6, "figS06_context_requirements", 16, 15)

## ---- FIGURE 11: where context actually shifts design.
## 11a is the model-adjusted deviation and 11b the raw signed gap: the gap between a
## context's documented-fit rate and the corpus rate on the same component, built
## from the city sheet's own rates (CITY), so 11b and 12a are the same numbers,
## differenced against the baseline versus stated absolutely.
GAP_COMP <- tribble(
  ~var,      ~short,
  "fit_D1",  "Measures match\nthe hazard",
  "fit_D2",  "Route beyond\nthe owner",
  "fit_D3a", "Technical\nenablement",
  "fit_D3b", "Cost not fronted\nby resident",
  "fit_D3c", "Navigable\nprocedure",
  "fit_D4a", "Maintenance duty\n+ support",
  "fit_D4b", "Persistence\nchecked")
.fitrate <- function(d, v) {
  x <- as.character(d[[v]]); x <- x[!x %in% c("Indeterminate", "Not applicable")]
  if (!length(x)) NA_real_ else 100 * mean(x == "Documented fit")
}
CORP_BASE <- tibble(var = GAP_COMP$var,
                    base = vapply(GAP_COMP$var, function(v) .fitrate(Rq, v), numeric(1)))
GAPM <- purrr::map2_dfr(CITY_CTX$ctx, CITY_CTX$grp, function(cc, gg) {
  d <- ctx_rows(cc, gg)          # the shared filter, not a second copy
  tibble(ctx = cc, grp = gg, n_ctx = nrow(d), var = GAP_COMP$var, short = GAP_COMP$short,
         rate = vapply(GAP_COMP$var, function(v) .fitrate(d, v), numeric(1)))
}) %>% left_join(CORP_BASE, by = "var") %>%
  mutate(gap = rate - base, grp = factor(grp, levels = unname(CITY_GRP)),
         short = factor(short, levels = GAP_COMP$short),
         ctx_lab = sprintf("%s\n(%d programmes)", ctx, n_ctx))
stopifnot(all(!is.na(GAPM$gap)))
save_tab(GAPM %>% select(grp, ctx, n_ctx, var, short, rate, base, gap),
         "14_b6_context_gap_vs_corpus")

## =============================================================================
## FIGURE 13 | DISCUSSION SYNTHESIS
##
## Where figS15 prescribes, this figure carries no action word: it shows whether the
## level a city faces on each component is set field-wide or by its own context,
## measured on the contexts x components of 14_b6_context_gap_vs_corpus, and leaves
## the implication to the reader.
##
## Encoding: one row per component, ordered by corpus level. The grey bar and tick
## are the corpus level and each context is a point on the same row, so points
## clustering on the tick mean the context does not move the level and points
## fanning away mean it does. No colour carries a judgement.
## =============================================================================
## GAPM is the in-memory frame 14_b6_context_gap_vs_corpus is written from, and this
## figure reads it directly rather than a table written later in the pipeline.
stopifnot(exists("GAPM"), nrow(GAPM) > 0,
          all(c("ctx", "short", "rate", "base", "gap", "grp") %in% names(GAPM)))
GAPD <- GAPM

.dom_ord <- GAPD %>% group_by(short) %>%
  summarise(base = dplyr::first(base), spread = max(rate) - min(rate),
            mad = mean(abs(gap)), .groups = "drop") %>%
  arrange(base) %>%
  mutate(lab = gsub("\n", " ", short))
GAPD <- GAPD %>%
  mutate(lab = factor(gsub("\n", " ", short), levels = .dom_ord$lab),
         grp = factor(grp, levels = c("Who owns the housing", "How the city is built",
                                      "What the land is used for", "Which hazard it faces")))
.dl <- .dom_ord %>% mutate(lab = factor(lab, levels = .dom_ord$lab))

p_13a <- ggplot(GAPD, aes(rate, lab)) +
  geom_segment(data = .dl, aes(x = 0, xend = base, y = lab, yend = lab),
               colour = "grey89", linewidth = 3.2, inherit.aes = FALSE) +
  geom_point(aes(colour = grp), size = 1.9, alpha = .85,
             position = position_jitter(height = .15, width = 0, seed = 7)) +
  geom_point(data = .dl, aes(base, lab), shape = 124, size = 5.4,
             colour = PAL$ink, inherit.aes = FALSE) +
  geom_text(data = .dl, aes(base, lab, label = sprintf("%.0f%%", base)),
            vjust = -1.6, size = 2.3, colour = PAL$ink, inherit.aes = FALSE) +
  geom_text(data = .dl, aes(x = 102, y = lab,
                            label = sprintf("%.0f pts", spread)),
            hjust = 0, size = 2.2, colour = "grey40", fontface = "bold", inherit.aes = FALSE) +
  geom_text(data = .dl[which.max(.dl$spread), ], aes(x = 102, y = lab, label = "spread across contexts"),
            hjust = 0, vjust = -1.7, size = 2.0, colour = "grey55", inherit.aes = FALSE) +
  scale_x_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 122),
                     breaks = seq(0, 100, 25)) +
  scale_colour_manual(values = unname(PAL_REGION)[1:4], name = "Context dimension") +
  labs(title = "a. Six of the seven components sit at a level the field sets; one depends on the city",
       subtitle = WRAP(paste0(
         "Grey bar and tick: the corpus level for that component. Each point is one of the ",
         dplyr::n_distinct(GAPD$ctx), " coded contexts at its own level, jittered vertically so ",
         "overlapping contexts stay countable. Points on the tick mean the context does not move ",
         "the level; points fanning away from it mean it does. Across all ", nrow(GAPD),
         " context-component cells the mean absolute deviation from the corpus level is ",
         sprintf("%.1f", mean(abs(GAPD$gap))), " points and ", sum(abs(GAPD$gap) > 10),
         " cells deviate by more than ten.")),
       x = "Share of evaluable records with documented or partial fit", y = NULL) +
  theme_nbs(8) +
  theme(legend.position = "bottom",
        panel.grid.major.y = element_line(colour = "grey95", linewidth = .3),
        plot.margin = margin(4, 4, 4, 4))

## PANEL B: tenure access, the component whose level tracks its context, drawn on
## its own terms: the tenure contexts against the corpus level, with the count in
## each. The tenure context labels are read from the data, not typed, so a label
## spelled differently cannot fall out of the legend.
.ten_lv <- sort(unique(GAPD$ctx[GAPD$grp == "Who owns the housing"]))
.ten_lv <- c(grep("Owner", .ten_lv, value = TRUE), grep("Mixed", .ten_lv, value = TRUE),
             grep("Renter", .ten_lv, value = TRUE))
stopifnot(length(.ten_lv) == 3, !is.null(PAL$blue), !is.null(PAL$softblue), !is.null(PAL$darkred))
TEN13 <- GAPD %>% filter(grp == "Who owns the housing", ctx %in% .ten_lv) %>%
  mutate(ctx = factor(ctx, levels = .ten_lv))
## Only the three substantive tenure bands are drawn; "Tenure not verified" is a
## data-availability state, not a context.
stopifnot(all(!is.na(TEN13$ctx)), nlevels(TEN13$ctx) == 3)
p_13b <- ggplot(TEN13, aes(rate, lab, colour = ctx)) +
  geom_segment(data = .dl, aes(x = 0, xend = base, y = lab, yend = lab),
               colour = "grey92", linewidth = 3.2, inherit.aes = FALSE) +
  geom_point(size = 2.2, alpha = .9,
             position = position_jitter(height = .13, width = 0, seed = 3)) +
  geom_point(data = .dl, aes(base, lab), shape = 124, size = 5.4,
             colour = PAL$ink, inherit.aes = FALSE) +
  scale_x_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 105),
                     breaks = seq(0, 100, 25)) +
  ## PAL's emphasis colour is $misfit (R/00b_design.R); the length is asserted
  ## rather than trusting the names.
  scale_colour_manual(values = setNames(c(PAL$blue, PAL$softblue, PAL$darkred), .ten_lv),
                      name = NULL, drop = FALSE) +
  labs(title = "b. The tenure axis, on its own terms",
       subtitle = WRAP(paste0(
         "The same rows, restricted to the tenure contexts. The spread on the tenure-access ",
         "row is what makes that component context-contingent; on every other row the three ",
         "tenure contexts sit close together, which is the same statement panel a makes and ",
         "the reason the other six components cannot be addressed city by city.")),
       x = "Share of evaluable records with documented or partial fit", y = NULL) +
  theme_nbs(8) +
  theme(legend.position = "bottom",
        panel.grid.major.y = element_line(colour = "grey95", linewidth = .3))

fig13 <- p_13a / p_13b + plot_layout(heights = c(1.25, 1)) +
  plot_annotation(
    title = "Figure 12. Where programme design is set by the field and where it is set by the city",
    subtitle = WRAP(paste0(
      "A synthesis of the fit results as structure rather than instruction. Read each row ",
      "against its own grey bar: the bar is what the corpus does, and the points are what each ",
      "context does. The pattern across ", nrow(GAPD), " context-component cells is a field-wide ",
      "floor -- six components whose level barely moves with context -- and a single ",
      "context-contingent axis. Verdict definitions and denominators are those of figure 6; ",
      "nothing here is a recommendation.")),
    theme = TITLE())
save_fig(fig13, "fig12_field_vs_city", 17, 15)
## the caption's tenure gaps come from GAPM, the frame the panel draws, so caption
## and tiles cannot diverge
.ten_gap <- function(ctxname) {
  v <- GAPM$gap[GAPM$ctx == ctxname & grepl("owner", GAPM$short, ignore.case = TRUE)]
  stopifnot(length(v) == 1, is.finite(v))
  v
}
p_fig11b <- ggplot(GAPM, aes(short, ctx_lab, fill = gap)) +
  geom_tile(colour = "white", linewidth = .6) +
  geom_text(aes(label = sprintf("%+.0f", gap)), size = 2.4) +
  facet_grid(grp ~ ., scales = "free_y", space = "free_y",
             labeller = labeller(grp = label_wrap_gen(14))) +
  scale_fill_div("Percentage points from\nthe corpus baseline") +
  labs(title = "b. Unadjusted: the same question read straight off the coded rates",
       ## The three tenure numbers in the caption are read from GAPM, not typed.
       subtitle = WRAP(sprintf("Signed gap between the context's documented-fit rate and the corpus rate on the same component. Negative (red) = programmes serving this context document the provision LESS often than the corpus average. Every context carries all seven components, so no cell is empty. ONE CELL IS DEFINITIONAL, not empirical: owner-dominated contexts read %+.0f on 'route beyond the owner' because the D2 rule treats an owner route as sufficient where owners predominate, so that context returns a documented fit by construction. It is drawn because removing it would hide a rule the reader should see, and it must not be read as evidence that owner-dominated cities provide more. The informative comparison is among the remaining contexts, where mixed tenure (%+.0f) and renter-majority (%+.0f) sit furthest below the corpus rate.",
               .ten_gap("Owner-dominated"), .ten_gap("Mixed tenure"), .ten_gap("Renter-majority"))),
       x = NULL, y = NULL) +
  theme_nbs(7.4) +
  theme(axis.text.x = element_text(size = 6, lineheight = .95),
        axis.text.y = element_text(size = 6.2, lineheight = .95),
        legend.position = "right", legend.key.width = unit(7, "pt"),
        strip.text.y = element_text(angle = 0, size = 6.6))
p_fig11a <- p_b6a + labs(title = "a. Model-adjusted: where sitting in a context changes what a programme provides")
fig11 <- p_fig11a / p_fig11b + plot_layout(heights = c(1, 1.05)) +
  plot_annotation(
  title = "Figure 10. Where context shifts programme design, and where it does not (RQ3)",
  subtitle = WRAP("Two readings of one question. Panel a is model-adjusted -- the average marginal effect of sitting in a context, holding region and city size constant, with country-clustered errors. Panel b is the unadjusted signed gap between a context's documented-fit rate and the corpus rate on the same component. They agree on the substance: the route beyond the owner is the one component context genuinely moves, and the components that are weak corpus-wide are weak in every context. Reading them together separates a real contextual effect from a compositional artefact."),
  theme = TITLE())
save_fig(fig11, "fig10_context_deviations", 17, 18)

# =============================================================================
# B7 | JUSTICE AS A CHAIN: TARGETING -> RECOGNITION -> BURDEN -> ACCOUNTABILITY
# =============================================================================
tern3 <- function(pres, abs01, label, panel) tibble(
  panel = panel, item = label,
  present = mean(pres == 1, na.rm = TRUE),
  absent  = mean(abs01 == 1 & pres != 1, na.rm = TRUE))
just <- bind_rows(
  tern3(FGB$equity_targeted, zero(FGB$equity_targeted), "Equity or vulnerability targeting (G-4)", "Distribution"),
  tern3(as.integer(FGB$spatial_target %in% c("Watershed/sewershed", "Priority zones", "Equity/vulnerability zones")),
        zero(FGB$obj_stated), "Hazard, catchment or priority-zone targeting (B-7)", "Distribution"),
  tern3(FGB$el_land, FGB$ex_land, "Landlords eligible (C-9)", "Recognition"),
  tern3(FGB$el_coop, FGB$ex_coop, "Co-operatives / HOAs eligible (C-11)", "Recognition"),
  tern3(FGB$el_tenant_direct, FGB$ex_tenant, "Tenants eligible directly (C-10)", "Recognition"),
  tern3(FGB$el_socho, FGB$ex_socho, "Social housing eligible (C-15)", "Recognition"),
  tern3(FGB$el_inform, FGB$ex_inform, "Informal groups eligible (C-16)", "Recognition"),
  tern3(as.integer(FGB$prefinancing_required == 0), as.integer(FGB$prefinancing_required == 1),
        "Payment without pre-financing (E-22)", "Distribution"),
  tern3(as.integer(FGB$p_guide >= 1), as.integer(FGB$guide_state == "documented absent"),
        "Applicant guide (D-1)", "Procedure"),
  tern3(FGB$p_multiling, zero(FGB$p_multiling), "More than one language (D-5)", "Recognition"),
  tern3(FGB$st_support, zero(FGB$st_support), "Maintenance support, not duty alone (E-15..18)", "Distribution"),
  tern3(FGB$p_codesign, zero(FGB$p_codesign), "Co-design with residents (D-6)", "Procedure"),
  tern3(FGB$f_feedback, zero(FGB$f_feedback), "Named feedback channel (F-4)", "Procedure"),
  tern3(FGB$q_equity_ind, zero(FGB$q_equity_ind), "Equity indicators tracked (G-5)", "Distribution"))
save_tab(just, "14_b7_justice_chain")

p_b7 <- just %>%
  mutate(panel = factor(panel, levels = c("Distribution", "Recognition", "Procedure"))) %>%
  group_by(panel) %>% mutate(item = reorder_within(str_wrap(item, 40), present, panel)) %>% ungroup() %>%
  ggplot(aes(y = item)) +
  ## ONE ENCODING: both states are bars on a single diverging axis at identical
  ## thickness, with the grey band behind carrying the third state, silence, so all
  ## three evidence states are comparable by length alone.
  geom_segment(aes(x = 0, xend = 1, yend = item), colour = "grey92", linewidth = 4.6) +
  geom_segment(aes(x = 0, xend = -absent, yend = item), colour = PAL$misfit,
               linewidth = 4.6, lineend = "butt") +
  geom_segment(aes(x = 0, xend = present, yend = item), colour = PAL$fit,
               linewidth = 4.6, lineend = "butt") +
  geom_text(aes(x = present, label = percent(present, 1)), hjust = -0.25, size = 2,
            colour = "grey25") +
  geom_text(data = ~ dplyr::filter(.x, absent > 0.02),
            aes(x = -absent, label = percent(absent, 1)), hjust = 1.25, size = 2,
            colour = PAL$misfit) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = .3) +
  facet_grid(panel ~ ., scales = "free_y", space = "free_y",
             labeller = labeller(panel = label_wrap_gen(16))) +
  scale_y_reordered() +

  scale_x_continuous(labels = function(z) percent(abs(z), 1), limits = c(-.3, 1.08),
                     breaks = c(-.25, 0, .25, .5, .75, 1)) +
  annotate("text", x = .35, y = 1, label = "", size = 2) +
  labs(title = "a. Justice provisions across the three dimensions: distribution, recognition, procedure",
       subtitle = WRAP(paste0("The framework's three justice dimensions, each a parallel provision set rather than a stage. Blue rightwards = documented present; red leftwards = documented explicitly absent; grey = not documented, which never becomes misfit. One encoding and one scale throughout, so any two provisions are comparable by bar length. Distributive accountability is where it collapses: equity-indicator tracking (G-5), the only provision that would show who actually benefited, is documented in ", sum(dplyr::coalesce(as.integer(A$q_equity_ind), 0L) == 1), " of ", nrow(A), " records.")),
       x = "Explicitly absent   |   Documented present", y = NULL,
       caption = WRAP("Justice is assessed inside every domain rather than as a fifth domain; the full variable inventory with all three evidence states is exported for the supplement.", 230)) +
  theme_nbs(8) + theme(strip.text.y = element_text(angle = 0))
## PANEL b CARRIES EVERY PROVISION PANEL a CARRIES, GROUPED THE SAME WAY. It is
## built from the same `just` specification as panel a, so the two cannot list
## different provisions: panel a reads the corpus rate and panel b splits that rate
## by architecture type.
.JUST_SPEC <- list(
  list(v = quote(as.integer(equity_targeted == 1)),            lab = "Equity or vulnerability targeting (G-4)",            dim = "Distribution"),
  list(v = quote(as.integer(spatial_target %in% c("Watershed/sewershed", "Priority zones", "Equity/vulnerability zones"))),
                                                               lab = "Hazard, catchment or priority-zone targeting (B-7)", dim = "Distribution"),
  list(v = quote(as.integer(prefinancing_required == 0)),      lab = "Payment without pre-financing (E-22)",               dim = "Distribution"),
  list(v = quote(as.integer(st_support == 1)),                 lab = "Maintenance support, not duty alone (E-15..18)",     dim = "Distribution"),
  list(v = quote(as.integer(q_equity_ind == 1)),               lab = "Equity indicators tracked (G-5)",                    dim = "Distribution"),
  list(v = quote(as.integer(el_land == 1)),                    lab = "Landlords eligible (C-9)",                           dim = "Recognition"),
  list(v = quote(as.integer(el_coop == 1)),                    lab = "Co-operatives / HOAs eligible (C-11)",               dim = "Recognition"),
  list(v = quote(as.integer(el_tenant_direct == 1)),           lab = "Tenants eligible directly (C-10)",                   dim = "Recognition"),
  list(v = quote(as.integer(el_socho == 1)),                   lab = "Social housing eligible (C-15)",                     dim = "Recognition"),
  list(v = quote(as.integer(el_inform == 1)),                  lab = "Informal groups eligible (C-16)",                    dim = "Recognition"),
  list(v = quote(as.integer(p_multiling == 1)),                lab = "More than one language (D-5)",                       dim = "Recognition"),
  list(v = quote(as.integer(p_guide >= 1)),                    lab = "Applicant guide (D-1)",                              dim = "Procedure"),
  list(v = quote(as.integer(p_codesign == 1)),                 lab = "Co-design with residents (D-6)",                     dim = "Procedure"),
  list(v = quote(as.integer(f_feedback == 1)),                 lab = "Named feedback channel (F-4)",                       dim = "Procedure"))

## The two panels must list the same provisions. Assert it rather than trust it.
.a_items <- sort(unique(just$item))
.b_items <- sort(vapply(.JUST_SPEC, function(z) z$lab, character(1)))
if (!identical(.a_items, .b_items))
  stop(sprintf(paste("figure 9 panels disagree on their provision set.",
                     "Only in a: %s. Only in b: %s."),
               paste(setdiff(.a_items, .b_items), collapse = "; "),
               paste(setdiff(.b_items, .a_items), collapse = "; ")))

just_arch <- purrr::map_dfr(.JUST_SPEC, function(z) {
  FGB %>% mutate(.hit = !!z$v) %>%
    group_by(typology_macro) %>%
    summarise(p = mean(.hit == 1, na.rm = TRUE), .groups = "drop") %>%
    mutate(item = z$lab, panel = z$dim)
})
save_tab(just_arch, "14_b5_justice_by_architecture")

## Provisions inside each dimension are ordered by the corpus rate panel a shows, so
## the row order is the same down both panels.
.ord <- just %>% select(item, present)
figS2 <- just_arch %>%
  left_join(.ord, by = "item") %>%
  mutate(panel = factor(panel, levels = c("Distribution", "Recognition", "Procedure")),
         item = reorder_within(str_wrap(item, 40), present, panel)) %>%
  ggplot(aes(p, item, colour = typology_macro)) +
  geom_line(aes(group = item), colour = "grey78", linewidth = .7) +
  geom_point(size = 2.7) +
  facet_grid(panel ~ ., scales = "free_y", space = "free_y",
             labeller = labeller(panel = label_wrap_gen(16))) +
  scale_y_reordered() +
  scale_colour_manual(values = PAL_TYPE, name = NULL,
                      labels = function(z) ifelse(z %in% names(TYPE_DESC),
                                                  sprintf("%s: %s", z, TYPE_DESC[z]), z)) +
  scale_x_continuous(labels = percent_format(), limits = c(0, 1)) +
  labs(title = "b. The same fourteen provisions, split by architecture type",
       subtitle = WRAP(paste(
         "Every provision from panel a, in the same three dimensions and the same row order, so the two panels",
         "read together: panel a is the corpus rate, panel b is that rate split by design type. Design provisions",
         "only -- never a claim that a programme 'is just'. The Type 2 lead is consistent but modest, and the",
         "distributive provisions that would show who actually benefited stay rare in all three types.")),
       x = "Share of the type's programmes", y = NULL) +
  theme_nbs(7.8) + theme(legend.position = "bottom", legend.text = element_text(size = 5.8),
                         strip.text.y = element_text(angle = 0)) +
  guides(colour = guide_legend(nrow = 3))
p_just_arch <- figS2

fig10 <- p_b7 / p_just_arch + plot_layout(heights = c(1, .95)) +
  plot_annotation(title = "Figure 9. Justice-related design provisions: how common they are, and where they sit",
                  theme = TITLE())
save_fig(fig10, "fig09_justice", 13, 15)

# =============================================================================
# B8 | DO WEAKNESSES CLUSTER? POLARISATION AGAINST A COUNTRY-STRATIFIED BENCHMARK
# =============================================================================
wk_map <- c(wk_access = "Access restricted\nto owners",
            wk_tech = "Technical requirements\nunmet",
            wk_admin = "Thin administrative\nprovision",
            wk_steward = "Weak post-installation\nsupport",
            wk_monitor = "No monitoring\nor feedback")
pairs <- t(combn(names(wk_map), 2))
phi_tab <- purrr::map_dfr(seq_len(nrow(pairs)), function(i) {
  a <- pairs[i, 1]; b <- pairs[i, 2]
  dd <- FGB[!is.na(FGB[[a]]) & !is.na(FGB[[b]]), c(a, b)]
  n11 <- sum(dd[[a]] == 1 & dd[[b]] == 1); n10 <- sum(dd[[a]] == 1 & dd[[b]] == 0)
  n01 <- sum(dd[[a]] == 0 & dd[[b]] == 1); n00 <- sum(dd[[a]] == 0 & dd[[b]] == 0)
  den <- sqrt(as.numeric(n11 + n10) * (n01 + n00) * (n11 + n01) * (n10 + n00))
  tibble(a, b, n = nrow(dd),
         phi = ifelse(den > 0, ((n11 * n00) - (n10 * n01)) / den, NA_real_),
         p = fisher.test(matrix(c(n11, n10, n01, n00), 2))$p.value)
}) %>% mutate(p_bh = p.adjust(p, "BH"), sig = p_bh < .05)
save_tab(phi_tab, "14_b8_signed_phi")

## Network: five weaknesses as nodes (size = prevalence), edges = signed phi (width
## = |phi|, solid = survives BH).
prev5 <- tibble(v = names(wk_map),
                lab = wk_map,
                p = purrr::map_dbl(names(wk_map), ~ mean(FGB[[.x]] == 1, na.rm = TRUE)))
## Circular node-link diagram: nodes on a ring in framework order, curved edges
## for the associations that survive BH correction. Only supported links are
## drawn, so the eye is not asked to discount a wall of noise.
ORD5 <- c("w_access", "w_tech", "w_admin", "w_post", "w_monitor")
ORD5 <- c(ORD5[ORD5 %in% prev5$v], setdiff(prev5$v, ORD5))
ang <- setNames(seq(90, 90 - 360 * (length(ORD5) - 1) / length(ORD5),
                    length.out = length(ORD5)) * pi / 180, ORD5)
nodes <- prev5 %>% mutate(a = ang[v], x = cos(a), y = sin(a),
                          hj = ifelse(abs(cos(a)) < .25, .5, ifelse(cos(a) > 0, 0, 1)),
                          lx = 1.16 * cos(a), ly = 1.16 * sin(a))
n_sig <- sum(phi_tab$sig, na.rm = TRUE)
edges <- phi_tab %>% filter(sig) %>%
  left_join(nodes %>% select(v, xa = x, ya = y), by = c("a" = "v")) %>%
  left_join(nodes %>% select(v, xb = x, yb = y), by = c("b" = "v"))
p_b8a <- ggplot() +
  annotate("path", x = cos(seq(0, 2 * pi, length.out = 200)),
           y = sin(seq(0, 2 * pi, length.out = 200)), colour = "grey90", linewidth = .5) +
  geom_curve(data = edges, aes(x = xa, y = ya, xend = xb, yend = yb,
                               linewidth = abs(phi), colour = phi > 0),
             curvature = .28, ncp = 12, lineend = "round") +
  geom_point(data = nodes, aes(x, y, size = p), colour = PAL$softblue, alpha = .95) +
  geom_text(data = nodes, aes(lx, ly, label = str_wrap(lab, 18), hjust = hj),
            size = 2.2, lineheight = .9, colour = PAL$ink, fontface = "bold") +
  geom_label(data = edges, aes((xa + xb) / 2 * .72, (ya + yb) / 2 * .72,
                               label = sprintf("phi = %.2f\nn = %d", phi, n)),
             size = 1.9, colour = "grey20", fill = "white", label.size = 0,
             label.padding = unit(1.1, "pt"), lineheight = .92) +
  scale_linewidth(range = c(.9, 3.2), guide = "none") +
  scale_colour_manual(values = c(`TRUE` = PAL$deep, `FALSE` = PAL$misfit),
                      labels = c(`TRUE` = "weaknesses co-occur", `FALSE` = "weaknesses substitute"),
                      name = NULL) +
  scale_size_area(max_size = 13, labels = percent_format(), name = "Weakness prevalence") +
  coord_fixed(xlim = c(-1.75, 1.75), ylim = c(-1.4, 1.4)) +
  labs(title = "a. Which weaknesses travel together",
       ## wrapped to its own column, since the panels sit side by side
       subtitle = WRAP(sprintf("Nodes sit on the ring in framework order (access, technical, administrative, post-installation, monitoring) and are sized by prevalence. Only the %d associations surviving Benjamini-Hochberg correction are drawn, each labelled with signed phi and its pairwise-evaluable n; every other pair showed no supported association (full matrix exported).", n_sig), 130)) +
  theme_void(base_size = 9) + TITLE() +
  theme(legend.position = "bottom", legend.text = element_text(size = 6.5),
        legend.title = element_text(size = 6.5, face = "bold"))

core <- FGB %>% filter(!is.na(n_weak))
obs <- core %>% count(n_weak) %>% mutate(src = "Observed", p = n / sum(n)) %>% select(n_weak, src, p)
set.seed(CFG$seed)
## naive independence benchmark
pm <- colMeans(core[, names(wk_map)])
sim1 <- replicate(4000, sum(rbinom(length(pm), 1, pm)))
## country-stratified benchmark: permute each weakness within country, so the
## national composition of the corpus is preserved
perm_counts <- replicate(1000, {
  permd <- core
  for (v in names(wk_map))
    permd[[v]] <- ave(permd[[v]], permd$country_mod, FUN = sample)
  tabulate(rowSums(permd[, names(wk_map)]) + 1, nbins = 6)
})
strat <- tibble(n_weak = 0:5, src = "Country-stratified benchmark",
                p = rowMeans(perm_counts) / nrow(core))
ind <- tibble(n_weak = 0:5, src = "Independence benchmark",
              p = purrr::map_dbl(0:5, ~ mean(sim1 == .x)))
dev8 <- obs %>% select(n_weak, p_obs = p) %>%
  left_join(strat %>% select(n_weak, p_exp = p), by = "n_weak") %>%
  mutate(diff = p_obs - p_exp)
p_b8b <- ggplot(dev8, aes(factor(n_weak), diff, fill = diff > 0)) +
  geom_col(width = .68) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = .35) +
  geom_text(aes(label = sprintf("%+.1f pp", 100 * diff),
                vjust = ifelse(diff > 0, -.35, 1.3)), size = 2.3, colour = "grey25") +
  scale_fill_manual(values = c(`TRUE` = PAL$purple, `FALSE` = "#d73027"), guide = "none") +
  scale_y_continuous(labels = function(z) sprintf("%+.0f pp", 100 * z)) +
  labs(title = "b. Polarised, not uniformly compounding",
       subtitle = WRAP(sprintf("Observed share minus the country-stratified expectation (weaknesses permuted within country, 1,000 draws; complete core n = %d). Excess programmes at zero AND at three-plus; a deficit in the middle. Strict confirmed misfits never co-occur at all.", nrow(core)), 110),
       x = "Documented weaknesses per programme",
       y = "Observed minus expected share") +
  theme_nbs(8)

## Both panels use every applicable variable: panel a all five weakness constructs
## (every pairwise phi, 10 pairs) and panel b the same five as a per-programme
## count, benchmarked against a country-stratified permutation. Both are about
## shape, a correlation structure and a distributional excess, so they stay a
## figure.
fig_b8 <- p_b8a | p_b8b
fig_b8 <- fig_b8 +
  plot_annotation(
    title = "Figure 7. Do documented implementation weaknesses cluster within programmes? (RQ2)",
    subtitle = WRAP("Strict confirmed misfits are too rare to compound (none co-occur). The clustering question is therefore answered with documented weaknesses, whose weaker evidentiary status is stated, and the polarisation survives a benchmark that preserves country composition. All five weakness constructs enter both panels: panel a shows every one of the ten pairwise associations, panel b the full per-programme count."),
    theme = TITLE())
save_fig(fig_b8, "fig07_weakness_clustering", 16, 8.5)

## ---------------------------------------------------------------------------


## The compounding result as a table: pairs surviving BH correction, with phi and n.
tab2 <- phi_tab %>% filter(sig) %>%
  transmute(`Weakness pair` = paste(unname(wk_map[a]), "\u00d7", unname(wk_map[b])),
            `n evaluable` = n, phi = round(phi, 2),
            `BH-adjusted p` = signif(p_bh, 3))
save_tab(tab2, "14_table2_compounding_pairs")

## ---------------------------------------------------------------------------
## THE MAINTENANCE-CONDITION x TENURE ASSOCIATION, on the pipeline's own variables:
## s_condition = yes1(v_E17) (a binding maintenance condition is documented) and
## ten_status == "direct" (tenants admitted in their own right). It is reported with
## its exact test, since one cell is small.
.mc <- A %>%
  dplyr::mutate(.cond = dplyr::coalesce(as.integer(s_condition), 0L) == 1,
                .tend = dplyr::coalesce(el_tenant_direct, 0L) == 1,
                .land = dplyr::coalesce(el_home * 0L + as.integer(el_land), 0L) == 1)
.a <- sum(.mc$.cond & .mc$.tend);  .b <- sum(.mc$.cond & !.mc$.tend)
.c <- sum(!.mc$.cond & .mc$.tend); .d <- sum(!.mc$.cond & !.mc$.tend)
.ft <- stats::fisher.test(matrix(c(.a, .b, .c, .d), nrow = 2, byrow = TRUE))
.mctab <- tibble::tibble(
  `Maintenance condition` = c("Documented (E-17 yes)", "Not documented"),
  `Programmes`            = c(.a + .b, .c + .d),
  `Tenants admitted directly` = c(.a, .c),
  `Tenant-direct rate (%)` = round(100 * c(.a / (.a + .b), .c / (.c + .d)), 1),
  `Landlords eligible`     = c(sum(.mc$.cond & .mc$.land), sum(!.mc$.cond & .mc$.land)),
  `Landlord rate (%)`      = round(100 * c(sum(.mc$.cond & .mc$.land) / (.a + .b),
                                           sum(!.mc$.cond & .mc$.land) / (.c + .d)), 1),
  `Odds ratio (tenant-direct)` = c(round(unname(.ft$estimate), 3), NA_real_),
  `Fisher exact p`             = c(signif(.ft$p.value, 3), NA_real_))
stopifnot(sum(.mctab$Programmes) == nrow(A))
save_tab(.mctab, "14_b9_maintenance_condition_tenure")

msg("Part B (RQ-answering): figures written.")
