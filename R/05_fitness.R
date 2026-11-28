# =============================================================================
# 05_fitness.R  |  PROGRAMME FIT
# Seven components, each producing a per-programme outcome on the common scale:
#   documented fit | partial fit | confirmed misfit | indeterminate | not applicable
# Two rules hold everywhere:
#   R1  Every confirmed misfit rests on a named evidentiary route: (a) absence-
#       evidenced, an explicit exclusion or absence ("No"); (b) design-evidenced,
#       a documented design choice that creates the barrier; (c) documentation-
#       evidenced, silence on one provision in a record that documents its others.
#       The route of every misfit is reported (05_misfit_route_composition).
#   R2  Applicability is decided before fit. A test that does not apply to a
#       programme returns Not applicable, not a poor score.
# =============================================================================

A <- arch %>% left_join(ctx, by = "case_id")

# -----------------------------------------------------------------------------
# ROUTE (c) ELIGIBILITY  --  universal rule 2
# -----------------------------------------------------------------------------
## A DOCUMENTATION-EVIDENCED misfit (route c) says the programme documents its other
## provisions and is silent on this one, so a prospective participant cannot find
## the provision and cannot act on it. That reading needs a well-documented record,
## so the predicate below is testable per record:
##   (i)  the record is not in the bottom decile of source depth, and
##   (ii) it affirmatively documents at least two of applicant guide, accessible
##        forms and actor eligibility (the coded value leads with a positive token).
## A record failing it is thinly documented overall, so its silence is a limit of
## the record.
.rc_depth <- doc$n_url_unique[match(A$case_id, doc$case_id)]
.rc_cut   <- as.numeric(stats::quantile(doc$n_url_unique, 0.10, na.rm = TRUE, type = 7))
A <- A %>% mutate(
  rc_depth      = .rc_depth,
  ## Eligibility is read from n_actor_types (03_architecture.R), since
  ## elig_documented is defined further down. A documented guide or form at any
  ## level counts (p_guide >= 1, p_forms >= 1), since a partial guide is still
  ## publication.
  rc_documented = (p_guide >= 1L) + (p_forms >= 1L) +
                  (coalesce(n_actor_types, 0L) > 0L),
  ## route_c_ok is REPORTED, NOT OPERATIVE: it drives a sensitivity table, not the
  ## verdicts. TRUE = the silence is in the documents; FALSE = the record is too
  ## thin to carry the inference.
  route_c_ok    = !is.na(rc_depth) & rc_depth > .rc_cut & rc_documented >= 2L)
msg("  route (c) predicate: depth cut > %g unique URLs, >= 2 of guide/forms/eligibility; %d of %d records eligible",
    .rc_cut, sum(A$route_c_ok, na.rm = TRUE), nrow(A))


# -----------------------------------------------------------------------------
# DOMAIN 1 | ECOLOGICAL-FUNCTIONAL FIT
# objective -> required ecological function -> supported intervention
# -----------------------------------------------------------------------------
## Function-match matrix (rows: objective; cols: measures that can plausibly deliver
## the required function). Deliberately generous: the test is a floor. Turf
## conversion and rainwater harvesting deliver documented ecological functions
## (lower irrigation demand and permeable vegetated surface; captured rainfall
## replacing potable supply and detaining roof runoff), and m_soil (compost/soil
## amendment) improves infiltration and moisture retention.
fn_match <- list(
  storm   = c("m_greenroof","m_raingard","m_depave","m_barrel","m_infiltr","m_disconn",
              "m_rainharv","m_turf","m_soil"),
  heat    = c("m_trees","m_greenroof","m_facade","m_depave","m_planting","m_turf"),
  biodiv  = c("m_raingard","m_trees","m_greenroof","m_facade","m_planting","m_turf"),
  drought = c("m_barrel","m_greywater","m_planting","m_infiltr","m_turf","m_rainharv","m_soil"),
  amenity = c("m_trees","m_raingard","m_greenroof","m_facade","m_planting","m_turf")
)
obj_cols <- c(storm = "obj_storm", heat = "obj_heat", biodiv = "obj_biodiv",
              drought = "obj_drought", amenity = "obj_amenity")

matched <- map_dfc(names(fn_match), function(o) {
  has_obj <- A[[obj_cols[[o]]]] == 1
  has_fn  <- rowSums(A[, fn_match[[o]], drop = FALSE] == 1, na.rm = TRUE) > 0
  tibble(!!paste0("mt_", o) := as.integer(has_obj & has_fn))
})
A <- bind_cols(A, matched)

## Applicability (an objective and a measure both documented) is decided before any
## case is called fit or misfit.

A <- A %>% mutate(
  n_obj_matched = rowSums(across(starts_with("mt_")), na.rm = TRUE),
  eco_applicable = as.integer(obj_stated == 1 & measures_documented == 1),
  eco_fit = case_when(
    is.na(eco_applicable) | eco_applicable == 0 ~ "Indeterminate",
    n_obj_matched == obj_n                      ~ "Documented fit",
    n_obj_matched >  0                          ~ "Partial fit",
    TRUE                                        ~ "Confirmed misfit"),

  ## Spatial responsiveness (reported alongside D1, never scored as fit)
  spatial_response = case_when(
    is.na(spatial_target)                                     ~ "Indeterminate",
    equity_target %in% c("Low-income/equity zones",
                         "Vulnerable populations")            ~ "Vulnerability-targeted",
    spatial_target == "Watershed/sewershed" |
      equity_target == "Hazard-exposure zones"                ~ "Hazard/catchment-targeted",
    spatial_target == "Priority zones"                        ~ "Area-targeted",
    spatial_target == "Citywide"                              ~ "Citywide (untargeted)",
    TRUE                                                      ~ "Indeterminate"),
  ## congruence between independently documented hazard exposure and targeting
  hazard_congruent = case_when(
    is.na(hx_n) | hx_n == 0                                   ~ NA_integer_,
    haz_storm == 1 & hx_flood == 1                            ~ 1L,
    haz_heat  == 1 & hx_heat  == 1                            ~ 1L,
    haz_drought == 1 & hx_drought == 1                        ~ 1L,
    TRUE                                                      ~ 0L)
)

# -----------------------------------------------------------------------------
# DOMAIN 2 | TENURE AND AUTHORITY ACCESS
# authority fit (who may authorise) + participation-pathway fit (who may act)
# -----------------------------------------------------------------------------
elig_cols  <- c("el_home","el_land","el_coop","el_school","el_ngo","el_sme",
                "el_socho","el_inform","el_tenant_direct","el_tenant_cond")
excl_cols  <- c("ex_land","ex_coop","ex_socho","ex_tenant")

A <- A %>% mutate(
  elig_documented = as.integer(rowSums(across(all_of(elig_cols)) == 1, na.rm = TRUE) > 0),
  controller_incl = as.integer(rowSums(across(c("el_land","el_coop","el_socho")) == 1,
                                       na.rm = TRUE) > 0),
  n_explicit_excl = rowSums(across(all_of(excl_cols)) == 1, na.rm = TRUE),

  ## Applicability, two tiers (either suffices):
  ##  (a) structural: the programme funds work ON BUILDINGS, which in multi-unit
  ##      stock cannot be authorised by an occupant alone;
  ##  (b) contextual: the city is renter-dominant, so an owner-only design has
  ##      demonstrable consequences for reach.
  access_appl_bldg = as.integer(m_greenroof == 1 | m_facade == 1),
  access_appl_ctx  = as.integer(renter_pct >= 40),
  access_applicable = as.integer(access_appl_bldg == 1 | access_appl_ctx == 1),

  ## Explicit closure of CONTROLLER routes (not merely of tenants): a tenant
  ## exclusion alone leaves an owner/landlord route open and is not a misfit.
  controller_closed = as.integer(rowSums(across(c("ex_land","ex_coop","ex_socho")) == 1,
                                         na.rm = TRUE) > 0),

  access_route = case_when(
    elig_documented == 0                                    ~ "Indeterminate",
    ## CONFIRMED MISFIT: applicable case, at least one controller category
    ## EXPLICITLY excluded, no controller or tenant route opened anywhere.
    access_applicable == 1 & controller_incl == 0 &
      controller_closed == 1 &
      !(el_tenant_direct %in% 1) & !(el_tenant_cond %in% 1) &
      !(tenant_pathway %in% 1)                              ~ "Confirmed misfit",
    ## Direct and consent-dependent tenant routes are kept apart, since
    ## consent-dependent access is not equivalent to direct access.
    el_tenant_direct == 1                                   ~ "Direct tenant/broad pathway",
    el_tenant_cond == 1                                     ~ "Permission-dependent pathway",
    tenant_pathway == 1 & controller_incl == 1               ~ "Controller/collective pathway",
    tenant_pathway == 1                                     ~ "Permission-dependent pathway",
    controller_incl == 1                                    ~ "Controller/collective pathway",
    el_home == 1                                            ~ "Owner-restricted pathway",
    TRUE                                                    ~ "Indeterminate"),

  ## D2 is one relational test on three axes, as the figure reads: (1) the tenure
  ## context the city generates, never scored, which sets the requirement; (2) how
  ## far past the owner the documented route reaches; (3) whether the reach meets
  ## the requirement.
  ##
  ## Reach ranks on one dimension: homeowner < controller < tenant-with-consent <
  ## tenant-direct. Required reach: owner-dominated cities (<35% renting) need only
  ## a homeowner route, which is proportionate where nearly all housing is
  ## owner-occupied; mixed tenure (35-55%) needs a controller route; renter-majority
  ## (>=55%) needs a tenant route. Exceeding the requirement is a fit, not a
  ## separate state.
  ##
  ## Unverified city tenure cannot generate a requirement, so those records are
  ## Indeterminate on the match, an evidence limit rather than a design failure.
  d2_reach = case_when(
    access_route == "Direct tenant/broad pathway"            ~ 4L,
    access_route == "Permission-dependent pathway"           ~ 3L,
    access_route == "Controller/collective pathway"          ~ 2L,
    access_route == "Owner-restricted pathway"               ~ 1L,
    TRUE                                                     ~ NA_integer_),
  d2_band = case_when(
    is.na(renter_pct)                                        ~ NA_character_,
    renter_pct >= 55                                         ~ "Renter-majority",
    renter_pct >= 35                                         ~ "Mixed tenure",
    TRUE                                                     ~ "Owner-dominated"),
  d2_required = case_when(
    d2_band == "Renter-majority"                             ~ 3L,
    d2_band == "Mixed tenure"                                ~ 2L,
    d2_band == "Owner-dominated"                             ~ 1L,
    TRUE                                                     ~ NA_integer_),
  access_fit = case_when(
    access_route == "Confirmed misfit"                       ~ "Confirmed misfit",
    is.na(d2_reach) | is.na(d2_required)                     ~ "Indeterminate",
    ## A social-housing or co-operative route reaches tenants THROUGH an
    ## institution and needs no per-case permission; a consent route reaches any
    ## tenant in principle but makes every application depend on an individual
    ## landlord saying yes. The framework's own text is explicit that
    ## renter-dominated cities require "tenants, social-housing, co-operatives,
    ## intermediaries or collective routes" -- these are listed as ALTERNATIVES,
    ## not as a ladder -- and that owner consent "adds an additional permission
    ## layer" rather than constituting reach.
    ##
    ## Snep et al. (2023) identify social housing as the delivery vehicle in
    ## exactly that stock.
    ##
    ## Reach is therefore read as two independent properties -- does the route
    ## reach non-owner residents, and does it require per-case owner permission --
    ## and the requirement is stated per band rather than as a numeric threshold.
    d2_band == "Owner-dominated"                             ~ "Documented fit",
    d2_band %in% c("Mixed tenure", "Renter-majority") &
      access_route %in% c("Direct tenant/broad pathway",
                          "Controller/collective pathway")   ~ "Documented fit",
    d2_band %in% c("Mixed tenure", "Renter-majority") &
      access_route == "Permission-dependent pathway"          ~ "Partial fit",
    d2_band %in% c("Mixed tenure", "Renter-majority") &
      access_route == "Owner-restricted pathway"              ~ "Confirmed misfit",
    d2_reach >= d2_required                                  ~ "Documented fit",
    (d2_required - d2_reach) == 1L                           ~ "Partial fit",
    TRUE                                                     ~ "Confirmed misfit"),

  ## organisational participation scope (kept separate from authority route)
  participation_scope = case_when(
    elig_documented == 0                                   ~ "Indeterminate",
    el_inform == 1 | q_informal_ack == 1                   ~ "Informal/community actors",
    el_ngo == 1                                            ~ "Civil-society organisations",
    el_school == 1 | el_sme == 1 | el_socho == 1           ~ "Institutional actors",
    TRUE                                                   ~ "Individual property actors only")
)

# -----------------------------------------------------------------------------
# DOMAIN 3A | TECHNICAL ENABLEMENT -- REQUIREMENT MATCH, NOT A COUNT
#
# The test asks whether the provisions a measure needs are present, not how many
# provisions exist. A permit-fee waiver plus housing-type guidance answers almost
# nothing about installing a green roof, while installation standards plus
# professional site advice answer a great deal. The three complexity groups of the
# framework carry the requirement sets:
#
#   HIGH   building-integrated (green roofs, green facades)
#          core: a SPECIFICATION element  -- technical standards (C-5) or
#                eligible design/professional costs (E-21)
#          core: an ADVISORY element      -- technical advice (E-13)
#   MEDIUM ground-modifying (rain gardens, depaving, infiltration)
#          core: an ADVISORY element for siting, soil and drainage
#          supporting: specification
#   LOW    standardised distributions (barrels, tree or material giveaways)
#          core: installation guidance; supporting: establishment support
# -----------------------------------------------------------------------------
enab_cols <- c("r_standards","r_fasttrack","r_feewaiver","p_housetype","i_advice","cost_design")

A <- A %>% mutate(
  n_enablers = rowSums(across(all_of(enab_cols)) == 1, na.rm = TRUE),

  ## Requirement elements, built from technical variables only. The applicant guide
  ## (D-1) is administrative and belongs to D3c, and permit support (C-6/C-7) is
  ## nearly absent from the corpus, so it cannot discriminate: reg_element is fixed
  ## at 0 and permit support is reported descriptively.
  spec_element = as.integer(r_standards == 1 | cost_design == 1),
  adv_element  = as.integer(i_advice == 1),
  reg_element  = 0L,
  ## SUPPORT FLOOR FOR STANDARDISED MEASURES. The requirement matrix records P4
  ## guidance as required for every low-demand measure (rain barrels need overflow
  ## routing, winterisation and mosquito-control instructions; turf conversion and
  ## planting need establishment care) and P5 establishment as recommended, so
  ## guidance is the required element and establishment support the strengthening
  ## one. The guidance element is technical advice or the technical installation
  ## guide (s_guides); the D-1 application guide is administrative and does not
  ## enter.
  guid_element = as.integer(i_advice == 1 | s_guides == 1),
  est_element  = as.integer(s_guides == 1 | s_helpdesk == 1 | x_workshops == 1),
  ## TECHNICAL, NOT ADMINISTRATIVE. The technical guidance absence is a documented
  ## "No" on technical advice (E-13) or technical standards (C-5), with no technical
  ## guidance provided by any other route; D-1 does not enter.
  guid_absent  = as.integer((no1(raw$v_E13) %in% 1 | no1(raw$v_C5) %in% 1) &
                              !(i_advice %in% 1) & !(s_guides %in% 1)),

  ## explicit absences of those elements
  spec_absent = as.integer(no1(raw$v_C5) == 1 & !(cost_design %in% 1)),
  adv_absent_el = as.integer((adv_absent %in% 1 | no1(raw$v_D8) %in% 1) &
                               !(i_advice %in% 1) & !(p_housetype %in% 1)),

  ## every CLASSIFIED portfolio is testable -- the tier decides which
  ## provision the test demands, not whether a test happens at all. Only
  ## portfolios with no classifiable measure (tech_demand NA) fall outside.
  tech_applicable = as.integer(tech_demand %in% c("Low (standardised)",
                                                  "Medium (ground-modifying)",
                                                  "High (building-integrated)")),

  ## which requirement is unmet, reported alongside the verdict
  tech_requirement_profile = case_when(
    is.na(tech_demand)                                             ~ "Not classified",
    tech_demand == "Low (standardised)" & guid_element == 1 &
      est_element == 1                                             ~ "Guidance and establishment support",
    tech_demand == "Low (standardised)" & guid_element == 1         ~ "Guidance without establishment support",
    tech_demand == "Low (standardised)" & guid_absent == 1          ~ "No guidance documented",
    tech_demand == "Low (standardised)"                             ~ "Guidance not stated",
    tech_demand == "High (building-integrated)" &
      spec_element == 1 & adv_element == 1 & reg_element == 1       ~ "Specification, advice and permit support",
    tech_demand == "High (building-integrated)" &
      spec_element == 1 & adv_element == 1                          ~ "Specification and advice",
    tech_demand == "High (building-integrated)" & adv_element == 1  ~ "Advice without specification",
    tech_demand == "High (building-integrated)" & spec_element == 1 ~ "Specification without advice",
    tech_demand == "High (building-integrated)"                     ~ "Neither specification nor advice",
    adv_element == 1 & (spec_element == 1 | reg_element == 1)       ~ "Advice with standards or permit support",
    adv_element == 1                                                ~ "Advice only",
    TRUE                                                            ~ "No advisory provision"),

  tech_fit = case_when(
    is.na(tech_applicable) | tech_applicable == 0                   ~ NA_character_,
    ## HIGH complexity: both core elements required
    tech_demand == "High (building-integrated)" &
      spec_element == 1 & adv_element == 1                          ~ "Documented fit",
    tech_demand == "High (building-integrated)" &
      (spec_element == 1 | adv_element == 1)                        ~ "Partial fit",
    tech_demand == "High (building-integrated)" &
      (spec_absent == 1 | adv_absent_el == 1)                       ~ "Confirmed misfit",
    ## Building-integrated work needs specification and advice, but a programme
    ## documenting installation guidance or establishment support has provided
    ## technical enablement below what the class requires, which is partial rather
    ## than undeterminable.
    tech_demand == "High (building-integrated)" &
      (guid_element == 1 | est_element == 1)                        ~ "Partial fit",
    tech_demand == "High (building-integrated)"                     ~ "Indeterminate",
    ## LOW complexity: the guidance floor. Guidance is the required provision;
    ## establishment support strengthens it to a documented fit.
    tech_demand == "Low (standardised)" & guid_element == 1 &
      est_element == 1                                             ~ "Documented fit",
    tech_demand == "Low (standardised)" & guid_element == 1         ~ "Partial fit",
    tech_demand == "Low (standardised)" & guid_absent == 1          ~ "Confirmed misfit",
    ## A programme that documents technical standards or establishment support, but
    ## not guidance, has provided technical enablement, just not the element this
    ## demand class asks for first, so it is partial rather than Indeterminate.
    tech_demand == "Low (standardised)" &
      (spec_element == 1 | est_element == 1)                       ~ "Partial fit",
    ## A programme that documents its measures, eligibility, applicant guide and
    ## forms, and then no technical standard, advice, guidance or establishment
    ## support, has told the applicant to apply without saying what standard to
    ## meet. This is a documentation-evidenced misfit (route c).
    tech_demand == "Low (standardised)"                             ~ "Confirmed misfit",
    ## MEDIUM complexity: advisory element required, strengthened by the others
    adv_element == 1 & (spec_element == 1 | reg_element == 1)       ~ "Documented fit",
    adv_element == 1                                                ~ "Partial fit",
    adv_absent_el == 1                                              ~ "Confirmed misfit",
    ## ground-modifying work needs advice first, but standards, guidance or
    ## establishment support are documented technical provision all the same.
    spec_element == 1 | guid_element == 1 | est_element == 1        ~ "Partial fit",
    ## MEDIUM with nothing documented: a misfit, as in the Low class.
    TRUE                                                            ~ "Confirmed misfit"),

  ## breadth grade kept for description only, never as the verdict
  tech_grade = case_when(
    is.na(tech_demand)  ~ "Indeterminate",
    n_enablers == 0     ~ "No enabler documented",
    n_enablers == 1     ~ "One enabler",
    n_enablers <= 3     ~ "Two to three enablers",
    TRUE                ~ "Four or more enablers"),
  tech_grade = factor(tech_grade, levels = c("No enabler documented","One enabler",
                                             "Two to three enablers","Four or more enablers",
                                             "Indeterminate"))
)

save_tab(A %>% filter(tech_applicable == 1) %>%
           count(tech_demand, tech_requirement_profile, tech_fit, name = "n") %>%
           arrange(tech_demand, desc(n)),
         "05_technical_requirement_match")

# -----------------------------------------------------------------------------
# DOMAIN 3B | FINANCIAL ACCESSIBILITY AND CALIBRATION
# Full-corpus cost-barrier configuration.
# -----------------------------------------------------------------------------
A <- A %>% mutate(
  payment_config = case_when(
    is.na(disbursement) | disbursement == "Not stated"  ~ "Not stated",
    disbursement == "Reimbursement" & i_inkind == 1     ~ "Reimbursement + in-kind alternative",
    TRUE                                                ~ disbursement),
  ## D3b is tested corpus-wide, since the disbursement route is documented for most
  ## records:
  ##
  ##   fin_barrier (UNIVERSAL): does the programme require the applicant to carry the
  ##   cost first? Reimbursement and milestone payment both do; upfront/vendor
  ##   payment and fiscal credit at point of sale do not. A programme that names
  ##   low-income applicants and still demands pre-financing contradicts its own
  ##   stated target.
  ##
  ## fin_scope marks programmes that explicitly target financially constrained
  ## applicants.
  fin_scope = as.integer(equity_targeted == 1 | el_socho == 1 | q_equity_ind == 1 |
                           kw(raw$v_G4, "means-test|income|modeste|low-income") == 1),
  ## ---------------------------------------------------------------------------
  ## D3b CONSTRUCT. E-11 is a text field, not an exhaustive choice, and the coding
  ## rules state "Not stated != absent", so the coding cannot show that no
  ## alternative to pre-financing exists. The documented finding is that the
  ## published payment route requires the applicant to front the cost and no
  ## alternative is publicly documented, which is what an applicant reading the
  ## programme meets, and E-22, a single-select field, documents it positively. The
  ## level says exactly that. The strict-absence reading is computed as
  ## fin_barrier_strict below and reported as a sensitivity, so the
  ## documentation-based and explicit-absence verdicts can be seen side by side.
  fin_barrier = case_when(
    is.na(disbursement) | disbursement == "Not stated"             ~ "Indeterminate",
    prefinancing_required == 0                                     ~ "No pre-financing required",
    prefinancing_required == 1 & (i_inkind == 1 | i_discount == 1)  ~ "Pre-financing with a documented in-kind or discount alternative",
    prefinancing_required == 1                                      ~ "Documented route requires pre-financing; no alternative documented",
    TRUE                                                            ~ "Indeterminate"),
  fin_barrier = factor(fin_barrier, levels = c(
    "Documented route requires pre-financing; no alternative documented",
    "Pre-financing with a documented in-kind or discount alternative",
    "No pre-financing required", "Indeterminate")),

  ## STRICT-EVIDENCE SENSITIVITY, reported, never the headline. Here an absence
  ## must be EXPLICIT: E-11 must carry a documented "No". Every record whose
  ## alternative is merely unstated becomes Indeterminate.
  e11_explicit_no = as.integer(no1(raw$v_E11) %in% 1),
  fin_barrier_strict = case_when(
    is.na(disbursement) | disbursement == "Not stated"              ~ "Indeterminate",
    prefinancing_required == 0                                      ~ "No pre-financing required",
    prefinancing_required == 1 & (i_inkind == 1 | i_discount == 1)  ~ "Pre-financing with a documented alternative",
    prefinancing_required == 1 & e11_explicit_no == 1               ~ "Pre-financing, alternative explicitly absent",
    prefinancing_required == 1                                      ~ "Indeterminate (alternative undocumented)",
    TRUE                                                            ~ "Indeterminate"),
)

# -----------------------------------------------------------------------------
# DOMAIN 3C | ADMINISTRATIVE ACCESSIBILITY
# documented burden-reducing provisions (NOT experienced burden)
# -----------------------------------------------------------------------------
A <- A %>% mutate(
  ## D3c is ADMINISTRATIVE ACCESS -- how easy the programme is to apply to --
  ## measured on the two axes the codebook's D-block captures: CLARITY (can I find
  ## out what to do?) and SUBMISSION (can I actually lodge it?). Every input is a
  ## D-block procedural variable and appears in no other domain. Each variable
  ## contributes at most 1 and each axis needs two different provisions, so one good
  ## document cannot clear an axis on its own.
  clarity_score = rowSums(cbind(as.integer(coalesce(p_guide, 0L) >= 1),
                                coalesce(p_timeline, 0L),
                                coalesce(p_housetype, 0L)), na.rm = TRUE),
  submit_score  = rowSums(cbind(as.integer(coalesce(p_forms, 0L) >= 1),
                                as.integer(n_channels >= 2),
                                coalesce(p_multiling, 0L)), na.rm = TRUE),
  ## FUNCTION FLAGS. Two necessary capabilities, each with a core provision that
  ## delivers it and supporting provisions that widen access once the core exists,
  ## so a programme is not penalised for choosing a phone line over a multilingual
  ## form, but a second supporting provision cannot stand in for a missing core.
  ##   KNOW  core: D-1 applicant guide.      widened by D-2 timeline, D-8 housing guidance.
  ##   LODGE core: D-3 accessible forms.     widened by D-4 channels, D-5 language.
  ## A partial-strength core (guide or forms coded "partial", = 1) satisfies the
  ## core only at partial level.
  d3c_know  = as.integer(coalesce(p_guide, 0L) == 2),
  d3c_lodge = as.integer(coalesce(p_forms, 0L) == 2),
  d3c_know_part  = as.integer(coalesce(p_guide, 0L) >= 1),
  d3c_lodge_part = as.integer(coalesce(p_forms, 0L) >= 1),
  d3c_widen = as.integer(coalesce(p_timeline, 0L) == 1) +
              as.integer(coalesce(p_housetype, 0L) == 1) +
              as.integer(coalesce(n_channels, 0L) >= 2) +
              as.integer(coalesce(p_multiling, 0L) == 1),
  ## An explicit "No" on ANY administrative provision documents an absence.
  d3c_any_absent = as.integer(no1(raw$v_D1) %in% 1 | no1(raw$v_D2) %in% 1 | no1(raw$v_D3) %in% 1 |
                              no1(raw$v_D4) %in% 1 | no1(raw$v_D5) %in% 1 | no1(raw$v_D8) %in% 1),
  learn_score  = clarity_score,
  comply_score = submit_score,
  ## Evidence state for the administrative block, kept separate from the profile:
  ## a documented absence and a silence are different findings and are never merged.
  admin_evidence = case_when(
    guide_state == "documented present" | forms_state == "documented present" ~ "documented present",
    guide_state == "documented absent"  | forms_state == "documented absent"  ~ "documented absent",
    TRUE                                                                      ~ "not documented"),
  admin_profile = case_when(
    is.na(p_guide) & is.na(p_forms)                      ~ "Indeterminate",
    learn_score >= 4 & comply_score >= 2                 ~ "Broad learning + compliance support",
    learn_score >= 2 & comply_score >= 1                 ~ "Basic applicant pathway",
    learn_score >= 1 | comply_score >= 1                 ~ "Partial/mixed support",
    ## zero provisions: an explicit absence is a finding, silence is not
    admin_evidence == "documented absent"                ~ "No provision documented",
    TRUE                                                 ~ "Indeterminate"),
  admin_profile = factor(admin_profile,
    levels = c("No provision documented","Partial/mixed support",
               "Basic applicant pathway","Broad learning + compliance support","Indeterminate"))
)

# -----------------------------------------------------------------------------
# DOMAIN 4A | STEWARDSHIP FIT
# -----------------------------------------------------------------------------
A <- A %>% mutate(
  st_resp_assigned = as.integer(!is.na(s_respons) & s_respons != "Not stated"),
  st_support = as.integer(rowSums(cbind(s_maintgrant, s_maintcost,
                                        as.integer(s_nonfin_n > 0)) == 1, na.rm = TRUE) > 0),
  steward_config = case_when(
    is.na(s_respons) & is.na(s_condition) & is.na(s_nonfin_n)   ~ "Indeterminate",
    st_resp_assigned == 1 & s_condition == 1 & st_support == 1  ~ "Responsibility + obligation + support",
    st_resp_assigned == 1 & s_condition == 1                    ~ "Responsibility + obligation, no support",
    st_resp_assigned == 1 & st_support == 1                     ~ "Responsibility + support, no obligation",
    st_resp_assigned == 1                                       ~ "Responsibility only",
    st_support == 1                                             ~ "Support only, bearer unclear",
    s_condition == 1                                            ~ "Obligation only, bearer unclear",
    TRUE                                                        ~ "No maintenance architecture documented"),
  ## ---------------------------------------------------------------------------
  ## FIT READING: internal workability, not presence of a maintenance grant. F-5
  ## records whether the programme transfers the maintenance duty to the
  ## participant. A programme that documents the transfer and documents no support
  ## has published a design in which the duty moves and the capacity to discharge it
  ## does not follow, so the evidence is the transfer, which is stated. This is a
  ## design-evidenced misfit (route b), read the same way as D3b, where the
  ## documented payment route creates the barrier.
  ##
  ## Where the city retains the duty no transfer occurs, so the test returns Not
  ## applicable. Support is graded by what it gives the duty-holder: material
  ## support (a maintenance grant, covered costs, a site visit, an inspection
  ## reminder) carries capacity to the participant, while informational support (a
  ## guide, a helpdesk) leaves the doing with them and is a partial answer.
  ## ---------------------------------------------------------------------------
  st_duty_transferred = as.integer(st_resp_assigned == 1 &
                                     s_respons %in% c("Applicant/participant", "Shared")),
  st_city_retains     = as.integer(!is.na(s_respons) & s_respons == "City/utility"),
  st_support_tier = case_when(
    s_maintgrant == 1 | s_maintcost == 1 |
      s_sitevisit == 1 | s_reminders == 1 ~ "Material support",
    s_guides == 1 | s_helpdesk == 1       ~ "Informational support only",
    TRUE                                  ~ "No support documented"),
  steward_fit = case_when(
    st_city_retains == 1                                          ~ "Not applicable",
    ## Every supported measure carries some upkeep, so a programme that names no
    ## responsible party has assigned the obligation to no one, a
    ## documentation-evidenced misfit (route c). A programme that documents
    ## maintenance as a condition of the grant (E-17) has at least established that
    ## upkeep is owed, which is incomplete provision and scores Partial.
    st_resp_assigned == 0 & coalesce(s_condition, 0L) == 1        ~ "Partial fit",
    st_resp_assigned == 0                                         ~ "Confirmed misfit",
    st_duty_transferred == 1 & st_support_tier == "No support documented"
                                                                  ~ "Confirmed misfit",
    st_duty_transferred == 1 & st_support_tier == "Informational support only"
                                                                  ~ "Partial fit",
    st_duty_transferred == 1 & st_support_tier == "Material support"
                                                                  ~ "Documented fit",
    TRUE                                                          ~ "Indeterminate"),
  ## conditional strictness: high maintenance demand + obligation + no support
  steward_strain = as.integer(maint_demand == "High" & s_condition == 1 & st_support == 0)
)

# -----------------------------------------------------------------------------
# DOMAIN 4B | MONITORING AND ADAPTIVE MANAGEMENT
# -----------------------------------------------------------------------------
A <- A %>% mutate(
  ## published indicators or a formal reporting artefact
  mon_indicators = as.integer(f_me_published == 1 |
                                f_report_type %in% c("Open-data portal","PDF report")),
  ## weaker reporting tier: a webpage summary of programme activity
  mon_webpage    = as.integer(f_report_type == "Webpage summary"),
  monitor_evidence = case_when(
    mon_indicators == 1 | f_review == 1 | f_feedback == 1        ~ "documented present",
    f_me_absent == 1 | f_review_absent == 1 |
      f_report_type == "Not publicly reported"                   ~ "documented absent",
    TRUE                                                         ~ "not documented"),
  monitor_config = case_when(
    is.na(f_me_published) & is.na(f_review) & is.na(f_feedback)  ~ "Indeterminate",
    mon_indicators == 1 & f_review == 1                          ~ "Indicators + review",
    mon_indicators == 1                                          ~ "Published indicators/report",
    mon_webpage == 1 & f_feedback == 1                           ~ "Webpage reporting + feedback",
    mon_webpage == 1                                             ~ "Webpage reporting only",
    f_feedback == 1                                              ~ "Feedback channel only",
    f_review == 1                                                ~ "Review only",
    monitor_evidence == "documented absent"                      ~ "No provision documented",
    TRUE                                                         ~ "Indeterminate"),
  ## Ordered to match the verdict logic: no provision < feedback channel (a resident
  ## volunteers information) < webpage reporting (the programme publishes but checks
  ## nothing) < webpage + feedback < review (the programme looks) < published
  ## indicators < indicators + review.
  monitor_config = factor(monitor_config,
    levels = c("No provision documented","Feedback channel only","Webpage reporting only",
               "Webpage reporting + feedback","Review only","Published indicators/report",
               "Indicators + review","Indeterminate"))
)

# =============================================================================
# CANONICAL VERDICT LAYER  --  one scale, defined once, applied to all seven
#
# The outcome scale is identical across components and has five states. "No
# provision documented" arises only where the evidence state is an explicit No,
# which is route (a), so it resolves to Confirmed misfit rather than a state of its
# own.
# =============================================================================
FIT5 <- c("Documented fit", "Partial fit", "Confirmed misfit",
          "Indeterminate", "Not applicable")

A <- A %>% mutate(
  ## D1 and D2 already emit the canonical scale
  fit_D1  = as.character(eco_fit),
  fit_D2  = as.character(access_fit),
  ## D3a emits the scale; NA means the test does not arise (no classifiable measure)
  fit_D3a = ifelse(is.na(as.character(tech_fit)), "Not applicable", as.character(tech_fit)),
  ## Where the payment route itself is undocumented (E-22 not stated) the programme
  ## invites applications without saying how or when an applicant is paid, so a
  ## prospective participant cannot establish whether they must front the cost. This
  ## is a documentation-evidenced misfit (route c). Records whose route is
  ## documented but whose pre-financing status cannot be resolved from it stay
  ## Indeterminate.
  fit_D3b = case_when(
    as.character(fin_barrier) == "Documented route requires pre-financing; no alternative documented" ~ "Confirmed misfit",
    as.character(fin_barrier) == "Pre-financing with a documented in-kind or discount alternative"     ~ "Partial fit",
    as.character(fin_barrier) == "No pre-financing required"                             ~ "Documented fit",
    ## no participant-facing cash transaction -> the test does not apply.
    ## 19 records document this expressly ("no cash disbursement to residents; city
    ## directly supplies/installs", "benefit realised through reduced permeability
    ## requirement", "subsidised purchase rather than a disbursement"). There is no
    ## payment cycle for an applicant to front, so a financial-accessibility verdict
    ## has no object -- applicability precedes fit, as in D3a and D4a. This is
    ## kept strictly separate from the 62 records whose timing is simply
    ## undocumented, which remain Indeterminate.
    ## routed here. `disb_not_applicable` is 0 for all 707 -- NA_PAT requires E-22
    ## to OPEN with "not applicable"/"n/a", and no cell does. Nor do the phrasings
    ## the comment describes: "reduced permeability requirement" appears 0 times,
    ## "subsidised purchase" 0, "directly supplies" twice (neither an E-22
    ## non-applicability). The nineteen were never in this corpus, so the branch
    ## asserted a route the data never takes. Removing it changes no verdict.
    ## `disb_not_applicable` is retained in 03_architecture.R as a diagnostic and
    ## is verified to be zero, so a future corpus that does carry such cells is
    ## surfaced rather than silently folded into Indeterminate.
    ##
    ## Where the PAYMENT ROUTE ITSELF is undocumented (E-22 not
    ## stated, 54 records) the programme invites applications without saying how
    ## or when an applicant is paid: a prospective participant cannot establish
    ## whether they must front the cost. These records carry corpus-median source
    ## depth (7 URLs), 53/54 document eligibility and 41/54 an applicant guide, so
    ## the silence is in the documents. Scored as a misfit. The remaining records,
    ## whose route IS documented but whose pre-financing status cannot be resolved
    ## from it, stay Indeterminate -- there the test is genuinely undetermined.
    is.na(disbursement) | disbursement == "Not stated"                                   ~ "Confirmed misfit",
    TRUE                                                                                 ~ "Indeterminate"),
  fit_D3c = case_when(
    ## REQUIREMENT-MATCHED, NOT COUNTED. Administrative access asks two things of an
    ## applicant, both necessary and neither a substitute for the other:
    ##   KNOW    what to do and what to expect  (D-1 guide OR D-2 timeline OR D-8 guidance)
    ##   LODGE   the application                (D-3 forms OR D-4 channels OR D-5 language)
    ## A programme that publishes three guides but no way to submit has not made
    ## itself accessible, so FIT requires both capabilities delivered in full.
    d3c_know == 1 & d3c_lodge == 1                                       ~ "Documented fit",
    ## MISFIT: the programme itself states that the guide (D-1) or the forms (D-3)
    ## are absent. This sits above the partial branch, since half a route to lodge
    ## cannot repair a stated absence. no1() returns 1 only for a coded "No", never
    ## for "Not stated", so silence is never a misfit here.
    no1(raw$v_D1) %in% 1 | no1(raw$v_D3) %in% 1                          ~ "Confirmed misfit",
    ## PARTIAL: at least one capability present, in full or in part, and neither
    ## documented as absent.
    d3c_know_part == 1 | d3c_lodge_part == 1                             ~ "Partial fit",
    TRUE                                                                 ~ "Indeterminate"),
  ## D4a emits the scale (DOMAIN 4A above)
  fit_D4a = as.character(steward_fit),
  ## D4b asks whether the programme checks what it funded. A webpage describing the
  ## programme checks nothing and a feedback address only reports what a resident
  ## volunteers, so documented fit rests on the provisions where the programme
  ## looks, read off their coded values (F-1 indicators, F-2 report type, F-3
  ## periodic review):
  ##
  ##   published indicators (F-1 Yes) or a formal report (F-2 PDF/open data)
  ##                                      -> documented fit
  ##   F-1 and F-3 both No, or F-2 "Not publicly reported"
  ##                                      -> confirmed misfit (route a)
  ##   webpage reporting, a periodic review or a feedback channel
  ##                                      -> partial fit
  ##   none of these documented           -> confirmed misfit (route c)
  d4b_looks   = as.integer(coalesce(f_me_published, 0L) == 1) +
                as.integer(as.character(f_report_type) %in% c("PDF report", "Open-data portal")),
  ## "Webpage summary" is documented evidence, not silence. F-2 is an
  ## exhaustive-choice field, so the code names a publication that is neither a
  ## formal report nor open data, which is reporting below the monitoring floor and
  ## is met at the partial level.
  d4b_web          = as.integer(as.character(f_report_type) == "Webpage summary"),
  d4b_not_reported = as.integer(as.character(f_report_type) == "Not publicly reported"),
  d4b_absent  = as.integer(coalesce(f_me_absent, 0L) == 1) +
                as.integer(as.character(f_report_type) %in%
                           c("Not publicly reported", "Webpage summary")),
  ## The absence route needs both looking routes denied, since the requirement is
  ## disjunctive (published indicators OR a periodic review) and a programme that
  ## denies one may still hold the other. Both denials are explicit coded values
  ## (no1() reads "No", never "Not stated"). F-2 "Not publicly reported" is a
  ## standalone route, since it states that nothing is reported at all. The misfit
  ## branch sits above the partial branch, so a webpage or a feedback address cannot
  ## override a stated denial of both.
  d4b_denies_looking = as.integer(
    coalesce(f_me_absent, 0L) == 1 & coalesce(f_review_absent, 0L) == 1),
  ## a documented absence on one disjunct only
  d4b_partial_absence = as.integer(
    (coalesce(f_me_absent, 0L) == 1 | coalesce(f_review_absent, 0L) == 1) &
      d4b_denies_looking == 0),
  fit_D4b = case_when(
    d4b_looks >= 1                                                   ~ "Documented fit",
    d4b_denies_looking == 1 | d4b_not_reported == 1                  ~ "Confirmed misfit",
    d4b_web == 1 | coalesce(f_review, 0L) == 1 |
      coalesce(f_feedback, 0L) == 1                                  ~ "Partial fit",
    ## Nothing met. A programme that documents none of these provisions offers no
    ## way for anyone, resident or city, to establish whether it works, so this is a
    ## documentation-evidenced misfit (route c), whether or not one disjunct is
    ## denied.
    d4b_partial_absence == 1                                         ~ "Confirmed misfit",
    TRUE                                                             ~ "Confirmed misfit")
)

## ---------------------------------------------------------------------------
## ROUTE (c) PREDICATE, reported rather than applied. Setting ROUTE_C_OPERATIVE to
## TRUE moves the route (c) misfits that fail route_c_ok to Indeterminate in D3a,
## D3b, D4a and D4b. It stays FALSE because one shared gate would give the four
## components' remaining misfits a common cause and correlate them by construction,
## which would bias the compounding analysis. The cells it would move are reported
## in 05_route_c_predicate_sensitivity below.
ROUTE_C_OPERATIVE <- FALSE
if (isTRUE(ROUTE_C_OPERATIVE)) {
  .rc_bad <- !A$route_c_ok
  .n0 <- c(D3a = sum(A$fit_D3a == "Confirmed misfit"), D3b = sum(A$fit_D3b == "Confirmed misfit"),
           D4a = sum(A$fit_D4a == "Confirmed misfit"), D4b = sum(A$fit_D4b == "Confirmed misfit"))
  A$fit_D3a[A$fit_D3a == "Confirmed misfit" & A$tech_demand == "Low (standardised)" & .rc_bad] <- "Indeterminate"
  A$fit_D3b[A$fit_D3b == "Confirmed misfit" &
              (is.na(A$disbursement) | A$disbursement == "Not stated") & .rc_bad] <- "Indeterminate"
  A$fit_D4a[A$fit_D4a == "Confirmed misfit" & A$st_resp_assigned == 0 & .rc_bad] <- "Indeterminate"
  A$fit_D4b[A$fit_D4b == "Confirmed misfit" & A$monitor_config == "Indeterminate" & .rc_bad] <- "Indeterminate"
  A$steward_fit[A$fit_D4a == "Indeterminate" & A$steward_fit != "Indeterminate" &
                  A$st_resp_assigned == 0 & .rc_bad] <- "Indeterminate"
  A$tech_fit[A$fit_D3a == "Indeterminate" & !is.na(A$tech_fit) &
               A$tech_fit != "Indeterminate" & .rc_bad] <- "Indeterminate"
  .n1 <- c(D3a = sum(A$fit_D3a == "Confirmed misfit"), D3b = sum(A$fit_D3b == "Confirmed misfit"),
           D4a = sum(A$fit_D4a == "Confirmed misfit"), D4b = sum(A$fit_D4b == "Confirmed misfit"))
  msg("  route (c) predicate APPLIED: %d misfit cells -> Indeterminate (%s)",
      sum(.n0 - .n1), paste(sprintf("%s %d->%d", names(.n0), .n0, .n1), collapse = "; "))
}

## Hard guard: any component emitting an off-scale verdict halts the pipeline.
.fitcols <- c("fit_D1","fit_D2","fit_D3a","fit_D3b","fit_D3c","fit_D4a","fit_D4b")
for (.v in .fitcols) {
  .bad <- setdiff(unique(A[[.v]]), FIT5)
  if (length(.bad)) stop(sprintf("%s emits off-scale verdict(s): %s",
                                 .v, paste(.bad, collapse = " | ")))
}
## Every component must have a reachable misfit route.
.nomisfit <- .fitcols[vapply(.fitcols, function(v) sum(A[[v]] == "Confirmed misfit") == 0, logical(1))]
if (length(.nomisfit))
  stop(sprintf("components with no reachable misfit route: %s",
               paste(.nomisfit, collapse = ", ")))
msg("Canonical verdict layer: 7 components on one 5-state scale; all seven have a reachable misfit route")

# -----------------------------------------------------------------------------
# MISFIT AND WEAKNESS INDICATORS
#   strict  = confirmed misfits only (used for compound-misfit analysis)
#   broad   = documented weaknesses (used only in sensitivity analysis)
# -----------------------------------------------------------------------------
A <- A %>% mutate(
  mf_eco    = ifelse(eco_fit    == "Indeterminate", NA_integer_, as.integer(eco_fit    == "Confirmed misfit")),
  mf_access = ifelse(access_fit == "Indeterminate", NA_integer_, as.integer(access_fit == "Confirmed misfit")),
  mf_tech   = ifelse(is.na(tech_fit) | tech_fit == "Indeterminate", NA_integer_,
                     as.integer(tech_fit == "Confirmed misfit")),
  mf_fin    = ifelse(fit_D3b == "Indeterminate" | fit_D3b == "Not applicable", NA_integer_,
                     as.integer(fit_D3b == "Confirmed misfit")),
  ## The strict set covers all seven components. Indeterminate and Not applicable
  ## are NA, never 0, as above.
  mf_admin   = ifelse(fit_D3c == "Indeterminate" | fit_D3c == "Not applicable", NA_integer_,
                      as.integer(fit_D3c == "Confirmed misfit")),
  mf_steward = ifelse(fit_D4a == "Indeterminate" | fit_D4a == "Not applicable", NA_integer_,
                      as.integer(fit_D4a == "Confirmed misfit")),
  mf_monitor = ifelse(fit_D4b == "Indeterminate" | fit_D4b == "Not applicable", NA_integer_,
                      as.integer(fit_D4b == "Confirmed misfit")),
  wk_access = ifelse(access_fit == "Indeterminate", NA_integer_,
                     as.integer(access_route %in% c("Owner-restricted pathway","Confirmed misfit"))),
  wk_tech   = ifelse(tech_applicable == 1, as.integer(n_enablers <= 1), NA_integer_),
  wk_admin  = ifelse(admin_profile == "Indeterminate", NA_integer_,
                     as.integer(admin_profile %in% c("No provision documented",
                                                     "Partial/mixed support"))),
  wk_steward= ifelse(steward_config == "Indeterminate", NA_integer_,
                     as.integer(steward_config %in% c("No maintenance architecture documented",
                                                      "Obligation only, bearer unclear",
                                                      "Responsibility + obligation, no support"))),
  wk_monitor= ifelse(monitor_config == "Indeterminate", NA_integer_,
                     as.integer(monitor_config %in% c("No provision documented","Feedback channel only"))),
  ## evaluability flags per domain (Stage-1 outcomes)
  ev_eco     = as.integer(eco_fit    != "Indeterminate"),
  ev_access  = as.integer(access_fit != "Indeterminate"),
  ev_tech    = as.integer(!is.na(tech_fit) & tech_fit != "Indeterminate"),
  ev_admin   = as.integer(admin_profile != "Indeterminate"),
  ev_steward = as.integer(steward_config != "Indeterminate"),
  ev_monitor = as.integer(monitor_config != "Indeterminate"),
  n_domains_evaluable = ev_eco + ev_access + ev_admin + ev_steward + ev_monitor
)

## -----------------------------------------------------------------------------
## ROUTE COMPOSITION OF EVERY MISFIT COUNT (universal rule 2)
## -----------------------------------------------------------------------------
## Universal rule 2 requires the route composition of every misfit count to be
## reported, so it is computed here from the same flags the verdicts use. D3a
## misfits are attributed by demand class, low demand to route (c) and medium or
## high demand to route (a), as SI table S4 reports them.
.rc_tab <- dplyr::bind_rows(
  tibble(component = "D1  Ecological-functional", route = "(a) absence-evidenced",
         n = sum(A$fit_D1 == "Confirmed misfit")),
  tibble(component = "D2  Tenure & authority",    route = "(a) absence-evidenced",
         n = sum(A$fit_D2 == "Confirmed misfit" & A$access_route == "Confirmed misfit")),
  tibble(component = "D2  Tenure & authority",    route = "(b) design-evidenced",
         n = sum(A$fit_D2 == "Confirmed misfit" & A$access_route != "Confirmed misfit")),
  tibble(component = "D3a Technical enablement",  route = "(c) documentation-evidenced",
         n = sum(A$fit_D3a == "Confirmed misfit" & A$tech_demand == "Low (standardised)")),
  tibble(component = "D3a Technical enablement",  route = "(a) absence-evidenced",
         n = sum(A$fit_D3a == "Confirmed misfit" & A$tech_demand != "Low (standardised)")),
  tibble(component = "D3b Financial accessibility", route = "(c) documentation-evidenced",
         n = sum(A$fit_D3b == "Confirmed misfit" &
                   (is.na(A$disbursement) | A$disbursement == "Not stated"))),
  tibble(component = "D3b Financial accessibility", route = "(b) design-evidenced",
         n = sum(A$fit_D3b == "Confirmed misfit" &
                   !(is.na(A$disbursement) | A$disbursement == "Not stated"))),
  tibble(component = "D3c Administrative access", route = "(a) absence-evidenced",
         n = sum(A$fit_D3c == "Confirmed misfit")),
  tibble(component = "D4a Stewardship",           route = "(c) documentation-evidenced",
         n = sum(A$fit_D4a == "Confirmed misfit" & A$st_resp_assigned == 0)),
  tibble(component = "D4a Stewardship",           route = "(b) design-evidenced",
         n = sum(A$fit_D4a == "Confirmed misfit" & A$st_resp_assigned != 0)),
  tibble(component = "D4b Monitoring",            route = "(c) documentation-evidenced",
         n = sum(A$fit_D4b == "Confirmed misfit"))
) %>% filter(n > 0) %>% mutate(pct_of_component = round(100 * n / ave(n, component, FUN = sum), 1))
save_tab(.rc_tab, "05_misfit_route_composition")

## How many misfit cells the route (c) predicate would move to Indeterminate, per
## component, if it were applied (ROUTE_C_OPERATIVE).
.rc_excl <- tibble(
  component = c("D3a", "D3b", "D4a", "D4b"),
  misfit_reported = c(sum(A$fit_D3a == "Confirmed misfit"), sum(A$fit_D3b == "Confirmed misfit"),
                     sum(A$fit_D4a == "Confirmed misfit"), sum(A$fit_D4b == "Confirmed misfit")),
  would_fail_predicate = c(
    sum(A$fit_D3a == "Confirmed misfit" & A$tech_demand == "Low (standardised)" & !A$route_c_ok, na.rm = TRUE),
    sum(A$fit_D3b == "Confirmed misfit" &
          (is.na(A$disbursement) | A$disbursement == "Not stated") & !A$route_c_ok, na.rm = TRUE),
    sum(A$fit_D4a == "Confirmed misfit" & A$st_resp_assigned == 0 & !A$route_c_ok, na.rm = TRUE),
    sum(A$fit_D4b == "Confirmed misfit" & A$monitor_config == "Indeterminate" & !A$route_c_ok, na.rm = TRUE))) %>%
  mutate(misfit_if_predicate_applied = misfit_reported - would_fail_predicate)
save_tab(.rc_excl, "05_route_c_predicate_sensitivity")

## The strict reading: the compound headline when documentation-evidenced misfits
## are set aside and only routes (a) and (b) count.
.is_c <- tibble(
  case_id = A$case_id,
  D3a = A$fit_D3a == "Confirmed misfit" & A$tech_demand == "Low (standardised)",
  D3b = A$fit_D3b == "Confirmed misfit" &
          (is.na(A$disbursement) | A$disbursement == "Not stated"),
  D4a = A$fit_D4a == "Confirmed misfit" & A$st_resp_assigned == 0,
  D4b = A$fit_D4b == "Confirmed misfit")
.mis_all <- (A$fit_D1  == "Confirmed misfit") + (A$fit_D2  == "Confirmed misfit") +
            (A$fit_D3a == "Confirmed misfit") + (A$fit_D3b == "Confirmed misfit") +
            (A$fit_D3c == "Confirmed misfit") + (A$fit_D4a == "Confirmed misfit") +
            (A$fit_D4b == "Confirmed misfit")
.mis_c   <- .is_c$D3a + .is_c$D3b + .is_c$D4a + .is_c$D4b
.mis_str <- .mis_all - .mis_c
.strict <- tibble(
  reading = c("all routes (headline)", "routes (a) and (b) only (strict)",
              "misfit only via route (c)"),
  n_programmes = c(sum(.mis_all > 0), sum(.mis_str > 0), sum(.mis_all > 0 & .mis_str == 0)),
  pct = round(100 * c(sum(.mis_all > 0), sum(.mis_str > 0),
                      sum(.mis_all > 0 & .mis_str == 0)) / nrow(A), 1))
save_tab(.strict, "05_compound_headline_by_route")

## -----------------------------------------------------------------------------
## EXEMPLAR REGISTER  --  regenerated every run, one case per point
## -----------------------------------------------------------------------------
## The register is built from the run, not kept as a static file, so every exemplar
## matches the verdicts it illustrates. No case may illustrate two points: points
## are filled in order, each takes the best-documented unused case, and an assigned
## case leaves the pool.
.pts <- list(
  list(id = "D1 ecological misfit",              f = A$fit_D1  == "Confirmed misfit"),
  list(id = "D2 route explicitly closed",        f = A$fit_D2  == "Confirmed misfit" &
                                                     A$access_route == "Confirmed misfit"),
  list(id = "D2 tenure-generated misfit",        f = A$fit_D2  == "Confirmed misfit" &
                                                     A$access_route != "Confirmed misfit"),
  list(id = "D3a absence-evidenced misfit",      f = A$fit_D3a == "Confirmed misfit" &
                                                     A$tech_demand != "Low (standardised)"),
  list(id = "D3a documentation-evidenced misfit",f = A$fit_D3a == "Confirmed misfit" &
                                                     A$tech_demand == "Low (standardised)"),
  list(id = "D3b design-evidenced misfit",       f = A$fit_D3b == "Confirmed misfit" &
                                                     !(is.na(A$disbursement) | A$disbursement == "Not stated")),
  list(id = "D3b documentation-evidenced misfit",f = A$fit_D3b == "Confirmed misfit" &
                                                      (is.na(A$disbursement) | A$disbursement == "Not stated")),
  list(id = "D3c documented absence",            f = A$fit_D3c == "Confirmed misfit"),
  list(id = "D4a design-evidenced misfit",       f = A$fit_D4a == "Confirmed misfit" & A$st_resp_assigned != 0),
  list(id = "D4a documentation-evidenced misfit",f = A$fit_D4a == "Confirmed misfit" & A$st_resp_assigned == 0),
  list(id = "D4b documentation-evidenced misfit",f = A$fit_D4b == "Confirmed misfit"),
  list(id = "zero-misfit programme",             f = .mis_all == 0),
  list(id = "compounding D3a x D4a",             f = A$fit_D3a == "Confirmed misfit" &
                                                     A$fit_D4a == "Confirmed misfit"),
  list(id = "compounding D4a x D4b",             f = A$fit_D4a == "Confirmed misfit" &
                                                     A$fit_D4b == "Confirmed misfit"))
.depth <- doc$n_url_unique[match(A$case_id, doc$case_id)]
## Points whose eligible pool is small enough that the paper enumerates it (D1's
## seven misfits, D2's eleven explicit closures). The whole pool is reserved, since
## a case named in an enumeration is already used.
.ENUMERATED <- c("D1 ecological misfit", "D2 route explicitly closed")
.depth[is.na(.depth)] <- 0L
.used <- character(0); .reg <- list()
for (.pt in .pts) {
  .ok <- which(.pt$f %in% TRUE & !(A$case_id %in% .used))
  if (!length(.ok)) next
  if (.pt$id %in% .ENUMERATED) .used <- c(.used, A$case_id[which(.pt$f %in% TRUE)])
  ## best documented first, then lowest case id so the pick is deterministic
  .ok <- .ok[order(-.depth[.ok], suppressWarnings(as.numeric(A$case_id[.ok])))]
  .take <- head(.ok, 3)
  .used <- c(.used, A$case_id[.take])
  .reg[[length(.reg) + 1]] <- tibble(
    point = .pt$id, rank = seq_along(.take), case_id = A$case_id[.take],
    city = A$city[.take], country = A$country[.take],
    n_source_urls = .depth[.take], n_misfit = .mis_all[.take],
    eligible_pool = length(which(.pt$f %in% TRUE)))
}
.exreg <- bind_rows(.reg)
stopifnot(!any(duplicated(.exreg$case_id)))   # the no-reuse rule, asserted
save_tab(.exreg, "05_exemplar_register")
msg("  exemplar register: %d points, %d cases, no case used twice",
    length(unique(.exreg$point)), nrow(.exreg))

## -----------------------------------------------------------------------------
## STRENGTH REGISTER  --  one documented-fit exemplar per component
## -----------------------------------------------------------------------------
## The misfit register shows what fails, so this register shows what holding a
## condition looks like. Three selection rules apply, all mechanical:
##   (1) no case is used twice and countries are capped (below), since ranking on
##       documentation depth alone returns an almost entirely United States table
##       (301 of the 707 records);
##   (2) the scarcest pool picks first, so a component with hundreds of candidates
##       does not spend a country that a constrained component needs;
##   (3) within those constraints, best documented first, then lowest case id, as
##       in the misfit register.
## The trade column reads the same verdict vector as the rest of the analysis, so an
## exemplar's own misfits are reported alongside its strength.
.STR_LAB <- c(fit_D1  = "D1 Ecological-functional fit",
              fit_D2  = "D2 Tenure and authority access",
              fit_D3a = "D3a Technical enablement",
              fit_D3b = "D3b Financial accessibility",
              fit_D3c = "D3c Administrative access",
              fit_D4a = "D4a Maintenance responsibility and support",
              fit_D4b = "D4b Monitoring, feedback and review")
.FCV  <- names(.STR_LAB)
.Vmat <- as.data.frame(A[.FCV], stringsAsFactors = FALSE)
.mmat <- sapply(.Vmat, function(x) x == "Confirmed misfit")
.fmat <- sapply(.Vmat, function(x) x == "Documented fit")
.spool <- vapply(.FCV, function(k) sum(.Vmat[[k]] == "Documented fit"), integer(1))
## Three exemplars per component show the range within which a component is held. No
## country supplies two exemplars of the same component and no country appears more
## than twice in the table.
.N_EACH <- 3L; .CAP <- 2L
.uc <- character(0); .cn <- integer(0); .sreg <- list()
for (.k in .FCV[order(.spool)]) {
  .took <- character(0); .rows <- list()
  for (.r in seq_len(.N_EACH)) {
    .ok <- which(.Vmat[[.k]] == "Documented fit" & !(A$case_id %in% .uc))
    .ok <- .ok[!(A$country[.ok] %in% .took)]
    .ok <- .ok[vapply(A$country[.ok],
                      function(.cc) (if (is.na(.cn[.cc])) 0L else .cn[.cc]) < .CAP,
                      logical(1))]
    if (!length(.ok)) break
    .ok <- .ok[order(-.depth[.ok], suppressWarnings(as.numeric(A$case_id[.ok])))]
    .i  <- .ok[1]
    .uc <- c(.uc, A$case_id[.i]); .took <- c(.took, A$country[.i])
    .cc <- A$country[.i]; .cn[.cc] <- (if (is.na(.cn[.cc])) 0L else .cn[.cc]) + 1L
    .rows[[.r]] <- tibble(
      component = unname(.STR_LAB[.k]), rank = .r, case_id = A$case_id[.i],
      city = A$city[.i], country = A$country[.i],
      programme = as.character(A$programme[.i]), lead_body = as.character(A$lead_body[.i]),
      n_source_urls = .depth[.i], documented_fit_pool = unname(.spool[.k]),
      n_misfit = .mis_all[.i],
      trades = paste(sub("^fit_", "", .FCV[.mmat[.i, ]]), collapse = ", "))
  }
  .sreg[[.k]] <- bind_rows(.rows)
}
.streg <- bind_rows(.sreg[.FCV[.FCV %in% names(.sreg)]])
stopifnot(!any(duplicated(.streg$case_id)),
          max(table(.streg$country)) <= .CAP,
          all(table(.streg$component) == .N_EACH),
          !any(duplicated(.streg[c("component", "country")])))

## English gloss for programmes named in another language. These are editorial
## translations, not coded data: `programme` stays as recorded from the official
## page and `programme_display` carries the native name with the gloss in square
## brackets. Keyed on case_id so a gloss cannot attach to the wrong programme.
.GLOSS <- c(
  "21"  = "Green Property Tax",
  "96"  = "Support for installing a rainwater collector",
  "19"  = "Property tax discount, native trees",
  "383" = "Targeted grants from the Pruszków city budget for small-retention works",
  "394" = "Financial contribution for rainwater management",
  "171" = "More Green for Nuremberg",
  "7"   = "Subsidy for roof and façade greening",
  "347" = "Green-Blue Subsidy, Enschede",
  "335" = "Green Roofs Subsidy, Amersfoort",
  "128" = "Climate Bonus",
  "199" = "Provision of rainwater collection tanks for residents",
  "390" = "Small-retention subsidy",
  "243" = "Izumi rainwater storage tank purchase subsidy; septic tank conversion subsidy")
## Where the coders already carried a gloss themselves the native name is kept and
## the trailing "/ english" form is dropped, so one convention holds throughout.
.strip_slash <- function(x) sub("\\s*/\\s*small-retention subsidy$", "", x)
.streg$programme_display <- vapply(seq_len(nrow(.streg)), function(.j) {
  .nm <- .strip_slash(.streg$programme[.j])
  .i  <- match(as.character(.streg$case_id[.j]), names(.GLOSS))
  if (is.na(.i)) .nm else sprintf("%s [%s]", .nm, unname(.GLOSS[.i]))
}, character(1))
.orphan <- setdiff(names(.GLOSS), as.character(.streg$case_id))
if (length(.orphan))
  msg("  NOTE  %d gloss(es) unused because selection changed: %s",
      length(.orphan), paste(.orphan, collapse = " "))
msg("  strength register: %d of %d exemplars carry an English gloss",
    sum(grepl("\\[", .streg$programme_display)), nrow(.streg))
save_tab(.streg, "05_strength_exemplars")

## PROGRAMMES CLEARING EVERY CONDITION, counted on documented fit rather than on
## absence of misfit, since a programme can carry no misfit while some components
## sit at partial or indeterminate. Only a positive verdict on all seven means the
## whole chain was evidenced.
.nfit_all <- rowSums(.fmat, na.rm = TRUE)
.allseven <- tibble(case_id = A$case_id[.nfit_all == 7], city = A$city[.nfit_all == 7],
                    country = A$country[.nfit_all == 7],
                    programme = as.character(A$programme[.nfit_all == 7]),
                    lead_body = as.character(A$lead_body[.nfit_all == 7]),
                    n_source_urls = .depth[.nfit_all == 7])
save_tab(.allseven, "05_all_seven_conditions")
msg("  strength register: %d exemplars across %d components and %d countries; %d programmes clear all seven",
    nrow(.streg), length(unique(.streg$component)), length(unique(.streg$country)),
    nrow(.allseven))

msg("  compound headline: all routes %d (%.1f%%); strict (a)+(b) %d (%.1f%%); route-(c)-only %d (%.1f%%)",
    .strict$n_programmes[1], .strict$pct[1], .strict$n_programmes[2], .strict$pct[2],
    .strict$n_programmes[3], .strict$pct[3])

msg("  route (c): %d misfit cells across four components; predicate would move %d of them to Indeterminate",
    sum(.rc_tab$n[grepl("^\\(c\\)", .rc_tab$route)]), sum(.rc_excl$would_fail_predicate))

A <- A %>% left_join(doc, by = "case_id")

## ---- Fit profile table (the paper's core per-programme object) ---------
profile <- A %>% select(case_id, city, country, region,
                        eco_fit, spatial_response, access_route, access_fit,
                        tech_demand, tech_grade, tech_fit,
                        payment_config, coverage_scope,
                        admin_profile, steward_config, steward_fit, monitor_config,
                        n_domains_evaluable)
save_tab(profile, "05_programme_fitness_profiles")

## ---- Domain summaries, programme-weighted and country-standardised ---------
fit_vars <- c("eco_fit","access_fit","tech_fit","fin_barrier","admin_profile",
              "steward_config","monitor_config","spatial_response","tech_grade","access_route")
fit_summary <- map_dfr(fit_vars, function(v) {
  d <- A %>% mutate(.val = as.character(.data[[v]]))
  dist_table(d, ".val") %>% mutate(variable = v) %>% rename(level = .val)
})
save_tab(fit_summary, "05_fitness_distributions")

msg("Fit domains complete.")
for (v in c("eco_fit","access_fit","tech_fit","fin_barrier")) {
  tb <- table(A[[v]], useNA = "no")
  msg("  %-11s : %s", v, paste(sprintf("%s=%d", names(tb), tb), collapse = "  "))
}
