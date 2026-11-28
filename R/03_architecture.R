# =============================================================================
# 03_architecture.R  |  PROGRAMME ARCHITECTURE
# The programme's component parts: what it seeks to do, for whom, through which
# means. Architecture is descriptive; it is NOT fit. It supplies (a) RQ1,
# (b) the active variables for the typology, (c) predictors in Stage-2 models.
#
# Every variable is defined exactly once. Where a coded field carries more
# detail than a single indicator can hold (E-7, E-13, E-14, E-19, D-4, D-5,
# E-18, F-4, A-7i), the detail is preserved as separate named items and only
# summarised later, in 04_configurations.R.
# =============================================================================

arch <- raw %>% transmute(
  case_id,

  # ===========================================================================
  # B | ENVIRONMENTAL ORIENTATION
  # ===========================================================================
  ## VOCABULARY WIDTH. The patterns include the synonyms coders used for each of the
  ## five objective families ("runoff reduction", "potable water savings", "shade
  ## and cooling", "pollinator habitat"), drawn from the values in the coded field.
  ## A record with no objective at all is still Indeterminate.
  obj_storm    = multi_has(v_B5, "stormwater|storm water|flood|runoff|run-off|drainage|sewer overflow|water retention|retention|infiltration|permeab"),
  obj_heat     = multi_has(v_B5, "urban heat|heat|cooling|shade|shading|temperature|heat island"),
  obj_biodiv   = multi_has(v_B5, "biodiversity|habitat|pollinator|ecolog|native (planting|species|vegetation)|greening|green space|wildlife"),
  obj_drought  = multi_has(v_B5, "drought|water conservation|water conserv|water saving|water efficien|potable water|xeriscap|irrigation"),
  obj_amenity  = multi_has(v_B5, "amenity|aesthetic|liveab|livab|quality of life|recreation|streetscape"),
  obj_n        = obj_storm + obj_heat + obj_biodiv + obj_drought + obj_amenity,
  obj_stated   = as.integer(obj_n > 0),
  obj_inferred = as.integer(is_inferred(v_B5)),

  haz_storm    = multi_has(v_B6, "stormwater|flood"),
  haz_heat     = multi_has(v_B6, "urban heat"),
  haz_air      = multi_has(v_B6, "air quality"),
  haz_drought  = multi_has(v_B6, "drought"),
  haz_erosion  = multi_has(v_B6, "erosion"),
  haz_coastal  = multi_has(v_B6, "coastal"),
  haz_biodiv   = multi_has(v_B6, "biodiversity loss"),
  haz_n        = haz_storm + haz_heat + haz_air + haz_drought + haz_erosion +
                 haz_coastal + haz_biodiv,

  obj_class = case_when(
    obj_n == 0 | is.na(obj_n)         ~ NA_character_,
    obj_n >= 3                        ~ "Multi-objective (3+)",
    obj_storm == 1 & obj_drought == 1 ~ "Stormwater + water conservation",
    obj_storm == 1                    ~ "Stormwater-led",
    obj_drought == 1                  ~ "Water-conservation-led",
    obj_heat == 1                     ~ "Heat-led",
    obj_biodiv == 1                   ~ "Biodiversity-led",
    TRUE                              ~ "Amenity/other"),

  # ===========================================================================
  # B-7 / G-4 | SPATIAL ORIENTATION (spatial responsiveness, not site fit)
  # ===========================================================================
  spatial_target = pick_option(v_B7, c(
    "Equity/vulnerability zones" = "equity|vulnerab|low-income",
    "Watershed/sewershed"        = "watershed|sewershed|catchment",
    "Priority zones"             = "priority zone|priority area|f\u00f6rdergebiet|programmgebiet",
    "Citywide"                   = "citywide|city-wide|service-area",
    "Not stated"                 = "not stated")),
  equity_target = pick_option(v_G4, c(
    "Vulnerable populations"  = "vulnerable population",
    "Low-income/equity zones" = "low-income|equity zone|income-condition|means-test|qpv",
    "Hazard-exposure zones"   = "hazard-exposure|hazard exposure",
    "Citywide"                = "citywide|city-wide|service-area",
    "Not stated"              = "not stated")),
  targeted_prog = as.integer(
    spatial_target %in% c("Priority zones", "Watershed/sewershed", "Equity/vulnerability zones") |
    equity_target %in% c("Hazard-exposure zones", "Low-income/equity zones", "Vulnerable populations")),
  equity_targeted = as.integer(equity_target %in% c("Low-income/equity zones",
                                                    "Vulnerable populations")),

  # ===========================================================================
  # E-1..E-7 | INTERVENTION PORTFOLIO
  # E-1 to E-6 are coded fields; the remainder are recovered from the E-7 free
  # text, which is non-empty for 648 of 707 cases and would otherwise be lost.
  # ===========================================================================
  m_greenroof = yes1(v_E1),
  m_facade    = yes1(v_E2),
  m_raingard  = yes1(v_E3),
  ## "Entsiegelung" is German for unsealing/depaving and belongs here, not with planting
  m_depave    = pmax(yes1(v_E4), kw_pos(v_E7, "entsiegel|unsealing|desealing"), na.rm = TRUE),
  m_trees     = yes1(v_E5),
  ## Measure 1 covers capture, storage and reuse: rainwater harvesting is absorbed
  ## into it, greywater is not.
  ##   ABSORB harvesting -- 23 records, 21 already carry E-6; the other two (87
  ##     Lille, 100 Paris) document cistern-type capture against a silent E-6.
  ##   REJECT greywater -- 15 records, 13 already carry E-6; the other two (72
  ##     Frederiksberg, 571 Minneapolis) code E-6 as an explicit "No", so absorbing
  ##     it would set the measure on programmes that deny it. Greywater reuse also
  ##     has no vegetated or soil-based mechanism, so it is not nature-based.
  m_barrel    = pmax(yes1(v_E6),
                     kw_pos(v_E7, "rainwater harvest|rainwater collect"), na.rm = TRUE),
  m_infiltr   = pmax(kw_pos(v_E7, "infiltrat|soakaway|dry ?well|versickerung|\u6d78\u900f|drainage pit"), 0, na.rm = TRUE),
  m_disconn   = pmax(kw_pos(v_E7, "downspout|disconnect|abkopp"), 0, na.rm = TRUE),
  ## The patterns come from a classification of all 707 E-7 strings against written
  ## operational definitions (data/E7_MEASURE_CLASSIFICATION.csv), and 16_verify.R
  ## asserts that they still reproduce it.
  ##
  ## OPERATIONAL DEFINITION -- turf replacement: the programme supports REMOVING or
  ## CONVERTING existing turf/lawn/grass to another surface or planting. Incidental
  ## lawn mentions (mowers, clippings, lawn-care education, grass swales, grass
  ## pavers, lawn watering) are stripped before matching, not counted.
  ##
  ## OPERATIONAL DEFINITION -- native/drought planting: the programme supports
  ## installing native, drought-tolerant, low-water, water-wise, pollinator,
  ## meadow/wildflower or climate-adapted vegetation.
  m_planting  = pmax(kw_pos(v_E7, M_PAT$planting), 0, na.rm = TRUE),
  m_turf      = pmax(kw_pos(gsub(M_PAT$turf_neg, " ", tolower(v_E7)), M_PAT$turf), 0, na.rm = TRUE),
  ## Rainwater harvesting overlaps rain barrels (E-6) and is kept separate from greywater
  m_greywater = pmax(kw_pos(v_E7, "greywater|grey water|water reuse"), 0, na.rm = TRUE),
  m_rainharv  = pmax(kw_pos(v_E7, "rainwater harvest|rainwater collect"), 0, na.rm = TRUE),
  m_compost   = pmax(kw_pos(v_E7, "compost|mulch bin|leaf mould|leaf mold|soil improver"), 0, na.rm = TRUE),
  ## PONDS, WETLANDS AND SWALES count only where the mention is citizen-scale: the
  ## pond term must appear with citizen-measure context (rain garden, cistern,
  ## permeable, native planting, downspout, resident/homeowner) and without a
  ## municipal-asset or negation marker (municipal, city-owned, regional,
  ## street/right-of-way, park, "none documented"). The excluded set is emitted
  ## below.
  m_pond      = pmax(kw_pos(v_E7, "pond|wetland|swale") *
                       kw(v_E7, "rain ?garden|cistern|permeable|native plant|downspout|rain barrel|resident|homeowner|property owner|garden") *
                       (1 - kw(v_E7, "municipal|city-owned|regional |public park|street |right-of-way|none documented")),
                     0, na.rm = TRUE),
  ## The raw side uses kw_pos() too, so "excluded" means named and not negated, but
  ## failing the citizen-scale test.
  m_pond_excluded = pmax(kw_pos(v_E7, "pond|wetland|swale") - m_pond, 0, na.rm = TRUE),
  m_soil      = pmax(kw_pos(v_E7, "soil amend|soil improv|topsoil|bodenverbesser"), 0, na.rm = TRUE),

  ## Row sums are NA-safe, and NA is kept only where every component is missing, the
  ## one case where the count is unknown rather than partly documented. The measure
  ## set comes from MEASURES$var in 00b_design.R, and 16_verify.R asserts that no
  ## module enumerates measures independently.
  n_measures  = ifelse(rowSums(!is.na(across(all_of(MEASURES$var)))) == 0,
                       NA_integer_,
                       rowSums(across(all_of(MEASURES$var)), na.rm = TRUE)),
  ## n_measures counts the primary taxonomy used for portfolio and demand classes,
  ## and n_measures_all adds the secondary categories recovered from E-7, so a
  ## portfolio made entirely of secondary measures counts as the measures it
  ## documents. Compost and soil amendment remain descriptive-only. m_rainharv is
  ## absorbed into m_barrel, so it is not counted here again; it stays as a named
  ## descriptive flag.
  n_measures_sec = rowSums(cbind(m_greywater, m_compost, m_soil),
                           na.rm = TRUE),
  n_measures_all = ifelse(is.na(n_measures) & n_measures_sec == 0, NA_integer_,
                          coalesce(n_measures, 0L) + n_measures_sec),
  ## Applicability uses the full measure set, so programmes documenting only
  ## secondary measures (lawn-to-desert-landscape conversion, for example) are
  ## assessed. n_measures itself keeps the primary taxonomy, so the demand classes,
  ## portfolio labels and D3a tiers are unaffected.
  measures_documented = as.integer(coalesce(n_measures_all, n_measures) > 0),

  portfolio = case_when(
    is.na(n_measures) | n_measures == 0                     ~ NA_character_,
    (m_greenroof + m_facade) > 0 & n_measures >= 3          ~ "Mixed incl. building-integrated",
    (m_greenroof + m_facade) > 0                            ~ "Building-integrated",
    (m_raingard + m_depave + m_infiltr) > 0 & m_barrel == 1 ~ "Ground + storage",
    (m_raingard + m_depave + m_infiltr) > 0                 ~ "Ground/infiltration",
    m_barrel == 1                                           ~ "Storage only",
    m_trees == 1                                            ~ "Trees/planting only",
    TRUE                                                    ~ "Other/single measure"),

  tech_demand = case_when(
    is.na(n_measures) | n_measures == 0        ~ NA_character_,
    (m_greenroof + m_facade) > 0               ~ "High (building-integrated)",
    (m_raingard + m_depave + m_infiltr + m_pond) > 0 ~ "Medium (ground-modifying)",
    TRUE                                       ~ "Low (standardised)"),
  tech_demand = factor(tech_demand, levels = c("Low (standardised)",
                                               "Medium (ground-modifying)",
                                               "High (building-integrated)")),
  maint_demand = case_when(
    is.na(n_measures) | n_measures == 0            ~ NA_character_,
    (m_greenroof + m_facade + m_raingard) > 0      ~ "High",
    (m_trees + m_depave + m_infiltr) > 0           ~ "Medium",
    TRUE                                           ~ "Low"),
  maint_demand = factor(maint_demand, levels = c("Low", "Medium", "High")),

  # ===========================================================================
  # C-8..C-16 | ACTOR ELIGIBILITY (documented Yes and explicit No kept apart)
  # ===========================================================================
  el_home   = yes1(v_C8),   ex_home   = no1(v_C8),
  el_land   = yes1(v_C9),   ex_land   = no1(v_C9),
  el_coop   = yes1(v_C11),  ex_coop   = no1(v_C11),
  el_school = yes1(v_C12),  ex_school = no1(v_C12),
  el_ngo    = yes1(v_C13),  ex_ngo    = no1(v_C13),
  el_sme    = yes1(v_C14),  ex_sme    = no1(v_C14),
  el_socho  = yes1(v_C15),  ex_socho  = no1(v_C15),
  el_inform = yes1(v_C16),  ex_inform = no1(v_C16),

  ten_raw = strip_qual(v_C10),
  ten_status = case_when(
    str_detect(ten_raw, regex("^not stated|^not applicable|^cannot verify", TRUE)) ~ "not_stated",
    str_detect(ten_raw, regex("^yes.*conditional", TRUE)) |
      (str_detect(ten_raw, regex("^yes", TRUE)) &
       str_detect(ten_raw, regex("consent|approval|permission", TRUE)))            ~ "conditional",
    str_detect(ten_raw, regex("^yes", TRUE))                                       ~ "direct",
    str_detect(ten_raw, regex("^no\\b|^no[-,;.]", TRUE))                           ~ "excluded",
    TRUE                                                                           ~ NA_character_),
  el_tenant_direct = as.integer(ten_status == "direct"),
  el_tenant_cond   = as.integer(ten_status == "conditional"),
  ex_tenant        = as.integer(ten_status == "excluded"),

  d7_tenant_path = yes1(v_D7),
  g2_tenant_path = yes1(v_G2),
  tenant_pathway = pmax(d7_tenant_path, g2_tenant_path, na.rm = TRUE),

  n_actor_types = el_home + el_land + el_coop + el_school + el_ngo + el_sme +
                  el_socho + el_inform + pmax(el_tenant_direct, el_tenant_cond, na.rm = TRUE),
  actor_breadth = case_when(
    is.na(n_actor_types)                         ~ NA_character_,
    el_inform == 1 | el_ngo == 1                 ~ "Civil society / informal included",
    el_school == 1 | el_sme == 1 | el_socho == 1 ~ "Institutional actors included",
    n_actor_types >= 1                           ~ "Individual property actors only",
    TRUE                                         ~ "None documented"),

  # ===========================================================================
  # E-8..E-14 | INSTRUMENT PACKAGE
  # ===========================================================================
  i_grant    = yes1(v_E8),
  i_taxreb   = yes1(v_E9),
  i_loan     = yes1(v_E10),
  i_discount = yes1(v_E11),
  i_reward   = pmax(yes1(v_E12),
                    kw(v_E12, "recognition|award|label|certif|competition|plaque"), na.rm = TRUE),
  i_inkind   = pmax(kw(v_E11, "free of charge|donated|in-kind|no cost|city (supplies|installs)"),
                    kw(v_E8,  "in-kind|city installs|free of charge|no cost to"),
                    kw(v_E25, "in-kind|city installs|free of charge"), na.rm = TRUE),

  ## E-13, kept as specific types rather than only as a collapsed category
  adv_multiple   = kw(v_E13, "multiple"),
  adv_guides     = pmax(kw(v_E13, "guide|manual|brochure|factsheet|handbook"), adv_multiple, na.rm = TRUE),
  adv_helpdesk   = pmax(kw(v_E13, "helpdesk|hotline|phone|contact point|advice line"), adv_multiple, na.rm = TRUE),
  adv_sitevisits = pmax(kw(v_E13, "site visit|on-?site|consultation visit"), adv_multiple, na.rm = TRUE),
  adv_type = pick_option(v_E13, c(
    "Multiple types" = "multiple",
    "Site visits"    = "site visit",
    "Helpdesk"       = "helpdesk|hotline|phone:|contact point",
    ## includes the harmonised wording "Advice/contact support stated"
    "Guides only"    = "guide|advice/contact support",
    "None"           = "none|not stated")),
  i_advice = as.integer(adv_type %in% c("Guides only", "Helpdesk", "Site visits", "Multiple types")),
  ## E-13 offers "None" as a controlled option, a documented absence, and "Not
  ## stated", silence; the technical requirement test needs the difference. SILENCE
  ## IS NOT ABSENCE. E-13's absence value is coded as the compound "None/Not stated"
  ## in all 81 occurrences, which cannot establish a documented absence, so
  ## adv_absent is set only by an unambiguous absence and the compound falls through
  ## to NA (Indeterminate). D-8 ("No") remains a valid explicit absence
  ## (adv_absent_el in 05_fitness.R).
  adv_absent = as.integer(str_detect(strip_qual(v_E13), regex("^none", ignore_case = TRUE)) &
                          !str_detect(strip_qual(v_E13), regex("^none\\s*/\\s*not stated", ignore_case = TRUE))),

  ## E-14 free text: support no coded instrument variable captures (598 cases)
  x_freematerials  = pmax(kw(v_E14, "free (material|plant|tree|barrel|seed)|materials provided|kostenlos"),
                          kw(v_E11, "free of charge|donated|no cost"), na.rm = TRUE),
  x_workshops      = kw(v_E14, "workshop|training|course|webinar|demonstration|schulung"),
  x_contractorlist = kw(v_E14, "contractor list|approved installer|vendor list|preferred supplier"),
  x_voucher        = kw(v_E14, "voucher|coupon|gutschein"),
  x_billcredit     = pmax(kw(v_E14, "bill credit|fee credit|utility credit"),
                          kw(v_E9,  "credit|fee reduction"), na.rm = TRUE),

  instrument_pkg = case_when(
    is.na(i_grant) & is.na(i_taxreb) & is.na(i_discount) & is.na(i_inkind) ~ NA_character_,
    (i_inkind == 1 | i_discount == 1) & i_advice == 1                      ~ "Direct provision + advice",
    (i_inkind == 1 | i_discount == 1)                                      ~ "Direct provision",
    (i_grant == 1 | i_taxreb == 1) & i_advice == 1                         ~ "Financial + technical",
    (i_grant == 1 | i_taxreb == 1)                                         ~ "Financial only",
    i_advice == 1                                                          ~ "Technical only",
    TRUE                                                                   ~ "Other/unclear"),

  # ===========================================================================
  # E-19..E-25 | FINANCIAL CALIBRATION
  # Currencies are NOT converted: exchange-rate and purchasing-power conversion
  # would add error the dataset cannot support. Amounts are analysed within
  # currency and banded by within-currency tertiles (computed after transmute).
  # ===========================================================================
  cap_text       = strip_qual(v_E19),
  cap_documented = as.integer(!str_detect(cap_text,
                     regex("^(not stated|not applicable|cannot verify)", ignore_case = TRUE))),
  cap_currency = case_when(
    cap_documented != 1                                       ~ NA_character_,
    str_detect(cap_text, "\u20ac|EUR|euro")                   ~ "EUR",
    ## A bare "$" is resolved from the country field (212 US, 25 CA, 2 AU, plus
    ## SGD/NZD/TWD singletons) rather than pooled, so caps in different currencies
    ## never share cut points.
    str_detect(cap_text, "USD")                               ~ "USD",
    str_detect(cap_text, regex("CAD|C\\$", TRUE))              ~ "CAD",
    str_detect(cap_text, regex("AUD|A\\$", TRUE))              ~ "AUD",
    str_detect(cap_text, "\\$") & country == "United States"   ~ "USD",
    str_detect(cap_text, "\\$") & country == "Canada"          ~ "CAD",
    str_detect(cap_text, "\\$") & country == "Australia"       ~ "AUD",
    str_detect(cap_text, "\\$") & country == "New Zealand"     ~ "NZD",
    str_detect(cap_text, "\\$") & country == "Singapore"       ~ "SGD",
    str_detect(cap_text, "\\$")                                ~ "Other dollar",
    str_detect(cap_text, "\u00a5|JPY|\u5186")                 ~ "JPY",
    str_detect(cap_text, regex("PLN|z\u0142", TRUE))          ~ "PLN",
    str_detect(cap_text, "\u00a3|GBP")                        ~ "GBP",
    str_detect(cap_text, regex("R\\$|BRL", TRUE))             ~ "BRL",
    ## Named minor currencies are kept SEPARATE rather than pooled into one band:
    ## they are 1-2 records each, so they fall below the 12-record banding floor
    ## and are correctly left unbanded instead of banded against each other.
    str_detect(cap_text, regex("CHF", TRUE))                  ~ "CHF",
    str_detect(cap_text, regex("DKK", TRUE))                  ~ "DKK",
    str_detect(cap_text, regex("HUF", TRUE))                  ~ "HUF",
    str_detect(cap_text, regex("MYR", TRUE))                  ~ "MYR",
    str_detect(cap_text, regex("NOK", TRUE))                  ~ "NOK",
    TRUE                                                      ~ NA_character_),
  cap_amount = ifelse(cap_documented == 1,
                      first_num(str_extract(str_remove_all(cap_text, "[,\u00a0]"),
                                            "[0-9]{2,9}(\\.[0-9]+)?")), NA_real_),
  cap_pct    = first_num(str_extract(cap_text, "[0-9]{1,3}(?= ?%)")),

  incentive_basis = pick_option(v_E20, c(
    "% of eligible costs"     = "% of eligible|percentage of",
    "Per m2/unit"             = "per m|per unit|/unit",
    "Flat per intervention"   = "flat",
    "Custom/project-specific" = "custom|project-specific",
    "Not stated"              = "not stated")),
  ## disb_not_applicable flags an E-22 that documents non-applicability ("Not
  ## applicable -- no cash disbursement to residents"), which norm_txt/NA_PAT would
  ## otherwise merge with silence. No record carries it, and 16_verify.R asserts
  ## that.
  disb_not_applicable = as.integer(str_detect(norm_txt(v_E22), NA_PAT) %in% TRUE),
  disbursement = pick_option(v_E22, c(
    ## includes "Payment after completion/document review as stated" and "Payment by
    ## mailed check after final approval", both reimbursement
    "Reimbursement"  = "reimburse|payment after (completion|final approval)|paid after (completion|install)|mailed check after",
    "Upfront/vendor" = "upfront|before install|point of sale|voucher|city pays|direct-vendor",
    "Milestone"      = "milestone",
    "Fiscal credit"  = "fiscal credit|bill reduction",
    "Not stated"     = "not stated")),
  ## A milestone schedule says payment is staged, not when the first tranche lands,
  ## and staged-after-completion (applicant fronts) and staged-in-advance (city
  ## fronts) sit on opposite sides of this test. Milestone therefore yields NA
  ## (indeterminate) unless the coded record documents the timing, and these records
  ## are listed in the milestone case table. Both E-22 and E-25 are read: Zilina
  ## (395) documents an advance tranche in E-25, while Amersfoort ("90% of the
  ## subsidy in advance"), Tourcoing (in-kind provision during installation) and
  ## Laguna Niguel (direct-install cost sharing) document it in E-22. An in-kind or
  ## direct-install milestone counts as no pre-financing, since there is no cost for
  ## the resident to front.
  milestone_advance_documented = as.integer(
    disbursement == "Milestone" &
      (str_detect(strip_qual(v_E25), regex("tranche|advance|in advance|paid up front",
                                           ignore_case = TRUE)) %in% TRUE |
       str_detect(strip_qual(v_E22), regex("tranche|advance|in advance|paid up front|in-kind|direct.install|city (supplies|installs)",
                                           ignore_case = TRUE)) %in% TRUE)),
  prefinancing_required = case_when(
    disbursement == "Reimbursement"                          ~ 1L,
    disbursement %in% c("Upfront/vendor", "Fiscal credit")   ~ 0L,
    disbursement == "Milestone" & milestone_advance_documented == 1 ~ 0L,
    disbursement == "Milestone"                              ~ NA_integer_,
    TRUE ~ NA_integer_),

  cost_design  = multi_has(v_E21, "design|planning"),
  cost_install = multi_has(v_E21, "installation"),
  cost_permit  = multi_has(v_E21, "permitting"),
  cost_maint   = multi_has(v_E21, "maintenance"),
  cost_monitor = multi_has(v_E21, "monitoring"),
  n_cost_types = multi_n(v_E21),
  coverage_scope = case_when(
    is.na(v_E25) | str_detect(strip_qual(v_E25),
        regex("^(not stated|not applicable|cannot verify)", ignore_case = TRUE)) ~ NA_character_,
    kw(v_E25, "100%|full cost|entire cost|all costs|covers all|free of charge") == 1 &
      kw(v_E25, "exclud|not covered") == 0                             ~ "Full",
    kw(v_E25, "exclud|not covered|only materials|up to|cap|max") == 1   ~ "Partial/capped",
    TRUE                                                               ~ "Scope unclear"),

  funding_source = pick_option(v_E23, c(
    "Mixed"                  = "^mixed",
    "Utility/stormwater fee" = "utility|stormwater fee|wasser",
    "State/national grant"   = "state/national|national grant",
    "Donor/foundation"       = "donor|foundation",
    "Municipal budget"       = "municipal",
    "Not stated"             = "not stated")),
  funding_horizon = pick_option(v_E24, c(
    "Recurring annual" = "recurring",
    "Fixed-term"       = "fixed-term",
    "Pilot"            = "pilot",
    "Not stated"       = "not stated")),

  # ===========================================================================
  # D-1..D-8 | PROCEDURAL / ADMINISTRATIVE PROVISIONS
  # ===========================================================================
  d1_guide   = ternary(v_D1),
  ## Three evidence states are preserved. p_guide scores documented provision;
  ## guide_state records whether a zero is a documented absence or a silence.
  p_guide    = case_when(d1_guide == "yes" ~ 2L, d1_guide == "partial" ~ 1L,
                         d1_guide %in% c("no", "not_stated") ~ 0L, TRUE ~ NA_integer_),
  guide_state = case_when(d1_guide %in% c("yes", "partial") ~ "documented present",
                          d1_guide == "no"                  ~ "documented absent",
                          d1_guide == "not_stated"          ~ "not documented",
                          TRUE ~ NA_character_),
  p_timeline = yes1(v_D2),
  d3_forms   = ternary(v_D3),
  p_forms    = case_when(d3_forms == "yes" ~ 2L, d3_forms == "partial" ~ 1L,
                         d3_forms %in% c("no", "not_stated") ~ 0L, TRUE ~ NA_integer_),
  forms_state = case_when(d3_forms %in% c("yes", "partial") ~ "documented present",
                          d3_forms == "no"                  ~ "documented absent",
                          d3_forms == "not_stated"          ~ "not documented",
                          TRUE ~ NA_character_),

  ## D-4 channels, itemised
  ch_online     = multi_has(v_D4, "online form"),
  ch_email      = multi_has(v_D4, "email"),
  ## "mail" IS A SUBSTRING OF "Email", so the paper channel is anchored on a word
  ## boundary and excludes the e-mail form ("Email", "E-mail" -> 0; "Paper or mail",
  ## "by mail", "Mail-in", "Postal" -> 1), and 16_verify.R asserts the pattern.
  ## These itemised flags feed figures only; the verdicts read p_guide and p_forms.
  ch_paper      = multi_has(v_D4, "paper|postal|(?<![e-])\\bmail"),
  ch_thirdparty = multi_has(v_D4, "third-party portal"),
  ch_inperson   = multi_has(v_D4, "in-person"),
  ch_other      = multi_has(v_D4, "other"),
  n_channels    = multi_n(v_D4),

  ## D-5 languages: the field uses commas, not semicolons
  lang_text   = strip_qual(v_D5),
  n_languages = ifelse(str_detect(lang_text, regex("^(not stated|not applicable)", TRUE)), 0L,
                       str_count(lang_text, ",") + 1L),
  lang_en     = kw(v_D5, "\\bEN\\b|english"),
  language_profile = case_when(
    is.na(n_languages) | n_languages == 0 ~ "not stated",
    n_languages == 1 & lang_en == 1       ~ "English only",
    n_languages == 1                      ~ "single national language",
    n_languages == 2                      ~ "bilingual",
    TRUE                                  ~ "three or more languages"),
  p_multiling = as.integer(n_languages >= 2),
  p_codesign  = yes1(v_D6),
  p_housetype = yes1(v_D8),

  # ===========================================================================
  # B-4, C-1..C-7 | DELIVERY ARCHITECTURE AND REGULATORY ENABLERS
  # ===========================================================================
  lead_tag      = norm_txt(str_remove_all(str_extract(v_B4, "\\{[^}]+\\}"), "[{}]")),
  lead_body_txt = norm_txt(v_B4),
  lead_body = case_when(
    !is.na(lead_tag) & str_detect(lead_tag, regex("municipal", TRUE)) &
      str_detect(lead_tag, regex("utility|ngo", TRUE))            ~ "Mixed/partnership",
    !is.na(lead_tag) & str_detect(lead_tag, regex("utility", TRUE)) &
      str_detect(lead_tag, regex("ngo", TRUE))                    ~ "Mixed/partnership",
    !is.na(lead_tag) & str_detect(lead_tag, regex("municipal", TRUE)) ~ "Municipality",
    !is.na(lead_tag) & str_detect(lead_tag, regex("utility", TRUE))   ~ "Utility",
    !is.na(lead_tag) & str_detect(lead_tag, regex("ngo|partnership", TRUE)) ~ "NGO/partnership",
    !is.na(lead_tag)                                              ~ "Other",
    ## fallback where the {tag} is missing: classify from the body name
    str_detect(lead_body_txt, regex("water district|utility|waterschap|sewer|stadtwerke|water authority", TRUE)) ~ "Utility",
    str_detect(lead_body_txt, regex("city of|stadt|ville de|municipal|county|gemeente|department of", TRUE)) ~ "Municipality",
    TRUE                                                          ~ NA_character_),
  g_dept     = yes1(v_C1),
  g_multidep = yes1(v_C2),
  g_coord    = yes1(v_C3),
  g_partners = yes1(v_C4),
  delivery_arch = case_when(
    is.na(g_dept) & is.na(g_multidep) & is.na(g_coord) & is.na(g_partners) ~ NA_character_,
    g_coord == 1                      ~ "Coordinated (named office)",
    g_multidep == 1 & g_partners == 1 ~ "Multi-department + partners",
    g_partners == 1                   ~ "Partnered delivery",
    g_multidep == 1                   ~ "Multi-department",
    TRUE                              ~ "Single body"),
  r_standards = yes1(v_C5),
  r_fasttrack = yes1(v_C6),
  r_feewaiver = yes1(v_C7),

  # ===========================================================================
  # E-15..E-18, F | LIFECYCLE PROVISIONS
  # ===========================================================================
  s_maintgrant = yes1(v_E15),
  s_maintcost  = yes1(v_E16),
  s_condition  = yes1(v_E17),
  s_duration   = first_num(str_extract(strip_qual(v_E17),
                   regex("[0-9]+ ?(year|jahr|yr|\u5e74)", ignore_case = TRUE))),
  s_duration_band = cut(s_duration, c(-Inf, 2, 5, 10, Inf),
                        labels = c("1-2 years", "3-5 years", "6-10 years", ">10 years")),
  ## E-18 codes exactly four non-financial maintenance support types, so each is
  ## flagged individually and no residual "other" category is needed.
  s_guides    = multi_has(v_E18, "guide"),
  s_sitevisit = multi_has(v_E18, "site visit"),
  s_helpdesk  = multi_has(v_E18, "helpdesk"),
  s_reminders = multi_has(v_E18, "inspection reminder"),
  s_helpdesk  = multi_has(v_E18, "helpdesk"),
  s_sitevisit = multi_has(v_E18, "site visit"),
  s_reminders = multi_has(v_E18, "inspection reminder"),
  s_nonfin_n  = multi_n(v_E18),
  st_resp_named = as.integer(!str_detect(strip_qual(v_F5),
                    regex("^(not stated|not applicable|cannot verify)", ignore_case = TRUE))),
  s_respons = pick_option(v_F5, c(
    "Applicant/participant" = "applicant|participant|owner",
    "City/utility"          = "city|utility|municipal",
    "Shared"                = "shared",
    "Contractor"            = "contractor",
    "Not stated"            = "not stated")),

  f_me_published = yes1(v_F1),
  f_me_absent    = no1(v_F1),
  f_report_type  = pick_option(v_F2, c(
    "Open-data portal"      = "open-data|open data",
    ## includes "PDF municipal MS4 annual report" and "Webpage map"
    "PDF report"            = "pdf report|pdf [a-z ]*report|annual report",
    "Webpage summary"       = "webpage summary|summary on programme|webpage map",
    "Not publicly reported" = "not publicly reported",
    "Not stated"            = "not stated")),
  f_review = yes1(v_F3),
  f_review_absent = no1(v_F3),

  ## F-4 feedback: the specific channel types, itemised
  fb_phone   = kw(v_F4, "phone|tel[:.]|telefon|\u96fb\u8a71"),
  fb_email   = kw(v_F4, "e-?mail|@"),
  fb_webform = kw(v_F4, "web ?form|online form|portal|contact form|formular"),
  fb_app     = kw(v_F4, "\\bapp\\b|mobile"),
  f_feedback = as.integer(!str_detect(strip_qual(v_F4),
                 regex("^(not stated|none|not applicable|cannot verify)", ignore_case = TRUE)) &
                 str_detect(strip_qual(v_F4),
                 regex("phone|email|web form|app\\b|portal|hotline|@", ignore_case = TRUE))),

  # ===========================================================================
  # G | RECOGNITION PROVISIONS
  # ===========================================================================
  q_informal_ack = yes1(v_G1),
  q_civsoc       = yes1(v_G3),
  q_equity_ind   = yes1(v_G5),
  q_informal_act = yes1(v_G6),

  # ===========================================================================
  # A-7i | TOPOGRAPHY (context detail, never a fit input)
  # ===========================================================================
  topo_coastal  = kw(v_A7i, "coastal|sea\\b|estuar|tidal|bay\\b|harbou?r"),
  topo_river    = kw(v_A7i, "river|creek|stream|canal|delta"),
  topo_flat     = kw(v_A7i, "flat|lowland|plain|low-lying|polder"),
  topo_hilly    = kw(v_A7i, "hill|slope|steep|valley|undulating|escarp"),
  topo_elevated = kw(v_A7i, "plateau|highland|elevation|upland|mountain|alpine"),
  topo_other    = kw(v_A7i, "karst|volcanic|desert|island"),

  year_launched = first_year(v_B3),
  prog_age      = 2026 - year_launched
) %>%
  select(-ten_raw, -lead_tag, -lead_body_txt, -cap_text, -lang_text)

## Within-currency banding of documented contribution caps (computed after the
## transmute so that tertiles are defined on the observed distribution). An amount
## whose currency cannot be identified is left unbanded, since group_by() would
## otherwise treat NA as its own pool.
arch <- arch %>%
  group_by(cap_currency) %>%
  mutate(cap_band = if (!is.na(dplyr::first(cap_currency)) && sum(!is.na(cap_amount)) >= 12)
                      as.character(cut(cap_amount,
                        breaks = unique(quantile(cap_amount, c(0, 1/3, 2/3, 1), na.rm = TRUE)),
                        labels = c("lower third", "middle third", "upper third"),
                        include.lowest = TRUE))
                    else NA_character_) %>%
  ungroup()

## Feedback-channel signature, needed by 04_configurations.R
arch <- arch %>%
  mutate(feedback_types = {
    tp  <- cbind(fb_phone, fb_email, fb_webform, fb_app)
    lbl <- c("phone", "email", "web form", "app")
    apply(tp, 1, function(r) {
      h <- lbl[which(r == 1)]
      if (!length(h)) NA_character_ else paste(h, collapse = " + ")
    })
  })

msg("Architecture derived: %d variables (%d documented contribution caps parsed)",
    ncol(arch) - 1, sum(!is.na(arch$cap_amount)))

## ---- Delivery body distribution --------------------------------------------
## Saved as a table because the Results quote it. Unclassified cases are a category
## here rather than dropped: B-4 gives no {tag} and the body name matches no
## pattern, so the lead body is not determinable from the documentation.
lead_dist <- arch %>%
  count(lead_body = replace_na(as.character(lead_body), "Not classifiable from documentation")) %>%
  mutate(pct_all      = round(100 * n / sum(n), 1),
         pct_classified = ifelse(lead_body == "Not classifiable from documentation", NA_real_,
                                 round(100 * n / sum(n[lead_body != "Not classifiable from documentation"]), 1))) %>%
  arrange(desc(n))
save_tab(lead_dist, "03_lead_body_distribution")
msg("  delivery body: %s", paste(sprintf("%s %d (%.1f%% of all)", lead_dist$lead_body,
                                         lead_dist$n, lead_dist$pct_all), collapse = "; "))

## ---- Prevalence screen (pre-registered) ------------------------------------
bin_vars <- names(arch)[map_lgl(arch, ~ is.integer(.x) && all(.x %in% c(0L, 1L, NA_integer_)))]
prev <- tibble(variable = bin_vars,
               n_valid = map_int(bin_vars, ~ sum(!is.na(arch[[.x]]))),
               n_yes   = map_int(bin_vars, ~ sum(arch[[.x]] == 1, na.rm = TRUE))) %>%
  mutate(prevalence = n_yes / n_valid,
         modellable = n_yes >= CFG$min_events & prevalence >= CFG$min_prevalence &
                      (n_valid - n_yes) >= CFG$min_events) %>%
  arrange(prevalence)
save_tab(prev, "03_prevalence_screen")
msg("  %d of %d binary architecture variables pass the prevalence screen",
    sum(prev$modellable), nrow(prev))
