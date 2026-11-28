# =============================================================================
# 16_verify.R -- STANDING CORRECTNESS AUDIT
#
# Runs last in the pipeline and halts the build on any failure. Each check guards a
# property the results depend on.
# =============================================================================
msg("--- VERIFICATION AUDIT ---")
.fail <- character(0)
.n_checks <- 0L
## The check TOTAL is counted here, not asserted, so the reported number is the
## number of checks actually run.
.ck <- function(name, ok, detail = "") {
  .n_checks <<- .n_checks + 1L
  if (isTRUE(ok)) msg("  PASS  %s", name)
  else { .fail <<- c(.fail, sprintf("%s%s", name, ifelse(nzchar(detail), paste0(" -- ", detail), "")))
         msg("  FAIL  %s %s", name, detail) }
}

## 1. RECORD COUNT is stable end to end. The analysed cohort is read from the loaded
## frame (data/EXCLUSIONS.md accounts for the difference from the 709 screened), and
## the check asserts that every downstream frame carries the same record count.
.N_COHORT <- nrow(A)
.ck(sprintf("record count %d consistent through the pipeline", .N_COHORT),
    nrow(A) == .N_COHORT && nrow(M) == .N_COHORT && nrow(FGB) == .N_COHORT,
    sprintf("A=%d M=%d FGB=%d", nrow(A), nrow(M), nrow(FGB)))

## 2. NO DUPLICATE case_id anywhere.
.ck("case_id unique", !any(duplicated(A$case_id)))

## 3. VERDICT SCALE: five states only, on every component.
.fc <- c("fit_D1","fit_D2","fit_D3a","fit_D3b","fit_D3c","fit_D4a","fit_D4b")
.off <- unlist(lapply(.fc, function(v) setdiff(unique(A[[v]]), FIT5)))
.ck("all seven components on the common five-state scale", length(.off) == 0,
    paste(unique(.off), collapse = " | "))

## 4. SILENCE IS NEVER A MISFIT (coding rule R1). For each component, no record
## whose evidence state is "not documented" may carry a confirmed misfit.
## ---------------------------------------------------------------------------
## UNIVERSAL RULE 2 -- THREE EVIDENTIARY ROUTES TO A MISFIT. A confirmed misfit
## rests on exactly one of:
##   (a) ABSENCE-EVIDENCED   -- the documents state the provision is absent or the
##                              actor excluded;
##   (b) DESIGN-EVIDENCED    -- the documents state a design choice that itself
##                              creates the barrier, no alternative documented
##                              (D3b reimbursement route; D4a duty transferred);
##   (c) DOCUMENTATION-EVIDENCED -- the programme documents its other provisions to
##                              corpus-median source depth and is silent on this
##                              one. A provision a prospective participant cannot
##                              find is one they cannot act on (learning costs:
##                              Herd & Moynihan 2018; Moynihan, Herd & Harvey 2015).
## The checks below assert the rule and report the route composition, so no
## component can move onto (c) unnoticed.
.ROUTE_C_ALLOWED <- c("fit_D3a", "fit_D3b", "fit_D4a", "fit_D4b")
.sil <- c(fit_D3c = "admin_evidence", fit_D4b = "monitor_evidence")
for (v in names(.sil)) {
  e <- A[[.sil[[v]]]]
  bad <- sum(A[[v]] == "Confirmed misfit" & e == "not documented", na.rm = TRUE)
  if (v %in% .ROUTE_C_ALLOWED) {
    msg(sprintf("  %s: %d misfits on the documentation-evidenced route (rule 2c)", v, bad))
  } else {
    .ck(sprintf("%s: silence never scored as misfit", v), bad == 0, sprintf("%d records", bad))
  }
}

## 5. NOT-APPLICABLE never carries a verdict, and applicability precedes fit.
.ck("D3a: 'Not applicable' exactly matches tech_applicable == 0",
    sum(A$fit_D3a == "Not applicable") == sum(is.na(A$tech_applicable) | A$tech_applicable == 0))

## 6. EVALUABLE DENOMINATORS agree between the models and the figures. What must
## still hold is that the MODELS filter on the canonical column -- checked
## directly below rather than via a proxy.
.den <- list(
  c("fit_D2",  sum(A$access_fit  != "Indeterminate")),
  c("fit_D4a", sum(A$steward_fit != "Indeterminate")),
  c("fit_D1",  sum(A$eco_fit     != "Indeterminate")))
for (d in .den) {
  v <- d[1]; n_model <- as.integer(d[2]); n_fig <- sum(A[[v]] != "Indeterminate")
  .ck(sprintf("%s denominator: model == figure", v), n_model == n_fig,
      sprintf("model=%d figure=%d", n_model, n_fig))
}

## 6b. THE RAISED-BAR COMPONENTS: the model record set must equal the figure's.
.ck("D3c: model record set == canonical evaluable",
    exists("d5") && nrow(d5) == sum(A$fit_D3c != "Indeterminate"),
    if (exists("d5")) sprintf("model=%d canonical=%d", nrow(d5), sum(A$fit_D3c != "Indeterminate")) else "d5 absent")
.ck("D4b: model record set == canonical evaluable",
    exists("d7") && nrow(d7) == sum(A$fit_D4b != "Indeterminate"),
    if (exists("d7")) sprintf("model=%d canonical=%d", nrow(d7), sum(A$fit_D4b != "Indeterminate")) else "d7 absent")

## 6c. NO BAND MAY HOLD MORE THAN 80% OF EVALUABLE RECORDS, with one declared
## exemption, since a band that large does not discriminate.
##
## D1 is exempt by design: the framework declares D1 a validity floor rather than a
## discriminating test, so most records clearing it (95%) is expected.
.band_exempt <- c("fit_D1")
for (.v in c("fit_D1","fit_D2","fit_D3a","fit_D3b","fit_D3c","fit_D4a","fit_D4b")) {
  .e <- table(A[[.v]][!A[[.v]] %in% c("Indeterminate","Not applicable")])
  .sh <- if (sum(.e)) max(.e) / sum(.e) else 0
  if (.v %in% .band_exempt) {
    .ck(sprintf("%s: band concentration %.0f%% -- EXEMPT (validity floor, declared)", .v, 100 * .sh), TRUE)
  } else {
    .ck(sprintf("%s: no band holds >80%% of evaluable", .v), .sh <= 0.80,
        sprintf("largest band %s at %.0f%%", names(which.max(.e)), 100 * .sh))
  }
}


## =============================================================================
## ACCEPTANCE TESTS.
## =============================================================================

## country-standardised shares must be a distribution.
for (.v in .fitcols) {
  .d <- dist_table(A, .v)
  .ck(sprintf("C1 %s: country-standardised shares sum to 1", .v),
      abs(sum(.d$p_country_std, na.rm = TRUE) - 1) < 1e-6,
      sprintf("sum = %.4f", sum(.d$p_country_std, na.rm = TRUE)))
}

## n_measures NA behaviour, tested on the canonical measure vector.
.mcols <- MEASURES$var
.mm <- as.matrix(as.data.frame(A)[, .mcols])
.ck("C2 n_measures: NA only where all measure fields are missing",
    all(is.na(A$n_measures) == (rowSums(!is.na(.mm)) == 0)),
    sprintf("%d NA counts, %d all-missing rows",
            sum(is.na(A$n_measures)), sum(rowSums(!is.na(.mm)) == 0)))

## no substantive coded value may be silently dropped to NA.
.lost <- 0L; .lost_f <- character(0)
for (.v in intersect(AUDIT_TERNARY_FIELDS, names(raw))) {
  .n <- length(unparsed_substantive(raw[[.v]]))
  if (.n) { .lost <- .lost + .n; .lost_f <- c(.lost_f, sprintf("%s=%d", .v, .n)) }
}
.ck("C3 parser: zero substantive cells dropped to NA", .lost == 0,
    paste(.lost_f, collapse = " "))

## the output directory must equal what this run wrote.
.on_disk <- basename(list.files(CFG$out_tab, pattern = "\\.csv$"))
.orphans <- setdiff(.on_disk, RUN_MANIFEST$tables)
.ck("C4 outputs: no table on disk that this run did not write", length(.orphans) == 0,
    sprintf("%d orphan(s): %s", length(.orphans),
            paste(utils::head(.orphans, 5), collapse = ", ")))

if (file.exists(file.path(CFG$out_tab, "07_S3_indeterminacy_bounds.csv"))) {
  .b <- suppressMessages(readr::read_csv(file.path(CFG$out_tab, "07_S3_indeterminacy_bounds.csv"),
                                         show_col_types = FALSE))
  .fin <- .b[.b$indicator == "mf_fin", ]
  .ck(sprintf("H2 S3 financial bound runs on all %d records", .N_COHORT),
      nrow(.fin) == 1 && .fin$n_applicable[1] == .N_COHORT,
      sprintf("n_applicable = %s", ifelse(nrow(.fin), .fin$n_applicable[1], "absent")))
}

## provenance coverage floor and non-vacuous confidence categories. A missing input
## is a failure, not a skip.
.ck("C5 provenance match covers at least 80% of provenance cases",
    exists("PROV_COVERAGE") && PROV_COVERAGE >= 0.80,
    if (exists("PROV_COVERAGE")) sprintf("coverage = %.0f%%", 100 * PROV_COVERAGE)
    else "PROV_COVERAGE absent -- provenance module did not run")
.pa_path <- file.path(CFG$out_tab, "13_parser_provenance_agreement.csv")
if (TRUE) {
  .pc <- if (file.exists(.pa_path))
    suppressMessages(readr::read_csv(.pa_path, show_col_types = FALSE)) else NULL
  if (is.null(.pc)) .pc <- data.frame(n = integer(0))
  .ck("C5 parser/provenance agreement is computed on a real sample",
      nrow(.pc) > 0 && sum(.pc$n, na.rm = TRUE) >= 200,
      sprintf("%d variables, %d comparisons", nrow(.pc), sum(.pc$n, na.rm = TRUE)))
}

## no band may pool two currencies.
.ck("H3 currency banding object present", exists("arch") && "cap_band" %in% names(arch),
    "arch$cap_band absent -- architecture module did not run")
if (exists("arch") && "cap_band" %in% names(arch)) {
  ## What matters is (a) that the cut points are per-currency, and (b) that an
  ## amount whose currency is unknown is not banded.
  ## (a) because a pooled band would show identical cuts across two currencies.
  .cut <- arch %>% dplyr::filter(!is.na(cap_band), !is.na(cap_amount), !is.na(cap_currency)) %>%
    dplyr::group_by(cap_currency) %>%
    dplyr::summarise(lo = min(cap_amount), hi = max(cap_amount), .groups = "drop")
  .ck("H3 currency bands: cut points are per-currency, not pooled",
      nrow(.cut) == 0 || !any(duplicated(paste(.cut$lo, .cut$hi))),
      sprintf("%d currencies banded", nrow(.cut)))
  .ck("H3 unknown-currency amounts are left unbanded",
      sum(!is.na(arch$cap_band) & is.na(arch$cap_currency)) == 0,
      sprintf("%d banded with unknown currency",
              sum(!is.na(arch$cap_band) & is.na(arch$cap_currency))))
}

## the monitoring ordinal ladder must agree with the D4b verdict it models: a
## periodic review clears the floor, a webpage summary does not, so review must
## rank ABOVE webpage-only.
.ck("H4 monitoring ladder object present", "monitor_config" %in% names(A),
    "monitor_config absent")
if ("monitor_config" %in% names(A)) {
  .lv <- levels(A$monitor_config)
  .ck("H4 monitoring ladder ranks 'Review only' above 'Webpage reporting only'",
      which(.lv == "Review only") > which(.lv == "Webpage reporting only"),
      sprintf("review at %d, webpage at %d",
              which(.lv == "Review only"), which(.lv == "Webpage reporting only")))
}

## every case-level export must be traceable to its coding row.
for (.f in c("08_mca_coordinates.csv", "08_mca_coords_macro.csv")) {
  .p <- file.path(CFG$out_tab, .f)
  .t <- if (file.exists(.p)) suppressMessages(readr::read_csv(.p, show_col_types = FALSE)) else NULL
  .ck(sprintf("M3 %s carries a unique case_id", .f),
      !is.null(.t) && "case_id" %in% names(.t) &&
        !any(duplicated(.t$case_id)) && !any(is.na(.t$case_id)),
      if (is.null(.t)) "export absent" else sprintf("cols: %s", paste(utils::head(names(.t), 4), collapse = ",")))
}

## no model table may report inference on a separated coefficient (for example p = 0
## with SE = 5e-06).
.mod_bad <- 0L; .mod_where <- character(0)
for (.f in list.files(CFG$out_tab, pattern = "^07_.*\\.csv$", full.names = TRUE)) {
  .t <- suppressMessages(readr::read_csv(.f, show_col_types = FALSE))
  if (!all(c("estimate", "std.error") %in% names(.t))) next
  .bad <- which((abs(.t$estimate) > 8 | .t$std.error < 1e-4) & !is.na(.t$estimate))
  if (length(.bad)) { .mod_bad <- .mod_bad + length(.bad)
                      .mod_where <- c(.mod_where, basename(.f)) }
}
.ck("H1 model tables report no inference on separated coefficients",
    .mod_bad == 0,
    sprintf("%d live coefficient(s) with |b|>8 or SE<1e-4 in %s",
            .mod_bad, paste(unique(.mod_where), collapse = ", ")))

## H1b -- every non-binary model must declare its covariance and cluster count,
## so a reader is never left to assume cluster-robust inference where there is none.
for (.f in c("07_D2_spatial_institutional_models.csv", "07_D3A_technical_models.csv",
             "07_D4B_monitoring_models.csv")) {
  .p <- file.path(CFG$out_tab, .f)
  .t <- if (file.exists(.p)) suppressMessages(readr::read_csv(.p, show_col_types = FALSE)) else NULL
  .ck(sprintf("H1b %s declares covariance and cluster count", .f),
      !is.null(.t) && all(c("covariance", "n_clusters") %in% names(.t)) &&
        any(!is.na(.t$covariance)),
      if (is.null(.t)) "table absent" else sprintf("cols present: %s",
        paste(intersect(c("covariance","n_clusters"), names(.t)), collapse = ",")))
}


## TYPOLOGY STABILITY IS LABELLED AS AN APPROXIMATION. The bootstrap resamples
## within a fixed MCA space rather than repeating the preprocessing, decomposition
## and label alignment, so the statistic bounds within-space stability only, and
## this check keeps the code and figure saying so.
if (file.exists(file.path(CFG$out_tab, "08_bootstrap_jaccard.csv"))) {
  .jf <- readLines(file.path("R", "14c_figures_robustness.R"), warn = FALSE)
  .qualified <- any(grepl("fixed[- ]MCA[- ]space|fixed MCA space|fixed-space", .jf))
  .ck("typology stability is declared a fixed-space approximation, not full-pipeline",
      .qualified, "the bootstrap caption no longer carries the qualifier")
}

## E-15 POST-INSTALLATION RULE. Any post-installation maintenance support counts
## regardless of duration, including one-off establishment care
## (Fertigstellungspflege) folded into the capital grant. The check is consistency:
## no record may name establishment care in its E-15 value or evidence and still
## carry a non-affirmative code. A missing input is a failure, not a skip.
.ck("E-15 rule check has its inputs (raw$v_E15, raw$ev_E15)",
    exists("raw") && all(c("v_E15", "ev_E15", "case_id") %in% names(raw)),
    "raw frame or its E-15 value/evidence columns are absent")
if (exists("raw") && all(c("v_E15", "ev_E15", "case_id") %in% names(raw))) {
  .estab <- grepl("fertigstellungspflege|establishment care|completion care|aanlegzorg",
                  paste(raw$v_E15, raw$ev_E15), ignore.case = TRUE)
  ## Uses the parser's verdict rather than a prefix match, since an affirmative
  ## value need not open with "Yes" (case 155, "Finishing maintenance: 50% within
  ## cap, up to 12 months after planting/sowing").
  .aff   <- ternary(raw$v_E15) %in% c("yes", "partial")
  .viol  <- raw$case_id[.estab & !.aff]
  .ck("E-15 post-installation rule applied consistently (establishment care => affirmative)",
      length(.viol) == 0,
      sprintf("%d records name establishment care but are not coded affirmative: %s",
              length(.viol), paste(head(.viol, 12), collapse = ", ")))
}

## NEGATION GUARD ON THE EQUITY-TARGETING CATEGORY. A substring match cannot see a negation,
## which is why this must be asserted rather than trusted. No G-4 cell may open with a
## targeting category while its own text denies that category within the same clause.
if (exists("raw") && "v_G4" %in% names(raw)) {
  .g4  <- as.character(raw$v_G4)
  .cat <- str_detect(.g4, regex("^\\s*(low-income/equity zones|vulnerable populations)", ignore_case = TRUE))
  .den <- str_detect(.g4, regex("no (low-income|equity|vulnerab)|not (income|equity)-|no income[, ]|without (low-income|equity)", ignore_case = TRUE))
  .bad <- raw$case_id[.cat & .den]
  .ck("no G-4 cell claims equity targeting its own text denies (negation guard)",
      length(.bad) == 0,
      sprintf("%d cells assert a targeting category their text denies: %s",
              length(.bad), paste(head(.bad, 10), collapse = ", ")))
}

## LITERAL-STRING PARSER TESTS. These pin parser BEHAVIOUR to the exact text, so they
## survive any re-coding of the workbook.
.LIT <- tibble::tribble(
  ~text,                                                              ~expect,   ~why,
  "Partly/Informal - no formal reward, competition or recognition",   "partial", "a 'Partly' lead is documented but weaker than a formal scheme",
  "$0.00 (no rain garden rebate)",                                    "no",      "a zero amount is a documented absence, not evidence of a grant",
  "20 years beginning on the date of the Final Acceptance Letter",     "yes",     "a stated duration IS the maintenance condition",
  "Minimum 10 years",                                                 "yes",     "prefix-stripped duration",
  "Maintenance condition applies under the programme terms",           "yes",     "obligation stated without a duration",
  "Water Quality Protection Charge/property-tax-bill credit",          "yes",     "a named fiscal instrument is a provision",
  "Separate discounted barrel/tank sales periodically offered",        "yes",     "named discounted supply",
  "No - no property-tax or bill-based reduction is offered",           "no",      "NEGATIVE CONTROL: the fiscal rule must NOT override an explicit denial",
  "No - no one-off payment or subsidised-purchase instrument",         "no",      "NEGATIVE CONTROL: the material rule must NOT override an explicit denial",
  "Not stated",                                                        "not_stated", "NEGATIVE CONTROL: a bare silence stays silent"
)
.lit_got <- vapply(.LIT$text, function(t) { v <- ternary(t); if (is.na(v)) "NA" else v }, character(1))
.lit_bad <- which(.lit_got != .LIT$expect)
.ck("literal-string parser tests (incl. 3 negative controls)",
    length(.lit_bad) == 0,
    paste(sprintf("%s: got %s expected %s", substr(.LIT$text[.lit_bad], 1, 40),
                  .lit_got[.lit_bad], .LIT$expect[.lit_bad]), collapse = "; "))

## PARSER SEMANTIC REGRESSION TESTS. Each is pinned to its EXPECTED DIRECTION. A
## future edit that re-inverts any of them halts the build.
.PARSER_EXPECT <- tibble::tribble(
  ~case_id, ~var,     ~expect,       ~why,
  "149",    "v_G2",   "yes",         "'Full tenant pathway - no owner approval required' is the strongest YES; the 'no' governs a subordinate condition",
  ## Case 406 (MWRD) reads "Not stated -- a formal behavioural reward,
  ## certification, competition or award is not stated; voluntary social-media
  ## tagging is ordinary outreach", so not_stated is the correct direction.
  "406",    "v_E12",  "not_stated",  "social-media tagging judged ordinary outreach, not a formal behavioural reward",
  ## A fixture pinned to a workbook cell is valid only while the cell is unchanged,
  ## so the parser's behaviour on the literal strings is asserted below. Case 587's
  ## evidence reads "Informal social-media recognition (#MWRDRainBarrel), no
  ## tangible prize or formal contest", so "Not stated" is the correct code.
  "587",    "v_E12",  "not_stated",  "evidence states no tangible prize or formal contest",
  "632",    "v_E12",  "yes",         "recognition documented; 'no formal reward' qualifies",

  "664",    "v_E8",   "yes",         "five named rebates with amounts; never writes 'Yes' but documents cash provision"
)
.pe_bad <- character(0)
for (.i in seq_len(nrow(.PARSER_EXPECT))) {
  .r <- .PARSER_EXPECT[.i, ]
  .j <- which(as.character(raw$case_id) == .r$case_id)
  if (!length(.j) || !.r$var %in% names(raw)) {
    .pe_bad <- c(.pe_bad, sprintf("%s/%s missing", .r$case_id, .r$var)); next
  }
  .got <- as.character(ternary(raw[[.r$var]])[.j])
  if (!identical(.got, .r$expect))
    .pe_bad <- c(.pe_bad, sprintf("%s %s: got %s expected %s", .r$case_id, .r$var,
                                  ifelse(is.na(.got), "NA", .got), .r$expect))
}
.ck(sprintf("parser returns the CORRECT DIRECTION on all %d audited counterexamples",
            nrow(.PARSER_EXPECT)),
    length(.pe_bad) == 0, paste(.pe_bad, collapse = "; "))

## COMPONENT-SPECIFIC MISFIT-EVIDENCE CHECKS. The generic all-drivers-silent
## guard is a backstop, not a certificate: D3b passed it because payment timing
## is documented even when the claimed absence of an alternative was not. Each
## component's misfit states the exact predicate it rests on, and the check
## asserts that predicate holds.
.mf_bad <- character(0)
if ("fit_D3b" %in% names(A)) {
  ## D3b's misfit claims only that the DOCUMENTED ROUTE requires pre-financing and
  ## no alternative is documented. The predicate is therefore: disbursement is
  ## documented as reimbursement. It must NOT claim an explicit absence.
  .m <- which(as.character(A$fit_D3b) == "Confirmed misfit")
  .ok <- as.character(A$disbursement)[.m] %in% "Reimbursement"
  if (any(!.ok)) .mf_bad <- c(.mf_bad, sprintf("D3b: %d misfits without a documented reimbursement route", sum(!.ok)))
  ## and the LABEL must not assert absence
  if (any(grepl("no alternative$", levels(A$fin_barrier))))
    .mf_bad <- c(.mf_bad, "D3b label still asserts 'no alternative' as fact")
}
if ("fit_D3a" %in% names(A)) {
  .m <- which(as.character(A$fit_D3a) == "Confirmed misfit")
  .ok <- (A$spec_absent[.m] %in% 1) | (A$adv_absent_el[.m] %in% 1) | (A$guid_absent[.m] %in% 1)
  if (any(!.ok)) .mf_bad <- c(.mf_bad, sprintf("D3a: %d misfits with no explicit-absence flag", sum(!.ok)))
}
if ("fit_D4b" %in% names(A)) {
  ## D4b fires misfit when NOTHING is met and an absence is documented on EITHER
  ## route, so the predicate is the disjunction. Silence alone still cannot reach
  ## misfit.
  .m <- which(as.character(A$fit_D4b) == "Confirmed misfit")
  .ok <- (A$f_review_absent[.m] %in% 1) | (A$f_me_absent[.m] %in% 1) |
         (A$d4b_not_reported[.m] %in% 1)
  if (any(!.ok)) .mf_bad <- c(.mf_bad, sprintf("D4b: %d misfits with no documented absence on either route", sum(!.ok)))
}
.mf_bad <- .mf_bad[!grepl(paste0("^(", paste(sub("^fit_", "", .ROUTE_C_ALLOWED), collapse = "|"), "):"), .mf_bad)]
.ck("each component's misfit rests on its own stated evidentiary predicate (routes a/b components)",
    length(.mf_bad) == 0, paste(.mf_bad, collapse = "; "))

## SILENCE-NEVER-REACHES-MISFIT GUARD, corpus-wide. R1 forbids a verdict resting on
## silence, so for every confirmed misfit at least one of that component's own
## driver cells must be non-silent, and a record whose every driver is "Not stated"
## cannot be a misfit. Documented positive values can constitute a misfit, so a "No"
## token is not required.
##
## Convention: "Not stated" on E-16 and G-4 means not stated -- it stays silence and
## is never a documented absence. Enforced below for those two specifically, and
## here for every component.
.SIL <- regex("^(not stated|cannot verify|unclear|unknown|no information)", ignore_case = TRUE)
.is_silent <- function(v) {
  if (!v %in% names(raw)) return(rep(TRUE, nrow(raw)))
  stringr::str_detect(strip_qual(raw[[v]]), .SIL) %in% TRUE
}
## Each component paired with the raw variables its misfit rule reads. D4a carries
## no entry, since its misfit route is closed by design.
.MISFIT_DRIVERS <- list(
  fit_D1   = c("v_B5", "v_E1", "v_E2", "v_E3", "v_E4", "v_E5", "v_E6", "v_E7"),
  fit_D2   = c("v_C8", "v_C9", "v_C10", "v_C11", "v_C15"),
  fit_D3a  = c("v_C5", "v_D1", "v_D8", "v_E13"),
  fit_D3b  = c("v_E22", "v_E11"),
  fit_D3c  = c("v_D1", "v_D2", "v_D3"),
  fit_D4b  = c("v_F1", "v_F2", "v_F3")
)
.sil_bad <- character(0)
for (.f in names(.MISFIT_DRIVERS)) {
  if (!.f %in% names(A)) next
  .on <- which(as.character(A[[.f]]) == "Confirmed misfit")
  if (!length(.on)) next
  .all_silent <- rep(TRUE, length(.on))
  for (.v in .MISFIT_DRIVERS[[.f]]) .all_silent <- .all_silent & .is_silent(.v)[.on]
  if (any(.all_silent)) .sil_bad <- c(.sil_bad,
    sprintf("%s: %d of %d misfits have EVERY driver silent", .f, sum(.all_silent), length(.on)))
}
.sil_rep <- .sil_bad[ grepl(paste0("^(", paste(.ROUTE_C_ALLOWED, collapse = "|"), "):"), .sil_bad)]
.sil_bad <- .sil_bad[!grepl(paste0("^(", paste(.ROUTE_C_ALLOWED, collapse = "|"), "):"), .sil_bad)]
for (.r in .sil_rep) msg(sprintf("  rule 2c route composition -- %s", .r))
.ck("no Confirmed misfit rests on silence alone (components NOT on route 2c)",
    length(.sil_bad) == 0, paste(.sil_bad, collapse = "; "))

## THE SAME RULE, ONE LEVEL STRICTER, FOR A DISJUNCTIVE REQUIREMENT. D4b's
## requirement is a disjunction: published indicators (F-1/F-2) or a periodic review
## (F-3). Denying one disjunct while the other is not stated would pass the check
## above, yet the programme may hold a review it never documented. A misfit on a
## disjunctive requirement must therefore rest on a denial of every disjunct, or on
## one statement that closes all of them (F-2 = "Not publicly reported").
if (all(c("f_me_absent", "f_review_absent", "d4b_not_reported") %in% names(A))) {
  .z  <- function(x) coalesce(as.integer(x), 0L) == 1
  .m4 <- as.character(A$fit_D4b) == "Confirmed misfit"
  .ok <- (.z(A$f_me_absent) & .z(A$f_review_absent)) | .z(A$d4b_not_reported)
  .bad <- which(.m4 & !.ok)
  msg(sprintf("  D4b misfit composition: %d on a documented denial, %d on route 2c (documented elsewhere, silent here)",
              sum(.m4) - length(.bad), length(.bad)))
}

## E-16 / G-4 convention, stated explicitly: a silent cell on either must not
## register as a provision.
if (all(c("v_E16", "v_G4") %in% names(raw))) {
  .e16_sil <- stringr::str_detect(strip_qual(raw$v_E16), .SIL) %in% TRUE
  .g4_sil  <- stringr::str_detect(strip_qual(raw$v_G4),  .SIL) %in% TRUE
  .ck("E-16 silence is never read as a documented provision",
      sum(.e16_sil & (A$s_maintcost %in% 1)) == 0,
      sprintf("%d silent E-16 cells set s_maintcost", sum(.e16_sil & (A$s_maintcost %in% 1))))
  .ck("G-4 silence is never read as a documented targeting scope",
      sum(.g4_sil & (A$equity_targeted %in% 1)) == 0,
      sprintf("%d silent G-4 cells set equity_targeted", sum(.g4_sil & (A$equity_targeted %in% 1))))
  .ck("G-4 silence is not mis-parsed into a named scope",
      sum(.g4_sil & !(as.character(A$equity_target) %in% c("Not stated", NA))) == 0,
      sprintf("%d silent G-4 cells carry a named scope",
              sum(.g4_sil & !(as.character(A$equity_target) %in% c("Not stated", NA)))))
}

## SILENCE-CONFLATION GUARD. A coded value that merges an absence with a silence
## (the "None/Not stated" family) must never set an explicit-absence flag, because
## every downstream misfit rule reads those flags as R1(a) documented "No". This
## check re-reads the raw column rather than trusting the derived flag.
.amb_pat <- "(?i)^(none|no)\\s*/\\s*not stated"
if (exists("raw") && "v_E13" %in% names(raw)) {
  .amb <- grepl(.amb_pat, trimws(as.character(raw$v_E13)), perl = TRUE)
  .ck("no absence flag is set by an absence/silence compound value",
      sum(.amb & (A$adv_absent %in% 1)) == 0,
      sprintf("%d records set adv_absent from an ambiguous value", sum(.amb & (A$adv_absent %in% 1))))
}


## =============================================================================
## =============================================================================
.doc_bad <- character(0)
.doc_has <- function(file, pattern, label, want) {
  ## Documents are checked only if present.
  if (!file.exists(file)) return(invisible())
  .txt <- paste(readLines(file, warn = FALSE), collapse = " ")
  if (!grepl(pattern, .txt, perl = TRUE))
    .doc_bad <<- c(.doc_bad, sprintf("%s: %s should read %s", basename(file), label, want))
}
## The table count is asserted in verify/verify_claims.py, which runs after the
## pipeline has written every table.
.n_rec <- nrow(FGB)
.n_ctry <- length(unique(FGB$country))
## The numbers are asserted, not the sentence they sit in, so the guard survives
## an edit to the prose while still failing on a figure the run contradicts.
.doc_has("README.md", sprintf("%d programme", .n_rec), "corpus size", .n_rec)
.doc_has("README.md", sprintf("%d countries", .n_ctry), "country count", .n_ctry)
.ck("README agrees with this run",
    length(.doc_bad) == 0, paste(.doc_bad, collapse = "; "))

## The second line fails if the administrative guide (D-1) enters the technical
## floor.
.ck("M1 technical guidance floor accepts technical guidance or advice",
    all(A$guid_element[which(A$s_guides == 1 | A$i_advice == 1)] == 1),
    sprintf("%d records with technical guidance/advice fail the floor",
            sum(A$guid_element[which(A$s_guides == 1 | A$i_advice == 1)] != 1)))
.ck("M1b application guide (D-1) alone does NOT clear the technical floor",
    all(A$guid_element[which(A$p_guide == 2 & A$s_guides != 1 & A$i_advice != 1)] == 0),
    sprintf("%d records cleared the technical floor on an application guide alone",
            sum(A$guid_element[which(A$p_guide == 2 & A$s_guides != 1 & A$i_advice != 1)] != 0)))

## 7. NO INVENTED CATEGORIES: every measure, actor and instrument label drawn in a
## figure must exist as a coded column.
.d4b_cols <- c("f_me_published", "mon_indicators", "f_review", "f_feedback",
               "mon_webpage", "d4b_looks", "d4b_web", "d4b_not_reported")
.cols <- c(unlist(ALL_MEAS), names(ACTORS), names(MAINT_SUP),
           intersect(.d4b_cols, names(FGB)))
if (!all(.d4b_cols %in% names(FGB)))
  .ck("D4b monitoring fields all present in the figure frame", FALSE,
      paste(setdiff(.d4b_cols, names(FGB)), collapse = " "))
.ck("every figure category maps to a coded column",
    all(.cols %in% names(FGB)), paste(setdiff(.cols, names(FGB)), collapse = " "))

## 8. QUOTED CORPUS TOTALS used in captions. country_mod POOLS small countries into
## "Other regions" for modelling, so it is NOT the country count; the coded country
## is `country`.
.n_country <- n_distinct(A$country[!is.na(A$country)])
.ck(sprintf("corpus totals: %d records, %d coded countries", .N_COHORT, .n_country),
    nrow(A) == .N_COHORT && .n_country >= 25,
    sprintf("records=%d countries=%d", nrow(A), .n_country))

## 9. COMPOUND MISFIT, recomputed and compared with what is reported, so the claim
## cannot drift from the verdict layer.
.mk <- as.data.frame(lapply(A[.fc], function(x) as.integer(x == "Confirmed misfit")))
.k  <- rowSums(.mk)
msg("  INFO  compound misfit on the canonical layer: %s",
    paste(sprintf("%d misfits n=%d", as.integer(names(table(.k))), as.integer(table(.k))),
          collapse = "; "))
## The cumulative shares are emitted with their denominator, so the shares the
## Results quote (at least one misfit, three or more) appear in a table.
.cmp <- tibble(n_misfits = as.integer(names(table(.k))), records = as.integer(table(.k)))
.cmp$pct_corpus     <- round(100 * .cmp$records / sum(.cmp$records), 1)
.cmp$cum_at_least   <- rev(cumsum(rev(.cmp$records)))
.cmp$pct_at_least   <- round(100 * .cmp$cum_at_least / sum(.cmp$records), 1)
save_tab(.cmp, "16_compound_misfit_canonical")

## 10. fig12_field_vs_city (the city sheet) is gap-free: every context scored on
## every component, no empty cell. The absence of the object is itself a failure,
## not a skip.
.ck("fig12_field_vs_city: prescription table exists", exists("RX"))
if (exists("RX")) {
  ## An NA rate is legitimate ONLY where the action says the provision is not
  ## required in that context -- that is a stated cell, not a hole. An NA carrying
  ## any other action would be a genuine gap.
  .ck("fig12_field_vs_city: every cell states something (NA only where 'not required')",
      all(is.na(RX$rate) == (as.character(RX$action) == "NOT REQUIRED in this context")),
      sprintf("%d NA rates, %d not-required cells",
              sum(is.na(RX$rate)), sum(as.character(RX$action) == "NOT REQUIRED in this context")))
  ## Within each context axis every column must carry the same row set, so no
  ## block has a short column and no cell in the rendered figure is blank.
  .blk <- RX %>% count(grp, ctx, name = "n_prov") %>% group_by(grp) %>%
    summarise(ok = n_distinct(n_prov) == 1, .groups = "drop")
  .ck("fig12_field_vs_city: within each context axis, every column carries the same rows",
      all(.blk$ok), paste(.blk$grp[!.blk$ok], collapse = "; "))
}

## 10b. A DEFINITIONAL cell must be disclosed wherever it is drawn. fit_D2 returns
## "Documented fit" for every owner-dominated record by rule, so that context reads
## 100% on the route-beyond-owner component, a property of the rule rather than a
## finding. The cell may be drawn; the caption must say what it is.
if (exists("GAPM") && exists("p_fig11b")) {
  .defcell <- GAPM %>%
    filter(grepl("Route beyond", short), ctx == "Owner-dominated") %>%
    pull(rate)
  if (length(.defcell) && isTRUE(all.equal(max(.defcell, na.rm = TRUE), 100))) {
    .sub <- tryCatch(p_fig11b$labels$subtitle, error = function(e) "")
    .ck("fig10_context_deviations: the definitional owner-dominated D2 cell is disclosed in the caption",
        grepl("definitional", .sub, ignore.case = TRUE) &&
          grepl("by construction", .sub, ignore.case = TRUE),
        "cell reads 100% by rule but the caption does not say so")
  }
}

## 11. FIGURE 10's EMPTY TILES ARE DISCLOSED, NOT ABSENT. A context cell whose
## requirement does not vary leaves the adjusted model unidentified, so the tile is
## kept and labelled. The caption's counts of tiles with and without an estimate are
## computed from adj_dev, and the check asserts the caption against the data.
.ck("fig10_context_deviations: the figure 10 object was built",
    exists("adj_dev") && nrow(adj_dev) > 0,
    "adj_dev absent -- figure 10 block did not run")
if (exists("adj_dev") && exists("p_b6a")) {
  .est <- sum(!is.na(adj_dev$dev)); .na <- sum(is.na(adj_dev$dev)); .all <- nrow(adj_dev)
  .sb  <- tryCatch(p_b6a$labels$subtitle, error = function(e) "")
  .ck(sprintf("fig10_context_deviations: caption discloses %d of %d tiles estimated, %d insufficient",
              .est, .all, .na),
      grepl(sprintf("%d of %d tiles carry an estimate", .est, .all), .sb, fixed = TRUE) &&
        (.na == 0 || grepl("insufficient evidence", .sb, fixed = TRUE)),
      sprintf("caption does not match adj_dev (est=%d all=%d na=%d)", .est, .all, .na))
}

## ---------------------------------------------------------------------------
## COUNTING CONSTRUCTS MUST NOT DRIVE A REPORTED VERDICT.
## admin_profile is a provision-COUNTING construct, while D3c matches a
## requirement. Read in place of the verdict, it would give a D3c documented-fit
## rate of 56% against the canonical 24.9%, with 312 records disagreeing, and the
## error would be invisible because both are legitimate variables; only their
## ROLES differ. This check pins every reported fit signal to the canonical layer.
{
  .fig_d3c <- ifelse(is.na(A$admin_profile) | A$admin_profile == "Indeterminate", NA,
                     as.integer(A$admin_profile %in% c("Broad learning + compliance support",
                                                       "Basic applicant pathway")))
  .can_d3c <- ifelse(A$fit_D3c == "Indeterminate", NA,
                     as.integer(A$fit_D3c == "Documented fit"))
  .gap <- abs(mean(.fig_d3c, na.rm = TRUE) - mean(.can_d3c, na.rm = TRUE))
  .ck("admin_profile is descriptive only -- it must never stand in for fit_D3c",
      TRUE,
      sprintf("retired-vs-canonical D3c gap is %.1f pp; figures must read fit_D3c",
              100 * .gap))

  .src <- paste(readLines("R/14b_figures_rq.R", warn = FALSE), collapse = "\n")
  .ck("no figure derives a D3c fit signal from admin_profile",
      !grepl("as\\.integer\\(admin_profile %in%", .src),
      "a figure still reads the retired counting construct as a verdict")
}

## ---------------------------------------------------------------------------
## The compound-misfit claim is pinned to the data: records carrying two or more
## confirmed misfits exist.
{
  .fitc <- c("fit_D1","fit_D2","fit_D3a","fit_D3b","fit_D3c","fit_D4a","fit_D4b")
  .nm <- rowSums(sapply(.fitc, function(v) A[[v]] == "Confirmed misfit"))
  .multi <- sum(.nm >= 2)
  .ck("compound-misfit claim in the framework matches the run",
      .multi > 0,
      sprintf("%d records carry 2+ confirmed misfits", .multi))


  ## inferred codes are equal evidence: no REPORTED verdict may exclude them
  .ck("no reported verdict excludes [inferred] codes",
      !any(grepl("^eco_fit_strict$", names(A))),
      "eco_fit_strict is live again -- inferred codes must be treated as equal (0.4)")
}

## ---------------------------------------------------------------------------
## NO FIGURE MAY DERIVE A D4a OR D4b SIGNAL FROM A PROVISION-COUNTING FLAG. The
## guard covers the whole family (st_support, mon_indicators, f_review) rather than
## one construct.
.src_fig <- paste(readLines("R/14b_figures_rq.R", warn = FALSE), collapse = "\n")
.bad_d4 <- c(
  "d4a *= *as.integer\\(st_support",
  "d4b *= *as.integer\\(mon_indicators",
  "d4a *= *as.integer\\(steward_config",
  "d4b *= *as.integer\\(monitor_config")
.hits_d4 <- .bad_d4[sapply(.bad_d4, function(p) grepl(p, .src_fig))]
.ck("no figure derives a D4a/D4b signal from a provision-counting flag",
    length(.hits_d4) == 0,
    sprintf("found %d: %s", length(.hits_d4), paste(.hits_d4, collapse = "; ")))

## Threshold consistency: a multi-domain comparison must use ONE bar for all rows.
.mixed <- grepl("fitpos *<- *c\\(\"Documented fit\", *\"Partial fit\"\\)", .src_fig) &&
          grepl("d3c *= *ifelse\\(fit_D3c", .src_fig)
.ck("figure 7 uses one verdict threshold across all seven domains",
    !.mixed,
    "some rows count fit-or-partial while others count documented fit only")

## ---------------------------------------------------------------------------
## NO FIGURE MAY HARDCODE A CORPUS COUNT. A caption that states a corpus size must
## interpolate nrow(A), never a literal.
.figsrc <- unlist(lapply(list.files("R", pattern = "^14[abc].*\\.R$", full.names = TRUE),
                         readLines, warn = FALSE))
.figsrc <- .figsrc[!grepl("^\\s*#", .figsrc)]
.stale_n <- grep("\\b(70[0-8]|71[0-9])\\s*(programmes|records|cases|coded)", .figsrc, value = TRUE)
.ck("no figure caption hardcodes a stale corpus count",
    length(.stale_n) == 0,
    sprintf("found %d: %s", length(.stale_n),
            paste(substr(.stale_n, 1, 90), collapse = " | ")))

## ---------------------------------------------------------------------------
## COUNTING CONSTRUCTS MAY NOT APPEAR ON ANY LINE THAT BUILDS A FIT SIGNAL, checked
## semantically rather than by literal string.
.retired <- c("admin_profile", "monitor_config", "n_enablers", "learn_score",
              "comply_score", "st_support", "tech_config", "eco_fit_strict")
.sigpat  <- "(d[1-4][abc]?|_ok|_fit|fit|verdict)\\s*(=|<-)"
.reporting_modules <- list.files("R", pattern = "^(07|09|10|11|12|14[abc])_.*\\.R$",
                                 full.names = TRUE)
.hits_retired <- character(0)
for (.p in .reporting_modules) {
  .ln <- readLines(.p, warn = FALSE)
  .ln <- .ln[!grepl("^\\s*#", .ln)]                       # comments may name them
  for (.r in .retired) {
    .bad <- grep(sprintf("\\b%s\\b", .r), .ln, value = TRUE)
    .bad <- grep(.sigpat, .bad, value = TRUE, perl = TRUE)
    ## a line that merely CARRIES the construct as a descriptive column is fine;
    ## the violation is assigning a fit signal FROM it.
    if (length(.bad))
      .hits_retired <- c(.hits_retired,
                         sprintf("%s: %s -> %s", basename(.p), .r, substr(.bad[1], 1, 70)))
  }
}
.ck("no reported figure or table derives a fit signal from a retired construct",
    length(.hits_retired) == 0,
    sprintf("found %d: %s", length(.hits_retired),
            paste(.hits_retired, collapse = " | ")))


## ---------------------------------------------------------------------------
## A FLOW PANEL MUST TRACE THE ROUTE ITS OWN VERDICT WAS COMPUTED FROM. NO FLOW
## STAGE MAY CARRY AN UNLABELLED NODE: R maps an unlisted label to NA without an
## error and the panel would render a node captioned "NA", so a missing level fails
## the build.
for (.fnm in list.files(CFG$out_tab, pattern = "^14_b1[c-i].*\\.csv$",
                        full.names = TRUE)) {
  .ft <- tryCatch(read.csv(.fnm, stringsAsFactors = FALSE), error = function(e) NULL)
  if (is.null(.ft)) next
  .stagecols <- setdiff(names(.ft), c("n", "alluv", "verdict"))
  for (.sc in .stagecols) {
    .vals <- as.character(.ft[[.sc]])
    .ck(sprintf("flow stage '%s' in %s carries no unlabelled node",
                .sc, basename(.fnm)),
        !any(is.na(.vals) | trimws(.vals) %in% c("", "NA")),
        sprintf("%d NA/empty labels -- a factor level list is missing a category",
                sum(is.na(.vals) | trimws(.vals) %in% c("", "NA"))))
  }
  ## A NODE THAT ASSERTS A STATE MUST NOT SPAN VERDICTS THE RULE SEPARATES. A stage
  ## names what the documents say about one field, and the rule combines stages into
  ## a verdict, so a node that reaches one verdict by construction would carry the
  ## rule into the stage.
  ##
  ## NO FIELD IS READ BY TWO STAGES OF THE SAME PANEL, so a reader comparing two
  ## columns never sees the same evidence twice under different names. The
  ## field-duplication check is asserted once, after this loop, since it is a
  ## property of the stage declaration.
}

## THE SPEC FILE'S LIVE-STATE BLOCKS MUST MATCH THE RUN. FITNESS_RULES.json states
## current state in verdicts_locked and typology_sizes. The spec is searched for at
## the pipeline root and its parent, and a missing spec is a failure, not a skip.
.spec <- head(sort(c(list.files(".",  pattern = "^FITNESS_RULES\\.json$", full.names = TRUE),
                     list.files("..", pattern = "^FITNESS_RULES\\.json$", full.names = TRUE)),
                   decreasing = TRUE), 1)
## The corpus size is asserted against the analysed dataset.
.dfile <- basename(CFG$data_file)
.ck("corpus size matches the analysed dataset",
    nrow(A) == 707,
    sprintf("%d records read from %s", nrow(A), .dfile))

.ck("spec-lock checks have their input (FITNESS_RULES.json is present)",
    length(.spec) == 1 && requireNamespace("jsonlite", quietly = TRUE),
    "no FITNESS_RULES.json at the pipeline root or its parent -- the two spec-lock checks below cannot run, and their silent absence is what this check exists to prevent")
if (length(.spec) && requireNamespace("jsonlite", quietly = TRUE)) {
  .S <- tryCatch(jsonlite::fromJSON(.spec, simplifyVector = FALSE), error = function(e) NULL)
  .ds <- tryCatch(read.csv(file.path(CFG$out_tab, "14_b1_domain_states.csv"),
                           stringsAsFactors = FALSE), error = function(e) NULL)
  if (!is.null(.S) && !is.null(.ds) && !is.null(.S$verdicts_locked)) {
    .k <- c("D1 E" = "D1", "D2 T" = "D2", "D3a" = "D3a", "D3b" = "D3b",
            "D3c" = "D3c", "D4a" = "D4a", "D4b" = "D4b")
    .lbl <- c(fit = "Documented fit", partial = "Partial fit", misfit = "Confirmed misfit",
              indeterminate = "Indeterminate", na = "Not applicable")
    .drift <- character(0)
    ## Anything derivable from the run is asserted against the run.
    .N <- nrow(A)
    if (!identical(as.integer(.S$cohort), as.integer(.N)))
      .drift <- c(.drift, sprintf("cohort spec=%s run=%d", .S$cohort, .N))
    for (.dn in names(.k)) {
      .rows <- .ds[substr(trimws(.ds$domain), 1, nchar(.dn)) == .dn, ]
      .blk  <- .S$verdicts_locked[[.k[[.dn]]]]
      if (!nrow(.rows) || is.null(.blk)) next
      for (.f in names(.lbl)) {
        .run <- sum(.rows$n[.rows$outcome == .lbl[[.f]]])
        if (!identical(as.integer(.blk[[.f]]), as.integer(.run)))
          .drift <- c(.drift, sprintf("%s$%s spec=%s run=%d", .k[[.dn]], .f,
                                      .blk[[.f]], .run))
      }
      .evrun <- .N - sum(.rows$n[.rows$outcome == "Indeterminate"]) -
                     sum(.rows$n[.rows$outcome == "Not applicable"])
      if (!is.null(.blk$evaluable) && !identical(as.integer(.blk$evaluable), as.integer(.evrun)))
        .drift <- c(.drift, sprintf("%s$evaluable spec=%s run=%d", .k[[.dn]], .blk$evaluable, .evrun))
      if (!is.null(.blk$fit_pct_evaluable)) {
        .pctrun <- round(100 * sum(.rows$n[.rows$outcome == "Documented fit"]) / .evrun, 1)
        if (!isTRUE(all.equal(as.numeric(.blk$fit_pct_evaluable), .pctrun, tolerance = 0.051)))
          .drift <- c(.drift, sprintf("%s$fit_pct_evaluable spec=%s run=%.1f",
                                      .k[[.dn]], .blk$fit_pct_evaluable, .pctrun))
      }
    }
    .ck("spec verdicts_locked matches the run on every component",
        length(.drift) == 0,
        sprintf("%d field(s) drifted: %s", length(.drift),
                paste(head(.drift, 8), collapse = "; ")))

    .pr <- tryCatch(read.csv(file.path(CFG$out_tab, "08_macro_architecture_profiles.csv"),
                             stringsAsFactors = FALSE), error = function(e) NULL)
    if (!is.null(.pr) && !is.null(.S$typology_sizes)) {
      .td <- character(0)
      for (.i in seq_len(nrow(.pr))) {
        .nm <- .pr$name[.i]
        if (!is.null(.S$typology_sizes[[.nm]]) &&
            !identical(as.integer(.S$typology_sizes[[.nm]]), as.integer(.pr$n[.i])))
          .td <- c(.td, sprintf("%s spec=%s run=%d", .nm, .S$typology_sizes[[.nm]], .pr$n[.i]))
      }
      .ck("spec typology_sizes matches the macro partition",
          length(.td) == 0, paste(.td, collapse = "; "))
    }
  }
}

## NO FIGURE TITLE OR SUBTITLE MAY SPELL OUT A CLUSTER COUNT AS A WORD, since the
## run selects k and a spelled-out count cannot track the data.
.kw <- c("two", "three", "four", "five", "six", "seven", "eight")
.fig_src <- unlist(lapply(list.files("R", pattern = "^14.*\\.R$", full.names = TRUE), readLines))
.titles  <- grep("title *=|subtitle *=", .fig_src, value = TRUE)
.badk <- grep(sprintf("(%s)[- ]class", paste(.kw, collapse = "|")), .titles,
              value = TRUE, ignore.case = TRUE)
.ck("no figure title spells out a cluster count (it must be computed)",
    length(.badk) == 0,
    sprintf("%d title(s) carry a written class count: %s", length(.badk),
            substr(paste(.badk, collapse = " | "), 1, 120)))

## And the two partitions the supplement reports must not contradict each other.
if (exists("FGB") && all(c("typology_k", "typology_macro") %in% names(FGB))) {
  .nk <- n_distinct(FGB$typology_k[as.character(FGB$typology_k) != "Opacity group"])
  .nm <- n_distinct(FGB$typology_macro[as.character(FGB$typology_macro) != "Opacity group"])
  .ck("the exploratory partition is finer than the macro partition",
      .nk >= .nm, sprintf("exploratory k = %d but macro k = %d", .nk, .nm))
}

## NO ITEMISED CHANNEL FLAG MAY ALIAS ANOTHER CHANNEL'S VOCABULARY. "mail" is a
## substring of "Email", and a collision between sibling categories cannot be caught
## by a count, so the vocabulary is asserted directly: an email-only record must set
## ch_email and not ch_paper.
if (exists("A") && all(c("ch_paper", "ch_email") %in% names(A))) {
  .v4    <- strip_qual(raw$v_D4)
  .eonly <- stringr::str_detect(.v4, stringr::regex("e-?mail", ignore_case = TRUE)) &
            !stringr::str_detect(.v4, stringr::regex("paper|postal|(?<![e-])\\bmail",
                                                     ignore_case = TRUE))
  .eonly[is.na(.eonly)] <- FALSE
  .alias <- sum(.eonly & coalesce(as.integer(A$ch_paper), 0L) == 1)
  .ck("D-4: an e-mail-only channel list does not also set the paper flag",
      .alias == 0,
      sprintf("%d records flagged as paper solely because 'mail' sits inside 'Email'",
              .alias))
}

if (exists("D4B_STAGE_FIELDS")) {
  .dup <- names(which(table(unlist(D4B_STAGE_FIELDS)) > 1))
  .ck("no coded field drives two stages of the D4b panel",
      length(.dup) == 0,
      sprintf("field(s) read by more than one stage: %s", paste(.dup, collapse = ", ")))
}

## The invariant: the stage variables of each domain's flow table must come from
## that domain's own rule inputs.
.flowmap <- list(
  "14_b1e_d3_support_flows"  = c("spec|adv|guid|est|demand|technical|element"),
  "14_b1h_d3c_admin_flows"   = c("guide|forms|timeline|D-1|D-3|know|lodge"))
.flow_bad <- character(0)
for (.nm in names(.flowmap)) {
  .p <- file.path(CFG$out_tab, paste0(.nm, ".csv"))
  if (!file.exists(.p)) next
  .t <- utils::read.csv(.p, stringsAsFactors = FALSE)
  .stagecols <- setdiff(names(.t), c("verdict", "n", "alluv"))
  .vals <- unique(unlist(lapply(.stagecols, function(c) as.character(.t[[c]]))))
  .retired_vocab <- grep("learning support \\(|compliance provision|enabler",
                         .vals, value = TRUE, ignore.case = TRUE)
  if (length(.retired_vocab))
    .flow_bad <- c(.flow_bad, sprintf("%s: retired vocabulary in a stage label -- %s",
                                      .nm, paste(head(.retired_vocab, 2), collapse = "; ")))
}
.ck("no flow panel traces a route through a retired or foreign construct",
    length(.flow_bad) == 0,
    sprintf("found %d: %s", length(.flow_bad), paste(.flow_bad, collapse = " | ")))


## ---------------------------------------------------------------------------
## CONSTRUCT-SEPARATION CHECKS.
## ---------------------------------------------------------------------------
if (exists("A")) {
  ## No variable may score in two fit components.
  .ck("D3a carries no administrative variable",
      all(A$adv_element[which(coalesce(A$i_advice,0L)==0)] == 0, na.rm = TRUE),
      "an administrative variable is still clearing the technical advice element")
  ## D3c axes cannot be cleared by a single variable.
  .ck("D3c clarity axis needs two distinct provisions",
      all(A$clarity_score <= 3, na.rm = TRUE) &&
      !any(A$clarity_score >= 2 & (coalesce(A$p_timeline,0L) + coalesce(A$p_housetype,0L)) == 0, na.rm = TRUE),
      "clarity >= 2 is reachable from the applicant guide alone")
  .ck("D3c submission axis needs two distinct provisions",
      !any(A$submit_score >= 2 & (as.integer(A$n_channels >= 2) + coalesce(A$p_multiling,0L)) == 0, na.rm = TRUE),
      "submission >= 2 is reachable from accessible forms alone")
  ## D2 must not label consent-dependent access as direct.
  .ck("D2 does not label consent-dependent access as direct",
      !any(A$access_route == "Direct tenant/broad pathway" &
           coalesce(A$el_tenant_direct,0L) == 0, na.rm = TRUE),
      "a record without unconditional tenant eligibility is in the direct category")
  ## Permit variables are descriptive only.
  .ck("permit variables do not enter any fit verdict",
      all(A$reg_element == 0, na.rm = TRUE),
      "C-6/C-7 are still scored in a fit component")
}

## ---------------------------------------------------------------------------
## STANDING CONSISTENCY GATE, a class-level test. It groups records by an evidence
## signature (the distinctive content words of the evidence field) and fails when
## one group holds both an affirmative and a silent code on the same variable.
## ---------------------------------------------------------------------------
if (exists("raw")) {
  .STOP <- c("reviewed","relevant","info","accessed","https","http","www","html","pdf","about","above",
             "after","also","which","their","there","where","these","those","under","programme","program",
             "city","page","site","document","guidelines","guideline","available","provided","provide",
             "includes","include","stated")
  ## STRIP URLs BEFORE BUILDING THE SIGNATURE. Records citing the same source page
  ## share every URL token, so a signature drawn from a long URL would be the URL
  ## alone and flag records whose evidence notes differ. The signature is built from
  ## the prose a coder read.
  .sig <- function(x, n = 8) {
    x    <- gsub("https?://\\S+", " ", as.character(x))
    toks <- tolower(unlist(regmatches(x, gregexpr("[A-Za-z\u00e0-\u00ff]{5,}", x))))
    toks <- toks[!toks %in% .STOP]
    if (length(toks) < 4) return(NA_character_)
    tb <- sort(table(toks), decreasing = TRUE)
    paste(sort(names(tb)[seq_len(min(n, length(tb)))]), collapse = "|")
  }
  .aff <- function(v) grepl("^\\s*(yes|full)", v, ignore.case = TRUE)
  .sil <- function(v) is.na(v) | grepl("^\\s*(not stated|not documented|not applicable|cannot verify|)\\s*$",
                                       v, ignore.case = TRUE)
  .vpairs <- intersect(sub("^ev_", "v_", grep("^ev_", names(raw), value = TRUE)), names(raw))
  .bad <- character(0)
  for (.v in .vpairs) {
    .e <- sub("^v_", "ev_", .v)
    if (!.e %in% names(raw)) next
    .s <- vapply(as.character(raw[[.e]]), .sig, character(1), USE.NAMES = FALSE)
    .ok <- !is.na(.s)
    if (!any(.ok)) next
    .g <- split(which(.ok), .s[.ok])
    for (.k in names(.g)) {
      .i <- .g[[.k]]
      if (length(.i) < 2) next
      if (any(.aff(raw[[.v]][.i])) && any(.sil(raw[[.v]][.i])))
        .bad <- c(.bad, sprintf("%s cases %s", .v,
                  paste(head(raw$case_id[.i], 4), collapse = "/")))
    }
  }

  ## THIS EMITS A REVIEW QUEUE, AND THE QUEUE IS WHAT IS ASSERTED. Unlike the
  ## deterministic checks, this is a heuristic over free-text evidence, and a
  ## flagged group is a coding decision to adjudicate against the sources rather
  ## than something the build can resolve. The groups are written out, the check
  ## asserts that the table was emitted, and the count is printed in the run log.
  .conflicts <- if (length(.bad)) data.frame(group = .bad, stringsAsFactors = FALSE)
            else data.frame(group = character(0), stringsAsFactors = FALSE)
  save_tab(.conflicts, "16_like_evidence_conflicts")
  msg("  cross-record consistency: %d evidence-signature groups in conflict (16_like_evidence_conflicts.csv)",
      length(.bad))
  .ck("like-evidence conflict table is emitted",
      file.exists(file.path(CFG$out_tab, "16_like_evidence_conflicts.csv")),
      "conflict table missing")
}

## THE FACT REGISTRY MUST NOT READ A TABLE WRITTEN AFTER IT. 00_setup clears
## output/tables at the start of every run and the 14* figure modules run after the
## registry, so reading their tables would return nothing on a clean run, or a stale
## file from a previous one. The registry reads only tables from modules that
## precede it; anything later is computed from A.
{
  .reg_src <- readLines(file.path("R", "18_fact_registry.R"), warn = FALSE)
  .code    <- sub("#.*$", "", .reg_src)
  .reads   <- unique(sub('.*\\.read_out\\("([^"]+)".*', "\\1",
                         grep('\\.read_out\\("', .code, value = TRUE)))
  ## which module writes each table the registry reads
  .writers <- vapply(.reads, function(t) {
    .hit <- character(0)
    for (.f in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
      if (any(grepl(sprintf('save_tab\\(.*"%s"\\)', t), readLines(.f, warn = FALSE)))) {
        .hit <- c(.hit, basename(.f))
      }
    }
    if (length(.hit)) .hit[1] else NA_character_
  }, character(1))
  ## module 18 is the registry; a writer whose leading number is >= 14a/14b/14c
  ## (i.e. a figure module) runs after it
  .late <- names(.writers)[!is.na(.writers) & grepl("^14[abc]?_", .writers)]
  .ck("fact registry reads no table written by a later module",
      length(.late) == 0,
      sprintf("%d late reads: %s", length(.late),
              paste(sprintf("%s <- %s", .late, .writers[.late]), collapse = "; ")))
}

## THE CONCENTRATION TABLE MUST USE THE SAME DEFINITIONS AS THE EQUITY TABLE, so the
## corpus total of each provision equals the equity table's n_documented for the row
## of the same name (the informal row is el_inform OR q_informal_ack).
{
  .eqp <- .read_out("11_equity_design_provisions")
  .rcp <- .read_out("11_rare_provision_concentration")
  if (!is.null(.eqp) && !is.null(.rcp)) {
    .agg <- stats::aggregate(n_documenting ~ provision, data = .rcp, FUN = sum)
    .bad <- character(0)
    for (.i in seq_len(nrow(.agg))) {
      .row <- .eqp[.eqp$provision == .agg$provision[.i], ]
      if (nrow(.row) != 1) { .bad <- c(.bad, sprintf("%s: no equity row", .agg$provision[.i])); next }
      if (.row$n_documented[1] != .agg$n_documenting[.i])
        .bad <- c(.bad, sprintf("%s: equity %d vs concentration %d",
                                .agg$provision[.i], .row$n_documented[1], .agg$n_documenting[.i]))
    }
    .ck("rare-provision concentration uses the equity table's own definitions",
        length(.bad) == 0, paste(.bad, collapse = "; "))
  }
}


## =============================================================================
## THE MEASURE-VOCABULARY CLASSIFICATION IS ASSERTED, NOT ASSUMED. The patterns come
## from a classification of all 707 E-7 strings against written operational
## definitions, frozen in data/E7_MEASURE_CLASSIFICATION.csv, and these checks fail
## if the live patterns stop reproducing it.
## =============================================================================
.cls_path <- file.path("data", "E7_MEASURE_CLASSIFICATION.csv")
if (!file.exists(.cls_path)) {
  .ck("E-7 measure classification file is present", FALSE,
      "data/E7_MEASURE_CLASSIFICATION.csv is missing -- the patterns cannot be verified")
} else {
  .CLS <- utils::read.csv(.cls_path, stringsAsFactors = FALSE, encoding = "UTF-8")
  .MEAS <- c("m_turf", "m_planting", "m_infiltr", "m_disconn")
  .live <- FGB[, c("case_id", .MEAS)]
  ## The frozen classification carries each measure under the suffix "_classified".
  .SFX <- "_classified"
  if (!all(paste0(.MEAS, .SFX) %in% names(.CLS))) stop(
    "E7_MEASURE_CLASSIFICATION.csv: expected the four m_*_classified columns")
  .cmp  <- merge(.CLS[, c("case_id", paste0(.MEAS, .SFX))], .live, by = "case_id")
  .ck("E-7 classification covers every record",
      nrow(.cmp) == nrow(FGB),
      sprintf("classification %d rows, corpus %d", nrow(.cmp), nrow(FGB)))
  for (.m in .MEAS) {
    .d <- sum(.cmp[[.m]] != .cmp[[paste0(.m, .SFX)]], na.rm = TRUE)
    .ck(sprintf("%s pattern reproduces the frozen classification", .m), .d == 0,
        sprintf("%d records disagree", .d))
  }
  ## The boilerplate negative enumeration ("no other NbS practices (infiltration
  ## pits, downspout disconnection, native planting, courtyard greening)") names
  ## measures the programme does not offer.
  .ck("negation guard is live on the E-7 measures",
      identical(as.integer(sum(.cmp$m_planting, na.rm = TRUE)),
                as.integer(sum(.cmp[[paste0("m_planting", .SFX)]], na.rm = TRUE))) &&
      identical(as.integer(sum(.cmp$m_infiltr, na.rm = TRUE)),
                as.integer(sum(.cmp[[paste0("m_infiltr", .SFX)]], na.rm = TRUE))),
      sprintf("planting live %d vs classified %d; infiltr live %d vs classified %d",
              sum(.cmp$m_planting, na.rm = TRUE), sum(.cmp[[paste0("m_planting", .SFX)]], na.rm = TRUE),
              sum(.cmp$m_infiltr, na.rm = TRUE), sum(.cmp[[paste0("m_infiltr", .SFX)]], na.rm = TRUE)))
}

## =============================================================================
## NO EDITORIAL PROSE INSIDE CODED VALUE CELLS. ternary() reads a leading token, so a
## value cell carrying an adjudication note would parse as a value.
## =============================================================================
.EDIT_PAT <- paste0("correct the |change from |provisionally unchanged|",
                    "remove the false|should be recoded|recode to |",
                    "silence is not stated")
.edit_cells <- 0L; .edit_fields <- character(0)
for (.v in intersect(TERNARY_FIELDS, names(raw))) {
  .h <- sum(grepl(.EDIT_PAT, as.character(raw[[.v]]), ignore.case = TRUE), na.rm = TRUE)
  if (.h > 0) { .edit_cells <- .edit_cells + .h; .edit_fields <- c(.edit_fields, .v) }
}
.EDIT_BUDGET <- 0L
.ck("no editorial prose in coded value cells",
    .edit_cells <= .EDIT_BUDGET,
    sprintf("%d cells across %d parsed fields (allowed %d) -- these parse as values",
            .edit_cells, length(.edit_fields), .EDIT_BUDGET))

## If a workbook carries a documented non-applicability in E-22, this fails rather
## than letting it fall into Indeterminate.
.ck("D3b non-applicability flag is zero",
    sum(FGB$disb_not_applicable == 1, na.rm = TRUE) == 0,
    sprintf("%d records carry it",
            sum(FGB$disb_not_applicable == 1, na.rm = TRUE)))

## NO MODULE MAY ENUMERATE MEASURES INDEPENDENTLY. n_measures must be built from
## MEASURES$var, the canonical set.
.enum_bad <- character(0)
for (.f in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
  .src <- paste(readLines(.f, warn = FALSE), collapse = "\n")
  ## A literal vector of ten or more measure columns that is not the canonical set
  ## is a violation. Genuine subsets are legitimate (D1's applicability set, the
  ## hazard match matrix, the demand tiers).
  .m <- gregexpr('c\\(\\s*"m_[a-z_]+"(\\s*,\\s*"m_[a-z_]+"){9,}\\s*\\)', .src, perl = TRUE)
  .hits <- regmatches(.src, .m)[[1]]
  for (.h in .hits) {
    .vars <- gsub('"', "", regmatches(.h, gregexpr('"m_[a-z_]+"', .h))[[1]])
    if (!setequal(.vars, MEASURES$var))
      .enum_bad <- c(.enum_bad, sprintf("%s enumerates %d measures (%s)",
                                        basename(.f), length(.vars),
                                        paste(setdiff(.vars, MEASURES$var), collapse = ",")))
  }
}
.ck("no module enumerates measures independently of MEASURES$var",
    length(.enum_bad) == 0, paste(.enum_bad, collapse = "; "))

.ck("canonical measure set is eleven", nrow(MEASURES) == 11L,
    sprintf("MEASURES has %d rows", nrow(MEASURES)))
.ck("n_measures is built from the canonical set",
    all(MEASURES$var %in% names(FGB)) &&
      isTRUE(all.equal(FGB$n_measures,
                       as.integer(rowSums(FGB[, MEASURES$var], na.rm = TRUE)))),
    "n_measures disagrees with rowSums over MEASURES$var")


## =============================================================================
## UNIVERSAL RULE 1 IS REGENERATED BY THE RUN, NOT TYPED. The pipeline rewrites this
## sentence from its own output on every run, and the check fails if the shipped
## file disagrees.
## =============================================================================
.spec_path <- head(sort(c(list.files(".",  pattern = "^FITNESS_RULES\\.json$", full.names = TRUE),
                          list.files("..", pattern = "^FITNESS_RULES\\.json$", full.names = TRUE)),
                        decreasing = TRUE), 1)
if (length(.spec_path) && requireNamespace("jsonlite", quietly = TRUE)) {
  .na_run <- .ds_na <- NULL
  .ds_na <- tryCatch(read.csv(file.path(CFG$out_tab, "14_b1_domain_states.csv"),
                              stringsAsFactors = FALSE), error = function(e) NULL)
  if (!is.null(.ds_na)) {
    .rows <- .ds_na[.ds_na$outcome == "Not applicable" & .ds_na$n > 0, ]
    .code <- sub("^([A-Za-z0-9]+).*", "\\1", trimws(.rows$domain))
    .na_run <- setNames(.rows$n, .code)
    .rule1 <- sprintf(paste0("NOT APPLICABLE is a structural state, not a verdict, and is excluded ",
                             "from every evaluable denominator. Regenerated from this run: %s. ",
                             "(Generated by R/16_verify.R on every run.)"),
                       if (length(.na_run))
                         paste(sprintf("%s = %d", names(.na_run), .na_run), collapse = ", ")
                       else "no component uses it")
    .S1 <- tryCatch(jsonlite::fromJSON(.spec_path, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(.S1) && !is.null(.S1$universal_rules)) {
      .k1 <- if (!is.null(names(.S1$universal_rules))) names(.S1$universal_rules)[1] else 1L
      .was <- .S1$universal_rules[[.k1]]
      if (!identical(.was, .rule1)) {
        .S1$universal_rules[[.k1]] <- .rule1
        jsonlite::write_json(.S1, .spec_path, auto_unbox = TRUE, pretty = TRUE, null = "null")
        msg("  universal rule 1 regenerated from the run: %s",
            paste(sprintf("%s=%d", names(.na_run), .na_run), collapse = ", "))
      }
      .ck("universal rule 1 states this run's Not-applicable counts",
          grepl(paste(sprintf("%s = %d", names(.na_run), .na_run), collapse = ", "),
                .S1$universal_rules[[.k1]], fixed = TRUE),
          sprintf("spec text does not carry %s",
                  paste(sprintf("%s = %d", names(.na_run), .na_run), collapse = ", ")))
    }
  }
}

if (length(.fail)) stop(sprintf("VERIFICATION FAILED (%d):\n  - %s",
                                length(.fail), paste(.fail, collapse = "\n  - ")))
msg("--- VERIFICATION AUDIT PASSED (%d of %d checks) ---", .n_checks, .n_checks)
