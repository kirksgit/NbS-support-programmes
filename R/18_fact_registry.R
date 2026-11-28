## =============================================================================
## 18_fact_registry.R  --  THE SINGLE SOURCE OF EVERY QUOTABLE NUMBER
##
## Every number a reader might quote is registered here with a stable key, its
## value, its denominator where it has one, and the table or column it came from.
## verify/verify_manuscript.py then checks that every number in the manuscript is a
## registry value or a registered external fact.
##
## The registry holds what a reader could quote: verdict counts, the rates a claim
## rests on, corpus totals, reliability, typology sizes and stability, and justice
## provisions. Every other cell stays in the result tables.
## =============================================================================

.facts <- new.env(parent = emptyenv())
.facts$rows <- list()

## fact(key, value, unit, denom, source) -- register one quotable number.
## `source` names the table/column the value is computed from, so a reader can
## go from a sentence in the paper to the line of code behind it.
fact <- function(key, value, unit = "count", denom = NA_real_, source = "") {
  stopifnot(is.character(key), length(key) == 1L)
  if (!is.null(.facts$rows[[key]]))
    stop(sprintf("fact key '%s' registered twice -- keys must be unique", key))
  .facts$rows[[key]] <- data.frame(
    key = key,
    value = as.numeric(value),
    unit = unit,
    denom = as.numeric(denom),
    pct = if (is.na(denom) || denom == 0) NA_real_ else round(100 * as.numeric(value) / as.numeric(denom), 1),
    source = source,
    stringsAsFactors = FALSE)
  invisible(value)
}

## ---- Corpus scale -----------------------------------------------------------
fact("corpus.n",            nrow(A),                              "count", source = "A")
fact("corpus.n_countries",  length(unique(stats::na.omit(A$country))), "count", source = "A$country")

## ---- Units: cities and programme families (Methods 4.1, Results 2.1) ------
.cg <- ctx %>% group_by(country, city_group) %>%
  summarise(r = n(), p = n_distinct(prog_family), .groups = "drop")
fact("units.city_groups",            nrow(.cg),                 "count", source = "ctx$city_group")
fact("units.cities_multi_programme", sum(.cg$p >= 2),           "count", nrow(.cg), "ctx$city_group x ctx$prog_family")
fact("units.programmes",             n_distinct(ctx$prog_family), "count", nrow(ctx), "ctx$prog_family")
fact("units.families_multi_record",  n_distinct(ctx$prog_family[ctx$family_size > 1]), "count", source = "ctx$family_size")
fact("units.records_in_families",    sum(ctx$family_size > 1),  "count", nrow(ctx), "ctx$family_size")

## ---- Verdict counts, per component -----------------------------------------
## These are the numbers the Results section leads with. Each is read from the
## canonical fit_D* column -- never from a configuration or provision count.
.comp <- c("D1","D2","D3a","D3b","D3c","D4a","D4b")
for (k in .comp) {
  v <- A[[paste0("fit_", k)]]
  evaluable <- sum(!(v %in% c("Indeterminate", "Not applicable")))
  fact(sprintf("fit.%s.documented", k),  sum(v == "Documented fit"),   "count", evaluable, sprintf("A$fit_%s", k))
  fact(sprintf("fit.%s.partial", k),     sum(v == "Partial fit"),      "count", evaluable, sprintf("A$fit_%s", k))
  fact(sprintf("fit.%s.misfit", k),      sum(v == "Confirmed misfit"), "count", evaluable, sprintf("A$fit_%s", k))
  fact(sprintf("fit.%s.indeterminate", k), sum(v == "Indeterminate"),  "count", nrow(A),   sprintf("A$fit_%s", k))
  fact(sprintf("fit.%s.notapplicable", k), sum(v == "Not applicable"), "count", nrow(A),   sprintf("A$fit_%s", k))
  fact(sprintf("fit.%s.evaluable", k),   evaluable,                    "count", nrow(A),   sprintf("A$fit_%s", k))
}

## ---- Compound misfit --------------------------------------------------------
.nm <- rowSums(sapply(.comp, function(k) A[[paste0("fit_", k)]] == "Confirmed misfit"), na.rm = TRUE)
for (i in 0:4) fact(sprintf("compound.n%d", i), sum(.nm == i), "count", nrow(A), "fit_D* rowwise")
fact("compound.two_plus", sum(.nm >= 2), "count", nrow(A), "fit_D* rowwise")
fact("compound.max",      max(.nm),      "count", NA,       "fit_D* rowwise")

## ---- Clearing every condition ----------------------------------------------
## Counted on documented fit, not on the absence of misfit. 11 of the 60 zero-misfit
## records still have components at partial or indeterminate, so the two counts
## answer different questions.
.nf <- rowSums(sapply(.comp, function(k) A[[paste0("fit_", k)]] == "Documented fit"),
               na.rm = TRUE)
fact("allfit.n7",        sum(.nf == 7), "count", nrow(A), "fit_D* rowwise")
fact("allfit.n6_plus",   sum(.nf >= 6), "count", nrow(A), "fit_D* rowwise")
fact("allfit.mean_zero_misfit", round(mean(.nf[.nm == 0]), 2), "components", 7,
     "fit_D* rowwise, zero-misfit subset")
fact("allfit.mean_rest",        round(mean(.nf[.nm >  0]), 2), "components", 7,
     "fit_D* rowwise, remainder")
## Documented-fit pool per component. These are the denominators the exemplar
## table reports, and the spread between them (D1 against D4a) is itself quoted.
for (k in .comp)
  fact(sprintf("fitpool.%s", k), sum(A[[paste0("fit_", k)]] == "Documented fit"),
       "count", nrow(A), sprintf("A$fit_%s", k))

## ---- Instrument families ----------------------------------------------------
## Instrument families, justice provisions and typology sizes are read back from
## the tables the pipeline has already written. Reading the EMITTED table rather
## than an in-memory object means the registry certifies what was actually
## published, not what a variable happened to hold at this point in the run.
.read_out <- function(nm) {
  p <- file.path(CFG$out_tab, paste0(nm, ".csv"))
  if (file.exists(p)) utils::read.csv(p, stringsAsFactors = FALSE) else NULL
}
## Computed from A rather than read back from 14_a3_instrument_family_totals, since
## the figure modules run after this one. Same definition as 14a's ifam_tot (a
## programme counts once per family if it offers any member).
for (.g in names(PAL_INSTR)) {
  .vars <- INSTRUMENTS$var[INSTRUMENTS$family == .g]
  .vars <- .vars[.vars %in% names(A)]
  if (!length(.vars)) next
  fact(sprintf("instrument.%s", tolower(gsub("[^A-Za-z]", "", .g))),
       sum(rowSums(A[, .vars, drop = FALSE] == 1, na.rm = TRUE) > 0),
       "count", nrow(A), "A[INSTRUMENTS$var by family]")
}

## ---- Justice provisions -----------------------------------------------------
.eq <- .read_out("11_equity_design_provisions")
if (!is.null(.eq))
  for (i in seq_len(nrow(.eq))) {
    k <- tolower(gsub("[^A-Za-z]+", "_", .eq$provision[i]))
    k <- gsub("^_|_$", "", substr(k, 1, 40))
    fact(sprintf("justice.%s", k), .eq$n_documented[i], "count", nrow(A),
         "11_equity_design_provisions")
  }

## ---- Typology ---------------------------------------------------------------
.ms <- .read_out("08_macro_architecture_sizes")
if (!is.null(.ms))
  for (i in seq_len(nrow(.ms)))
    fact(sprintf("typology.%s", tolower(gsub("[^A-Za-z0-9]", "", .ms$typology_macro[i]))),
         .ms$n[i], "count", sum(.ms$n), "08_macro_architecture_sizes")
.bj <- .read_out("08_bootstrap_jaccard")
if (!is.null(.bj) && "k" %in% names(.bj)) {
  .b3 <- .bj[.bj$k == 3, ]
  if (nrow(.b3)) {
    fact("typology.jaccard_min", round(min(.b3$jaccard), 3), "ratio", source = "08_bootstrap_jaccard")
    fact("typology.jaccard_max", round(max(.b3$jaccard), 3), "ratio", source = "08_bootstrap_jaccard")
  }
}

## PER-CLASS PROVISION RATES, AS PERCENTAGES. The profile table stores proportions
## (0.846) while the Results quote percentages (84.6%), so the rounded percentage is
## registered and the stored proportion is left for the figures.
.mp <- .read_out("08_macro_architecture_profiles")
if (!is.null(.mp) && all(c("name", "ten", "grant", "supp", "std") %in% names(.mp)))
  for (i in seq_len(nrow(.mp))) {
    .k <- tolower(gsub("[^A-Za-z0-9]", "", .mp$name[i]))
    for (.v in c("ten", "grant", "supp", "std"))
      fact(sprintf("archpct.%s.%s", .k, .v), round(100 * as.numeric(.mp[[.v]][i]), 1),
           "percent", 100, "08_macro_architecture_profiles")
  }

## EVIDENTIARY ROUTE TOTALS. The total of misfit verdicts and the number the
## documents evidence directly are sums across the route table, so they are
## registered here.
.rt <- .read_out("05_misfit_route_composition")
if (!is.null(.rt) && all(c("route", "n") %in% names(.rt))) {
  fact("routes.total", sum(.rt$n), "count", NA, "05_misfit_route_composition")
  fact("routes.direct_evidence", sum(.rt$n[grepl("^\\((a|b)\\)", .rt$route)]), "count",
       sum(.rt$n), "05_misfit_route_composition")
  fact("routes.documentation_evidenced", sum(.rt$n[grepl("^\\(c\\)", .rt$route)]), "count",
       sum(.rt$n), "05_misfit_route_composition")
}


## ---- Reliability ------------------------------------------------------------
## Reliability comes from the parser/coder concordance frame (`agree`).
if (exists("agree") && is.data.frame(agree)) {
  fact("reliability.parser_value_agreement",  round(mean(agree$pct_value_agreement), 1), "percent",
       source = "13_parser_provenance_agreement$pct_value_agreement")
  fact("reliability.parser_concordant",       round(mean(agree$pct_concordant), 1), "percent",
       source = "13_parser_provenance_agreement$pct_concordant")
  fact("reliability.parser_n_variables",      nrow(agree), "count",
       source = "13_parser_provenance_agreement")
}


## ---- further numbers quoted in the Results ------------------------------
## Computed from A, since the 14_* tables are written after this module runs.
fact("instrument.permitfasttrack", sum(A$r_fasttrack == 1, na.rm = TRUE),
     "count", nrow(A), "A$r_fasttrack")
fact("instrument.permitfeewaiver", sum(A$r_feewaiver == 1, na.rm = TRUE),
     "count", nrow(A), "A$r_feewaiver")
## The denominator is registered with the median and computed from the same measure
## set n_measures sums.
fact("measures.median_per_programme", stats::median(A$n_measures, na.rm = TRUE),
     "count", source = "A$n_measures")
## n_measures sums the primary measure set, while n_measures_sec holds five
## secondary measures (turf replacement, greywater, rainwater harvesting, compost,
## soil) that enter applicability but not the primary count. The set is read from
## MEASURES$var in 00b_design.R, the one canonical vector every consumer reads.
.mvars <- MEASURES$var
stopifnot("canonical measure set is empty"        = length(.mvars) > 1,
          "canonical measure vars are not m_*"    = all(grepl("^m_", .mvars)),
          "canonical measure vars absent from A"  = all(.mvars %in% names(A)))
fact("measures.n_primary_types", length(.mvars), "count",
     source = "MEASURES$var in R/00b_design.R -- the canonical measure set (R5)")

## Rare recognition provisions are nationally concentrated rather than thinly
## spread, so the country share and the within-country rate are both registered.
## 11_reporting.R runs before this module, so the table exists; the read is guarded
## anyway.
.rc <- .read_out("11_rare_provision_concentration")
stopifnot("11_rare_provision_concentration missing at registry time" = !is.null(.rc))
for (.p in list(c("Social housing eligible", "socho", "Netherlands"),
                c("Informal groups eligible or acknowledged", "inform", "Netherlands"))) {
  .s <- .rc[.rc$provision == .p[1], ]
  .row <- .s[.s$country == .p[3], ]
  if (nrow(.row) == 1) {
    fact(sprintf("recognition.%s.total", .p[2]), .row$n_corpus_total[1], "count", nrow(A),
         "11_rare_provision_concentration")
    fact(sprintf("recognition.%s.nl_n", .p[2]), .row$n_documenting[1], "count",
         .row$n_country_corpus[1], "11_rare_provision_concentration")
  }
}

## ---- Emit -------------------------------------------------------------------
FACTS <- do.call(rbind, .facts$rows)
FACTS <- FACTS[order(FACTS$key), ]
save_tab(FACTS, "18_quotable_facts")

msg("Fact registry: %d quotable numbers emitted to 18_quotable_facts.csv", nrow(FACTS))
msg("  A number may appear in a manuscript ONLY if it appears in this table.")
