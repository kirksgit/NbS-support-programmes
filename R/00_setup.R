# =============================================================================
# 00_setup.R  |  Packages, global options, shared helpers
# Project: Programme fit in citizen-led micro-scale NbS support programmes
# =============================================================================

suppressPackageStartupMessages({
  library(readxl); library(dplyr); library(tidyr); library(stringr)
  library(purrr);  library(tibble)
})

## ---- Global configuration ---------------------------------------------------
## Data location. NBS_DATA overrides the default, and the released dataset is the
## only default. There is no fallback list, because a run that silently picked up
## another workbook would produce a complete, internally consistent, wrong
## analysis, so pick_data() announces the file it uses.
DATA_CANDIDATES <- c(
  Sys.getenv("NBS_DATA", ""),
  "data/NBS_707_FINAL_VERIFIED.xlsx"
)
pick_data <- function(cands) {
  cands <- path.expand(cands[nzchar(cands)])
  hit <- cands[file.exists(cands)]
  if (!length(hit)) stop("Coding sheet not found. Set Sys.setenv(NBS_DATA = \"/path/to/file.xlsx\").")
  ## ANNOUNCE THE RESOLVED FILE, so the log always says which dataset was analysed.
  message(sprintf("  data file: %s%s", hit[1],
                  if (nzchar(Sys.getenv("NBS_DATA"))) " (pinned via NBS_DATA)" else " (default)"))
  hit[1]
}

CFG <- list(
  data_file   = pick_data(DATA_CANDIDATES),
  data_sheet  = "Coding Sheet",
  header_row  = 2,          # row 1 = section banner, row 2 = variable names
  drop_rows   = 1,          # first data row is the template/instruction row
  out_tab     = "output/tables",
  out_fig     = "output/figures",
  out_der     = "output/derived",
  # Pre-registered analysis parameters
  min_prevalence   = 0.05,  # variables below this are described, never modelled
  min_events       = 20,    # minimum cells per outcome level for model inclusion
  fdr_alpha        = 0.05,  # Benjamini-Hochberg level within each test family
  min_country_n    = 10,    # countries below this are pooled as "Other" in models
  mca_dims         = 5,     # dimensions retained from MCA for clustering
  k_range          = 2:8,   # candidate cluster solutions
  seed             = 20260724
)
set.seed(CFG$seed)
options(stringsAsFactors = FALSE, dplyr.summarise.inform = FALSE)

## Every run starts from an empty output tree, and save_tab() records a manifest of
## what this run wrote, which the verifier reconciles against the directory. The
## figures directory is emptied whenever it exists, so no stale figure survives, and
## save_fig() creates it on first use.
.want_fig <- !identical(tolower(Sys.getenv("NBS_FIGURES", "off")), "off")
for (.d in c(CFG$out_tab, CFG$out_fig, CFG$out_der)) {
  if (dir.exists(.d)) {
    unlink(list.files(.d, full.names = TRUE, recursive = TRUE), force = TRUE)
    if (identical(.d, CFG$out_fig) && !.want_fig) unlink(.d, recursive = TRUE)
  }
  if (!identical(.d, CFG$out_fig) || .want_fig)
    dir.create(.d, recursive = TRUE, showWarnings = FALSE)
}
RUN_MANIFEST <- new.env(parent = emptyenv())
RUN_MANIFEST$tables <- character(0)
RUN_MANIFEST$figures <- character(0)

msg <- function(...) cat(sprintf(...), "\n")

save_tab <- function(x, name) {
  ## THE OUTPUT ENCODING IS PINNED. write.csv() serialises in the native encoding,
  ## so under a non-UTF-8 locale UTF-8 strings would be written as escapes
  ## ("<U+20AC>" for a euro sign). The encoding is stated rather than inherited from
  ## the machine.
  utils::write.csv(x, file.path(CFG$out_tab, paste0(name, ".csv")),
                   row.names = FALSE, fileEncoding = "UTF-8")
  ## Record what THIS run wrote, so the verifier can reconcile the output
  ## directory against the manifest and catch an orphan the moment it appears.
  RUN_MANIFEST$tables <- union(RUN_MANIFEST$tables, paste0(name, ".csv"))
  invisible(x)
}

# =============================================================================
# NORMALISATION HELPERS
# The coded sheet mixes controlled vocabulary with free-text qualifiers,
# "[inferred]" flags, and em-dash annotations. Every helper below is
# deliberately conservative: anything it cannot map is returned as NA and
# counted, never silently coerced to a substantive value.
# =============================================================================

## Squash whitespace, unify dashes, lower-case
norm_txt <- function(x) {
  x <- as.character(x)
  x <- str_replace_all(x, "[\u2010-\u2015\u2212]", "-")   # all dashes -> hyphen
  x <- str_replace_all(x, "[\u00a0\u3000]", " ")
  x <- str_squish(x)
  x
}

## TRUE where the cell carries an "[inferred]" qualifier
is_inferred <- function(x) str_detect(norm_txt(x), regex("\\[inferred", ignore_case = TRUE))

## Remove bracketed qualifiers so prefix matching can work
strip_qual <- function(x) {
  x <- norm_txt(x)
  ## "[was prose: ...]" AND "[was: ...]" ARE PROVENANCE, NOT VALUES. They record
  ## what a cell said before normalisation, as "[inferred]" records how it was
  ## reached, so they are stripped before any keyword pattern reads the cell.
  ## ternary() is unaffected, since the fields it parses lead with the code.
  x <- str_remove_all(x, regex("\\[(inferred|free text|was prose|was)[^]]*\\]",
                               ignore_case = TRUE))
  str_squish(x)
}

## Structural non-codes: "Not applicable", "Cannot verify", template leftovers
NA_PAT  <- regex("^(not applicable|n/?a\\b|nicht zutreffend)", ignore_case = TRUE)
UNV_PAT <- regex("^(cannot verify|unverifiable|no access)", ignore_case = TRUE)
TPL_PAT <- regex("^(yes ?/ ?no ?/|yes ?/ ?partial|\\[free text\\]|^-$)", ignore_case = TRUE)
## shapes that carry a coded value with the option word stripped (see pass 6).
MAINT_DURATION     <- regex("(^|[^a-z])([0-9]{1,3}|ten|five|three|twenty)\\s?(years?|yrs?)\\b|\\bin perpetuity\\b|\\bpermanent\\b", ignore_case = TRUE)
MAINT_OBLIGATION   <- regex("(condition|obligation|requirement)[^.;]{0,30}(applies|imposed|required|mandatory)", ignore_case = TRUE)
FISCAL_INSTRUMENT  <- regex("(bill|tax|fee|charge)[- ]?(credit|reduction|rebate|waiver|discount)|property-tax", ignore_case = TRUE)
MATERIAL_PROVISION <- regex("(discounted|subsidised|subsidized|reduced-price)[a-z ]{0,18}(sale|purchase|barrel|tank|bin|kit)|(barrel|tank|kit|material)[a-z /]{0,12}provision", ignore_case = TRUE)

## Three-level coded variable -> yes | no | not_stated ; NA for n/a & unverifiable
##
## Coders sometimes led with the measure rather than the verdict ("Green Walls and
## Roofs: Yes - 50% up to $5,000 AUD; ..."), so the parser runs in passes. The
## anchored patterns come first, since a leading token is the coders' convention. A
## second pass reads a verdict after a field label ("<label>: Yes"), and a third
## accepts a bare controlled term ("Recognition", "Conditional") that fills the
## whole cell. Anything still unresolved but substantive is collected by
## `unparsed_substantive()` and the verifier halts the build.
ternary <- function(x) {
  s <- strip_qual(x)
  out <- rep(NA_character_, length(s))

  ## pass 1 -- leading token (highest precedence)
  out[str_detect(s, regex("^yes", ignore_case = TRUE))]        <- "yes"
  ## PASS 0 -- SEMANTIC GUARDS, run before the patterns below, where a later pattern
  ## would otherwise override the cell's real sense.
  ## (a) zero amount = documented absence, whatever else the cell says
  out[str_detect(s, ZERO_AMOUNT) &
        str_detect(s, regex("no [a-z ]*(rebate|grant|subsid|incentive|payment)",
                            ignore_case = TRUE))]                <- "no"
  ## (a2) A LIST OF NAMED REBATES WITH AMOUNTS is a documented cash provision even
  ## when the cell never writes "Yes" (case 664 lists five rebates with amounts).
  out[is.na(out) &
        str_detect(s, regex("(rebate|grant|subsid|incentive|credit|voucher)[^.]{0,40}[$\u20ac\u00a3]\\s?[0-9]",
                            ignore_case = TRUE)) &
        !str_detect(s, ZERO_AMOUNT)]                            <- "yes"
  ## (b) positive lead + trailing negative clause = the positive stands
  .pos_lead <- opens_positive(s) & is.na(out)
  out[.pos_lead & str_detect(s, regex("^(partial|partly)", ignore_case = TRUE))] <- "partial"
  out[.pos_lead & is.na(out)]                                    <- "yes"
  ## (c) "no minimum / no cap / no formal prize" qualify terms, they do not negate
  ##     the provision -- strip them so the generic negative pass cannot fire on them
  s_eff <- str_remove_all(s, NEG_QUALIFIER)

  out[str_detect(s, regex("^(no\\b|no-|no,|no;|no\\.|nein)", ignore_case = TRUE))] <- "no"
  out[is.na(out) & str_detect(s_eff, regex("^(not stated|none/not stated|none|not documented|unclear)",
                          ignore_case = TRUE))]                <- "not_stated"
  out[str_detect(s, regex("^partial", ignore_case = TRUE))]    <- "partial"

  ## pass 2 -- verdict after a field label, e.g. "Rainwater Tanks: Yes - 50% ...".
  ## A "Yes" anywhere in a labelled list means at least one listed item is
  ## documented, which is exactly what the presence indicator asks.
  .todo <- is.na(out)
  out[.todo & str_detect(s, regex("(^|[:;,\\-]\\s*)yes\\b", ignore_case = TRUE))] <- "yes"
  .todo <- is.na(out)
  out[.todo & str_detect(s, regex("(^|[:;,\\-]\\s*)partial", ignore_case = TRUE))] <- "partial"
  .todo <- is.na(out)
  out[.todo & str_detect(s, regex("(^|[:;,\\-]\\s*)no\\b", ignore_case = TRUE))]  <- "no"

  ## pass 3 -- a bare controlled term occupying the whole cell. These are coded
  ## vocabulary, not free text: "Recognition" (E-12) and "Conditional" (G-2) are
  ## documented provisions, and "Indirect" is a documented qualification.
  .todo <- is.na(out)
  out[.todo & str_detect(s, regex("^(recognition|award|label|certif\\w*|competition|plaque|conditional|indirect|direct|mentioned)\\.?$",
                                  ignore_case = TRUE))]        <- "yes"

  ## pass 4 -- FIELD-SHAPED EVIDENCE, five shapes, each resolved on what the coded
  ## content means:
  ##   (a) a monetary amount or stated rate is a documented cash provision
  ##       ("Green roof: $100/m2 up to $100,000");
  ##   (b) "Full" / "Complete" (D-3 form availability) is a documented provision;
  ##   (c) a named recognition or competition instrument (E-12) is documented even
  ##       when the cell leads with "Type:" or "Case study";
  ##   (d) "Possibly" / "may still" (G-2) records uncertainty, so it maps to
  ##       not_stated, as the silence rule requires;
  ##   (e) a bare named body or office (C-3, C-4) is an identifier, not a ternary;
  ##       it stays NA here and is read by its own parser.
  .todo <- is.na(out)
  out[.todo & str_detect(s, regex("possibly|may still|might still|unclear whether",
                                  ignore_case = TRUE))]        <- "not_stated"
  .todo <- is.na(out)
  out[.todo & str_detect(s, "[\u20ac\u00a3$\u00a5]\\s?[0-9]|[0-9][0-9.,]*\\s?(%|/m|per m|eur|usd|cad|aud|chf|gbp)")] <- "yes"
  .todo <- is.na(out)
  out[.todo & str_detect(s, regex("^(full|complete)\\b", ignore_case = TRUE))] <- "yes"
  .todo <- is.na(out)
  out[.todo & str_detect(s, regex("recognition|competition|wettbewerb|award|public gallery|case study|kataster",
                                  ignore_case = TRUE))]        <- "yes"

  ## pass 5 -- the last eight cells, each read individually:
  ##   * "Mentioned: ... is explicitly ..." / "subsidy scheme present" (E-2)
  ##     records that the measure is documented;
  ##   * "Indirect (via fees/rebate on bill)" / "Partly / Indirect" (E-9) is a
  ##     documented but indirect provision, a PARTIAL rather than an absence;
  ##   * a named in-kind incentive (E-12: donated barrel, free soaker hose) is a
  ##     documented provision even with no verdict token.
  .todo <- is.na(out)
  ## GUARDED. "is explicitly" must not fire on a sentence asserting the measure is
  ## absent (case 583: "Rainwater storage IS NOT LISTED among the supported
  ## measures. The programme is explicitly a grass-to-desert-landscape rebate."), so
  ## a cell stating that the measure is not listed or supported never resolves to
  ## "yes" here.
  .not_listed <- str_detect(s, regex(paste0("not listed|not among|is not supported|",
                                            "are not supported|not included among|not offered|",
                                            "no [a-z ]{0,25}(listed|among the supported)"),
                                     ignore_case = TRUE))
  out[.todo & !.not_listed &
        str_detect(s, regex("^mentioned\\b|scheme present|is explicitly|explicitly (listed|documented|stated)",
                                  ignore_case = TRUE))]        <- "yes"
  ## An explicit statement that the measure is not listed or supported is a
  ## documented absence (the source was reached and excludes the feature).
  out[is.na(out) & .not_listed]                                <- "no"
  .todo <- is.na(out)
  out[.todo & str_detect(s, regex("^(partly|indirect)\\b|partly ?[/|] ?indirect",
                                  ignore_case = TRUE))]        <- "partial"
  .todo <- is.na(out)
  out[.todo & str_detect(s, regex("free [a-z ]*(barrel|hose|tree|plant|kit)|donated|in-kind item|participation incentive",
                                  ignore_case = TRUE))]        <- "yes"

  ## pass 6 -- PREFIX-STRIPPED CELLS. Eight cells across three fields would
  ## otherwise fall through to NA.
  ##
  ## All four rules apply to NA cells only, since FISC and MATP also match denials
  ## that already parse as an explicit "No" ("No - no property-tax or bill-based
  ## reduction"). Restricted to NA they change exactly 8 cells and alter no existing
  ## parse, as asserted below and in 16_verify.R. grepl() discards a stringr
  ## regex()'s ignore_case flag, so these patterns are used with str_detect().
  .todo <- is.na(out)
  out[.todo & str_detect(s, MAINT_DURATION)] <- "yes"   # a stated duration IS the condition
  .todo <- is.na(out)
  out[.todo & str_detect(s, MAINT_OBLIGATION)] <- "yes" # obligation stated, duration not
  .todo <- is.na(out)
  out[.todo & str_detect(s, FISCAL_INSTRUMENT)] <- "yes"# a named bill/tax credit is a provision
  .todo <- is.na(out)
  out[.todo & str_detect(s, MATERIAL_PROVISION)] <- "yes"# named discounted/in-kind supply

  ## sentinel patterns always win: template text, unverifiable, explicit NA
  out[str_detect(s, NA_PAT) | str_detect(s, UNV_PAT) |
        str_detect(s, TPL_PAT) | is.na(s) | s == ""]           <- NA_character_
  out
}

## Substantive text the parser could not resolve.
## -----------------------------------------------------------------------------
## SEMANTIC INVERSIONS. Three causes, three rules:
##   (a) a trailing negative clause qualifies a positive lead: "Full tenant
##       pathway - no owner approval required" is a yes, so if the cell opens
##       with a documented provision a later "no" cannot flip it;
##   (b) a zero amount is a documented absence: "$0.00 (no rain garden rebate)"
##       is a no;
##   (c) "no minimum" / "no maximum" / "no cap" qualify the terms of a provision
##       rather than negate it.
## Each is exercised by a regression test in R/16_verify.R that asserts the expected
## direction.
NEG_QUALIFIER <- regex(paste0("no (minimum|maximum|cap|limit|upper limit|match|fee|cost|charge)",
                              "|no formal (reward|prize|competition|scheme|certificate)",
                              "|no owner approval|no additional|no separate application"),
                       ignore_case = TRUE)
ZERO_AMOUNT   <- regex("(^|[^0-9])[$\u20ac\u00a3]?0(\\.0{1,2})?($|[^0-9%])", ignore_case = TRUE)

## Does the cell OPEN with a documented provision?
opens_positive <- function(s) {
  stringr::str_detect(s, regex(paste0("^(yes|full|partial|partly|recognition|social media",
                                      "|award|label|competition|certificate)"),
                               ignore_case = TRUE)) %in% TRUE
}

## The fields ternary(), yes1() and no1() parse.
TERNARY_FIELDS <- c("v_C1","v_C2","v_C3","v_C4","v_C5","v_C6","v_C7","v_C8","v_C9",
                    "v_C11","v_C12","v_C13","v_C14","v_C15","v_C16",
                    "v_D2","v_D6","v_D7","v_D8",
                    "v_E1","v_E2","v_E3","v_E4","v_E5","v_E6","v_E8","v_E9","v_E10",
                    "v_E11","v_E12","v_E15","v_E16","v_E17",
                    "v_F1","v_F3","v_G1","v_G2","v_G3","v_G5","v_G6")
## Of those, the fields whose answer is a named body or contact rather than a
## verdict: C-1 the lead body, C-3 the responsible office, C-4 the contact. yes1()
## on these asks only whether anything is named, so NA from ternary() is correct.
NON_TERNARY_FIELDS <- c("v_C1", "v_C3", "v_C4")
AUDIT_TERNARY_FIELDS <- setdiff(TERNARY_FIELDS, NON_TERNARY_FIELDS)

unparsed_substantive <- function(x) {
  s <- strip_qual(x); t <- ternary(x)
  keep <- !is.na(s) & s != "" & nchar(s) > 3 & is.na(t) &
    !str_detect(s, regex("^(not stated|none|not documented|unclear|not applicable|cannot verify)",
                         ignore_case = TRUE)) &
    !str_detect(s, NA_PAT) & !str_detect(s, UNV_PAT) & !str_detect(s, TPL_PAT)
  which(keep)
}

## yes -> 1, {no, not_stated} -> 0, NA preserved.  Documented-presence indicator:
## implements the conservative documentation rule (absence of evidence != absence).
yes1 <- function(x) {
  t <- ternary(x); ifelse(is.na(t), NA_integer_, as.integer(t == "yes"))
}
## explicit exclusion indicator (needed for CONFIRMED misfit, which requires a
## closed enumeration / explicit "No", never a "Not stated")
no1  <- function(x) {
  t <- ternary(x); ifelse(is.na(t), NA_integer_, as.integer(t == "no"))
}

## Controlled single-select: match against permitted options, first hit wins.
## `opts` is a named character vector: names = canonical label, values = regex.
pick_option <- function(x, opts) {
  s <- strip_qual(x)
  out <- rep(NA_character_, length(s))

  ## SILENCE PRECEDENCE (convention: "not stated" means NOT STATED). A cell that
  ## OPENS with a silence token is silent, whatever it goes on to explain.
  ## Silence is therefore resolved FIRST and is never overridden.
  .silent <- str_detect(s, regex("^(not stated|cannot verify|unclear|unknown|no information)",
                                 ignore_case = TRUE)) %in% TRUE

  for (nm in names(opts)) {
    hit <- is.na(out) & !.silent & str_detect(s, regex(opts[[nm]], ignore_case = TRUE))
    out[hit] <- nm
  }
  out[str_detect(s, NA_PAT) | str_detect(s, TPL_PAT)] <- NA_character_
  out
}

## Multi-select membership: does the cell list `item`?
multi_has <- function(x, pattern) {
  s <- strip_qual(x)
  bad <- str_detect(s, NA_PAT) | str_detect(s, TPL_PAT) | is.na(s) | s == ""
  out <- as.integer(str_detect(s, regex(pattern, ignore_case = TRUE)))
  out[bad] <- NA_integer_
  out
}

## Count of items in a ';'-separated multi-select, excluding null answers
multi_n <- function(x) {
  s <- strip_qual(x)
  null_ans <- str_detect(s, regex("^(not stated|none|none/not stated|not applicable)",
                                  ignore_case = TRUE))
  n <- str_count(s, ";") + 1L
  n[null_ans] <- 0L
  n[is.na(s) | s == ""] <- NA_integer_
  n
}

## First number in a messy numeric string ("~1,700 inh/km2 (LGA)" -> 1700)
first_num <- function(x) {
  s <- str_replace_all(norm_txt(x), "[,\u00a0]", "")
  m <- str_extract(s, "[0-9]+(\\.[0-9]+)?")
  suppressWarnings(as.numeric(m))
}

## First plausible 4-digit year
first_year <- function(x) {
  s <- norm_txt(x)
  m <- str_extract(s, "\\b(18|19|20)[0-9]{2}\\b")
  suppressWarnings(as.integer(m))
}

## Free-text keyword detector (returns 0/1, NA only if the cell is empty)
## =============================================================================
## NEGATION-AWARE KEYWORD MATCHING. Coders recorded absence in E-7 with a standing
## boilerplate ("no other NbS practices (infiltration pits, downspout disconnection,
## native planting, courtyard greening) are supported"), so a plain regex would
## count measures the programme does not offer. kw_pos() keeps a match only outside
## a negative scope: a match is negated when its own clause (bounded by ; . | : or
## brackets) carries a negator, or when a negator governs it from up to 120
## characters back within the same sentence. Of 194 records matching the planting
## vocabulary, the 48 that match only inside a negative scope are all this
## boilerplate (data/E7_MEASURE_CLASSIFICATION.csv).
## =============================================================================
.NEG_RE <- "\\b(no|not|none|without|neither|nor|absent|lacks?|lacking|excluded|ineligible)\\b"

kw_pos <- function(x, pattern) {
  s <- strip_qual(x)
  out <- integer(length(s))
  for (i in seq_along(s)) {
    si <- s[i]
    if (is.na(si) || !nzchar(si)) { out[i] <- NA_integer_; next }
    ## ABBREVIATION PERIODS ARE NOT CLAUSE BOUNDARIES. "e.g." would split the
    ## boilerplate "no other NbS practices (e.g. infiltration pits, ...)" right
    ## after "e.g", leaving the measure in a clause without its negator, so periods
    ## inside common abbreviations are removed before splitting.
    si <- gsub("\\be\\.\\s?g\\.", "eg", si, ignore.case = TRUE, perl = TRUE)
    si <- gsub("\\bi\\.\\s?e\\.", "ie", si, ignore.case = TRUE, perl = TRUE)
    si <- gsub("\\b(etc|approx|incl|vs|cf|resp|est)\\.", "\\1", si,
               ignore.case = TRUE, perl = TRUE)
    loc <- stringr::str_locate_all(si, stringr::regex(pattern, ignore_case = TRUE))[[1]]
    if (!nrow(loc)) { out[i] <- 0L; next }
    keep <- FALSE
    for (j in seq_len(nrow(loc))) {
      st <- loc[j, "start"]
      ## clause containing the match
      pre  <- substr(si, 1, st - 1)
      cuts <- gregexpr("[;.|:()]", pre)[[1]]
      cs   <- if (cuts[1] == -1) 1L else max(cuts) + 1L
      post <- substr(si, st, nchar(si))
      nxt  <- regexpr("[;.|:()]", post)
      ce   <- if (nxt == -1) nchar(si) else st + nxt - 2L
      clause <- substr(si, cs, max(cs, ce))
      neg <- grepl(.NEG_RE, clause, ignore.case = TRUE, perl = TRUE)
      if (!neg) {
        look <- substr(si, max(1L, st - 200L), st - 1L)
        neg <- grepl(paste0(.NEG_RE, "[^.;]{0,120}$"), look, ignore.case = TRUE, perl = TRUE)
      }
      if (!neg) { keep <- TRUE; break }
    }
    out[i] <- as.integer(keep)
  }
  out
}

kw <- function(x, pattern) {
  s <- strip_qual(x)
  out <- as.integer(str_detect(s, regex(pattern, ignore_case = TRUE)))
  out[is.na(s) | s == ""] <- NA_integer_
  out
}



# =============================================================================
# ANALYSIS HELPERS
# =============================================================================


## Simple distribution table with both weightings. The country-standardised share is
## the mean across all countries of each country's within-country share, with the
## grid completed by explicit zeros, so the shares of a variable sum to exactly 1
## and the verifier tests it.
dist_table <- function(df, var, country = "country") {
  prog <- df %>% count(.data[[var]]) %>% mutate(p_prog = n / sum(n))
  d <- df %>% filter(!is.na(.data[[var]]), !is.na(.data[[country]]))
  cstd <- d %>% count(.data[[country]], .data[[var]]) %>%
    tidyr::complete(.data[[country]], .data[[var]], fill = list(n = 0L)) %>%
    group_by(.data[[country]]) %>% mutate(p = n / sum(n)) %>% ungroup() %>%
    group_by(.data[[var]]) %>% summarise(p_country_std = mean(p), .groups = "drop")
  out <- left_join(prog, cstd, by = var)
  ## halt rather than emit an invalid distribution
  .s <- sum(out$p_country_std, na.rm = TRUE)
  if (abs(.s - 1) > 1e-6)
    stop(sprintf("dist_table(%s): country-standardised shares sum to %.4f, not 1", var, .s))
  out
}

## Benjamini-Hochberg within a pre-registered test family
bh <- function(p) p.adjust(p, method = "BH")

## Prevalence screen: returns TRUE if a binary/categorical variable is
## informative enough to model (pre-registered rule, not post hoc).
modellable <- function(x, min_prev = CFG$min_prevalence, min_ev = CFG$min_events) {
  x <- x[!is.na(x)]
  if (!length(x)) return(FALSE)
  tb <- table(x)
  min(tb) >= min_ev && min(tb) / sum(tb) >= min_prev
}
