# =============================================================================
# 20_scope_and_cohorts.R  |  scope of the corpus and the grant-advice pairing
#
# How far conclusions drawn from a corpus concentrated in high-income countries
# reach is shown by three tables from the coded data:
# the income composition of the corpus, the regional spread of each fit
# dimension in percent (the manuscript quotes these), and, because discovery
# admitted only programmes offering financial, material or regulatory support,
# how often a capital grant travels with technical advice inside that
# population. The records the bundle classes as technical-only are listed.
# =============================================================================

X <- M

## World Bank income groups, FY2026 classification (July 2025), for the 28 countries in the corpus.
INCOME_FY2026 <- c(
  "United States" = "High income", "Japan" = "High income", "Germany" = "High income",
  "Canada" = "High income", "Netherlands" = "High income", "France" = "High income",
  "Poland" = "High income", "Belgium" = "High income", "Denmark" = "High income",
  "Hungary" = "High income", "Switzerland" = "High income", "Austria" = "High income",
  "Australia" = "High income", "Czech Republic" = "High income", "Ireland" = "High income",
  "Korea, Rep." = "High income", "Slovak Republic" = "High income", "Spain" = "High income",
  "United Kingdom" = "High income", "New Zealand" = "High income", "Norway" = "High income",
  "Singapore" = "High income", "Taiwan, Province of China" = "High income",
  "Brazil" = "Upper-middle income", "Argentina" = "Upper-middle income",
  "Malaysia" = "Upper-middle income", "Mexico" = "Upper-middle income",
  "India" = "Lower-middle income")
.unmapped <- setdiff(unique(X$country), names(INCOME_FY2026))
if (length(.unmapped)) stop("20_scope_and_cohorts: no income group for ", paste(.unmapped, collapse = ", "))
INCOME_COMP <- tibble(income_group = unname(INCOME_FY2026[X$country])) %>%
  count(income_group, name = "records") %>%
  right_join(tibble(income_group = c("High income", "Upper-middle income",
                                     "Lower-middle income", "Low income")), by = "income_group") %>%
  mutate(records = replace_na(records, 0L), pct = round(100 * records / nrow(X), 1))
save_tab(INCOME_COMP, "20_income_group_composition")

## Grant and advice inside the tangible-support population
.inst <- c("i_grant", "i_taxreb", "i_loan", "i_discount", "i_inkind", "i_advice", "i_reward")
.g <- X$i_grant == 1 & !is.na(X$i_grant)
.a <- X$i_advice == 1 & !is.na(X$i_advice)
.other <- rowSums(as.matrix(X[, setdiff(.inst, c("i_grant", "i_advice"))]) == 1, na.rm = TRUE) > 0
GRANT_ADVICE <- tibble(
  records = nrow(X), grant = sum(.g), grant_with_advice = sum(.g & .a),
  pct_of_grant = round(100 * sum(.g & .a) / sum(.g), 1),
  grant_and_advice_only = sum(.g & .a & !.other),
  bundle_technical_only = sum(X$instrument_pkg %in% "Technical only"))
save_tab(GRANT_ADVICE, "20_grant_advice_cooccurrence")
save_tab(X %>% filter(instrument_pkg %in% "Technical only") %>%
           select(case_id, country, any_of(.inst), instrument_pkg),
         "20_technical_only_records")

## Regional spread of fit, in the percentages the manuscript quotes
if (exists("reg_sum")) {
  REGION_PCT <- reg_sum %>% transmute(region = region_mod, dimension = key,
                                      evaluable = n, pct_fit = round(100 * prog))
  save_tab(REGION_PCT, "20_region_fit_pct")
}
cat(sprintf("Scope tables: %d high, %d upper-middle, %d lower-middle income records; %d of %d grant programmes also give advice; %d technical-only records flagged.\n",
    INCOME_COMP$records[INCOME_COMP$income_group == "High income"],
    INCOME_COMP$records[INCOME_COMP$income_group == "Upper-middle income"],
    INCOME_COMP$records[INCOME_COMP$income_group == "Lower-middle income"],
    GRANT_ADVICE$grant_with_advice, GRANT_ADVICE$grant, GRANT_ADVICE$bundle_technical_only))
