# =============================================================================
# 14a_figures_descriptive.R  |  DESCRIPTIVE FIGURES
#
# What the corpus contains, before any fit judgement:
#   fig01_study_pipeline        the study pipeline
#   fig02_framework             the framework as a wiring diagram (paper figure S1)
#   fig03_geography_delivery    geography, delivery and country context
#                               (working version of figure 1)
#   fig04_measures              the NbS measures (figure 2)
#   fig05_instruments_support   the support instruments (figure 3)
# =============================================================================

suppressPackageStartupMessages({ library(ggplot2); library(patchwork); library(scales); library(forcats) })
HAS <- function(p) requireNamespace(p, quietly = TRUE)


FG <- M %>% left_join(config_signatures, by = "case_id") %>% add_city_typology()


# =============================================================================
# fig01_study_pipeline. Three numbered premises feed three analysis stages, draining
# into scaling pathways.
# =============================================================================
sp_box <- function(x0, x1, y0, y1, fill = "#ffffff", col = "grey45", lw = .4)
  annotate("rect", xmin = x0, xmax = x1, ymin = y0, ymax = y1, fill = fill, colour = col, linewidth = lw)
sp_txt <- function(x, y, lab, size = 2.5, face = "plain", col = PAL$ink, hj = 0, lh = 1.1)
  annotate("text", x = x, y = y, label = lab, size = size, fontface = face, colour = col, hjust = hj, lineheight = lh)
sp_num <- function(x, y, n) list(
  annotate("point", x = x, y = y, size = 7.5, colour = "#1b7a72"),
  annotate("text", x = x, y = y, label = n, size = 3.1, fontface = "bold", colour = "white"))
sp_arr <- function(x0, x1, y) annotate("segment", x = x0, xend = x1, y = y, yend = y,
  linewidth = .65, colour = "grey25", arrow = arrow(length = unit(6, "pt"), type = "closed"))
TEAL <- "#1b7a72"

p_pipe <- ggplot() +
  ## premise row
  sp_num(.55, 9.3, "1") + sp_box(.95, 4.35, 8.55, 10.05) +
  sp_txt(1.15, 9.6, "City mandate", 2.7, "bold") +
  sp_txt(1.15, 9.05, "NbS goals whose reach ends at the\nparcel boundary", 2.25, col = "grey30") +
  sp_num(5.05, 9.3, "2") + sp_box(5.45, 8.85, 8.55, 10.05) +
  sp_txt(5.65, 9.6, "Programme mechanism", 2.7, "bold") +
  sp_txt(5.65, 9.05, "support programmes carrying\ndifferent instrument families", 2.25, col = "grey30") +
  sp_num(9.55, 9.3, "3") + sp_box(9.95, 13.35, 8.55, 10.05) +
  sp_txt(10.15, 9.6, "Citizen-led NbS", 2.7, "bold") +
  sp_txt(10.15, 9.05, "micro-scale measures on\n(semi-)private land", 2.25, col = "grey30") +
  ## stage row
  sp_box(.95, 4.35, 4.7, 7.9) +
  sp_txt(1.15, 7.45, "Programme landscape\nmapping", 2.6, "bold") +
  sp_txt(1.15, 6.2, sprintf("hazards, measures and support\ntypes documented across %d\nprogrammes in %d countries\n(RQ1 \u00b7 Figures 3\u20136)",
                           nrow(A), dplyr::n_distinct(A$country)), 2.2, col = "grey30") +
  sp_arr(4.45, 5.35, 6.3) +
  sp_box(5.45, 8.85, 4.7, 7.9) +
  sp_txt(5.65, 7.45, "Programme fit\nassessment", 2.6, "bold") +
  sp_txt(5.65, 6.2, "seven relational fit tests across\nthree domains assess design\nquality and equity alignment\n(RQ2 \u00b7 Figures 7\u20138)", 2.2, col = "grey30") +
  sp_arr(8.95, 9.85, 6.3) +
  sp_box(9.95, 13.35, 4.7, 7.9) +
  sp_txt(10.15, 7.45, "Programme\ntypologies", 2.6, "bold") +
  sp_txt(10.15, 6.2, "design typologies from MCA and\nhierarchical clustering on the\nprogramme-design constructs\n(RQ3 \u00b7 Figure 8)", 2.2, col = "grey30") +
  ## vertical premise -> stage connectors
  annotate("segment", x = c(2.65, 7.15, 11.65), xend = c(2.65, 7.15, 11.65),
           y = 8.5, yend = 7.95, linewidth = .5, colour = "grey25",
           arrow = arrow(length = unit(5, "pt"), type = "closed")) +
  ## outcome
  sp_arr(13.45, 14.25, 6.3) +
  annotate("point", x = 16.1, y = 6.3, size = 62, colour = TEAL) +
  sp_txt(16.1, 6.95, "Scaling pathways", 2.75, "bold", "white", hj = .5) +
  sp_txt(16.1, 6.0, "context-sensitive guidance\nby hazard orientation, urban\ndensity, tenure and typology", 2.1, col = "white", hj = .5) +
  coord_cartesian(xlim = c(0, 18.3), ylim = c(3.9, 10.55), expand = FALSE) +
  theme_void() +
  plot_annotation(
    title = "Figure 1. Study overview: from the city mandate to context-sensitive scaling pathways",
    theme = TITLE())
save_fig(p_pipe, "fig01_study_pipeline", 13, 5)


# =============================================================================
# fig02_framework | THE FRAMEWORK AS A WIRING DIAGRAM
#
# Every fit test (centre) receives the context element(s) that generate its
# requirement (blue edges, from the left) and the architecture element(s) that
# answer it (amber edges, from the right), so any single wire can be traced: tenure
# runs into D2 and nowhere else, post-installation arrangements run into D4 and
# nowhere else, and D3's requirement side comes from the programme's own measure
# portfolio, an amber edge from Measures (assumption A3). Tests drain into one
# five-state profile and the profile into the two outputs. Justice is three red taps
# on the tests it is read from.
# =============================================================================
fw_box <- function(x0, x1, y0, y1, fill, col = NA, lw = .35) annotate("rect",
  xmin = x0, xmax = x1, ymin = y0, ymax = y1, fill = fill, colour = col, linewidth = lw)
fw_txt <- function(x, y, lab, size = 2.3, face = "plain", col = PAL$ink, hj = .5, lh = 1.08, a = 0)
  annotate("text", x = x, y = y, label = lab, size = size, fontface = face,
           colour = col, hjust = hj, lineheight = lh, angle = a)
fw_edge <- function(x0, y0, x1, y1, col, lw = .55, curv = .12) annotate("curve",
  x = x0, y = y0, xend = x1, yend = y1, colour = col, linewidth = lw,
  curvature = curv, alpha = .85)

C_CTX <- "#2b6cb0"; C_ARC <- "#c05621"
F_CTX <- "#deebf7"; F_ARC <- "#fdefd2"
S_FIT <- "#2b6cb0"; S_PART <- "#fdae61"; S_MIS <- "#d73027"; S_IND <- "#8a8a8a"; S_NA <- "#e8e8e8"

## ---- node positions --------------------------------------------------------
## tests, centre column
tst <- tibble::tribble(
  ~y,    ~id,    ~lab,
  10.9, "D1",  "D1   hazard is answered by a delivering measure",
   9.6, "D2",  "D2   authority over the space matches who is admitted",
   8.3, "D3a", "D3a  portfolio's technical demand is enabled",
   7.0, "D3b", "D3b  cost falls within the applicant's reach",
   5.7, "D3c", "D3c  procedure is navigable",
   4.4, "D4a", "D4a  maintenance duty carries support",
   3.1, "D4b", "D4b  persistence is checked")
TX0 <- 5.05; TX1 <- 11.6                     # test box extent
## context nodes, left
ctx <- tibble::tribble(
  ~y,    ~lab,
  10.9, "hazard exposure",
   9.6, "tenure and authority",
   8.45, "built form",
   7.0, "applicant financial capacity",
   5.5, "density \u00b7 population")
CX0 <- .3; CX1 <- 3.3
## architecture nodes, right
arc <- tibble::tribble(
  ~y,     ~lab,
  10.9, "measures (NbS taxonomy)",
   9.3, "eligible actors and routes",
   7.75, "support instruments",
   6.2, "procedure and payment design",
   4.4, "maintenance support")
AX0 <- 13.35; AX1 <- 16.75

## ---- edge list: requirement (blue) and provision (amber), per test ---------
## anchors are STAGGERED down each box edge (from_y offsets) so wires leaving
## the same box separate immediately instead of crossing at the box edge.
edges <- tibble::tribble(
  ~side,  ~from_y, ~to_y,
  "ctx",  10.9, 10.9,   # hazard -> D1
  "ctx",   9.6,  9.6,   # tenure -> D2
  "ctx",   8.45, 9.35,  # built form -> D2 (the space the measure occupies)
  "ctx",   7.0,  7.0,   # applicant financial capacity -> D3b
  "arc",  11.15, 10.9,  # measures -> D1 (top anchor)
  "arc",  10.9,   8.3,  # measures -> D3a (middle anchor)
  "arc",  10.65,  4.55, # measures -> D4a (bottom anchor)
  "arc",   9.3,   9.5,  # actors/routes -> D2
  "arc",   7.75,  8.15, # instruments -> D3a
  "arc",   6.35,  7.0,  # procedure/payment -> D3b (upper anchor)
  "arc",   6.05,  5.7,  # procedure/payment -> D3c (lower anchor)
  "arc",   4.55,  4.3,  # maintenance support -> D4a (upper anchor)
  "arc",   4.25,  3.1)  # maintenance support -> D4b (lower anchor)

p_fw <- ggplot() +

  ## column headers -----------------------------------------------------------
  fw_txt((CX0+CX1)/2, 12.15, "URBAN CONTEXT", 2.9, "bold", C_CTX) +
  fw_txt((CX0+CX1)/2, 11.72, "generates the requirement \u00b7 never scored", 2.0, "italic", "grey40") +
  fw_txt((TX0+TX1)/2, 12.15, "SEVEN RELATIONAL FIT TESTS", 2.9, "bold") +
  fw_txt((TX0+TX1)/2, 11.72, "does the provision answer the requirement?", 2.0, "italic", "grey40") +
  fw_txt((AX0+AX1)/2, 12.15, "PROGRAMME ARCHITECTURE", 2.9, "bold", "#9c4221") +
  fw_txt((AX0+AX1)/2, 11.72, "offers the provision \u00b7 documented design only", 2.0, "italic", "grey40") +

  ## edges first, so nodes sit on top -----------------------------------------
  purrr::pmap(edges, function(side, from_y, to_y) {
    if (side == "ctx") fw_edge(CX1 + .05, from_y, TX0 - .05, to_y, C_CTX,
                               curv = ifelse(abs(from_y - to_y) < .5, 0, .10))
    else               fw_edge(AX0 - .05, from_y, TX1 + .05, to_y, C_ARC,
                               curv = ifelse(abs(from_y - to_y) < .5, 0, -.10))
  }) +

  ## context nodes -------------------------------------------------------------
  purrr::pmap(ctx, function(y, lab) list(
    fw_box(CX0, CX1, y - .38, y + .38, F_CTX, C_CTX, .4),
    fw_txt((CX0+CX1)/2, y, lab, 2.3))) +
  ## density/population: enters the models directly, not a test -- shown as a
  ## grey wire bypassing the tests into PATTERNS, which is rule R2 drawn.
  annotate("curve", x = CX1 + .05, y = 5.5, xend = 2.2, yend = 1.05,
           colour = "grey60", linewidth = .5, curvature = .34, linetype = "22") +

  ## test nodes ----------------------------------------------------------------
  purrr::pmap(tst, function(y, id, lab) list(
    fw_box(TX0, TX1, y - .43, y + .43, "#fbfbfb", "grey45", .45),
    fw_txt(TX0 + .18, y, lab, 2.3, hj = 0))) +

  ## architecture nodes ---------------------------------------------------------
  purrr::pmap(arc, function(y, lab) list(
    fw_box(AX0, AX1, y - .38, y + .38, F_ARC, C_ARC, .4),
    fw_txt((AX0+AX1)/2, y, lab, 2.3))) +

  ## JUSTICE: a translucent band running the full height of the test column,
  ## with its three dimensions anchored at the tests each one is read from --
  ## recognitional at D2, procedural at D3b/D3c, distributive at D4a/D4b.
  fw_box(10.85, 11.5, 2.67, 11.33, "#fdf2f2", NA) +
  annotate("rect", xmin = 10.85, xmax = 11.5, ymin = 7.87, ymax = 10.03,
           fill = "#f3c3c3", colour = "#a50026", linewidth = .35) +
  annotate("rect", xmin = 10.85, xmax = 11.5, ymin = 5.27, ymax = 7.43,
           fill = "#f3c3c3", colour = "#a50026", linewidth = .35) +
  annotate("rect", xmin = 10.85, xmax = 11.5, ymin = 2.67, ymax = 4.83,
           fill = "#f3c3c3", colour = "#a50026", linewidth = .35) +
  fw_txt(11.17, 11.6, "JUSTICE", 2.3, "bold", "#a50026") +
  fw_txt(11.17, 8.95, "recognitional", 1.95, "bold", "#a50026", a = 90) +
  fw_txt(11.17, 6.35, "procedural", 1.95, "bold", "#a50026", a = 90) +
  fw_txt(11.17, 3.75, "distributive", 1.95, "bold", "#a50026", a = 90) +

  ## tests drain into ONE profile ----------------------------------------------
  purrr::map(tst$y, function(y) annotate("curve",
    x = (TX0+TX1)/2, y = y - .43, xend = (TX0+TX1)/2, yend = 2.28,
    colour = "grey55", linewidth = .35, curvature = 0, alpha = .5)) +
  fw_box(4.6, 12.05, 1.42, 2.28, "#ffffff", "grey40", .5) +
  fw_txt(4.85, 2.02, "the programme's PROFILE \u2014 seven verdicts, no score", 2.25, "bold", hj = 0) +
  fw_box(4.85, 6.15, 1.56, 1.84, S_FIT, NA)  + fw_txt(5.5, 1.7, "fit", 1.95, col = "white") +
  fw_box(6.3, 7.6, 1.56, 1.84, S_PART, NA)   + fw_txt(6.95, 1.7, "partial", 1.95) +
  fw_box(7.75, 9.05, 1.56, 1.84, S_MIS, NA)  + fw_txt(8.4, 1.7, "misfit", 1.95, col = "white") +
  fw_box(9.2, 10.5, 1.56, 1.84, S_IND, NA)   + fw_txt(9.85, 1.7, "indeterminate", 1.85, col = "white") +
  fw_box(10.65, 11.85, 1.56, 1.84, S_NA, "grey60") + fw_txt(11.25, 1.7, "not applicable", 1.85) +
  fw_txt(12.25, 1.85, "silence \u2260 misfit\napplicability first", 1.85, "italic", "#a50026", hj = 0) +

  ## profile drains into the two outputs ----------------------------------------
  fw_edge(5.6, 1.42, 3.4, .95, "grey45", .5, .18) +
  fw_edge(11.0, 1.42, 13.3, .95, "grey45", .5, -.18) +
  fw_box(.3, 6.0, .1, 1.0, F_CTX, C_CTX, .45) +
  fw_txt(.55, .72, "TYPOLOGIES", 2.35, "bold", C_CTX, hj = 0) +
  fw_txt(.55, .38, "which architecture types recur, where, and what travels together", 1.95, hj = 0) +
  fw_box(11.1, 16.75, .1, 1.0, F_ARC, C_ARC, .45) +
  fw_txt(11.35, .72, "SCALING PATHWAYS", 2.35, "bold", "#9c4221", hj = 0) +
  fw_txt(11.35, .38, "what each context requires for micro-NbS support to scale out", 1.95, hj = 0) +

  coord_cartesian(xlim = c(0, 16.95), ylim = c(-.1, 12.5), expand = FALSE) +
  theme_void() +
  plot_annotation(
    title = "Figure 2. Programme fit as a relational assessment: each test compares one requirement with one provision",
    subtitle = WRAP("Blue wires carry what the context requires; amber wires carry what the documented design offers. Five tests pair a context requirement with a design provision; D3c and D4b have no blue wire because their requirement is universal \u2014 every applicant must navigate a procedure and every installation must persist \u2014 so no contextual condition has to arise for them to apply. The dashed wire is context entering the models directly \u2014 never scored. Verdicts pool into a profile, never an index."),
    theme = TITLE())
save_fig(p_fw, "fig02_framework", 13.5, 10)



# =============================================================================
# fig03_geography_delivery | Corpus geography and delivery
# =============================================================================
if (HAS("maps")) {
  cmap <- c("United States"="USA","Japan"="Japan","Germany"="Germany","Canada"="Canada",
            "Netherlands"="Netherlands","France"="France","Poland"="Poland","Brazil"="Brazil",
            "Belgium"="Belgium","Hungary"="Hungary","Denmark"="Denmark","Switzerland"="Switzerland",
            "Austria"="Austria","Australia"="Australia","Spain"="Spain","Slovak Republic"="Slovakia",
            "Czech Republic"="Czech Republic","United Kingdom"="UK","Ireland"="Ireland",
            "Korea, Rep."="South Korea","India"="India","New Zealand"="New Zealand",
            "Malaysia"="Malaysia","Mexico"="Mexico","Taiwan, Province of China"="Taiwan",
            "Norway"="Norway","Argentina"="Argentina","Singapore"="Singapore")
  ## FROZEN GEOCODES. `maps::world.cities` differs between maps releases, so city
  ## coordinates are treated as input data: the first run writes
  ## data/CITY_GEOCODES.csv and every later run reads it. Delete the file to
  ## re-derive from the installed maps version.
  .geo_frozen <- file.path("data", "CITY_GEOCODES.csv")
  if (file.exists(.geo_frozen)) {
    wc <- as_tibble(utils::read.csv(.geo_frozen, stringsAsFactors = FALSE))
    msg("  city geocodes: read %d frozen rows from %s", nrow(wc), .geo_frozen)
  } else {
    wc <- as_tibble(maps::world.cities) %>%
      ## stringi, not iconv, so the key is identical under every locale and
      ## platform.
      mutate(ckey = tolower(stringi::stri_trans_general(name, "Latin-ASCII"))) %>%
      select(ckey, country.etc, lat, long) %>% distinct(ckey, country.etc, .keep_all = TRUE)
    utils::write.csv(wc, .geo_frozen, row.names = FALSE)
    msg("  city geocodes: froze %d rows to %s (delete to re-derive)", nrow(wc), .geo_frozen)
  }
  geo <- FG %>%
    ## The corpus-side key uses the same normalisation as norm_city(), so accented
    ## city names join the frozen keys on every platform (iconv's ASCII//TRANSLIT
    ## differs between macOS and glibc).
    mutate(ckey = tolower(stringi::stri_trans_general(city, "Latin-ASCII")),
           cmapped = unname(cmap[country])) %>%
    left_join(wc, by = c("ckey" = "ckey", "cmapped" = "country.etc"), relationship = "many-to-one")
  ## SAME-NAMED CITIES AND UNMATCHED ANCHORS. The lookup keys on name and country,
  ## so same-named cities in one country (Springfield, Lafayette, Peoria) and names
  ## with no match (East Norwalk; the New York City and Koeln group anchors) take
  ## coordinates from data/CITY_GEOCODE_OVERRIDES.csv.
  .gov <- utils::read.csv(file.path("data", "CITY_GEOCODE_OVERRIDES.csv"),
                          stringsAsFactors = FALSE, encoding = "UTF-8")
  .j <- match(geo$case_id, .gov$case_id)
  geo <- geo %>%
    mutate(lat  = ifelse(is.na(.j), lat,  .gov$lat[.j]),
           long = ifelse(is.na(.j), long, .gov$long[.j]),
           geo_type = ifelse(is.na(lat), "country centroid", "city match"))
  cent <- geo %>% filter(!is.na(lat)) %>% group_by(country) %>%
    summarise(clat = mean(lat), clon = mean(long), .groups = "drop")
  geo <- geo %>% left_join(cent, by = "country") %>%
    mutate(lat = coalesce(lat, clat), long = coalesce(long, clon))
  ## ONE POINT PER CITY GROUP, using the grouping of 02_context.R, so a district
  ## recorded under its own name (Albany Park, Queens, Hamburg-Nord) sits on its
  ## city and the ring counts the city's records, while same-named cities in
  ## different states stay apart. Each group takes the name and coordinates of the
  ## record that names the city itself (or carries an override), so a district whose
  ## own name matches a different place (Manhattan, Kansas) never anchors its city;
  ## failing that, its first matched record.
  geo <- geo %>% mutate(.ov = !is.na(.j), .self = norm_city(city) == city_group) %>%
    group_by(country, city_group) %>%
    mutate(.a = { .r <- order(-(geo_type == "city match"), -.ov, -.self); .r[1] },
           city = city[.a], lat = lat[.a], long = long[.a], geo_type = geo_type[.a]) %>%
    ungroup() %>% select(-.a, -.ov, -.self)
  ## One point per city. Nearly every city holds one programme, so size encodes city
  ## population and colour the lead body. Sizes stay in a narrow, always-visible
  ## band and dense regions get zoom insets instead of larger dots.
  city_pts <- geo %>% filter(!is.na(lat)) %>%
    group_by(city, country, lat, long, geo_type) %>%
    ## population per city group, for point size
    summarise(n = n(), pop = suppressWarnings(max(pop, na.rm = TRUE)),
              landuse_mix = { .t <- sort(table(landuse_mix), decreasing = TRUE)
                              if (length(.t)) names(.t)[1] else NA_character_ },

              lead = names(sort(table(lead_body), decreasing = TRUE))[1], .groups = "drop") %>%
    mutate(pop = ifelse(is.finite(pop), pop, NA_real_)) %>%
    left_join(FG %>% distinct(city, country, region_mod), by = c("city", "country"),
              relationship = "many-to-many") %>%
    distinct(city, country, lat, long, geo_type, .keep_all = TRUE)
  world <- ggplot2::map_data("world")

  base_map <- function(xlim, ylim, pts, psize = c(1.4, 4.6), show_centroid = FALSE) {
    p <- ggplot() +
      ## Land in a warm neutral with faint borders on a near-white ocean, so the
      ## programme points are the only saturated ink on the panel; no graticule.
      geom_polygon(data = world, aes(long, lat, group = group),
                   fill = "#EDE9E3", colour = "#FFFFFF", linewidth = .18) +
      geom_point(data = pts %>% filter(geo_type == "city match"),
                 aes(long, lat, fill = lead, size = pop), shape = 21,
                 alpha = .78, colour = "white", stroke = .25) +
      geom_point(data = pts %>% filter(geo_type == "city match", n >= 2),
                 aes(long, lat, size = pop), shape = 21, fill = NA,
                 colour = PAL$ink, stroke = .55)
    if (show_centroid)
      p <- p + geom_point(data = pts %>% filter(geo_type == "country centroid"),
                          aes(long, lat), shape = 21, size = 1.9,
                          colour = "grey35", fill = NA, stroke = .45)
    p + scale_fill_manual(values = PAL_LEAD, na.value = PAL$grey, name = "Lead body") +
      scale_size(range = psize, breaks = c(1e5, 5e5, 2e6, 8e6),
                 labels = c("100k", "500k", "2M", "8M"), name = "City population (Context)") +
      coord_fixed(1.32, xlim = xlim, ylim = ylim, expand = FALSE) +
      theme_nbs(9) +
      theme(axis.text = element_blank(), axis.title = element_blank(),
            panel.grid = element_blank(),
            panel.background = element_rect(fill = "#FBFCFD", colour = NA),
            panel.border = element_rect(fill = NA, colour = "grey86", linewidth = .3))
  }

  ## Zoom only the four regions where the corpus concentrates, with numbered boxes
  ## on the world map matching the numbered panels beneath it. Other regions are not
  ## zoomed, since their cities are scattered across four continents and the inset
  ## would reproduce the world map; those cities stay on the world map and in the
  ## country panel (A4c). Each box is trimmed to the central 98% of its region's
  ## points, so one outlying city (Hawaii, Alaska) cannot inflate it.
  REG_SEQ <- c("North America", "Western Europe", "Central/Eastern Europe", "East Asia")
  reg_box <- city_pts %>%
    filter(geo_type == "city match", region_mod %in% REG_SEQ) %>%
    group_by(region_mod) %>%
    summarise(x0 = stats::quantile(long, .01, names = FALSE),
              x1 = stats::quantile(long, .99, names = FALSE),
              y0 = stats::quantile(lat,  .01, names = FALSE),
              y1 = stats::quantile(lat,  .99, names = FALSE),
              n = n(), .groups = "drop") %>%
    mutate(region_mod = factor(region_mod, levels = REG_SEQ)) %>%
    filter(!is.na(region_mod)) %>% arrange(region_mod) %>%
    mutate(padx = pmax((x1 - x0) * .10, 2), pady = pmax((y1 - y0) * .10, 2),
           x0 = x0 - padx, x1 = x1 + padx, y0 = y0 - pady, y1 = y1 + pady,
           idx = row_number()) %>%
    ## EQUAL SQUARE INSETS. The maps draw under coord_fixed(1.32), so a panel's
    ## rendered aspect is 1.32 * (dlat/dlon); it renders as a SQUARE only when
    ## dlon = 1.32 * dlat exactly. Give each region the lat extent it needs
    ## (or lon/1.32 if that binds), centre on the midpoint, and set
    ## dlon = 1.32 * dlat -- every panel is then an identical square on the
    ## page while keeping its own zoom.
    mutate(cx = (x0 + x1) / 2, cy = (y0 + y1) / 2,
           dlat = pmax(y1 - y0, (x1 - x0) / 1.32),
           dlon = 1.32 * dlat,
           x0 = cx - dlon / 2, x1 = cx + dlon / 2,
           y0 = cy - dlat / 2, y1 = cy + dlat / 2)
  save_tab(reg_box, "14_a1_region_zoom_boxes")

  ## No dashed locator boxes: a numbered chip at the region's centroid carries the
  ## link, and the inset below repeats the number with a short rule in the same ink.
  p_world <- base_map(c(-165, 178), c(-56, 76), city_pts, show_centroid = TRUE) +
    geom_label(data = reg_box, aes(x = cx, y = y1 + 3, label = idx), inherit.aes = FALSE,
               size = 2.5, fontface = "bold", colour = "white", fill = PAL$ink,
               label.padding = unit(1.5, "pt"), label.size = 0, label.r = unit(3, "pt")) +
    labs(title = "a. Cities represented in the global-search programme corpus, and who delivers there",
         subtitle = WRAP("One point per city, sized by city population and coloured by lead body; a dark ring marks cities holding two or more programme records. Hollow points sit at a country centroid where the city could not be geocoded; unmarked countries reflect the search corpus, not an absence of programmes. Numbered chips mark the four regions enlarged below; cities in other regions appear on the world map only, as their combined extent spans four continents and would not enlarge meaningfully."))

  ## Each inset colours ONLY its own region's cities; cities of other regions
  ## that fall inside the shared square footprint are faint grey context --
  ## otherwise the Western Europe and Central/Eastern Europe squares, which
  ## overlap geographically, would read as duplicates.
  reg_panel <- function(i) {
    b <- reg_box[i, ]
    own   <- city_pts %>% filter(region_mod == as.character(b$region_mod))
    other <- city_pts %>% filter(region_mod != as.character(b$region_mod),
                                 geo_type == "city match")
    base_map(c(b$x0, b$x1), c(b$y0, b$y1), own, psize = c(1.7, 5.6)) +
      geom_point(data = other, aes(long, lat, size = pop), shape = 21,
                 fill = "grey82", colour = "white", alpha = .55, stroke = .2) +
      guides(fill = "none", size = "none") +
      labs(title = sprintf("%d \u2014 %s   (%d cities)", b$idx, b$region_mod, b$n)) +
      theme(plot.title = element_text(size = 7.6, face = "bold", colour = PAL$ink,
                                      margin = margin(b = 3)),
            plot.margin = margin(3, 4, 3, 4))
  }
  reg_panels <- lapply(seq_len(nrow(reg_box)), reg_panel)
  ## All four insets share one square footprint (equal geographic side length,
  ## equal panel size).
  p_zooms <- patchwork::wrap_plots(reg_panels, nrow = 1, widths = rep(1, 4))
  p_a1 <- p_world / p_zooms + plot_layout(heights = c(1.5, 1))
  ## The figure is completed after the country-context panel (A4c) is built, which
  ## becomes panel b with the renter-share distribution as its fourth column.

  save_tab(city_pts, "14_city_points_map")
}

# =============================================================================
# fig04_measures | The NbS measures: tiers, cross-section schematic, definitions
# =============================================================================
mprev <- MEASURES %>%
  mutate(n = map_int(var, ~ sum(FG[[.x]] == 1, na.rm = TRUE)), pct = n / nrow(FG)) %>%
  arrange(desc(n))

## Panel a: the hazard a programme names, the measure it supports and the technical
## support tier that measure needs. Multi-response, so a record contributes a flow
## for every hazard-measure pair it documents. ECO_FUN gives one ecological function
## per measure; it is kept in the flows table but not drawn, and pollination is
## folded into habitat.
ECO_FUN <- c(m_greenroof = "Retention",
             m_facade    = "Cooling",
             m_trees     = "Shading",
             m_raingard  = "Retention",
             m_pond      = "Retention",
             m_infiltr   = "Infiltration",
             m_depave    = "Infiltration",
             m_disconn   = "Infiltration",
             m_barrel    = "Capture and storage",
             m_planting  = "Habitat",
             m_turf      = "Habitat")
## Hazard vocabulary fixed across every figure: Floods, Heat, Drought,
## Biodiversity loss (see HAZ_FILL in 00b_design.R).
HAZ4 <- list(Floods               = quote(hx_flood == 1 | hx_coastal == 1),
             Heat                 = quote(hx_heat == 1),
             Drought              = quote(hx_drought == 1),
             `Biodiversity loss`  = quote(obj_biodiv == 1))
flows <- purrr::map_dfr(names(HAZ4), function(h) {
  keep <- which(sapply(seq_len(nrow(FG)), function(r)
    isTRUE(eval(HAZ4[[h]], envir = as.list(FG[r, ])))))
  if (!length(keep)) return(NULL)
  purrr::map_dfr(names(ECO_FUN), function(v) {
    nn <- sum(FG[[v]][keep] == 1, na.rm = TRUE)
    if (!nn) return(NULL)
    tibble(hazard = h, func = unname(ECO_FUN[v]),
           measure = MEASURES$measure[MEASURES$var == v],
           tier = MEASURES$tier[MEASURES$var == v], n = nn)
  })
})
save_tab(flows, "14_a2_hazard_function_measure_flows")

## TAXONOMY COMPLETENESS. Candidate measures recovered from the E-7 free text were
## each read back against the source wording, with the citizen-led test applied.
## ---- TAXONOMY COMPLETENESS ------------------------------------------------
##   - ponds / wetlands / bioswales: RETAINED where they sit inside citizen-measure
##     lists, as a vegetated ground-modifying measure with the requirement profile of
##     rain gardens; mentions that are municipal-asset context or explicit non-offers
##     are not retained (m_pond_excluded).
##   - compost / mulch and soil amendments: EXCLUDED. Support inputs to another
##     measure, not nature-based interventions in their own right.
##   - greywater reuse: EXCLUDED. A building water-services retrofit with no
##     vegetated or soil-based mechanism.
##   - rainwater harvesting: EXCLUDED as a separate row. The same practice as rain
##     barrels / cisterns (E-6), with which it almost always co-occurs.
audit <- tribble(
  ~vv, ~mm, ~decision, ~verdict,
  "m_pond",      "Ponds / wetlands / bioswales", "Retained in the analysis taxonomy",
    "Citizen-scale vegetated water measure; ground-modifying demand class, requirement profile mirrors rain gardens",
  "m_compost",   "Compost or mulch provision",   "Excluded -- supporting practice",
    "Material input supporting another measure, not an intervention in itself",
  "m_soil",      "Soil amendments",              "Excluded -- supporting practice",
    "Preparation input to planting or infiltration measures",
  "m_greywater", "Greywater reuse",              "Excluded -- not nature-based",
    "Building water-services retrofit; no vegetated or soil-based mechanism",
  "m_rainharv",  "Rainwater harvesting",         "Excluded -- duplicate of E-6",
    "Same practice as rain barrels / cisterns already coded at E-6") %>%
  mutate(n = purrr::map_int(vv, ~ sum(FG[[.x]] == 1, na.rm = TRUE)),
         pct = n / nrow(FG),
         overlap_rain_barrel = purrr::map_int(vv, ~ sum(FG[[.x]] == 1 & FG$m_barrel == 1, na.rm = TRUE)))
audit <- bind_rows(audit,
  tibble(vv = "m_pond_excluded", mm = "Pond/wetland/swale mentions NOT retained",
         decision = "Not retained",
         verdict = "Municipal-asset context or explicit non-offer, not a citizen-scale measure",
         n = sum(FG$m_pond_excluded == 1, na.rm = TRUE),
         pct = sum(FG$m_pond_excluded == 1, na.rm = TRUE) / nrow(FG), overlap_rain_barrel = NA_integer_))
save_tab(audit, "14_a2_measure_taxonomy_audit")
msg("  measure-taxonomy audit: ponds retained (n = %d citizen-scale, %d mentions not retained); 4 categories excluded",
    sum(FG$m_pond == 1, na.rm = TRUE), sum(FG$m_pond_excluded == 1, na.rm = TRUE))



## Panel B: a proper cross-section. EVERY measure is drawn as its own element
## with its own leader line, label, share and one-line definition -- nothing is
## pooled into a position zone. Drawing colours are muted-realistic; the dot
## beside each label carries the position palette so the legend stays unified.
mdef <- MEASURES %>%
  mutate(n = map_int(var, ~ sum(FG[[.x]] == 1, na.rm = TRUE)),
         pct = round(100 * n / nrow(FG)))

## anchors: where each measure's element sits on the drawing
anch <- tibble::tribble(
  ~var,         ~ax,  ~ay,
  "m_greenroof", 2.42, 4.68,
  "m_facade",    3.72, 3.30,
  "m_barrel",    4.16, 2.35,
  "m_disconn",   1.02, 2.30,
  "m_raingard",  5.35, 1.95,
  "m_infiltr",   5.35, 1.05,
  "m_depave",    6.55, 1.86,
  "m_trees",     7.55, 3.45,
  "m_planting",  0.52, 1.95,
  "m_turf",      2.85, 1.60,
  "m_pond",      6.05, 1.42)

## LABEL PLACEMENT. Labels are split into a left and a right stack by which half
## of the drawing the element sits in, and within each stack are ordered by
## height. A leader therefore travels only to its own side and never crosses the
## scene. Leaders are drawn as elbows (out horizontally, then to the label) so
## they read as pointers rather than diagonals.
SPLIT_X <- 4.30   # drawing mid-line
SCENE_L <- 0.00   # scene edges; elbows turn OUTSIDE these so no line crosses art
SCENE_R <- 8.15
lab <- mdef %>% left_join(anch, by = "var") %>%
  mutate(side = if_else(ax < SPLIT_X, "L", "R")) %>%
  group_by(side) %>%
  arrange(desc(ay), .by_group = TRUE) %>%
  mutate(ly = seq(6.10, by = -(5.55 / max(n() - 1, 1)), length.out = n()),
         ## elbow turns just OUTSIDE the scene, then runs vertically in the
         ## margin to the label row -- the vertical leg never overlays the drawing
         elbow = if_else(side == "L", SCENE_L - 0.28, SCENE_R + 0.28),
         lx    = if_else(side == "L", SCENE_L - 0.60, SCENE_R + 0.60),
         hj    = if_else(side == "L", 1, 0)) %>%
  ungroup() %>%
  mutate(head = sprintf("%s — %d%%", measure, pct))

leaf <- function(x, y, r = .085, col = "#5E9E6C")
  annotate("point", x = x, y = y, size = r * 28, colour = col, alpha = .85)

p_a2b <- ggplot() +
  ## sky, soil, ground line
  annotate("rect", xmin = 0, xmax = 8.15, ymin = 1.8, ymax = 6.45, fill = "#EDF3F7") +
  annotate("rect", xmin = 0, xmax = 8.15, ymin = 0.35, ymax = 1.8, fill = "#E4D6BE") +
  annotate("rect", xmin = 0, xmax = 8.15, ymin = 1.72, ymax = 1.8, fill = "#C9B893") +
  ## ---- house ----
  annotate("rect", xmin = 1.25, xmax = 3.6, ymin = 1.8, ymax = 4.35,
           fill = "#FDFCF8", colour = "grey40", linewidth = .5) +
  annotate("rect", xmin = 1.75, xmax = 2.15, ymin = 1.8, ymax = 2.75,
           fill = "#B9C4CC", colour = "grey45", linewidth = .35) +           # door
  annotate("rect", xmin = 2.55, xmax = 3.2, ymin = 3.0, ymax = 3.6,
           fill = "#DCE8F0", colour = "grey45", linewidth = .35) +           # window
  ## FLAT ROOF with a slight parapet. Extensive green roofs -- the type these
  ## programmes fund -- are installed on flat or low-slope roofs, not on steep
  ## pitches, so the schematic shows a flat deck.
  annotate("rect", xmin = 1.05, xmax = 3.80, ymin = 4.35, ymax = 4.52,
           fill = "#CFC6BA", colour = "grey40", linewidth = .5) +            # roof deck
  annotate("segment", x = 1.05, xend = 1.05, y = 4.52, yend = 4.72,
           colour = "grey40", linewidth = .5) +                              # parapet L
  annotate("segment", x = 3.80, xend = 3.80, y = 4.52, yend = 4.72,
           colour = "grey40", linewidth = .5) +                              # parapet R
  ## 1 GREEN ROOF: vegetated substrate layer across the flat deck
  annotate("rect", xmin = 1.10, xmax = 3.75, ymin = 4.52, ymax = 4.68,
           fill = "#79A96C", colour = "#4F7B45", linewidth = .4) +
  leaf(1.55, 4.74) + leaf(2.05, 4.78) + leaf(2.60, 4.74) + leaf(3.20, 4.78) +
  ## 2 GREEN FACADE: climbing greenery on the right wall
  annotate("rect", xmin = 3.52, xmax = 3.62, ymin = 1.8, ymax = 4.1,
           fill = "#8FB98A", colour = NA) +
  leaf(3.57, 2.3, .075) + leaf(3.62, 2.9, .07) + leaf(3.55, 3.5, .075) + leaf(3.63, 3.95, .065) +
  ## 3 RAIN BARREL at the right downspout
  annotate("segment", x = 3.78, xend = 4.16, y = 4.35, yend = 4.35, colour = "grey35", linewidth = .8) +
  annotate("segment", x = 4.16, xend = 4.16, y = 4.35, yend = 2.72, colour = "grey35", linewidth = .8) +
  annotate("rect", xmin = 3.98, xmax = 4.42, ymin = 1.8, ymax = 2.62,
           fill = "#D9A441", colour = "#8a6a2a", linewidth = .45) +
  annotate("segment", x = 3.98, xend = 4.42, y = 2.44, yend = 2.44, colour = "#8a6a2a", linewidth = .3) +
  ## 4 DOWNSPOUT DISCONNECTION on the left, elbowed onto the planting bed
  annotate("segment", x = 1.12, xend = 1.12, y = 4.35, yend = 2.1, colour = "grey35", linewidth = .8) +
  annotate("segment", x = 1.12, xend = 0.72, y = 2.1, yend = 1.92, colour = "grey35", linewidth = .8,
           arrow = arrow(length = unit(.13, "cm"), type = "closed")) +
  annotate("segment", x = 1.34, xend = 1.34, y = 4.35, yend = 4.05, colour = "grey60",
           linewidth = .55, linetype = "13") +   # the sewer stub
  ## 5 NATIVE / DROUGHT PLANTING bed left of the house
  annotate("rect", xmin = 0.18, xmax = 0.95, ymin = 1.8, ymax = 1.94, fill = "#9CBF74", colour = NA) +
  annotate("segment", x = c(.3,.5,.7,.88), xend = c(.3,.5,.7,.88), y = 1.94, yend = 2.16,
           colour = "#4F7B45", linewidth = .5) +
  annotate("point", x = c(.3,.5,.7,.88), y = 2.2, size = 1.3,
           colour = c("#C86BA8","#D9A441","#C86BA8","#7F5FA8")) +
  ## 6 TURF REPLACEMENT strip in the front yard: mown half -> planted half
  annotate("rect", xmin = 2.35, xmax = 2.85, ymin = 1.8, ymax = 1.9, fill = "#BFD98F", colour = NA) +
  annotate("segment", x = seq(2.4, 2.8, by = .1), xend = seq(2.4, 2.8, by = .1),
           y = 1.8, yend = 1.9, colour = "#96B36A", linewidth = .35) +
  annotate("rect", xmin = 2.9, xmax = 3.4, ymin = 1.8, ymax = 1.92, fill = "#9CBF74", colour = NA) +
  annotate("point", x = c(3.0, 3.15, 3.3), y = 2.0, size = 1.1,
           colour = c("#D9A441", "#C86BA8", "#7F5FA8")) +
  annotate("segment", x = 2.86, xend = 2.9, y = 1.98, yend = 1.98,
           arrow = arrow(length = unit(.09, "cm")), colour = "grey35", linewidth = .4) +
  ## 7 RAIN GARDEN: planted depression fed by the barrel overflow
  annotate("polygon", x = c(4.85, 5.05, 5.65, 5.85), y = c(1.8, 1.62, 1.62, 1.8),
           fill = "#7FA86B", colour = "#4F7B45", linewidth = .4) +
  annotate("segment", x = c(5.05, 5.3, 5.55), xend = c(5.05, 5.3, 5.55), y = 1.66, yend = 1.95,
           colour = "#4F7B45", linewidth = .55) +
  annotate("point", x = c(5.05, 5.3, 5.55), y = 2.0, size = 1.2,
           colour = c("#C86BA8", "#7F5FA8", "#D9A441")) +
  annotate("segment", x = 4.42, xend = 4.85, y = 1.86, yend = 1.78,
           colour = PAL$blue, linewidth = .5, arrow = arrow(length = unit(.1, "cm"))) +
  ## 8 INFILTRATION: soakaway beneath the rain garden, water arrows downwards
  annotate("rect", xmin = 4.95, xmax = 5.75, ymin = 0.72, ymax = 1.28,
           fill = "#9ED0C6", colour = "#3E8377", linewidth = .45, linetype = "22") +
  annotate("point", x = seq(5.05, 5.65, length.out = 5), y = rep(c(1.12, .92), 3)[1:5],
           size = .9, colour = "#3E8377") +
  annotate("segment", x = c(5.1, 5.35, 5.6), xend = c(5.1, 5.35, 5.6), y = .70, yend = .48,
           colour = "#3E8377", linewidth = .4, arrow = arrow(length = unit(.09, "cm"))) +
  ## 8b POND / WETLAND / BIOSWALE: shallow vegetated water feature
  annotate("polygon", x = c(5.85, 6.02, 6.28, 6.45), y = c(1.42, 1.30, 1.30, 1.42),
           fill = "#74add1", colour = "#4575b4", linewidth = .4) +
  annotate("segment", x = c(5.95, 6.15, 6.35), xend = c(5.95, 6.15, 6.35),
           y = 1.42, yend = 1.62, colour = "#4575b4", linewidth = .45) +
  annotate("point", x = c(5.95, 6.15, 6.35), y = 1.66, size = 1.1, colour = "#313695") +
  ## 9 DEPAVING / PERMEABLE: paver strip with open joints
  annotate("rect", xmin = 6.15, xmax = 7.05, ymin = 1.8, ymax = 1.92, fill = "#CDBFA6", colour = NA) +
  annotate("rect", xmin = seq(6.18, 6.9, by = .18), xmax = seq(6.18, 6.9, by = .18) + .13,
           ymin = 1.8, ymax = 1.92, fill = "#B7B2A5", colour = "grey55", linewidth = .25) +
  annotate("segment", x = c(6.33, 6.6, 6.87), xend = c(6.33, 6.6, 6.87), y = 1.78, yend = 1.58,
           colour = "#3E8377", linewidth = .4, arrow = arrow(length = unit(.08, "cm"))) +
  ## 10 TREE with prepared pit
  annotate("rect", xmin = 7.32, xmax = 7.78, ymin = 1.68, ymax = 1.8,
           fill = "#8a6a2a", alpha = .35, colour = "#8a6a2a", linewidth = .3) +
  annotate("rect", xmin = 7.48, xmax = 7.62, ymin = 1.8, ymax = 2.85, fill = "#6b4f2a", colour = NA) +
  annotate("point", x = 7.55, y = 3.35, size = 17, colour = "#4F7B45", alpha = .9) +
  annotate("point", x = 7.28, y = 3.05, size = 11, colour = "#5E9E6C", alpha = .9) +
  annotate("point", x = 7.85, y = 3.05, size = 11, colour = "#5E9E6C", alpha = .9) +
  ## ---- leader lines and the labelled column ----
  ## Leaders as short stubs + a margin run. A dot marks the element itself, a
  ## SHORT stub leaves it, then the line runs in the OUTSIDE margin to the label.
  ## Nothing long is drawn across the artwork.
  geom_point(data = lab, aes(x = ax, y = ay), size = .9, colour = "grey45") +
  geom_segment(data = lab, aes(x = ax, y = ay,
                               xend = ax + if_else(side == "L", -0.22, 0.22), yend = ay),
               colour = "grey62", linewidth = .28) +
  ## diagonal from the stub end straight to the label dot, kept faint
  geom_segment(data = lab, aes(x = ax + if_else(side == "L", -0.22, 0.22), y = ay,
                               xend = lx, yend = ly),
               colour = "grey78", linewidth = .22) +
  geom_point(data = lab, aes(x = lx, y = ly, colour = position), size = 2.5) +
  geom_text(data = lab, aes(x = lx + if_else(side == "L", -0.17, 0.17),
                            y = ly + .075, label = head, hjust = hj),
            size = 2.6, fontface = "bold", colour = PAL$ink) +
  geom_text(data = lab, aes(x = lx + if_else(side == "L", -0.17, 0.17),
                            y = ly - .155, label = str_wrap(definition, 44), hjust = hj),
            vjust = 1, size = 1.85, colour = "grey38", lineheight = .92) +
  scale_colour_manual(values = PAL_ECO, name = "Nature-based family",
                      guide = guide_legend(override.aes = list(size = 3), nrow = 2)) +
  coord_cartesian(xlim = c(-6.4, 14.6), ylim = c(0.2, 6.6), expand = FALSE) +
  labs(title = "a. The catalogued measure families, drawn where each member sits",
       subtitle = sprintf("Each element is one measure with its share of the %d records and a one-line definition, so no term stands unexplained.", nrow(A))) +
  theme_void(base_size = 9) + TITLE() +
  theme(legend.position = "bottom", legend.title = element_text(size = 7, face = "bold"),
        legend.text = element_text(size = 6.5))



## fig04_measures is assembled after p_a5 exists (FIGURE 4 ASSEMBLY below), since
## its right-hand panel is the country x measure matrix built later in this file.
## The measure-prevalence table is written here, next to its data.
save_tab(mprev %>% select(measure, tier, position, n, pct, definition), "14_measure_prevalence")

# =============================================================================
# fig05_instruments_support | The support instruments, by family
# =============================================================================
iprev <- INSTRUMENTS %>%
  mutate(n = map_int(var, ~ if (.x %in% names(FG)) sum(FG[[.x]] == 1, na.rm = TRUE) else 0L),
         pct = n / nrow(FG)) %>% arrange(desc(n))
save_tab(iprev, "14_instrument_prevalence")

## Panel A: instrument prevalence grouped by family
ifam_tot <- purrr::map_dfr(names(PAL_INSTR), function(g) {
  vars <- INSTRUMENTS$var[INSTRUMENTS$family == g]; vars <- vars[vars %in% names(FG)]
  tibble(family = g, n = sum(rowSums(FG[, vars, drop = FALSE] == 1, na.rm = TRUE) > 0))
}) %>% mutate(pct = n / nrow(FG), share = n / sum(n))
save_tab(ifam_tot, "14_a3_instrument_family_totals")

## Panel A1: composition donut -- how the instrument mix divides across families
don <- ifam_tot %>%
  mutate(family = factor(family, levels = names(PAL_INSTR))) %>%
  arrange(family) %>%
  mutate(ymax = cumsum(share), ymin = lag(ymax, default = 0),
         mid = (ymax + ymin) / 2,
         lab = sprintf("%s\n%s", family, percent(share, .1)))
p_a3a1 <- ggplot(don) +
  geom_rect(aes(xmin = 2.55, xmax = 4, ymin = ymin, ymax = ymax, fill = family),
            colour = "white", linewidth = .7) +
  ggrepel::geom_text_repel(aes(x = 4.15, y = mid, label = lab), size = 2.4,
                           lineheight = .95, direction = "y", box.padding = .25,
                           segment.colour = "grey65", segment.size = .3,
                           min.segment.length = 0, seed = 3) +
  annotate("text", x = 0, y = 0, size = 2.9, fontface = "bold", colour = PAL$ink,
           label = sprintf("%d\nfamily uses\nacross %d\nprogrammes",
                           sum(ifam_tot$n), nrow(FG))) +
  scale_fill_manual(values = PAL_INSTR, guide = "none") +
  coord_polar(theta = "y", clip = "off") + xlim(c(0, 5.6)) +
  labs(title = "a. Share of family totals") +
  theme_void(base_size = 8) +
  theme(plot.title = element_text(size = 8.4, face = "bold", colour = PAL$ink,
                                  margin = margin(b = 5)),
        plot.margin = margin(6, 26, 6, 26))

## Panel A2: trellis of the specific instruments, one uniform bar height per row
iprev2 <- iprev %>%
  mutate(family = factor(family, levels = names(PAL_INSTR))) %>%
  group_by(family) %>% arrange(n, .by_group = TRUE) %>%
  mutate(ilab = factor(instrument, levels = unique(instrument))) %>% ungroup() %>%
  left_join(ifam_tot %>% select(family, fam_n = n), by = "family") %>%
  mutate(fam_lab = sprintf("%s  (%d)", family, fam_n),
         fam_lab = factor(fam_lab, levels = unique(fam_lab[order(family)])))
save_tab(iprev2 %>% select(family, instrument, n, pct), "14_a3_instruments_hierarchy")
p_a3a2 <- ggplot(iprev2, aes(n, ilab, fill = family)) +
  geom_col(width = .62) +
  geom_text(aes(label = sprintf("%d (%s)", n, percent(pct, 1))), hjust = -.08,
            size = 2.15, colour = "grey25") +
  facet_grid(fam_lab ~ ., scales = "free_y", space = "free_y",
             labeller = labeller(fam_lab = label_wrap_gen(12))) +
  scale_fill_manual(values = PAL_INSTR, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, .30))) +
  labs(title = "b. The specific instruments inside each family",
       subtitle = WRAP("Every bar is the same height, so length alone carries the count. The family total in each strip counts programmes offering any member, and is smaller than the sum of its members because programmes combine instruments."),
       x = "Programmes offering the instrument", y = NULL) +
  theme_nbs(7.6) + theme(strip.text.y = element_text(angle = 0))

p_a3a <- p_a3a1 / p_a3a2 + plot_layout(heights = c(1.15, 1.35))

## Panel B: an UpSet view of instrument-FAMILY combinations. Sets, not a
## sequence, so an UpSet is the right device (a Sankey would imply flow).
fam_of <- function(fam) {
  vars <- INSTRUMENTS$var[INSTRUMENTS$family == fam]
  vars <- vars[vars %in% names(FG)]
  as.integer(rowSums(FG[, vars, drop = FALSE] == 1, na.rm = TRUE) > 0)
}
famM <- sapply(names(PAL_INSTR), fam_of)
FG$n_instr_families <- rowSums(famM)
combo <- as_tibble(famM) %>%
  mutate(id = row_number()) %>%
  pivot_longer(-id, names_to = "family", values_to = "on") %>%
  group_by(id) %>%
  summarise(key = paste(sort(family[on == 1]), collapse = "|"), .groups = "drop") %>%
  count(key, name = "n") %>%
  mutate(key = ifelse(key == "", "None documented", key)) %>%
  arrange(desc(n)) %>%
  mutate(rank = row_number())
save_tab(combo, "14_instrument_family_upset")

grid <- combo %>% tidyr::separate_rows(key, sep = "\\|") %>%
  rename(family = key) %>% filter(family != "None documented") %>% mutate(on = 1) %>%
  tidyr::complete(rank = combo$rank, family = names(PAL_INSTR), fill = list(on = 0)) %>%
  left_join(combo %>% select(rank, n), by = "rank") %>%
  mutate(family = factor(family, levels = rev(names(PAL_INSTR))))

p_a3b_top <- ggplot(combo, aes(factor(rank), n)) +
  geom_col(fill = PAL$softblue, width = .68) +
  geom_text(aes(label = n), vjust = -.35, size = 2.2) +
  scale_y_continuous(expand = expansion(mult = c(0, .16))) +
  labs(title = "c. Every observed family combination",
       subtitle = WRAP("Each column is one complete combination -- from a single family to many at once, not pairs. Read a column downwards: filled dots show every family that combination contains; the bar above is how many programmes use exactly that combination. All observed combinations are shown."),
       x = NULL, y = "Programmes") +
  theme_nbs(8) +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(),
        plot.margin = margin(7, 9, 0, 7))

p_a3b_grid <- ggplot(grid, aes(factor(rank), family)) +
  geom_point(aes(colour = ifelse(on == 1, as.character(family), "off"),
                 size = factor(on)), show.legend = FALSE) +
  geom_line(data = grid %>% filter(on == 1), aes(group = rank), colour = "grey40", linewidth = .35) +
  scale_colour_manual(values = c(PAL_INSTR, off = "grey88")) +
  scale_size_manual(values = c(`0` = 1.3, `1` = 2.7)) +
  labs(x = NULL, y = NULL) +
  theme_nbs(8) +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(),
        panel.grid.major.x = element_blank(), plot.margin = margin(0, 9, 7, 7))

p_a3b <- p_a3b_top / p_a3b_grid + plot_layout(heights = c(1, .62))

fig_a3 <- p_a3a | p_a3b
fig_a3 <- fig_a3 + plot_layout(widths = c(1.3, 1))
## p_a4a and p_a4b are drawn here and placed in figS04_access_supplements and
## figS13_context_access by 14b_figures_rq.R

# =============================================================================
# FIGURE A4 | The urban implementation context frame + context overlays
# =============================================================================
## Panel A: the 3x3 frame, counts, with hazard overlay
cell <- FG %>% filter(built_form != "Unknown", tenure_class != "Unknown") %>%
  count(built_form, tenure_class, name = "n")
p_a4a <- cell %>%
  ggplot(aes(tenure_class, built_form, fill = n)) +
  geom_tile(colour = "white", linewidth = 1) +
  geom_text(aes(label = n), size = 3.2, fontface = "bold", colour = PAL$ink) +
  scale_fill_seq("Cities", limits = c(0, max(cell$n))) +
  labs(title = "a. The urban implementation context frame",
       ## Wrapped to the half-width column this panel occupies in
       ## figS04_access_supplements.
       subtitle = WRAP("Two established dimensions, not a discovered typology: built form (how interventions physically fit, from density) against tenure (who can authorise them, from renter share). Weakly correlated here (|r| <= 0.28), so each carries independent information.", 92),
       x = "Tenure (Context)", y = "Built form (Context)") +
  theme_nbs(8.5)

## Panel B: hazard exposure across the frame (an overlay, not a third axis).
## Multi-response, so a flood-and-heat programme counts under both and shares within
## a cell can exceed 100%. Four rows: flooding as one hazard family (fluvial,
## pluvial/stormwater and coastal), heat, drought, and biodiversity as the standing
## non-hazard objective.
HAZ_SPEC <- list(Floods = quote(hx_flood == 1 | hx_coastal == 1),
                 Heat = quote(hx_heat == 1),
                 Drought = quote(hx_drought == 1),
                 `Biodiversity loss` = quote(obj_biodiv == 1))
haz_cell <- purrr::map_dfr(names(HAZ_SPEC), function(h) {
  FG %>% filter(built_form != "Unknown", tenure_class != "Unknown") %>%
    mutate(hit = purrr::map_lgl(seq_len(n()), ~ isTRUE(eval(HAZ_SPEC[[h]],
                                envir = as.list(cur_data_all()[.x, ]))))) %>%
    group_by(built_form, tenure_class) %>%
    summarise(p = mean(hit, na.rm = TRUE), n = n(), .groups = "drop") %>%
    mutate(hazard = h)
}) %>%
  bind_rows(FG %>% filter(built_form != "Unknown", tenure_class != "Unknown") %>%
              group_by(built_form, tenure_class) %>%
              summarise(p = mean(hx_flood != 1 & hx_coastal != 1 & hx_heat != 1 &
                                 hx_drought != 1 & obj_biodiv != 1, na.rm = TRUE),
                        n = n(), .groups = "drop") %>%
              mutate(hazard = "None documented")) %>%
  mutate(hazard = factor(hazard, levels = c(names(HAZ_SPEC), "None documented")))
save_tab(haz_cell, "14_a4_hazard_multiresponse_by_cell")
## Canonical hazard fill from 00b_design.R -- no local re-definition.
PAL_HAZSPEC <- HAZ_FILL
p_a4b <- haz_cell %>%
  ggplot(aes(p, fct_rev(hazard), fill = hazard)) +
  geom_col(width = .74) +
  geom_text(aes(label = ifelse(p >= .06, percent(p, 1), "")), hjust = 1.05, size = 1.8, colour = "white") +
  facet_grid(fct_rev(built_form) ~ tenure_class, switch = "y") +
  scale_fill_manual(values = PAL_HAZSPEC, name = "Documented pressure or objective (Context; multi-response)") +
  scale_x_continuous(labels = percent_format(), breaks = c(0, .5, 1), limits = c(0, 1)) +
  labs(y = "Documented hazard or objective (Context; multi-response)",
       title = "a. The specific hazards each context type faces",
       subtitle = WRAP("MULTI-RESPONSE: a flood-and-heat programme counts under both bars, so heat is never hidden inside a 'multiple' category and cell shares can exceed 100%. Flooding folds fluvial, pluvial/stormwater and coastal into one family; biodiversity is the standing non-hazard objective and is labelled as such, not as a hazard."),
       x = "Share of the cell's programmes citing it",
       y = "Documented hazard or objective (bars in legend order, top to bottom)") +
  theme_nbs(7.5) +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
        strip.placement = "outside", legend.position = "bottom")

## A4c by country: the continuous context variables behind the frame, one dot per
## city record, median tick per country
ctx_cty <- FG %>%
  filter(!is.na(renter_pct) | !is.na(landuse_n) | !is.na(density)) %>%
  transmute(country_mod = country, region_mod,
            ## Population sizes the map and enters every model, so this panel shows
            ## the three context axes: density, tenure and land use. Land use is
            ## categorical (A-5), so it gets its own box below.
            `Renter share (%)` = renter_pct,
            `Density (per km2, log10)` = log10(pmax(density, 10))) %>%
  pivot_longer(-(1:2), names_to = "dim", values_to = "val") %>%
  filter(!is.na(val))
cty_ord <- ctx_cty %>% count(region_mod, country_mod) %>%
  mutate(region_mod = factor(region_mod, levels = c(setdiff(sort(unique(region_mod)), "Other regions"), "Other regions"))) %>%
  arrange(region_mod, desc(n)) %>%
  distinct(country_mod, .keep_all = TRUE)

## MULTI-PANEL CLEVELAND DOT PLOT, city level, three framed boxes sharing the
## country rows. The mark is one dot per programme record (its city), so the spread
## within a country row is the real variation across its cities. Land use (A-5) is a
## per-record multi-select with no numeric value, so its four classes are columns in
## their own box, with one dot per record documenting that class.
ctx_pt <- ctx_cty %>%
  filter(!is.na(country_mod)) %>%
  mutate(panel = factor(ifelse(grepl("^Density", dim),
                               "Urban density (per km2, log10)",
                               "Renter tenure (% of households)"),
                        levels = c("Urban density (per km2, log10)",
                                   "Renter tenure (% of households)")),
         country_mod = factor(country_mod, levels = rev(cty_ord$country_mod)))

## Land use at RECORD level: one row per record x documented class.
LU_SHORT <- c(lu_lowrise = "Low-rise", lu_mixed = "Mixed-use",
              lu_highrise = "High-rise", lu_industrial = "Industrial")
ctx_lu_pt <- FG %>%
  filter(!is.na(country)) %>%
  select(country_mod = country, region_mod, all_of(names(LU_SHORT))) %>%
  pivot_longer(all_of(names(LU_SHORT)), names_to = "luvar", values_to = "flag") %>%
  filter(flag == 1) %>%
  mutate(class = factor(unname(LU_SHORT[luvar]), levels = unname(LU_SHORT)),
         panel = factor("Land-use mix (A-5; one dot per record)"),
         country_mod = factor(country_mod, levels = rev(cty_ord$country_mod))) %>%
  filter(!is.na(country_mod))

.dotbase <- function(p) p +
  scale_colour_manual(values = PAL_REGION, name = NULL,
                      guide = guide_legend(override.aes = list(size = 2.6, alpha = 1))) +
  labs(x = NULL, y = NULL) +
  theme_nbs(6.8) +
  theme(legend.position = "none",
        ## one framed box per variable domain
        panel.border = element_rect(colour = "grey70", fill = NA, linewidth = .35),
        panel.grid.major.x = element_line(colour = "grey93", linewidth = .22),
        panel.grid.major.y = element_line(colour = "grey96", linewidth = .18),
        strip.text = element_text(size = 6.4, face = "bold"))

## The panel's marks are saved as a table, one row per programme record per
## dimension, so the panel can be redrawn, checked against the corpus and verified
## like every other main-text panel.
save_tab(bind_rows(
  ctx_pt %>% transmute(country = country_mod, region = region_mod,
                       dimension = as.character(dim), value = val,
                       scale = "continuous"),
  ctx_lu_pt %>% transmute(country = country_mod, region = region_mod,
                          dimension = "Land-use mix (A-5)", value = NA_real_,
                          scale = "categorical", class = as.character(class))),
  "14_a4_context_points_by_record")

p_ctx_num <- .dotbase(
  ggplot(ctx_pt, aes(val, country_mod, colour = region_mod)) +
    geom_point(size = .55, alpha = .5, na.rm = TRUE,
               position = position_jitter(height = .22, width = 0, seed = 1)) +
    facet_wrap(~ panel, scales = "free_x", nrow = 1))

p_ctx_lu <- .dotbase(
  ggplot(ctx_lu_pt, aes(class, country_mod, colour = region_mod)) +
    geom_point(size = .55, alpha = .5, na.rm = TRUE,
               position = position_jitter(width = .17, height = .22, seed = 1)) +
    facet_wrap(~ panel, nrow = 1)) +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
        axis.text.x = element_text(angle = 32, hjust = 1, size = 5.8))

p_a4c <- (p_ctx_num | p_ctx_lu) +
  plot_layout(widths = c(2, 1.15)) +
  plot_annotation(
    title = "b. The urban context behind the corpus, city by city: density, tenure and land use",
    subtitle = WRAP(paste(
      "THREE framed panels, one per variable domain, sharing the country axis on the left. The mark is the same in all",
      "three: ONE DOT PER PROGRAMME RECORD, at its own city -- these are not country averages, and the spread within a",
      "country row is the real variation across its cities. Rows are the 28 coded countries grouped by region, 'Other",
      "regions' last. Density and renter tenure are per-record quantities on a continuous scale; land use (A-5) is a",
      "per-record multi-select with no numeric value, so its four classes are columns and a record documenting three",
      "classes appears in three of them. Dots are jittered vertically so overlapping cities stay countable.",
      "Population is not repeated here; the map above sizes by it. These variables enter every model directly."))) 

## the two halves are assembled as one grob so the shared country axis survives
## into the parent stack, which patchwork otherwise re-lays-out per panel.
p_a4c <- wrap_elements(full = patchwork::patchworkGrob(p_a4c))

## A missing optional plotting package must cost one panel, not the figure
## set.
if (exists("p_a1")) {
  fig3 <- p_a1 / p_a4c + plot_layout(heights = c(1.5, 1, 1.2)) +
    plot_annotation(title = "Figure 3. The corpus: where its cities are, who delivers there, and the urban context behind them",
                    theme = TITLE())
} else {
  msg("NOTE  figure 3: the `maps` package is absent, so the geography panel is omitted; the context panel is drawn alone")
  fig3 <- p_a4c +
    plot_annotation(title = "Figure 3. The corpus: who delivers, and the urban context behind them (geography panel omitted: `maps` not installed)",
                    theme = TITLE())
}
save_fig(fig3, "fig03_geography_delivery", 18, 17)

save_tab(FG %>% count(built_form, tenure_class, hazard_family), "14_city_typology_counts")

# =============================================================================
# FIGURE A5 | The measures across the countries (right-hand half of fig04_measures
# panel b)
# =============================================================================
## Region sequence: North America, Western Europe, Central/Eastern Europe, East
## Asia, then Other regions, the order of the map insets, rather than alphabetical.
.REG4B <- c("North America", "Western Europe", "Central/Eastern Europe",
            "East Asia", "Other regions")
cty <- FG %>% count(country, region_mod, name = "n_cty") %>%
  mutate(region_mod = factor(region_mod,
    levels = c(intersect(.REG4B, unique(region_mod)),
               setdiff(unique(region_mod), .REG4B))))
mc <- MEASURES %>% select(var, measure, eco_group, tier) %>%
  crossing(cty) %>%
  rowwise() %>%
  mutate(n_m = sum(FG[[var]][FG$country == country] == 1, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(share = n_m / n_cty)
save_tab(mc %>% select(country, region_mod, n_cty, measure, tier, n_m, share),
         "14_measures_by_country")

## DENOMINATOR IS RECORDS THAT NAME A MEASURE. Some records document no measure (the
## programme page states a rebate without naming what it covers), so a share over
## all records would understate a country, and a country whose only record is one of
## these would read as supporting nothing. The label carries both counts and the
## share denominator is n_meas_rec.
mrec <- FG %>% mutate(.anym = rowSums(across(all_of(MEASURES$var)) == 1, na.rm = TRUE) > 0) %>%
  group_by(country) %>% summarise(n_meas_rec = sum(.anym), .groups = "drop")
cty <- cty %>% left_join(mrec, by = "country")
mc  <- mc %>% select(-share) %>% left_join(mrec, by = "country") %>%
  mutate(share = ifelse(n_meas_rec > 0, n_m / n_meas_rec, NA_real_))
## Column headers stay short; the caveat sits in the subtitle, and the marks
## distinguish the two zero cases (open square = no measure-naming record, cross =
## records exist but none supports this measure).
mklab <- function(country, n_cty, n_meas_rec)
  sprintf("%s (%d)", country, n_cty)
cty_ord <- cty %>% arrange(region_mod, desc(n_cty)) %>%
  mutate(lab = mklab(country, n_cty, n_meas_rec))
mc <- mc %>% mutate(lab = factor(mklab(country, n_cty, n_meas_rec), levels = cty_ord$lab),
                    mrow = factor(measure, levels = rev(MEASURES$measure)),
                    tier = factor(tier, levels = names(PAL_TIER)),
                    eco_group = factor(eco_group, levels = names(PAL_ECO)))

fig6 <- fig_a3 +
  plot_annotation(title = "Figure 5. How programmes support participation, and how that support varies by country (descriptive foundation for D3)",
                  theme = TITLE())
save_fig(fig6, "fig05_instruments_support", 17, 12)



## ---------------------------------------------------------------------------
## FIGURE 4 ASSEMBLY (fig04_measures)
##   4a = the house cutaway, the only place a reader learns what each measure is
##        and where on a parcel it sits;
##   4b = one combined panel: hazard -> measure flow on the left and the country x
##        measure matrix on the right, sharing one measure axis, so a row reads
##        straight across from the hazards that drive a measure to the national
##        systems that support it. Demand class is the dot colour, so no third flow
##        axis is needed.
## Both halves are built from one ordering vector, so a measure sits at the same
## height in both: demand tier (building-integrated first), then prevalence.
.REF_ROWS <- c("Green roofs", "Green facades", "Infiltration systems",
               "Depaving / permeable", "Rain gardens", "Trees (pits)",
               "Garden ponds and swales", "Rain barrels / cisterns",
               "Downspout disconnection (to a vegetated or infiltrating receiver)",
               "Native / drought planting", "Turf replacement")
MEAS_ROW_ORDER <- mprev %>%
  mutate(tier = factor(tier, levels = levels(mc$tier))) %>%
  arrange(tier, desc(n)) %>%
  pull(measure) %>%
  as.character()
MEAS_ROW_ORDER <- c(intersect(.REF_ROWS, MEAS_ROW_ORDER),
                    setdiff(MEAS_ROW_ORDER, .REF_ROWS))
MEAS_ROW_ORDER <- MEAS_ROW_ORDER[MEAS_ROW_ORDER %in% unique(as.character(flows$measure))]

## LEFT: hazard -> measure only. The demand tier leaves the flow and becomes the
## dot colour on the right, which is what lets the two halves share one axis.
flows4b <- flows %>%
  group_by(hazard, measure) %>% summarise(n = sum(n), .groups = "drop") %>%
  mutate(hazard  = factor(hazard, levels = names(HAZ4)),
         measure = factor(as.character(measure), levels = rev(MEAS_ROW_ORDER)))

p_4b_flow <- ggplot(flows4b, aes(y = n, axis1 = hazard, axis2 = measure)) +
  ggalluvial::geom_alluvium(aes(fill = hazard), alpha = .62, width = .06,
                            curve_type = "sigmoid") +
  ggalluvial::geom_stratum(width = .06, fill = "grey25", colour = NA) +
  ## Hazard labels sit outside the left stratum, nudged clear of the ribbons, with
  ## room reserved by the expansion below.
  geom_text(stat = ggalluvial::StatStratum, size = 2.3, hjust = 1,
            nudge_x = -.055, lineheight = .95, colour = PAL$ink,
            aes(label = ifelse(after_stat(x) == 1,
                               sprintf("%s\n%s", as.character(after_stat(stratum)),
                                       format(after_stat(count), big.mark = ",")), ""))) +
  scale_fill_manual(values = HAZ_FILL, name = "Documented hazard (ribbon colour)") +
  ## The hazard names overhang the panel to the left of the first stratum, so
  ## clipping is off and the plot carries a left margin for them.
  scale_x_continuous(breaks = NULL, expand = expansion(mult = c(.46, .02))) +
  coord_cartesian(clip = "off") +
  scale_y_continuous(expand = expansion(mult = c(.01, .01))) +
  labs(x = NULL, y = NULL) +
  theme_nbs(7.6) +
  theme(legend.position = "bottom", panel.grid = element_blank(),
        axis.text = element_blank(), axis.ticks = element_blank(),
        plot.margin = margin(3, 0, 3, 16))

## RIGHT: the same measures, same order, one row each -- countries as columns.
mc4b <- mc %>%
  mutate(measure_lab = as.character(measure)) %>%
  filter(measure_lab %in% MEAS_ROW_ORDER) %>%
  mutate(measure_lab = factor(measure_lab, levels = rev(MEAS_ROW_ORDER)))
meas_tot <- mprev %>% filter(measure %in% MEAS_ROW_ORDER) %>%
  mutate(measure_lab = factor(as.character(measure), levels = rev(MEAS_ROW_ORDER)))

p_4b_matrix <- ggplot(mc4b, aes(lab, measure_lab)) +
  geom_point(data = mc4b %>% filter(n_meas_rec == 0), shape = 0, size = 1.2,
             colour = "grey62", stroke = .4) +
  geom_point(data = mc4b %>% filter(n_meas_rec > 0, n_m == 0), shape = 4,
             size = 1.1, colour = "grey45", stroke = .45) +
  geom_point(data = mc4b %>% filter(n_m > 0),
             aes(size = share, colour = eco_group, alpha = n_meas_rec >= 5)) +
  ## The measure name is a real right-side axis, laid out outside every facet; text
  ## at x = Inf would resolve per facet under free x scales and land inside the
  ## matrix. The corpus total is its own narrow panel to the right (p_4b_tot), so
  ## the two columns align.
  coord_cartesian(clip = "off") +
  facet_grid(. ~ region_mod, scales = "free_x", space = "free_x",
             labeller = labeller(region_mod = label_wrap_gen(14))) +
  scale_alpha_manual(values = c(`TRUE` = .9, `FALSE` = .35),
                     labels = c(`TRUE` = "5+ measure-naming records", `FALSE` = "under 5 (coarse)"),
                     name = NULL) +
  ## scale_radius with an explicit floor gives every present cell a readable mark
  ## and spreads the progression across a range a reader can discriminate; the exact
  ## count sits beside each measure in the total column, so nothing rests on judging
  ## area. Colour carries the nature-based family, the panel's own descriptive
  ## dimension.
  scale_radius(range = c(1.4, 5.2), labels = percent_format(),
               breaks = c(.1, .25, .5, .75, 1), limits = c(0, 1),
               name = "Share of the country's programmes (dot size)") +
  scale_colour_manual(values = PAL_ECO, name = "Nature-based family (dot colour)",
                      guide = guide_legend(override.aes = list(size = 2.6))) +
  labs(x = NULL, y = NULL) +
  theme_nbs(7.6) +
  ## Country labels sit at the top, clear of the legend block.
  scale_x_discrete(position = "top") +
  scale_y_discrete(position = "right") +
  theme(axis.text.x.top = element_text(angle = 90, hjust = 0, vjust = .5, size = 5.2),
        axis.text.y.right = element_text(size = 5.8, hjust = 0),
        axis.ticks.y = element_blank(),
        panel.grid.major.y = element_line(colour = "grey93", linewidth = .25),
        panel.grid.major.x = element_blank(),
        strip.placement = "outside",
        legend.position = "bottom", legend.box = "vertical",
        plot.margin = margin(3, 2, 3, 0))

## The corpus total is its own narrow panel at the far right, so it shares the
## measure axis and needs no hand-tuned position.
p_4b_tot <- ggplot(meas_tot, aes(x = 1, y = measure_lab)) +
  geom_text(aes(label = format(n, big.mark = ",")), size = 2.3,
            colour = PAL$indet, hjust = 1) +
  scale_x_continuous(limits = c(.4, 1.05), breaks = NULL, expand = expansion(0)) +
  labs(x = NULL, y = NULL, title = NULL) +
  theme_nbs(7.6) +
  theme(axis.text = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank(),
        plot.margin = margin(3, 2, 3, 0))

p_a2_combined <- (p_4b_flow | p_4b_matrix | p_4b_tot) +
  plot_layout(widths = c(1, 2.1, .12), guides = "collect") &
  theme(legend.position = "bottom", legend.box = "horizontal",
        legend.title = element_text(size = 6.4), legend.text = element_text(size = 6))

fig_a2 <- (p_a2b / wrap_elements(full = patchwork::patchworkGrob(p_a2_combined))) +
  plot_layout(heights = c(1, 1.35)) +
  plot_annotation(
    title = "Figure 4. What is supported: the measures themselves, the hazards behind them, and where each is supported",
    subtitle = WRAP(paste(
      "Panel a names each measure and shows where on a parcel it sits. Panel b puts the hazard-to-measure flow and the",
      "country matrix on ONE measure axis: read a row straight across from the hazards that drive that measure to the",
      "national systems supporting it, with the dot colour giving the nature-based family each measure belongs to. Multi-response",
      "throughout -- a record documenting three hazards and four measures contributes twelve flows -- so the flow widths are",
      "hazard-measure combinations, not programmes, and the number beside each measure is the count of programmes supporting it.",
      "Whether a supported measure actually delivers the ecological function its hazard requires is the D1 fit test,",
      "assessed in figure 7a, not here.")),
    theme = TITLE())
save_fig(fig_a2, "fig04_measures", 20, 19)

msg("Part A (descriptive overview): 5 figures written.")


## ---------------------------------------------------------------------------
## HAZARD FRAMING AND SUPPORT COMPOSITION, the numbers the results section quotes,
## emitted as tables so each quoted value has one addressable source.
{
  .z  <- function(x) dplyr::coalesce(as.integer(x), 0L)
  .nh <- .z(A$haz_storm) + .z(A$haz_heat) + .z(A$haz_drought) + .z(A$haz_biodiv)
  .ms <- grep("^m_", names(A), value = TRUE)
  .lead <- function(idx, k) {
    v <- sort(vapply(.ms, function(m) sum(.z(A[[m]][idx])), integer(1)), decreasing = TRUE)
    head(v, k)
  }
  .rows <- list()
  for (.h in c("haz_storm", "haz_heat", "haz_drought", "haz_biodiv")) {
    .i <- which(.z(A[[.h]]) == 1)
    .l <- .lead(.i, 3)
    .rows[[.h]] <- data.frame(
      hazard = .h, n_programmes = length(.i),
      pct_corpus = round(100 * length(.i) / nrow(A), 1),
      sole_objective = sum(.z(A[[.h]]) == 1 & .nh == 1),
      lead_measure_1 = names(.l)[1], lead_n_1 = as.integer(.l[1]),
      lead_measure_2 = names(.l)[2], lead_n_2 = as.integer(.l[2]),
      lead_measure_3 = names(.l)[3], lead_n_3 = as.integer(.l[3]),
      stringsAsFactors = FALSE)
  }
  .hz <- do.call(rbind, .rows)
  .hz <- rbind(.hz, data.frame(hazard = "two_or_more_hazards",
    n_programmes = sum(.nh >= 2), pct_corpus = round(100 * mean(.nh >= 2), 1),
    sole_objective = NA_integer_, lead_measure_1 = NA_character_, lead_n_1 = NA_integer_,
    lead_measure_2 = NA_character_, lead_n_2 = NA_integer_,
    lead_measure_3 = NA_character_, lead_n_3 = NA_integer_, stringsAsFactors = FALSE))
  save_tab(.hz, "14_a5_hazard_framing_and_lead_measures")

  ## Support-family composition by country, on the same var-to-family map as
  ## fig05_instruments_support (14_instrument_prevalence), so the two cannot
  ## disagree.
  .ip  <- .read_out("14_instrument_prevalence")
  if (!is.null(.ip)) {
    .fams <- split(.ip$var, .ip$family)
    .anyof <- function(idx, vs) {
      vs <- intersect(vs, names(A)); if (!length(vs)) return(0L)
      m <- vapply(vs, function(v) .z(A[[v]][idx]), integer(length(idx)))
      if (is.null(dim(m))) sum(m) else sum(apply(m, 1, max))
    }
    .cy <- A$country
    .keep <- names(which(table(.cy) >= 40))
    .out <- list()
    for (.k in c(.keep, "CORPUS")) {
      .i <- if (.k == "CORPUS") seq_len(nrow(A)) else which(.cy == .k)
      .o <- vapply(.fams, function(vs) .anyof(.i, vs), integer(1))
      .out[[.k]] <- data.frame(country = .k, n = length(.i), family = names(.o),
                               n_programmes = as.integer(.o),
                               pct = round(100 * .o / length(.i), 1),
                               stringsAsFactors = FALSE)
    }
    save_tab(do.call(rbind, .out), "14_a5_support_family_by_country")
  }
}
