# =============================================================================
# 14_dropout_drivers_v2.R
# Second look at what is associated with girls leaving school. Follows 13.
#   1. Urban and rural as the region: same model in each, and a test of differences
#   2. The 14 province x urban/rural areas
#   3. Poverty: full association (marriage not held constant) vs net of marriage
#   4. Wealth gradient: share leaving school by consumption quintile and province
#   5. Scholarships among enrolled girls, by province and poverty (programme masking)
#   6. The grade at which girls leave
#   7. Do married girls who left say marriage was the reason?
#   8. Boys: the same models, for comparison
#   9. Causal forests: poverty (full effect) and marriage, by area, and what the
#      effect varies with (best linear projection)
# Outcomes: A = reached grade 9, left before completing grade 12;
#           B = out of school with grade 8 or below.
# Exploratory: writes outputs/tables/dropout2_*.csv and outputs/figures/dropout2_*.png only.
# =============================================================================
suppressPackageStartupMessages({ library(tidyverse); library(haven); library(survey) })
options(width = 220, survey.lonely.psu = "adjust", dplyr.summarise.inform = FALSE)
load("outputs/cleaned_data_v2.RData")
stopifnot("ind_wt_hh" %in% names(df))
TAB <- "outputs/tables"; FIG <- "outputs/figures"
dir.create(TAB, showWarnings = FALSE, recursive = TRUE); dir.create(FIG, showWarnings = FALSE, recursive = TRUE)
set.seed(42); MINCELL <- 25
PROV <- c("Koshi", "Madhesh", "Bagmati", "Gandaki", "Lumbini", "Karnali", "Sudurpashchim")
OUT  <- c(A = "A. Reached grade 9, left before completing grade 12", B = "B. Out of school with grade 8 or below")
LAB  <- c(married = "Married", poor40 = "Poorest 40%", rural = "Rural", dalit = "Dalit", minority = "Religious/linguistic minority")
sec  <- function(title, expr) { cat("\n=====", title, "=====\n"); tryCatch(expr, error = function(e) cat("  FAILED:", conditionMessage(e), "\n")) }
show <- function(x) print(as.data.frame(x), right = FALSE, row.names = FALSE)
wm   <- function(x, w) { ok <- !is.na(x) & !is.na(w); if (!any(ok)) NA_real_ else 100 * sum(x[ok] * w[ok]) / sum(w[ok]) }
star <- function(p) case_when(is.na(p) ~ "", p < 0.01 ~ "***", p < 0.05 ~ "**", p < 0.10 ~ "*", TRUE ~ "")
ok2  <- function(d, v, k = MINCELL) min(table(factor(d[[v]], levels = 0:1))) >= k
th   <- theme_minimal(base_size = 12) + theme(plot.title = element_text(face = "bold"), plot.subtitle = element_text(colour = "#555555"),
          plot.caption = element_text(colour = "#555555", hjust = 0, size = 8), panel.grid.minor = element_blank(), legend.position = "bottom")
sv   <- function(p, n, w = 10, h = 5.5) { p$labels$subtitle <- if (!is.null(p$labels$subtitle)) str_wrap(p$labels$subtitle, 105); p$labels$caption <- if (!is.null(p$labels$caption)) str_wrap(p$labels$caption, 150)
          ggsave(file.path(FIG, paste0(n, ".png")), p, width = w, height = h, dpi = 200, bg = "white"); cat("  saved", n, "\n") }

# ---- data ---------------------------------------------------------------------
y0 <- df_b %>%
  filter(!is.na(female), !is.na(ind_wt), !is.na(province_lbl), !is.na(attend_any), !is.na(completed_secondary)) %>%
  mutate(province = factor(as.character(province_lbl), levels = PROV), area = factor(ifelse(rural == 1, "Rural", "Urban"), c("Urban", "Rural")),
         age = age_num, age2 = age_num^2, married = as.integer(currently_married == 1), poor40 = as.integer(quintile_n <= 2),
         dalit = as.integer(as.character(caste_broad) == "Dalit"), minority = as.integer(as.character(caste_broad) == "Religious/Linguistic"),
         janajati = as.integer(as.character(caste_broad) == "Janajati"), othcaste = as.integer(as.character(caste_broad) == "Other"),
         reached9 = as.integer(completed_secondary == 1),
         yA = as.integer(reached9 == 1 & attend_any == 0 & as.character(edu_cat) == "Secondary"),
         yB = as.integer(reached9 == 0 & attend_any == 0)) %>%
  filter(!is.na(province), !is.na(married), !is.na(poor40), !is.na(rural), !is.na(caste_broad))
g <- y0 %>% filter(female == 1); b <- y0 %>% filter(female == 0)
SG <- list(A = g %>% filter(reached9 == 1) %>% mutate(y = yA), B = g %>% mutate(y = yB))
SB <- list(A = b %>% filter(reached9 == 1) %>% mutate(y = yA), B = b %>% mutate(y = yB))
mkdes <- function(d) svydesign(ids = ~psu_number, strata = ~province_num, weights = ~ind_wt, data = d, nest = TRUE)

# one survey-weighted linear probability model; returns the coefficients of 'drivers' in pp
fit <- function(d, des, drivers, controls, where) {
  use  <- drivers[sapply(drivers, function(v) ok2(d, v))]
  ctrl <- controls[sapply(controls, function(v) if (is.numeric(d[[v]]) && all(d[[v]] %in% 0:1)) ok2(d, v, 5) else n_distinct(d[[v]]) > 1)]
  if (!length(use) || n_distinct(d$y) < 2) return(NULL)
  co <- summary(svyglm(as.formula(paste("y ~", paste(c(use, ctrl), collapse = " + "))), design = des))$coefficients
  tibble(where = where, driver = use, coef = 100 * co[use, 1], se = 100 * co[use, 2], p = co[use, 4],
         prevalence = sapply(use, function(v) wm(d[[v]], d$ind_wt)), n = nrow(d), n_left = sum(d$y), pct_left = wm(d$y, d$ind_wt))
}
wide <- function(r) r %>% mutate(cell = sprintf("%+.1f%s (%.1f)", coef, star(p), se)) %>% select(where, driver, cell) %>%
  pivot_wider(names_from = driver, values_from = cell) %>% left_join(r %>% distinct(where, n, n_left, pct_left = round(pct_left, 1)), by = "where")
NOTE <- "Coefficients in percentage points with standard errors in brackets; * p<0.10, ** p<0.05, *** p<0.01. Blank = fewer than 25 on one side.\n"
CTRL <- c("janajati", "othcaste", "age", "age2")

# ---- 1. urban and rural ---------------------------------------------------------
UR <- list()
for (o in names(SG)) sec(paste("1. Urban and rural as the region |", OUT[o]), {
  d <- SG[[o]]; des <- mkdes(d)
  r <- bind_rows(lapply(levels(d$area), function(a) fit(d[d$area == a, ], subset(des, area == a), c("married", "poor40", "dalit", "minority"), c(CTRL, "province"), a))) %>% mutate(outcome = o)
  UR[[o]] <- r; cat(NOTE); show(wide(r))
  cat("\nShare of girls exposed (%):\n"); show(r %>% mutate(cell = sprintf("%.1f", prevalence)) %>% select(where, driver, cell) %>% pivot_wider(names_from = driver, values_from = cell))
  m <- svyglm(y ~ rural * (married + poor40 + dalit) + minority + janajati + othcaste + age + age2 + province, design = des)
  t <- bind_rows(lapply(c("married", "poor40", "dalit"), function(v) { k <- paste0("rural:", v); co <- summary(m)$coefficients
    tibble(driver = LAB[v], rural_minus_urban_pp = round(100 * co[k, 1], 1), se = round(100 * co[k, 2], 1), p_value = signif(co[k, 4], 3)) }))
  cat("\nIs the association different in rural areas? (interaction, pp)\n"); show(t)
})
ur <- bind_rows(UR); if (nrow(ur)) write_csv(ur, file.path(TAB, "dropout2_urban_rural.csv"))

# ---- 2. the 14 province x urban/rural areas -------------------------------------
for (o in names(SG)) sec(paste("2. Province x urban/rural (14 areas) |", OUT[o]), {
  d <- SG[[o]] %>% mutate(cell = paste(province, area)); des <- mkdes(d)
  cells <- expand.grid(a = levels(d$area), p = PROV, stringsAsFactors = FALSE) %>% mutate(cell = paste(p, a))
  r <- bind_rows(lapply(cells$cell, function(k) { dd <- d[d$cell == k, ]; if (nrow(dd) < 60) return(tibble(where = k, driver = NA_character_, n = nrow(dd), n_left = sum(dd$y), pct_left = wm(dd$y, dd$ind_wt)))
    out <- tryCatch(fit(dd, subset(des, cell == k), c("married", "poor40", "dalit"), CTRL, k), error = function(e) NULL)
    if (is.null(out)) tibble(where = k, driver = NA_character_, n = nrow(dd), n_left = sum(dd$y), pct_left = wm(dd$y, dd$ind_wt)) else out }))
  cat(NOTE, "Areas with fewer than 60 girls show the rate only.\n", sep = "")
  base <- r %>% distinct(where, n, n_left, pct_left = round(pct_left, 1))
  prev <- d %>% group_by(where = cell) %>% summarise(pct_married = round(wm(married, ind_wt), 1), pct_poor40 = round(wm(poor40, ind_wt), 1))
  w <- r %>% filter(!is.na(driver)) %>% mutate(cell = sprintf("%+.1f%s (%.1f)", coef, star(p), se)) %>% select(where, driver, cell) %>% pivot_wider(names_from = driver, values_from = cell)
  show(base %>% left_join(prev, by = "where") %>% left_join(w, by = "where"))
  write_csv(r %>% mutate(outcome = o), file.path(TAB, paste0("dropout2_14areas_", o, ".csv")))
})

# ---- 3. poverty: full association vs net of marriage ------------------------------
PV <- list()
for (o in names(SG)) sec(paste("3. Poverty with and without holding marriage constant |", OUT[o]), {
  d <- SG[[o]]; des <- mkdes(d)
  one <- function(dd, ds, where, prov) bind_rows(
    fit(dd, ds, "poor40", c("rural", "dalit", "minority", CTRL, if (prov) "province"), where) %>% mutate(model = "Full (marriage not held constant)"),
    fit(dd, ds, "poor40", c("married", "rural", "dalit", "minority", CTRL, if (prov) "province"), where) %>% mutate(model = "Net of marriage"))
  r <- bind_rows(c(lapply(PROV, function(p) tryCatch(one(d[d$province == p, ], subset(des, province == p), p, FALSE), error = function(e) NULL)), list(one(d, des, "Nepal", TRUE)))) %>% mutate(outcome = o)
  PV[[o]] <- r
  link <- bind_rows(d %>% mutate(where = as.character(province)), d %>% mutate(where = "Nepal")) %>% group_by(where) %>%
    summarise(married_if_poor = round(wm(married[poor40 == 1], ind_wt[poor40 == 1]), 1), married_if_not_poor = round(wm(married[poor40 == 0], ind_wt[poor40 == 0]), 1))
  cat("Poorest 40% vs the rest, percentage points (standard error). The gap between the two columns is the part of poverty that runs through marriage.\n")
  show(r %>% mutate(cell = sprintf("%+.1f%s (%.1f)", coef, star(p), se)) %>% select(where, model, cell) %>% pivot_wider(names_from = model, values_from = cell) %>% left_join(link, by = "where"))
})
pv <- bind_rows(PV); if (nrow(pv)) write_csv(pv, file.path(TAB, "dropout2_poverty_full_vs_net.csv"))

# ---- 4. wealth gradient ------------------------------------------------------------
WG <- list()
for (o in names(SG)) sec(paste("4. Share leaving school by consumption quintile (1 = poorest), % |", OUT[o]), {
  d <- SG[[o]] %>% filter(!is.na(quintile_n))
  r <- bind_rows(d %>% mutate(where = as.character(province)), d %>% mutate(where = "Nepal")) %>% group_by(where, quintile = quintile_n) %>%
    summarise(n = n(), pct = wm(y, ind_wt)) %>% ungroup() %>% mutate(outcome = o, where = factor(where, c(PROV, "Nepal")))
  WG[[o]] <- r
  show(r %>% arrange(where, quintile) %>% mutate(cell = ifelse(n < MINCELL, sprintf("(%.0f)", pct), sprintf("%.0f", pct))) %>% select(where, quintile, cell) %>% pivot_wider(names_from = quintile, values_from = cell, names_prefix = "Q"))
  cat("Brackets = fewer than 25 girls in the cell.\n")
})
wg <- bind_rows(WG); if (nrow(wg)) write_csv(wg, file.path(TAB, "dropout2_wealth_gradient.csv"))

# ---- 5. scholarships among enrolled girls (programme masking) ----------------------
SCH <- NULL
sec("5. Scholarships among enrolled girls 15-24 (q07_18, q07_19)", {
  src <- g
  if (!all(c("q07_18", "q07_19") %in% names(src))) {
    s07 <- read_dta("data/NLSSIV_microdata/data/stata format/S07.dta"); names(s07) <- tolower(names(s07))
    KEY <- c("psu_number", "hh_number", "idcode"); kid <- function(d) do.call(paste, c(lapply(d[KEY], function(x) as.character(haven::zap_labels(x))), sep = "_"))
    i <- match(kid(src), kid(s07)); for (v in c("q07_18", "q07_19")) if (v %in% names(s07)) src[[v]] <- s07[[v]][i]
  }
  for (v in c("q07_18", "q07_19")) if (v %in% names(src)) { cat(v, "| label:", as.character(attr(src[[v]], "label")), "\n")
    x <- src[[v]][src$attend_any == 1]; tb <- sort(table(as.character(as_factor(x)), useNA = "ifany"), decreasing = TRUE); print(head(tb, 8)) }
  stopifnot("q07_18" %in% names(src))
  lb <- toupper(as.character(as_factor(src$q07_18)))
  src$schol <- if (any(grepl("^YES", lb), na.rm = TRUE)) as.integer(grepl("^YES", lb)) else as.integer(suppressWarnings(as.numeric(src$q07_18)) > 0)
  e <- src %>% filter(attend_any == 1, !is.na(schol))
  cat("\nReceived a scholarship (first category above), % of enrolled girls 15-24, survey-weighted:\n")
  SCH <- bind_rows(e %>% mutate(where = as.character(province)), e %>% mutate(where = "Nepal")) %>% group_by(where) %>%
    summarise(n = n(), n_poor = sum(poor40 == 1), n_dalit = sum(dalit == 1), sch_all = wm(schol, ind_wt), sch_poor40 = wm(schol[poor40 == 1], ind_wt[poor40 == 1]),
              sch_not_poor = wm(schol[poor40 == 0], ind_wt[poor40 == 0]), sch_dalit = wm(schol[dalit == 1], ind_wt[dalit == 1]), sch_not_dalit = wm(schol[dalit == 0], ind_wt[dalit == 0]),
              sch_grade9plus = wm(schol[reached9 == 1], ind_wt[reached9 == 1]), sch_below_grade9 = wm(schol[reached9 == 0], ind_wt[reached9 == 0])) %>%
    mutate(where = factor(where, c(PROV, "Nepal"))) %>% arrange(where)
  show(SCH %>% mutate(across(starts_with("sch_"), ~ round(.x, 1))))
  write_csv(SCH, file.path(TAB, "dropout2_scholarships.csv"))
})

# ---- 6. the grade at which girls leave ----------------------------------------------
GR <- NULL
sec("6. Highest level of girls 15-24 who are out of school, by province (%)", {
  stopifnot("edu_lbl_raw" %in% names(g))
  d <- g %>% filter(attend_any == 0) %>% mutate(raw = toupper(as.character(edu_lbl_raw)), lvl = case_when(
    grepl("ILLITERATE|LEVELLESS|PRE-SCHOOL|CLASS [1-5]$", raw) ~ "Grade 5 or below", grepl("CLASS [6-8]$", raw) ~ "Grades 6-8", grepl("CLASS 9$", raw) ~ "Grade 9",
    grepl("CLASS 10$", raw) ~ "Grade 10", grepl("SLC|SEE", raw) ~ "SEE/SLC", grepl("CLASS 1[12]|INTERMEDIATE", raw) ~ "Grade 12", grepl("BACHELOR|MASTER|PROFESSIONAL", raw) ~ "Higher", TRUE ~ "Never attended or unknown"))
  LV <- c("Never attended or unknown", "Grade 5 or below", "Grades 6-8", "Grade 9", "Grade 10", "SEE/SLC", "Grade 12", "Higher")
  GR <- bind_rows(d %>% mutate(where = as.character(province)), d %>% mutate(where = "Nepal")) %>% group_by(where, lvl) %>% summarise(w = sum(ind_wt), n = n()) %>%
    group_by(where) %>% mutate(pct = 100 * w / sum(w), n_all = sum(n)) %>% ungroup() %>% mutate(lvl = factor(lvl, LV), where = factor(where, c(PROV, "Nepal")))
  show(GR %>% arrange(where, lvl) %>% mutate(cell = sprintf("%.0f", pct)) %>% select(where, n_all, lvl, cell) %>% pivot_wider(names_from = lvl, values_from = cell, values_fill = "0"))
  write_csv(GR, file.path(TAB, "dropout2_grade_at_leaving.csv"))
})

# ---- 7. do married girls who left say marriage was the reason? ----------------------
sec("7. Married girls who are out of school: main reason given for leaving (q07_08), %", {
  s07 <- read_dta("data/NLSSIV_microdata/data/stata format/S07.dta"); names(s07) <- tolower(names(s07))
  KEY <- c("psu_number", "hh_number", "idcode"); kid <- function(d) do.call(paste, c(lapply(d[KEY], function(x) as.character(haven::zap_labels(x))), sep = "_"))
  r <- g %>% filter(attend_any == 0); r$raw <- toupper(as.character(as_factor(s07$q07_08))[match(kid(r), kid(s07))]); r <- r %>% filter(!is.na(raw)) %>% mutate(says_marriage = as.integer(grepl("MARRIAGE", raw)))
  t <- bind_rows(r %>% mutate(where = as.character(province)), r %>% mutate(where = "Nepal")) %>% group_by(where) %>%
    summarise(married_n = sum(married == 1), married_cite_marriage = round(wm(says_marriage[married == 1], ind_wt[married == 1]), 0),
              unmarried_n = sum(married == 0), unmarried_cite_marriage = round(wm(says_marriage[married == 0], ind_wt[married == 0]), 0),
              married_grade9plus_n = sum(married == 1 & reached9 == 1), married_grade9plus_cite_marriage = round(wm(says_marriage[married == 1 & reached9 == 1], ind_wt[married == 1 & reached9 == 1]), 0)) %>%
    mutate(where = factor(where, c(PROV, "Nepal"))) %>% arrange(where)
  cat("If most married girls name another reason, marriage often came after leaving school rather than causing it.\n"); show(t)
  write_csv(t, file.path(TAB, "dropout2_married_reasons.csv"))
})

# ---- 8. boys ---------------------------------------------------------------------------
BG <- list()
for (o in names(SG)) sec(paste("8. Girls and boys, same model |", OUT[o]), {
  one <- function(d, who) { des <- mkdes(d); bind_rows(fit(d, des, c("married", "poor40", "rural", "dalit", "minority"), c(CTRL, "province"), paste(who, "Nepal")),
    fit(d[d$area == "Urban", ], subset(des, area == "Urban"), c("married", "poor40", "dalit", "minority"), c(CTRL, "province"), paste(who, "urban")),
    fit(d[d$area == "Rural", ], subset(des, area == "Rural"), c("married", "poor40", "dalit", "minority"), c(CTRL, "province"), paste(who, "rural"))) }
  r <- bind_rows(one(SG[[o]], "Girls"), one(SB[[o]], "Boys")) %>% mutate(outcome = o); BG[[o]] <- r
  cat(NOTE); show(wide(r))
})
bg <- bind_rows(BG); if (nrow(bg)) write_csv(bg, file.path(TAB, "dropout2_girls_boys.csv"))

# ---- 9. causal forests: by area, and what the effect varies with -------------------------
FO <- NULL
sec("9. Causal forests | outcome A (left after reaching grade 9)", {
  if (!requireNamespace("grf", quietly = TRUE)) stop("package grf is not installed")
  d <- SG$A %>% filter(!is.na(any_difficulty), !is.na(quintile_n)) %>% mutate(caste_num = as.integer(caste_broad), prov_n = as.integer(province), age_minus_19 = age - 19)
  run <- function(w, xvars, blp, label) {
    cf <- grf::causal_forest(X = as.matrix(d[, xvars]), Y = d$y, W = d[[w]], sample.weights = d$ind_wt, clusters = d$psu_number, num.trees = 4000, seed = 42)
    ate <- function(sub, where) { a <- suppressWarnings(tryCatch(grf::average_treatment_effect(cf, target.sample = "overlap", subset = sub), error = function(e) c(NA, NA)))
      tibble(forest = label, where = where, n = sum(sub), n_exposed = sum(d[[w]][sub]), est = 100 * a[[1]], se = 100 * a[[2]]) }
    groups <- c(list(Nepal = rep(TRUE, nrow(d)), Urban = d$area == "Urban", Rural = d$area == "Rural"), setNames(lapply(PROV, function(p) d$province == p), PROV))
    r <- bind_rows(lapply(names(groups), function(k) if (sum(d[[w]][groups[[k]]]) < MINCELL || sum(1 - d[[w]][groups[[k]]]) < MINCELL) NULL else ate(groups[[k]], k)))
    cat("\n", label, ": effect on the probability of leaving school, pp (standard error). Overlap-weighted, so comparable where few girls are exposed.\n", sep = "")
    show(r %>% transmute(where, n, n_exposed, effect = sprintf("%+.1f%s (%.1f)", est, star(2 * pnorm(-abs(est / se))), se)))
    bl <- suppressWarnings(tryCatch(grf::best_linear_projection(cf, as.matrix(d[, blp])), error = function(e) NULL))
    if (!is.null(bl)) { cat("What the effect varies with (best linear projection, pp; intercept = urban, non-Dalit girl aged 19 not in the other group):\n")
      show(tibble(term = rownames(bl), estimate = round(100 * bl[, 1], 1), se = round(100 * bl[, 2], 1), p_value = signif(bl[, 4], 2))) }
    vi <- grf::variable_importance(cf); cat("Variables the forest splits on most:", paste(sprintf("%s %.0f%%", xvars[order(-vi)], 100 * vi[order(-vi)])[1:4], collapse = ", "), "\n")
    r
  }
  FO <- bind_rows(
    run("poor40", c("age", "age2", "rural", "caste_num", "prov_n", "any_difficulty"), c("rural", "dalit", "age_minus_19"), "Poverty, full effect (marriage not held constant)"),
    run("poor40", c("age", "age2", "rural", "married", "caste_num", "prov_n", "any_difficulty"), c("rural", "married", "dalit", "age_minus_19"), "Poverty, net of marriage"),
    run("married", c("age", "age2", "rural", "quintile_n", "caste_num", "prov_n", "any_difficulty"), c("rural", "poor40", "dalit", "age_minus_19"), "Marriage"))
  write_csv(FO, file.path(TAB, "dropout2_forests.csv"))
})

# ---- figures -----------------------------------------------------------------------------
sec("Figures", {
  if (nrow(ur)) sv(ggplot(ur %>% mutate(driver = factor(LAB[driver], LAB), outcome = OUT[outcome]), aes(coef, fct_rev(driver), colour = where)) +
    geom_vline(xintercept = 0, linetype = 2, colour = "#888888") + geom_pointrange(aes(xmin = coef - 1.96 * se, xmax = coef + 1.96 * se), position = position_dodge(width = 0.5)) +
    facet_wrap(~outcome) + scale_colour_manual(values = c(Urban = "#14213D", Rural = "#BF3F17"), name = NULL) +
    labs(x = "Change in the probability of leaving school (pp), 95% interval", y = NULL, title = "Drivers of leaving school: urban and rural girls",
         caption = "NLSS IV 2022/23, girls 15-24. Survey-weighted linear probability models with province fixed effects, controls: caste, age.") + th, "dropout2_urban_rural", 10, 4.8)
  if (nrow(pv)) sv(ggplot(pv %>% mutate(where = factor(where, rev(c(PROV, "Nepal"))), outcome = OUT[outcome]), aes(coef, where, colour = model)) +
    geom_vline(xintercept = 0, linetype = 2, colour = "#888888") + geom_pointrange(aes(xmin = coef - 1.96 * se, xmax = coef + 1.96 * se), position = position_dodge(width = 0.5)) +
    facet_wrap(~outcome) + scale_colour_manual(values = c("Full (marriage not held constant)" = "#BF3F17", "Net of marriage" = "#14213D"), name = NULL) +
    labs(x = "Poorest 40% vs the rest: change in the probability of leaving school (pp), 95% interval", y = NULL, title = "Poverty and leaving school, with and without holding marriage constant",
         caption = "NLSS IV 2022/23, girls 15-24. Survey-weighted linear probability models, controls: rural, caste, age.") + th, "dropout2_poverty_full_vs_net", 10, 5)
  if (nrow(wg)) sv(ggplot(wg %>% filter(n >= MINCELL) %>% mutate(outcome = OUT[outcome]), aes(quintile, pct, colour = where, linewidth = where == "Nepal")) + geom_line() + geom_point(size = 1.6) +
    facet_wrap(~outcome) + scale_linewidth_manual(values = c(`TRUE` = 1.6, `FALSE` = 0.6), guide = "none") +
    scale_colour_manual(values = c(Koshi = "#1C6FB0", Madhesh = "#BF3F17", Bagmati = "#5E8C61", Gandaki = "#8E6BB0", Lumbini = "#E08A4F", Karnali = "#6FA8D6", Sudurpashchim = "#B58B00", Nepal = "#14213D"), name = NULL) +
    labs(x = "Consumption quintile (1 = poorest, 5 = richest)", y = "% who left school", title = "Wealth gradient in leaving school, by province", caption = "NLSS IV 2022/23, girls 15-24, survey-weighted. Cells with fewer than 25 girls omitted.") + th, "dropout2_wealth_gradient", 10, 5)
  if (!is.null(SCH)) sv(ggplot(SCH %>% select(where, `Poorest 40%` = sch_poor40, `Other girls` = sch_not_poor) %>% pivot_longer(-where) %>% mutate(where = fct_rev(where)), aes(value, where, fill = name)) +
    geom_col(position = position_dodge(width = 0.75), width = 0.7) + geom_text(aes(label = sprintf("%.0f", value)), position = position_dodge(width = 0.75), hjust = -0.2, size = 3.2) +
    scale_fill_manual(values = c("Poorest 40%" = "#BF3F17", "Other girls" = "#5F7396"), name = NULL) + labs(x = "% of enrolled girls receiving a scholarship", y = NULL,
      title = "Scholarship coverage among enrolled girls 15-24", caption = "NLSS IV 2022/23, question q07_18, survey-weighted.") + th, "dropout2_scholarships", 9, 5)
  if (!is.null(GR)) sv(ggplot(GR %>% mutate(where = fct_rev(where)), aes(pct, where, fill = fct_rev(lvl))) + geom_col(width = 0.75) +
    geom_text(aes(label = ifelse(pct >= 7, sprintf("%.0f", pct), "")), position = position_stack(vjust = 0.5), size = 3.2, colour = "white") +
    scale_fill_manual(values = c("Never attended or unknown" = "#B5B5B5", "Grade 5 or below" = "#14213D", "Grades 6-8" = "#1C6FB0", "Grade 9" = "#E6B655", "Grade 10" = "#E08A4F", "SEE/SLC" = "#BF3F17", "Grade 12" = "#5E8C61", "Higher" = "#8E6BB0"),
      name = NULL, guide = guide_legend(reverse = TRUE, nrow = 2)) + labs(x = "% of out-of-school girls 15-24, by highest level", y = NULL, title = "Where girls leave school", caption = "NLSS IV 2022/23, survey-weighted.") + th, "dropout2_grade_at_leaving", 10, 5)
})
cat("\nDone.\n")
