# =============================================================================
# 13_dropout_drivers.R
# What is associated with girls leaving school, province by province?
#   A. Girls 15-24 who reached grade 9: left school before completing grade 12
#   B. All girls 15-24: out of school with grade 8 or below
# For each outcome: (1) the same linear probability model in every province,
# (2) a pooled test of whether the drivers differ across provinces,
# (3) causal forests for poverty and marriage read off by province (cross-check),
# (4) the reasons girls themselves give for leaving school, by province.
# Exploratory: writes tables to outputs/tables/dropout_*.csv and figures to
# outputs/figures/dropout_*.png. Changes nothing else.
# Run after 01b_fix_sample_and_weights.R.
# =============================================================================
suppressPackageStartupMessages({ library(tidyverse); library(haven); library(survey) })
options(width = 200, survey.lonely.psu = "adjust", dplyr.summarise.inform = FALSE)
load("outputs/cleaned_data_v2.RData")
stopifnot("ind_wt_hh" %in% names(df))            # needs 01b_fix_sample_and_weights.R
TAB <- "outputs/tables"; FIG <- "outputs/figures"
dir.create(TAB, showWarnings = FALSE, recursive = TRUE); dir.create(FIG, showWarnings = FALSE, recursive = TRUE)
set.seed(42)
MINCELL <- 25                                     # a driver is estimated in a province only with 25+ girls on each side
PROV <- c("Koshi", "Madhesh", "Bagmati", "Gandaki", "Lumbini", "Karnali", "Sudurpashchim")
DRV  <- c(married = "Married", poor40 = "Poorest 40%", rural = "Rural", dalit = "Dalit", minority = "Religious/linguistic minority")
OUT  <- c(A = "A. Reached grade 9, left before completing grade 12", B = "B. Out of school with grade 8 or below")
sec  <- function(title, expr) { cat("\n=====", title, "=====\n"); tryCatch(expr, error = function(e) cat("  FAILED:", conditionMessage(e), "\n")) }
show <- function(x) print(as.data.frame(x), right = FALSE, row.names = FALSE)
wm   <- function(x, w) { ok <- !is.na(x) & !is.na(w); if (!any(ok)) NA_real_ else 100 * sum(x[ok] * w[ok]) / sum(w[ok]) }
th   <- theme_minimal(base_size = 12) + theme(plot.title = element_text(face = "bold"), plot.subtitle = element_text(colour = "#555555"),
          plot.caption = element_text(colour = "#555555", hjust = 0, size = 8), panel.grid = element_blank(), legend.position = "bottom")

# ---- data ---------------------------------------------------------------------
g <- df_b %>%
  filter(female == 1, !is.na(ind_wt), !is.na(province_lbl), !is.na(attend_any), !is.na(completed_secondary)) %>%
  mutate(province = factor(as.character(province_lbl), levels = PROV),
         age = age_num, age2 = age_num^2,
         married  = as.integer(currently_married == 1),
         poor40   = as.integer(quintile_n <= 2),
         dalit    = as.integer(as.character(caste_broad) == "Dalit"),
         minority = as.integer(as.character(caste_broad) == "Religious/Linguistic"),
         janajati = as.integer(as.character(caste_broad) == "Janajati"),
         othcaste = as.integer(as.character(caste_broad) == "Other"),
         reached9 = as.integer(completed_secondary == 1),
         yA = as.integer(reached9 == 1 & attend_any == 0 & as.character(edu_cat) == "Secondary"),
         yB = as.integer(reached9 == 0 & attend_any == 0)) %>%
  filter(!is.na(province), !is.na(married), !is.na(poor40), !is.na(rural), !is.na(caste_broad))
S <- list(A = g %>% filter(reached9 == 1) %>% mutate(y = yA), B = g %>% mutate(y = yB))

sec("0. Samples", {
  for (o in names(S)) {
    cat("\n", OUT[o], "\n", sep = "")
    show(bind_rows(S[[o]] %>% group_by(province) %>% summarise(n = n(), n_left = sum(y), pct_left = round(wm(y, ind_wt), 1),
                     pct_married = round(wm(married, ind_wt), 1), pct_poor40 = round(wm(poor40, ind_wt), 1), pct_rural = round(wm(rural, ind_wt), 1),
                     pct_dalit = round(wm(dalit, ind_wt), 1), pct_minority = round(wm(minority, ind_wt), 1)) %>% mutate(province = as.character(province)),
                   S[[o]] %>% summarise(province = "Nepal", n = n(), n_left = sum(y), pct_left = round(wm(y, ind_wt), 1),
                     pct_married = round(wm(married, ind_wt), 1), pct_poor40 = round(wm(poor40, ind_wt), 1), pct_rural = round(wm(rural, ind_wt), 1),
                     pct_dalit = round(wm(dalit, ind_wt), 1), pct_minority = round(wm(minority, ind_wt), 1))))
  }
})

# ---- 1. the same model in every province -------------------------------------
fit_one <- function(d, des, where) {
  use  <- names(DRV)[sapply(names(DRV), function(v) min(table(factor(d[[v]], levels = 0:1))) >= MINCELL)]
  ctrl <- c("janajati", "othcaste")[sapply(c("janajati", "othcaste"), function(v) min(table(factor(d[[v]], levels = 0:1))) >= 5)]
  if (!length(use) || length(unique(d$y)) < 2) return(NULL)
  m  <- svyglm(as.formula(paste("y ~", paste(c(use, ctrl, "age", "age2", if (where == "Nepal") "province"), collapse = " + "))), design = des)
  co <- summary(m)$coefficients
  tibble(province = where, driver = use, coef = 100 * co[use, 1], se = 100 * co[use, 2], p = co[use, 4],
         prevalence = sapply(use, function(v) wm(d[[v]], d$ind_wt)), n = nrow(d), n_left = sum(d$y), pct_left = wm(d$y, d$ind_wt))
}
LPM <- list()
for (o in names(S)) sec(paste("1. Drivers by province, linear probability model |", OUT[o]), {
  d <- S[[o]]; des <- svydesign(ids = ~psu_number, strata = ~province_num, weights = ~ind_wt, data = d, nest = TRUE)
  r <- bind_rows(c(lapply(PROV, function(p) tryCatch(fit_one(d[d$province == p, ], subset(des, province == p), p), error = function(e) { cat("  ", p, "failed:", conditionMessage(e), "\n"); NULL })),
                   list(fit_one(d, des, "Nepal")))) %>%
    mutate(outcome = o, lo = coef - 1.96 * se, hi = coef + 1.96 * se, contribution = coef * prevalence / 100,
           star = case_when(p < 0.01 ~ "***", p < 0.05 ~ "**", p < 0.10 ~ "*", TRUE ~ ""))
  LPM[[o]] <- r
  cat("Coefficients in percentage points (change in the probability of leaving school); * p<0.10, ** p<0.05, *** p<0.01. Blank = fewer than", MINCELL, "girls on one side.\n")
  show(r %>% mutate(cell = sprintf("%+.1f%s", coef, star)) %>% select(province, driver, cell) %>%
         pivot_wider(names_from = driver, values_from = cell) %>% left_join(r %>% distinct(province, n, n_left, pct_left = round(pct_left, 1)), by = "province"))
  cat("\nStandard errors (pp):\n")
  show(r %>% mutate(cell = sprintf("%.1f", se)) %>% select(province, driver, cell) %>% pivot_wider(names_from = driver, values_from = cell))
  cat("\nContribution = coefficient x share of girls exposed (pp of the province's rate associated with the driver):\n")
  show(r %>% mutate(cell = sprintf("%+.1f", contribution)) %>% select(province, driver, cell) %>% pivot_wider(names_from = driver, values_from = cell))
})
lpm <- bind_rows(LPM); if (nrow(lpm)) write_csv(lpm, file.path(TAB, "dropout_lpm_by_province.csv"))

# ---- 2. do the drivers differ across provinces? ------------------------------
for (o in names(S)) sec(paste("2. Do the drivers differ across provinces? (pooled model with province interactions) |", OUT[o]), {
  d <- S[[o]]; des <- svydesign(ids = ~psu_number, strata = ~province_num, weights = ~ind_wt, data = d, nest = TRUE)
  m <- svyglm(y ~ province * (married + poor40 + rural) + dalit + minority + janajati + othcaste + age + age2, design = des)
  t <- bind_rows(lapply(c("married", "poor40", "rural"), function(v) {
    w <- regTermTest(m, as.formula(paste0("~province:", v)), method = "Wald")
    tibble(outcome = o, driver = DRV[v], F = round(as.numeric(w$Ftest), 2), p_value = signif(as.numeric(w$p), 3))
  }))
  cat("Small p-value = the association is not the same in all provinces.\n"); show(t)
  write_csv(t, file.path(TAB, paste0("dropout_interaction_tests_", o, ".csv")))
})

# ---- 3. causal forest cross-check (poverty and marriage), read off by province -
CF <- list()
sec("3. Causal forest cross-check | outcome A (left after reaching grade 9)", {
  if (!requireNamespace("grf", quietly = TRUE)) stop("package grf is not installed")
  d <- S$A %>% filter(!is.na(any_difficulty)) %>% mutate(caste_num = as.integer(caste_broad), prov_n = as.integer(province))
  run <- function(w, xvars) {
    cf <- grf::causal_forest(X = as.matrix(d[, xvars]), Y = d$y, W = d[[w]], sample.weights = d$ind_wt, clusters = d$psu_number, num.trees = 2000, seed = 42)
    ate <- function(sub, where) {
      a <- tryCatch(grf::average_treatment_effect(cf, subset = sub), error = function(e) tryCatch(grf::average_treatment_effect(cf, target.sample = "overlap", subset = sub), error = function(e2) c(NA, NA)))
      tibble(province = where, driver = DRV[w], forest = 100 * a[[1]], forest_se = 100 * a[[2]], n = sum(sub))
    }
    bind_rows(c(lapply(PROV, function(p) { sub <- d$province == p; if (min(table(factor(d[[w]][sub], levels = 0:1))) < MINCELL) NULL else ate(sub, p) }), list(ate(rep(TRUE, nrow(d)), "Nepal"))))
  }
  cf <- bind_rows(run("poor40", c("age", "age2", "rural", "married", "caste_num", "prov_n", "any_difficulty")),
                  run("married", c("age", "age2", "rural", "quintile_n", "caste_num", "prov_n", "any_difficulty")))
  cmp <- cf %>% left_join(lpm %>% filter(outcome == "A") %>% transmute(province, driver = DRV[driver], lpm = coef, lpm_se = se), by = c("province", "driver"))
  CF$A <- cmp
  cat("Effect on the probability of leaving school, percentage points (standard error).\n")
  show(cmp %>% transmute(driver, province, n, forest = sprintf("%+.1f (%.1f)", forest, forest_se), lpm = sprintf("%+.1f (%.1f)", lpm, lpm_se)))
  for (v in unique(cmp$driver)) { x <- cmp %>% filter(driver == v, province != "Nepal", !is.na(forest), !is.na(lpm))
    if (nrow(x) >= 4) cat(sprintf("Rank correlation between forest and LPM across provinces, %s: %.2f\n", v, cor(x$forest, x$lpm, method = "spearman"))) }
  write_csv(cmp, file.path(TAB, "dropout_forest_vs_lpm.csv"))
})

# ---- 4. reasons girls give for leaving school, by province (q07_08) -----------
RS <- NULL
sec("4. Reported main reason for leaving school, by province (q07_08)", {
  s07 <- read_dta("data/NLSSIV_microdata/data/stata format/S07.dta"); names(s07) <- tolower(names(s07))
  KEY <- c("psu_number", "hh_number", "idcode"); kid <- function(d) do.call(paste, c(lapply(d[KEY], function(x) as.character(haven::zap_labels(x))), sep = "_"))
  r <- g %>% filter(attend_any == 0); r$raw <- toupper(as.character(as_factor(s07$q07_08))[match(kid(r), kid(s07))]); r <- r %>% filter(!is.na(raw))
  r <- r %>% mutate(reason = case_when(grepl("MARRIAGE", raw) ~ "Marriage", grepl("HELP AT HOME", raw) ~ "Help at home",
          grepl("ACADEMIC", raw) ~ "Poor academic progress", grepl("EXPENSIVE", raw) ~ "Too expensive", grepl("PARENTS", raw) ~ "Parents did not want",
          grepl("WORK|JOB", raw) ~ "Started working", grepl("FAR|NOT AVAILABLE|FACILITIES", raw) ~ "School too far or not available", TRUE ~ "Other"))
  LV <- c("Marriage", "Help at home", "Poor academic progress", "Too expensive", "Parents did not want", "Started working", "School too far or not available", "Other")
  tab <- function(x, grp) bind_rows(x %>% mutate(province = as.character(province)), x %>% mutate(province = "Nepal")) %>%
    group_by(province, reason) %>% summarise(w = sum(ind_wt), .groups = "drop_last") %>% mutate(pct = 100 * w / sum(w)) %>% ungroup() %>% select(-w) %>%
    left_join(bind_rows(x %>% mutate(province = as.character(province)), x %>% mutate(province = "Nepal")) %>% count(province, name = "n"), by = "province") %>% mutate(group = grp)
  RS <- bind_rows(tab(r %>% filter(reached9 == 1), "Left after reaching grade 9"), tab(r, "All girls 15-24 who left school")) %>%
    mutate(reason = factor(reason, LV), province = factor(province, c(PROV, "Nepal")))
  for (grp in unique(RS$group)) { cat("\n", grp, " (% of girls with a stated reason; n = girls)\n", sep = "")
    show(RS %>% filter(group == grp) %>% arrange(province, reason) %>% mutate(pct = sprintf("%.0f", pct)) %>% pivot_wider(names_from = reason, values_from = pct, values_fill = "0") %>% select(-group)) }
  write_csv(RS, file.path(TAB, "dropout_reasons_by_province.csv"))
})

# ---- 5. figures ----------------------------------------------------------------
sv <- function(p, n, w = 10, h = 5.5) { p$labels$subtitle <- if (!is.null(p$labels$subtitle)) str_wrap(p$labels$subtitle, 105); p$labels$caption <- if (!is.null(p$labels$caption)) str_wrap(p$labels$caption, 150); ggsave(file.path(FIG, paste0(n, ".png")), p, width = w, height = h, dpi = 200, bg = "white"); cat("  saved", n, "\n") }
sec("5. Figures", {
  if (nrow(lpm)) for (o in unique(lpm$outcome)) {
    x <- lpm %>% filter(outcome == o) %>% mutate(driver = factor(DRV[driver], DRV), province = factor(province, rev(c(PROV, "Nepal")))) %>%
      complete(province, driver)
    for (k in c("coef", "contribution")) {
      x$val <- x[[k]]; x$lab <- ifelse(is.na(x$val), "n/a", sprintf("%+.0f%s", x$val, if (k == "coef") x$star else ""))
      lim <- if (k == "coef") 40 else 15
      p <- ggplot(x, aes(driver, province, fill = pmax(pmin(val, lim), -lim))) + geom_tile(colour = "white", linewidth = 1.2) +
        geom_text(aes(label = lab), size = 4.2, fontface = "bold") +
        scale_fill_gradient2(low = "#1C6FB0", mid = "#F4F1EA", high = "#BF3F17", midpoint = 0, limits = c(-lim, lim), na.value = "#E3E3E3", name = "pp") +
        scale_x_discrete(position = "top") + labs(x = NULL, y = NULL, title = OUT[o],
          subtitle = if (k == "coef") "Change in the probability of leaving school associated with each driver (percentage points), holding the others constant"
                     else "Coefficient x share of girls exposed: percentage points of the province's rate associated with each driver",
          caption = paste0("NLSS IV 2022/23, girls 15-24. Same survey-weighted linear probability model in each province, controls: caste, age. * p<0.10, ** p<0.05, *** p<0.01. n/a = fewer than ", MINCELL, " girls on one side.")) + th
      sv(p, paste0("dropout_drivers_", o, "_", k))
    }
  }
  if (!is.null(CF$A)) {
    x <- CF$A %>% pivot_longer(c(forest, lpm), names_to = "method", values_to = "est") %>%
      mutate(se = ifelse(method == "forest", forest_se, lpm_se), method = ifelse(method == "forest", "Causal forest", "Linear probability model"),
             province = factor(province, rev(c(PROV, "Nepal")))) %>% filter(!is.na(est))
    p <- ggplot(x, aes(est, province, colour = method)) + geom_vline(xintercept = 0, linetype = 2, colour = "#888888") +
      geom_pointrange(aes(xmin = est - 1.96 * se, xmax = est + 1.96 * se), position = position_dodge(width = 0.5)) + facet_wrap(~driver, scales = "free_x") +
      scale_colour_manual(values = c("Causal forest" = "#BF3F17", "Linear probability model" = "#14213D"), name = NULL) +
      labs(x = "Effect on the probability of leaving school (pp), 95% interval", y = NULL, title = "Poverty and marriage by province: two methods",
           subtitle = OUT["A"], caption = "NLSS IV 2022/23, girls 15-24 who reached grade 9.") + th + theme(panel.grid.major.x = element_line(colour = "#EEEEEE"))
    sv(p, "dropout_forest_vs_lpm", 10, 5)
  }
  if (!is.null(RS)) {
    p <- ggplot(RS %>% mutate(province = factor(province, rev(c(PROV, "Nepal")))), aes(pct, province, fill = fct_rev(reason))) + geom_col(width = 0.75) +
      geom_text(aes(label = ifelse(pct >= 8, sprintf("%.0f", pct), "")), position = position_stack(vjust = 0.5), size = 3.2, colour = "white") + facet_wrap(~group) +
      scale_fill_manual(values = c("Marriage" = "#BF3F17", "Help at home" = "#E08A4F", "Poor academic progress" = "#14213D", "Too expensive" = "#1C6FB0",
        "Parents did not want" = "#6FA8D6", "Started working" = "#5E8C61", "School too far or not available" = "#8E6BB0", "Other" = "#B5B5B5"), name = NULL, guide = guide_legend(reverse = TRUE, nrow = 2)) +
      labs(x = "% of girls who left school, by main reason given", y = NULL, title = "Why girls left school, by province", caption = "NLSS IV 2022/23, question q07_08, girls 15-24, survey-weighted.") + th
    sv(p, "dropout_reasons_by_province", 11, 5.5)
  }
})

# ---- 6. map (needs internet; skipped if the boundaries cannot be downloaded) ----
sec("6. Province maps", {
  if (!requireNamespace("jsonlite", quietly = TRUE)) stop("package jsonlite is not installed")
  f <- file.path("outputs", "npl_adm1.geojson")
  if (!file.exists(f)) download.file("https://github.com/wmgeolab/geoBoundaries/raw/main/releaseData/gbOpen/NPL/ADM1/geoBoundaries-NPL-ADM1_simplified.geojson", f, quiet = TRUE, mode = "wb")
  gj <- jsonlite::fromJSON(f, simplifyVector = FALSE)$features
  ring <- function(r, id, part) tibble(shape = id, part = part, lon = sapply(r, function(z) z[[1]]), lat = sapply(r, function(z) z[[2]]))
  poly <- bind_rows(lapply(seq_along(gj), function(i) { gm <- gj[[i]]$geometry
    ps <- if (gm$type == "Polygon") list(gm$coordinates) else gm$coordinates
    bind_rows(lapply(seq_along(ps), function(j) ring(ps[[j]][[1]], i, paste(i, j))))
  }))
  ref <- tibble(province = PROV, rlon = c(87.3, 85.7, 85.5, 84.0, 83.0, 82.3, 80.9), rlat = c(27.2, 26.9, 27.7, 28.4, 27.9, 29.2, 29.3))
  cen <- poly %>% group_by(shape) %>% summarise(clon = mean(range(lon)), clat = mean(range(lat)))
  cen$province <- sapply(seq_len(nrow(cen)), function(i) ref$province[which.min((ref$rlon - cen$clon[i])^2 + (ref$rlat - cen$clat[i])^2)])
  if (nrow(cen) != 7 || anyDuplicated(cen$province)) stop("could not match the seven provinces in the boundary file")
  poly <- poly %>% left_join(cen, by = "shape")
  mp <- function(dat, title, sub, file, lim) {
    x <- poly %>% left_join(dat, by = "province", relationship = "many-to-many"); lb <- cen %>% left_join(dat, by = "province", relationship = "many-to-many")
    p <- ggplot(x, aes(lon, lat)) + geom_polygon(aes(group = part, fill = pmax(pmin(val, lim), -lim)), colour = "white", linewidth = 0.4) +
      geom_text(data = lb, aes(clon, clat, label = paste0(province, "\n", lab)), size = 2.7, lineheight = 0.9) + facet_wrap(~panel, ncol = 2) + coord_quickmap() +
      scale_fill_gradient2(low = "#1C6FB0", mid = "#F4F1EA", high = "#BF3F17", midpoint = 0, limits = c(-lim, lim), na.value = "#E3E3E3", name = "pp") +
      labs(title = title, subtitle = sub, x = NULL, y = NULL, caption = "NLSS IV 2022/23. Boundaries: geoBoundaries (CC BY 4.0).") + th + theme(axis.text = element_blank())
    sv(p, file, 11, 7)
  }
  for (o in unique(lpm$outcome)) mp(lpm %>% filter(outcome == o, province != "Nepal") %>% transmute(province, panel = factor(DRV[driver], DRV), val = coef, lab = sprintf("%+.0f%s", coef, star)) %>%
     complete(province = PROV, panel) %>% mutate(lab = ifelse(is.na(val), "n/a", lab)),
     OUT[o], "Change in the probability of leaving school associated with each driver (pp), same model in each province", paste0("dropout_map_", o), 40)
})
cat("\nDone.\n")
