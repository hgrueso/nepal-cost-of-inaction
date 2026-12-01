# =============================================================================
# 15_dropout_summary.R
# Slide figures for the exploratory dropout analysis (follows 13 and 14):
#   outputs/figures/slides/dropout_by_sex_group.png    who leaves after grade 9: girls and boys, by group
#   outputs/figures/slides/dropout_summary_table.png   one table, provinces x indicators
#   outputs/figures/slides/dropout_net_<area>.png      one pathway diagram per area
# The pathway diagram is a recursive path model estimated one equation at a time
# (survey-weighted linear probability models, girls 15-24):
#   married          ~ poor40 + controls                      (poverty -> marriage)
#   out by grade 8   ~ poor40 + controls                      (poverty -> out of school by grade 8)
#   left after gr. 9 ~ married + poor40 + controls            (marriage -> leaving; poverty -> leaving, net of marriage)
# Controls: age, age squared, rural, caste; province fixed effects in the national model.
# An arrow is drawn only when p < 0.05. The table shows shares only; bold = different from the rest of Nepal (p < 0.05).
# =============================================================================
suppressPackageStartupMessages({ library(tidyverse); library(haven); library(survey) })
options(width = 220, survey.lonely.psu = "adjust", dplyr.summarise.inform = FALSE)
load("outputs/cleaned_data_v2.RData")
stopifnot("ind_wt_hh" %in% names(df))
TAB <- "outputs/tables"; FIG <- "outputs/figures/slides"; dir.create(FIG, showWarnings = FALSE, recursive = TRUE)
ALPHA <- 0.05
PROV <- c("Koshi", "Madhesh", "Bagmati", "Gandaki", "Lumbini", "Karnali", "Sudurpashchim")
show <- function(x) print(as.data.frame(x), right = FALSE, row.names = FALSE)
wm   <- function(x, w) { ok <- !is.na(x) & !is.na(w); if (!any(ok)) NA_real_ else 100 * sum(x[ok] * w[ok]) / sum(w[ok]) }
ok2  <- function(d, v, k = 5) min(table(factor(d[[v]], levels = 0:1))) >= k

# ---- data (same definitions as 13 and 14) -------------------------------------------
g <- df_b %>%
  filter(female == 1, !is.na(ind_wt), !is.na(province_lbl), !is.na(attend_any), !is.na(completed_secondary)) %>%
  mutate(province = factor(as.character(province_lbl), levels = PROV), age = age_num, age2 = age_num^2,
         married = as.integer(currently_married == 1), poor40 = as.integer(quintile_n <= 2),
         dalit = as.integer(as.character(caste_broad) == "Dalit"), minority = as.integer(as.character(caste_broad) == "Religious/Linguistic"),
         janajati = as.integer(as.character(caste_broad) == "Janajati"), othcaste = as.integer(as.character(caste_broad) == "Other"),
         reached9 = as.integer(completed_secondary == 1),
         yA = as.integer(reached9 == 1 & attend_any == 0 & as.character(edu_cat) == "Secondary"),
         yB = as.integer(reached9 == 0 & attend_any == 0)) %>%
  filter(!is.na(province), !is.na(married), !is.na(poor40), !is.na(rural), !is.na(caste_broad))
s07 <- read_dta("data/NLSSIV_microdata/data/stata format/S07.dta"); names(s07) <- tolower(names(s07))
KEY <- c("psu_number", "hh_number", "idcode"); kid <- function(d) do.call(paste, c(lapply(d[KEY], function(x) as.character(haven::zap_labels(x))), sep = "_"))
i07 <- match(kid(g), kid(s07))
g$says_marriage <- as.integer(grepl("MARRIAGE", toupper(as.character(as_factor(s07$q07_08))[i07])))
g$has_reason    <- !is.na(as_factor(s07$q07_08)[i07])
sc <- if ("q07_18" %in% names(g)) g$q07_18 else s07$q07_18[i07]
g$schol <- as.integer(grepl("^YES", toupper(as.character(as_factor(sc))))); g$schol[is.na(sc)] <- NA
g9 <- g %>% filter(reached9 == 1)
mkdes <- function(d) svydesign(ids = ~psu_number, strata = ~province_num, weights = ~ind_wt, data = d, nest = TRUE)
des <- mkdes(g); des9 <- mkdes(g9)
ctrl <- function(d, prov) c(c("rural", "dalit", "minority", "janajati", "othcaste")[sapply(c("rural", "dalit", "minority", "janajati", "othcaste"), function(v) ok2(d, v))], "age", "age2", if (prov) "province")
co1 <- function(m, v) { co <- summary(m)$coefficients; list(est = 100 * co[v, 1], se = 100 * co[v, 2], p = co[v, 4], sig = co[v, 4] < ALPHA) }
fitp <- function(y, x, d, ds, prov) svyglm(as.formula(paste(y, "~", paste(c(x, ctrl(d, prov)), collapse = " + "))), design = ds)

# ---- 1. pathway numbers, one set per area -------------------------------------------
net1 <- function(where) {
  nat <- where == "Nepal"
  d <- if (nat) g else g[g$province == where, ]; d9 <- if (nat) g9 else g9[g9$province == where, ]
  ds <- if (nat) des else subset(des, province == where); ds9 <- if (nat) des9 else subset(des9, province == where)
  mA <- fitp("yA", c("married", "poor40"), d9, ds9, nat)
  list(where = where, poor = wm(d$poor40, d$ind_wt), married = wm(d$married, d$ind_wt), out8 = wm(d$yB, d$ind_wt), left9 = wm(d9$yA, d9$ind_wt),
       p_b = co1(fitp("yB", "poor40", d, ds, nat), "poor40"), p_m = co1(fitp("married", "poor40", d, ds, nat), "poor40"),
       m_a = co1(mA, "married"), p_a = co1(mA, "poor40"), pov_A_full = co1(fitp("yA", "poor40", d9, ds9, nat), "poor40"))
}
NET <- lapply(c("Nepal", PROV), net1); names(NET) <- c("Nepal", PROV)
ARW <- c(p_b = "Poor -> out of school by grade 8", p_m = "Poor -> married", m_a = "Married -> left after grade 9", p_a = "Poor -> left after grade 9 (net of marriage)")
netdf <- bind_rows(lapply(NET, function(v) bind_rows(lapply(names(ARW), function(k) tibble(where = v$where, arrow = ARW[k], pp = v[[k]]$est, se = v[[k]]$se, p = v[[k]]$p, drawn = v[[k]]$sig)))))
cat("\n===== Pathway diagrams: boxes (% of girls) =====\n")
show(bind_rows(lapply(NET, function(v) tibble(where = v$where, poor40 = round(v$poor), married = round(v$married), out_by_grade8 = round(v$out8), left_after_grade9 = round(v$left9)))))
cat("\n===== Pathway diagrams: arrows, percentage points (standard error); [ ] = not drawn, p >= 0.05 =====\n")
show(netdf %>% mutate(cell = ifelse(drawn, sprintf("%+.0f (%.1f)", pp, se), sprintf("[%+.0f (%.1f)]", pp, se))) %>% select(where, arrow, cell) %>% pivot_wider(names_from = arrow, values_from = cell))
write_csv(netdf, file.path(TAB, "dropout_networks.csv"))

draw_net <- function(v) {
  rr <- function(id, x0, x1, y0, y1, r = 0.28, n = 12) { a <- seq(0, pi / 2, length.out = n)
    tibble(id = id, x = c(x1 - r + r * cos(a), x0 + r - r * sin(a), x0 + r - r * cos(a), x1 - r + r * sin(a)),
           y = c(y1 - r + r * sin(a), y1 - r + r * cos(a), y0 + r - r * sin(a), y0 + r - r * cos(a))) }
  bz <- function(id, p0, p1, p2, p3, n = 60) { t <- seq(0, 1, length.out = n)
    tibble(id = id, x = (1 - t)^3 * p0[1] + 3 * (1 - t)^2 * t * p1[1] + 3 * (1 - t) * t^2 * p2[1] + t^3 * p3[1],
           y = (1 - t)^3 * p0[2] + 3 * (1 - t)^2 * t * p1[2] + 3 * (1 - t) * t^2 * p2[2] + t^3 * p3[2]) }
  B <- tribble(~id, ~x0, ~x1, ~y0, ~y1, ~fill, ~line, ~ink, ~title, ~txt,
    "P", 0.4,  5.0,  5.6, 8.2, "#EAF3FB", "#3F9AD6", "#0B3C73", "Poor household",              sprintf("%.0f%% of girls", v$poor),
    "M", 6.7,  11.3, 0.8, 3.4, "#FBEAF3", "#C9368A", "#8E1B5A", "Married",                     sprintf("%.0f%% of girls", v$married),
    "B", 13.6, 19.3, 5.6, 8.2, "#FDF3DC", "#E3A72B", "#6B4B00", "Out of school by grade 8",    sprintf("%.0f%% of girls", v$out8),
    "A", 13.6, 19.3, 0.8, 3.4, "#F6C445", "#D49A1E", "#3F2C00", "Left after reaching grade 9", sprintf("%.0f%% of girls who reached it", v$left9))
  boxes <- bind_rows(lapply(seq_len(nrow(B)), function(i) rr(B$id[i], B$x0[i], B$x1[i], B$y0[i], B$y1[i]))) %>% left_join(B[, c("id", "fill", "line")], by = "id")
  A <- list(p_b = bz("p_b", c(5.0, 6.9), c(8, 6.9), c(10.5, 6.9), c(13.45, 6.9)),
            p_m = bz("p_m", c(2.7, 5.6), c(2.7, 2.1), c(4.4, 2.1), c(6.55, 2.1)),
            m_a = bz("m_a", c(11.3, 2.1), c(12, 2.1), c(12.7, 2.1), c(13.45, 2.1)),
            p_a = bz("p_a", c(5.0, 6.2), c(9.8, 6.2), c(8.8, 3.0), c(13.45, 2.9)))
  keep <- names(A)[sapply(names(A), function(k) isTRUE(v[[k]]$sig) && v[[k]]$est > 0)]
  p <- ggplot()
  if (length(keep)) {
    mid <- function(k) if (k == "m_a") c(12.45, 1.35) else if (k == "p_a") as.numeric(A[[k]][27, c("x", "y")]) else as.numeric(A[[k]][30, c("x", "y")])
    labs <- bind_rows(lapply(keep, function(k) tibble(x = mid(k)[1], y = mid(k)[2], lab = sprintf("%+.0f pts", v[[k]]$est))))
    p <- p + geom_path(data = bind_rows(A[keep]), aes(x, y, group = id), colour = "#8C8C8C", linewidth = 1.1, arrow = arrow(length = unit(0.14, "inches"), type = "closed"))
  }
  p <- p + geom_polygon(data = boxes, aes(x, y, group = id, fill = fill, colour = line), linewidth = 0.9) +
    geom_text(data = B, aes(x0 + 0.35, y1 - 0.85, label = title, colour = ink), hjust = 0, fontface = "bold", size = 5.6) +
    geom_text(data = B, aes(x0 + 0.35, y0 + 0.8, label = txt, colour = ink), hjust = 0, size = 5.4)
  if (length(keep)) p <- p + geom_label(data = labs, aes(x, y, label = lab), colour = "#333333", fill = "white", fontface = "bold", size = 5.6, label.size = 0, label.padding = unit(0.3, "lines"))
  p + scale_fill_identity() + scale_colour_identity() + coord_cartesian(xlim = c(0, 19.7), ylim = c(0.4, 8.6), expand = FALSE) + theme_void()
}
for (k in names(NET)) ggsave(file.path(FIG, paste0("dropout_net_", k, ".png")), draw_net(NET[[k]]), width = 11.5, height = 4.9, dpi = 200, bg = "white")
cat("saved", length(NET), "pathway diagrams\n")

# ---- 2. summary table, with a test of each province against the rest of Nepal ---------
vs_rest <- function(d, ds, yv, p) { d$inprov <- as.integer(d$province == p); ds <- update(ds, inprov = as.integer(province == p))
  tryCatch(summary(svyglm(as.formula(paste(yv, "~ inprov")), design = ds))$coefficients["inprov", 4], error = function(e) NA_real_) }
ge <- g %>% filter(attend_any == 1, !is.na(schol)); dese <- mkdes(ge)    # enrolled
G <- c("Girls leaving school", "Girls' situation")
cols <- tribble(~key, ~group, ~label,
  "left_B", G[1], "Out of school with\ngrade 8 or below", "left_A", G[1], "Left after\nreaching grade 9",
  "married", G[2], "Married", "poor", G[2], "In the poorest\n40% of households", "schol", G[2], "Has a scholarship\n(enrolled girls)")
share <- function(key, d, ds, yv) bind_rows(lapply(c(PROV, "Nepal"), function(p) { dd <- if (p == "Nepal") d else d[d$province == p, ]
  tibble(province = p, key = key, val = wm(dd[[yv]], dd$ind_wt), n = nrow(dd), p_vs_rest = if (p == "Nepal") NA_real_ else vs_rest(d, ds, yv, p), clear = TRUE) }))
TB <- bind_rows(share("left_B", g, des, "yB"), share("left_A", g9, des9, "yA"), share("married", g, des, "married"),
                share("poor", g, des, "poor40"), share("schol", ge, dese, "schol")) %>%
  mutate(differs = !is.na(p_vs_rest) & p_vs_rest < ALPHA, lab = sprintf("%.0f%%", val))
cat("\n===== Summary table (* = different from the rest of Nepal, p < 0.05; n = girls behind each cell) =====\n")
show(TB %>% mutate(cell = paste0(lab, ifelse(differs, "*", ""))) %>% select(province, key, cell) %>% pivot_wider(names_from = key, values_from = cell))
show(TB %>% select(province, key, n) %>% pivot_wider(names_from = key, values_from = n))
write_csv(TB, file.path(TAB, "dropout_summary_table.csv"))
d <- TB %>% left_join(cols, by = "key") %>% group_by(key) %>%
  mutate(shade = { v <- val[province != "Nepal"]; s <- pmin(pmax((val - min(v)) / (max(v) - min(v)), 0), 1); if (key[1] == "schol") 1 - s else s }) %>% ungroup() %>%
  mutate(shade = ifelse(province == "Nepal", NA, shade), province = factor(province, rev(c(PROV, "Nepal"))), label = factor(label, cols$label), group = factor(group, G))
p <- ggplot(d, aes(label, province)) + geom_tile(aes(fill = shade), colour = "white", linewidth = 1.5) +
  geom_text(aes(label = lab, fontface = ifelse(differs, "bold", "plain")), size = 5, colour = "#14213D") +
  facet_grid(. ~ group, scales = "free_x", space = "free_x") + scale_x_discrete(position = "top") +
  scale_fill_gradient(low = "#FBF3EA", high = "#E8875A", na.value = "#E9EEF6", guide = "none") + labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 13) + theme(panel.grid = element_blank(), strip.placement = "outside", strip.text = element_text(face = "bold", size = 14, colour = "#00377C"),
    axis.text.x = element_text(size = 11.5, colour = "#333333", lineheight = 0.9), axis.text.y = element_text(size = 13, colour = "#14213D"), panel.spacing.x = unit(16, "pt"))
ggsave(file.path(FIG, "dropout_summary_table.png"), p, width = 11, height = 5.2, dpi = 220, bg = "white")
cat("saved dropout_summary_table\n")

# ---- 3. who leaves school after reaching grade 9: girls and boys, by group --------------
yy <- df_b %>%
  filter(!is.na(female), !is.na(ind_wt), !is.na(province_lbl), !is.na(attend_any), completed_secondary == 1) %>%
  mutate(sex = ifelse(female == 1, "Girls", "Boys"), married = as.integer(currently_married == 1), poor40 = as.integer(quintile_n <= 2),
         dalit = as.integer(as.character(caste_broad) == "Dalit"),
         left = as.integer(attend_any == 0 & as.character(edu_cat) == "Secondary")) %>%
  filter(!is.na(married), !is.na(poor40), !is.na(rural), !is.na(caste_broad))
GRP <- tribble(~var, ~group, ~yes, ~no,
  "married", "Marriage", "Married", "Not\nmarried", "poor40", "Household wealth", "Poorest\n40%", "Other\nhouseholds",
  "rural", "Where they live", "Rural", "Urban", "dalit", "Caste", "Dalit", "Other\ngroups")
SX <- bind_rows(lapply(c("Girls", "Boys"), function(sx) { d <- yy[yy$sex == sx, ]; ds <- mkdes(d)
  bind_rows(tibble(sex = sx, group = " ", level = "All", pct = wm(d$left, d$ind_wt), n = nrow(d), p_diff = NA_real_),
    bind_rows(lapply(seq_len(nrow(GRP)), function(i) { v <- GRP$var[i]
      pd <- tryCatch(summary(svyglm(as.formula(paste("left ~", v)), design = ds))$coefficients[v, 4], error = function(e) NA_real_)
      tibble(sex = sx, group = GRP$group[i], level = c(GRP$yes[i], GRP$no[i]), pct = c(wm(d$left[d[[v]] == 1], d$ind_wt[d[[v]] == 1]), wm(d$left[d[[v]] == 0], d$ind_wt[d[[v]] == 0])),
             n = c(sum(d[[v]] == 1), sum(d[[v]] == 0)), p_diff = pd) }))) }))
cat("\n===== Left school after reaching grade 9, before completing grade 12 (% of each group; n in brackets; * = the two groups differ, p < 0.05) =====\n")
show(SX %>% mutate(level = gsub("\n", " ", level), cell = sprintf("%.0f%% (%d)%s", pct, n, ifelse(!is.na(p_diff) & p_diff < ALPHA, "*", ""))) %>% select(sex, level, cell) %>% pivot_wider(names_from = level, values_from = cell))
write_csv(SX, file.path(TAB, "dropout_by_sex_group.csv"))
LV <- c("All", as.vector(rbind(GRP$yes, GRP$no)))
dsx <- SX %>% mutate(level = factor(level, LV), group = factor(group, c(" ", GRP$group)), sex = factor(sex, c("Boys", "Girls")),
                     differs = !is.na(p_diff) & p_diff < ALPHA, lab = ifelse(n < 25, "n/a", sprintf("%.0f%%", pct)), shade = ifelse(n < 25, NA, pmin(pct, 80) / 80))
p <- ggplot(dsx, aes(level, sex)) + geom_tile(aes(fill = shade), colour = "white", linewidth = 2) +
  geom_text(aes(label = lab, fontface = ifelse(differs, "bold", "plain")), size = 7, colour = "#14213D") +
  facet_grid(. ~ group, scales = "free_x", space = "free_x") + scale_x_discrete(position = "top") +
  scale_fill_gradient(low = "#FBF3EA", high = "#E8875A", na.value = "#E9EEF6", guide = "none") + labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 14) + theme(panel.grid = element_blank(), strip.placement = "outside", strip.text = element_text(face = "bold", size = 15, colour = "#00377C"),
    axis.text.x = element_text(size = 12.5, colour = "#333333", lineheight = 0.9), axis.text.y = element_text(size = 16, face = "bold", colour = "#14213D"), panel.spacing.x = unit(16, "pt"))
ggsave(file.path(FIG, "dropout_by_sex_group.png"), p, width = 12, height = 3.7, dpi = 220, bg = "white")
cat("saved dropout_by_sex_group\n")
cat("Done.\n")
