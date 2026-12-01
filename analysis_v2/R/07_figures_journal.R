# analysis_v2 — step 7: journal figures (Health Policy and Planning style) and the CSV files
# behind them. Reads only what steps 1-6 wrote (results_v2/*.csv and, for balance and common
# support, the first imputed data set and its weights in analysis_v2/data/, which are local).
#
# Style: sober, greyscale, Arial, 7-8 pt text at final size; widths of 84 mm (one column) or
# 174 mm (two columns); exported as vector PDF, TIFF 1200 dpi (LZW; HPP minimum for line drawings, author
# guidelines 2026) and PNG 300 dpi (for the
# Word manuscript). Output folder: analysis_v2/figures/journal/.
#
#   fig_flow          STROBE flow diagram from results_v2/flow.csv (imputation step, sensitivity samples)
#   fig_forest        forest plot: RR and RD, neonatal and 12 months, primary and sensitivity analyses
#   fig_cumrisk       cumulative risk by month (A), RR (B) and RD (C), primary analysis
#   fig_love          covariate balance (absolute SMD and KS), first imputed data set
#   fig_support       propensity score distributions before and after weighting
#   fig_ecdf          weighted eCDF of maternal age and household wealth before and after weighting
#
# CSV written to results_v2/: forest_effects.csv, events_by_group.csv, balance_mi1.csv,
# positivity_balance.csv.

source(here::here("analysis_v2", "R", "00_setup.R"))
suppressPackageStartupMessages({
  library(ggplot2); library(patchwork); library(WeightIt); library(cobalt); library(ragg)
  library(DiagrammeR); library(DiagrammeRsvg); library(rsvg)
})
pdf(NULL)

JDIR <- file.path(FIG_DIR, "journal"); dir.create(JDIR, showWarnings = FALSE)
FONT <- "Arial"
BASE <- 7.5          # pt at final size
GREY <- "grey45"

theme_hpp <- function(base = BASE) {
  theme_classic(base_size = base, base_family = FONT) +
    theme(axis.line = element_line(linewidth = 0.3), axis.ticks = element_line(linewidth = 0.3),
          axis.text = element_text(colour = "black", size = base),
          axis.title = element_text(size = base),
          strip.background = element_blank(), strip.text = element_text(face = "bold", size = base),
          legend.key.size = unit(3, "mm"), legend.text = element_text(size = base),
          legend.title = element_blank(), plot.tag = element_text(face = "bold", size = base + 1),
          plot.margin = margin(2, 2, 2, 2, "mm"))
}

save_journal <- function(p, name, w_mm, h_mm) {
  message(format(Sys.time(), "%H:%M:%S"), " ", name)
  f <- file.path(JDIR, name)
  ggsave(paste0(f, ".pdf"), p, width = w_mm, height = h_mm, units = "mm", device = cairo_pdf)
  ggsave(paste0(f, ".tiff"), p, width = w_mm, height = h_mm, units = "mm", dpi = 1200,
         device = ragg::agg_tiff, compression = "lzw", bg = "white")
  ggsave(paste0(f, ".png"), p, width = w_mm, height = h_mm, units = "mm", dpi = 300,
         device = ragg::agg_png, bg = "white")
}

fmt_n <- function(x) format(x, big.mark = ",", trim = TRUE)
f2 <- function(x, k = 2) formatC(x, format = "f", digits = k)

# ---- Data ------------------------------------------------------------------------------
mi <- read_csv(file.path(RES_DIR, "effects_v2_mi.csv"), show_col_types = FALSE)
cc <- read_csv(file.path(RES_DIR, "effects_v2_full.csv"), show_col_types = FALSE)
du <- read_csv(file.path(RES_DIR, "effects_v2_mi_preDU.csv"), show_col_types = FALSE)
du_info <- read_csv(file.path(RES_DIR, "sensitivity_preDU_info.csv"), show_col_types = FALSE)
mi_info <- read_csv(file.path(RES_DIR, "mi_info.csv"), show_col_types = FALSE)
flow <- read_csv(file.path(RES_DIR, "flow.csv"), show_col_types = FALSE) %>%
  filter(version == "v2", year == "Total") %>% arrange(step_no)

d_mi1 <- readRDS(file.path(DATA_DIR, "analytic_v2_mi1.rds"))   # primary sample, imputation 1
d_cc <- readRDS(file.path(DATA_DIR, "analytic_v2.rds"))        # complete cases
W <- readRDS(file.path(DATA_DIR, "weightit_v2_mi1.rds"))
W_cc <- readRDS(file.path(DATA_DIR, "weightit_v2.rds"))
stopifnot(nrow(d_mi1) == mi_info$n, length(W$weights) == nrow(d_mi1))

# ---- Events by group (counts are the same in every imputation) ----------------------------
ev <- function(d, label) {
  d12 <- with(d, dead == 1 & !is.na(age_death_m) & age_death_m <= 11)
  neo <- with(d, dead == 1 & !is.na(age_death_m) & age_death_m == 0)
  tibble(analysis = label, n = nrow(d), n_none = sum(d$tto == 0), n_sis = sum(d$tto == 1),
         neo_none = sum(neo & d$tto == 0), neo_sis = sum(neo & d$tto == 1),
         d12_none = sum(d12 & d$tto == 0), d12_sis = sum(d12 & d$tto == 1))
}
events <- bind_rows(
  ev(d_mi1, "primary"), ev(d_cc, "complete_cases"),
  tibble(analysis = "pre_du", n = du_info$n, n_none = du_info$n_none, n_sis = du_info$n_sis,
         neo_none = du_info$neo_none, neo_sis = du_info$neo_sis,
         d12_none = du_info$d12_none, d12_sis = du_info$d12_sis))
write_csv(events, file.path(RES_DIR, "events_by_group.csv"))

# ---- Positivity and balance (primary: first imputed data set; complete cases for reference) ----
bal_one <- function(Wx) {
  b <- bal.tab(Wx, stats = c("mean.diffs", "ks.statistics"), binary = "std", un = TRUE)$Balance
  b <- b[rownames(b) != "prop.score", ]
  tibble(term = rownames(b), type = b$Type, smd_un = b$Diff.Un, smd_w = b$Diff.Adj,
         ks_un = b$KS.Un, ks_w = b$KS.Adj)
}
ess <- function(w) sum(w)^2 / sum(w^2)
pos_one <- function(Wx, d, label) {
  b <- bal_one(Wx); w0 <- Wx$weights[d$tto == 0]
  tibble(analysis = label, n_none = sum(d$tto == 0), max_att_weight = max(w0),
         ess_none = ess((d$wt_v005 * Wx$weights)[d$tto == 0]),
         ps_min_sis = min(Wx$ps[d$tto == 1]), ps_max_sis = max(Wx$ps[d$tto == 1]),
         ps_min_none = min(Wx$ps[d$tto == 0]), ps_max_none = max(Wx$ps[d$tto == 0]),
         n_terms = nrow(b), n_smd_un_gt010 = sum(abs(b$smd_un) > 0.10),
         max_abs_smd_w = max(abs(b$smd_w)), max_ks_w = max(b$ks_w))
}
write_csv(bind_rows(pos_one(W, d_mi1, "primary_imputation1"), pos_one(W_cc, d_cc, "complete_cases")),
          file.path(RES_DIR, "positivity_balance.csv"))

region_lab <- function(x) tools::toTitleCase(tolower(x))
bal <- bal_one(W) %>% mutate(
  group = case_when(term == "age" ~ "Mother", term == "working" ~ "Mother",
                    term == "wealth_rank" ~ "Household", term == "urban" ~ "Household",
                    term %in% c("multiple", "male") ~ "Child",
                    grepl("^educ_", term) ~ "Education", grepl("^tongue_", term) ~ "Mother tongue",
                    grepl("^marital_", term) ~ "Marital status", grepl("^parity_cat_", term) ~ "Birth order",
                    grepl("^year_", term) ~ "Survey year", grepl("^region_", term) ~ "Department"),
  label = case_when(term == "age" ~ "Age (years)", term == "working" ~ "Worked in last 12 months",
                    term == "wealth_rank" ~ "Wealth (within-round percentile)",
                    term == "urban" ~ "Urban residence", term == "multiple" ~ "Multiple birth",
                    term == "male" ~ "Male",
                    grepl("^educ_", term) ~ sub("^educ_", "", term),
                    grepl("^tongue_", term) ~ sub("Aymara/other native", "Aymara or other native", sub("^tongue_", "", term)),
                    grepl("^marital_", term) ~ sub("in union", "married or cohabiting", sub("^marital_", "", term)),
                    grepl("^parity_cat_", term) ~ sub("4\\+", "4 or more", sub("^parity_cat_", "", term)),
                    grepl("^year_", term) ~ sub("^year_", "", term),
                    grepl("^region_", term) ~ region_lab(sub("^region_", "", term))))
stopifnot(!anyNA(bal$group), !anyNA(bal$label))
write_csv(bal %>% select(group, label, term, type, smd_un, smd_w, ks_un, ks_w),
          file.path(RES_DIR, "balance_mi1.csv"))

# ---- Forest plot -------------------------------------------------------------------------
an_lab <- c(primary = sprintf("Primary (multiple imputation), n = %s", fmt_n(events$n[1])),
            complete_cases = sprintf("Complete cases, n = %s", fmt_n(events$n[2])),
            pre_du = sprintf("Before Decree 017-2019, n = %s", fmt_n(events$n[3])))
pick <- function(x, a, m) x %>% filter(time == m) %>%
  transmute(analysis = a, month = m, risk_none = 1000 * risk0, risk_sis = 1000 * risk1,
            rr, rr_lo, rr_hi, rd = 1000 * rd, rd_lo = 1000 * rd_lo, rd_hi = 1000 * rd_hi)
fo <- bind_rows(lapply(c(1, 12), function(m)
  bind_rows(pick(mi, "primary", m), pick(cc, "complete_cases", m), pick(du, "pre_du", m)))) %>%
  left_join(events, by = "analysis") %>%
  mutate(outcome = if_else(month == 1, "Neonatal mortality (first month)", "Mortality by 12 months"),
         deaths_none = if_else(month == 1, neo_none, d12_none),
         deaths_sis = if_else(month == 1, neo_sis, d12_sis),
         analysis_label = an_lab[analysis])
write_csv(fo %>% select(outcome, month, analysis, analysis_label, n, n_none, n_sis, deaths_none, deaths_sis,
                        risk_none, risk_sis, rr, rr_lo, rr_hi, rd, rd_lo, rd_hi),
          file.path(RES_DIR, "forest_effects.csv"))

# rows: outcome header, then the three analyses; y runs downwards
lay <- fo %>% arrange(desc(month == 1), match(analysis, names(an_lab))) %>%
  mutate(y = c(2:4, 7:9), primary = analysis == "primary")
heads <- tibble(y = c(1, 6), txt = c("Neonatal mortality (first month)", "Mortality by 12 months"))
YL <- c(9.6, 0.2)
ys <- scale_y_reverse(limits = c(YL[1], YL[2]), expand = c(0, 0))
col_theme <- theme_void(base_size = BASE, base_family = FONT) +
  theme(plot.title = element_text(size = BASE, face = "bold", hjust = 0, margin = margin(b = 2)),
        plot.margin = margin(1, 1, 1, 1, "mm"))
txt_col <- function(lbl, title, hjust = 0, x = 0) {
  ggplot(lay, aes(x = x, y = y)) +
    geom_text(aes(label = lbl, fontface = if_else(primary, "bold", "plain")), hjust = hjust,
              size = BASE / .pt, family = FONT) +
    scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + ys +
    labs(title = title) + coord_cartesian(clip = "off") + col_theme + theme(plot.title = element_text(hjust = hjust))
}
p_lab <- ggplot() +
  geom_text(data = heads, aes(x = 0, y = y, label = txt), hjust = 0, fontface = "bold",
            size = BASE / .pt, family = FONT) +
  geom_text(data = lay, aes(x = 0.04, y = y, label = sub(", n = ", "\nn = ", analysis_label, fixed = TRUE)),
            hjust = 0, lineheight = 0.9, size = BASE / .pt, family = FONT) +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + ys + labs(title = "Analysis") +
  coord_cartesian(clip = "off") + col_theme
p_dth <- txt_col(sprintf("%d / %s", lay$deaths_none, fmt_n(lay$n_none)), "Deaths / n,\nuninsured", hjust = 0.5, x = 0.5)
p_risk <- txt_col(sprintf("%s vs %s", f2(lay$risk_sis, 1), f2(lay$risk_none, 1)), "Risk per 1000,\nSIS vs uninsured", hjust = 0.5, x = 0.5)
whisk <- function(est, lo, hi, null, log = FALSE, xlab, breaks, lims) {
  p <- ggplot(lay, aes(y = y)) +
    geom_vline(xintercept = null, linewidth = 0.3, linetype = "dashed", colour = GREY) +
    geom_errorbarh(aes(xmin = .data[[lo]], xmax = .data[[hi]]), height = 0.25, linewidth = 0.35) +
    geom_point(aes(x = .data[[est]], shape = primary), size = 1.8, fill = "black", stroke = 0.4) +
    scale_shape_manual(values = c(`TRUE` = 15, `FALSE` = 21), guide = "none") + ys +
    labs(x = xlab, y = NULL, title = " ") + theme_hpp() +
    theme(axis.line.y = element_blank(), axis.ticks.y = element_blank(), axis.text.y = element_blank(),
          plot.title = element_text(size = BASE), plot.margin = margin(1, 2, 1, 2, "mm"))
  if (log) p + scale_x_log10(breaks = breaks, labels = breaks, limits = lims) +
    annotation_logticks(sides = "b", linewidth = 0.2, short = unit(0.5, "mm"), mid = unit(0.8, "mm"), long = unit(1, "mm"))
  else p + scale_x_continuous(breaks = breaks, limits = lims)
}
stopifnot(min(lay$rr_lo) > 0.2, max(lay$rr_hi) < 8, min(lay$rd_lo) > -30, max(lay$rd_hi) < 30)
p_rr <- whisk("rr", "rr_lo", "rr_hi", 1, TRUE, "Risk ratio (log scale)", c(0.25, 1, 4), c(0.2, 8))
p_rd <- whisk("rd", "rd_lo", "rd_hi", 0, FALSE, "Risk difference per 1000", seq(-30, 30, 15), c(-30, 30))
p_rrt <- txt_col(sprintf("%s (%s to %s)", f2(lay$rr), f2(lay$rr_lo), f2(lay$rr_hi)), "RR (95% CI)", hjust = 0.5, x = 0.5)
p_rdt <- txt_col(sprintf("%s (%s to %s)", f2(lay$rd, 1), f2(lay$rd_lo, 1), f2(lay$rd_hi, 1)), "RD per 1000 (95% CI)", hjust = 0.5, x = 0.5)
p_forest <- p_lab + p_dth + p_risk + p_rr + p_rrt + p_rd + p_rdt +
  plot_layout(nrow = 1, widths = c(3.0, 1.2, 1.5, 1.8, 1.8, 1.8, 1.9))
save_journal(p_forest, "fig_forest", 180, 78)

# ---- Cumulative risk, RR and RD by month (primary analysis) -----------------------------
cr <- bind_rows(tibble(time = 0, risk0 = 0, risk0_lo = 0, risk0_hi = 0, risk1 = 0, risk1_lo = 0, risk1_hi = 0),
                mi %>% select(time, risk0, risk0_lo, risk0_hi, risk1, risk1_lo, risk1_hi))
arm_lab <- c("SIS only (observed)", "Uninsured (counterfactual)")
crl <- bind_rows(
  cr %>% transmute(time, arm = arm_lab[1], est = 1000 * risk1, lo = 1000 * risk1_lo, hi = 1000 * risk1_hi),
  cr %>% transmute(time, arm = arm_lab[2], est = 1000 * risk0, lo = 1000 * risk0_lo, hi = 1000 * risk0_hi)) %>%
  mutate(arm = factor(arm, arm_lab))
# step ribbons: duplicate each month so that the band is flat within the month
step_rib <- function(x) x %>% group_by(arm) %>% arrange(time, .by_group = TRUE) %>%
  reframe(time = c(rbind(time, lead(time, default = 12))), lo = rep(lo, each = 2), hi = rep(hi, each = 2))
p_a <- ggplot(crl, aes(time, est)) +
  geom_ribbon(data = step_rib(crl), aes(x = time, ymin = lo, ymax = hi, fill = arm), inherit.aes = FALSE, alpha = 0.35) +
  geom_step(aes(linetype = arm), linewidth = 0.45) +
  scale_fill_manual(values = c("grey35", "grey75")) + scale_linetype_manual(values = c("solid", "22")) +
  scale_x_continuous(breaks = seq(0, 12, 2), expand = c(0, 0)) + scale_y_continuous(expand = expansion(c(0, 0.05))) +
  labs(x = "Age (months)", y = "Cumulative mortality per 1000") + theme_hpp() +
  theme(legend.position = c(0.02, 0.98), legend.justification = c(0, 1))
eff <- mi %>% transmute(time, rr, rr_lo, rr_hi, rd = 1000 * rd, rd_lo = 1000 * rd_lo, rd_hi = 1000 * rd_hi)
band <- function(e, lo, hi, null, ylab, log = FALSE) {
  p <- ggplot(eff, aes(time)) +
    geom_hline(yintercept = null, linetype = "dashed", linewidth = 0.3, colour = GREY) +
    geom_ribbon(aes(ymin = .data[[lo]], ymax = .data[[hi]]), fill = "grey80") +
    geom_line(aes(y = .data[[e]]), linewidth = 0.45) + geom_point(aes(y = .data[[e]]), size = 0.8) +
    scale_x_continuous(breaks = seq(1, 12, 1)) + labs(x = "Age (months)", y = ylab) + theme_hpp()
  if (log) p + scale_y_log10(breaks = c(0.25, 0.5, 1, 2), labels = c(0.25, 0.5, 1, 2)) else p
}
p_b <- band("rr", "rr_lo", "rr_hi", 1, "Risk ratio (log scale)", TRUE)
p_c <- band("rd", "rd_lo", "rd_hi", 0, "Risk difference per 1000")
p_cum <- p_a / (p_b | p_c) + plot_annotation(tag_levels = "A") + plot_layout(heights = c(1.1, 1))
save_journal(p_cum, "fig_cumrisk", 174, 130)

# ---- Love plot ---------------------------------------------------------------------------
gorder <- c("Mother", "Education", "Mother tongue", "Marital status", "Household", "Child", "Birth order",
            "Survey year", "Department")
bl <- bal %>% mutate(group = factor(group, gorder)) %>% group_by(group) %>%
  arrange(abs(smd_un), .by_group = TRUE) %>% ungroup() %>% mutate(label = factor(term, term, label)) %>%
  select(group, label, smd_un, smd_w, ks_un, ks_w) %>%
  pivot_longer(c(smd_un, smd_w, ks_un, ks_w), names_to = c("stat", "sample"), names_sep = "_") %>%
  mutate(value = abs(value),
         stat = factor(stat, c("smd", "ks"), c("Absolute standardized mean difference", "Kolmogorov–Smirnov statistic")),
         sample = factor(sample, c("un", "w"), c("Unweighted", "Weighted (ATT × survey weights)")))
p_love <- ggplot(bl, aes(value, label)) +
  geom_vline(xintercept = 0.1, linetype = "dashed", linewidth = 0.3, colour = GREY) +
  geom_line(aes(group = label), colour = "grey80", linewidth = 0.3) +
  geom_point(aes(shape = sample, fill = sample), size = 1.3, stroke = 0.35) +
  scale_shape_manual(values = c(21, 16)) + scale_fill_manual(values = c("white", "black")) +
  facet_grid(group ~ stat, scales = "free", space = "free_y", switch = "y") +
  scale_x_continuous(expand = expansion(c(0.01, 0.05))) +
  labs(x = NULL, y = NULL) + theme_hpp(7) +
  theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold"),
        panel.spacing.y = unit(1, "mm"), legend.position = "bottom",
        panel.grid.major.y = element_line(colour = "grey93", linewidth = 0.2))
save_journal(p_love, "fig_love", 174, 215)

# ---- Common support ----------------------------------------------------------------------
sw <- W$s.weights
tr <- as.numeric(W$treat)
cs <- bind_rows(tibble(ps = W$ps, tto = tr, w = sw, sample = "Unweighted"),
                tibble(ps = W$ps, tto = tr, w = sw * W$weights, sample = "Weighted (ATT × survey weights)")) %>%
  mutate(bin = cut(ps, seq(0, 1, 0.025), include.lowest = TRUE), mid = (as.numeric(bin) - 0.5) * 0.025) %>%
  group_by(sample, tto) %>% mutate(p = w / sum(w)) %>% group_by(sample, tto, mid) %>%
  summarise(p = sum(p), .groups = "drop") %>%
  mutate(group = factor(tto, 1:0, c("SIS only", "Uninsured")), p = if_else(tto == 1, p, -p))
p_cs <- ggplot(cs, aes(mid, p, fill = group)) +
  geom_col(width = 0.025, colour = "white", linewidth = 0.1) + geom_hline(yintercept = 0, linewidth = 0.3) +
  facet_wrap(~sample, nrow = 1) + scale_fill_manual(values = c("grey25", "grey65")) +
  scale_y_continuous(labels = function(x) f2(abs(x))) + scale_x_continuous(limits = c(0, 1)) +
  labs(x = "Propensity score (probability of SIS-only affiliation)", y = "Proportion of group") +
  theme_hpp() + theme(legend.position = "bottom")
save_journal(p_cs, "fig_support", 174, 75)

# ---- Weighted eCDF of maternal age and household wealth ----------------------------------
wecdf <- function(x, w) { o <- order(x); tibble(x = x[o], F = cumsum(w[o]) / sum(w)) }
ec <- bind_rows(lapply(c("age", "wealth_rank"), function(v) bind_rows(lapply(c("Unweighted", "Weighted (ATT × survey weights)"), function(s) {
  ww <- if (s == "Unweighted") sw else sw * W$weights
  bind_rows(lapply(0:1, function(g) wecdf(d_mi1[[v]][d_mi1$tto == g], ww[d_mi1$tto == g]) %>%
                     mutate(group = c("Uninsured", "SIS only")[g + 1]))) %>% mutate(sample = s, var = v)
}))))
ec <- ec %>% mutate(var = factor(var, c("age", "wealth_rank"), c("Maternal age (years)", "Household wealth (within-round percentile)")),
                    group = factor(group, c("SIS only", "Uninsured")))
p_ec <- ggplot(ec, aes(x, F, linetype = group, colour = group)) + geom_step(linewidth = 0.4) +
  facet_grid(sample ~ var, scales = "free_x") +
  scale_colour_manual(values = c("black", "grey50")) + scale_linetype_manual(values = c("solid", "22")) +
  labs(x = NULL, y = "Cumulative proportion") + theme_hpp() + theme(legend.position = "bottom")
save_journal(p_ec, "fig_ecdf", 174, 110)

# ---- Flow diagram (STROBE) ---------------------------------------------------------------
n_at <- function(k) flow$n[flow$step_no == k]
n_imp <- mi_info$n_incomplete
stopifnot(n_at(4) == n_at(3), n_at(8) == n_at(7), n_at(9) == n_at(7), n_at(10) == n_at(7))
box <- function(id, txt, fill = "white") sprintf('%s [label = "%s", fillcolor = "%s"]', id, txt, fill)
gv <- paste(
  "digraph flow { graph [rankdir = TB, nodesep = 0.3, ranksep = 0.22, fontname = Arial, splines = ortho]",
  "node [shape = box, style = filled, fontname = Arial, fontsize = 9, width = 3.3, margin = \"0.12,0.06\", penwidth = 0.8]",
  "edge [arrowsize = 0.6, penwidth = 0.8]",
  box("a", sprintf("Births in the 5 years before the interview,\\nENDES 2016–2022\\nn = %s", fmt_n(n_at(1)))),
  box("b", sprintf("Last live birth of each woman\\nn = %s", fmt_n(n_at(2)))),
  box("c", sprintf("Last live birth aged 12 months or less\\nat the interview (mother–child dyads)\\nn = %s", fmt_n(n_at(3)))),
  box("d", sprintf("Eligible dyads, mother with SIS only\\nor no health insurance\\nn = %s", fmt_n(n_at(7)))),
  box("e", sprintf("Analytic sample (primary analysis)\\nn = %s: SIS only %s; uninsured %s\\nMother tongue or employment missing\\n(2020–2021 telephone questionnaire),\\nmultiply imputed: n = %s",
                   fmt_n(n_at(10)), fmt_n(events$n_sis[1]), fmt_n(events$n_none[1]), fmt_n(n_imp))),
  box("x1", sprintf("Not the last birth: n = %s", fmt_n(n_at(1) - n_at(2))), "#EEEEEE"),
  box("x2", sprintf("Older than 12 months at the interview: n = %s", fmt_n(n_at(2) - n_at(3))), "#EEEEEE"),
  box("x3", sprintf("Excluded: n = %s\\l  Mother aged 12–14 years: %s\\l  Foreign mother tongue: %s\\l  Other or missing insurance: %s\\l",
                    fmt_n(n_at(3) - n_at(7)), fmt_n(n_at(4) - n_at(5)), fmt_n(n_at(5) - n_at(6)), fmt_n(n_at(6) - n_at(7))), "#EEEEEE"),
  box("s1", sprintf("Sensitivity analysis:\\ncomplete cases\\nn = %s", fmt_n(n_at(11))), "white"),
  box("s2", sprintf("Sensitivity analysis: interviews\\nbefore Emergency Decree 017-2019\\n(up to October 2019), n = %s", fmt_n(du_info$n)), "white"),
  "x1 [width = 2.6] x2 [width = 2.6] x3 [width = 2.6] s1 [width = 1.9, style = \"filled,dashed\"] s2 [width = 2.6, style = \"filled,dashed\"]",
  "a -> b -> c -> d -> e",
  "a -> x1 b -> x2 c -> x3",
  "e -> s1 [style = dashed] e -> s2 [style = dashed]",
  "{rank = same; a; x1} {rank = same; b; x2} {rank = same; c; x3} {rank = same; s1; s2}",
  "}", sep = "\n")
writeLines(gv, file.path(JDIR, "fig_flow.gv"))
svg <- export_svg(grViz(gv))
rsvg_pdf(charToRaw(svg), file.path(JDIR, "fig_flow.pdf"))
rsvg_png(charToRaw(svg), file.path(JDIR, "fig_flow.png"), width = 2100)    # ~300 dpi at 174 mm
png_hi <- tempfile(fileext = ".png"); rsvg_png(charToRaw(svg), png_hi, width = 8220)  # 1200 dpi at 174 mm
img <- png::readPNG(png_hi)
ragg::agg_tiff(file.path(JDIR, "fig_flow.tiff"), width = dim(img)[2], height = dim(img)[1], res = 1200,
               compression = "lzw", background = "white")
grid::grid.raster(img); invisible(dev.off())
message("Journal figures written to ", JDIR)
