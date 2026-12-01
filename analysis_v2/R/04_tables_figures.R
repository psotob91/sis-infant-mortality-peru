# analysis_v2 — step 4: tables (CSV in results_v2/, same layout as results/ so that the
# manuscript reader works unchanged) and figures in English (R1-10: "Risk ratio", not
# "Hazard ratio"), plus the STROBE flow diagram (F2-05).
#
# Formats copied from v1 (results/*.csv):
#   risks per 1000 with 2 decimals; RR "0.724 (0.202 a 1.681)" with 3 decimals; RD per 1000
#   "-0.33 (-2.52 a 0.33)" with 2 decimals; Table 1 categorical "n_unweighted (weighted %)",
#   continuous "weighted mean ± weighted SD"; group headers "<label>\nn = N (P%)".

source(here::here("analysis_v2", "R", "00_setup.R"))
suppressPackageStartupMessages({
  library(survey); library(ggplot2); library(patchwork); library(WeightIt); library(cobalt)
  library(DiagrammeR); library(DiagrammeRsvg); library(rsvg)
})
pdf(NULL)   # cobalt draws on the default device; avoid a stray Rplots.pdf

# Primary analysis = multiple imputation (investigator's chat decision 10): effects from
# effects_v2_mi.csv (Rubin's rules, bootstrap variance within each imputation); Table 1 describes
# the whole analytic sample with missing values shown; balance and common-support figures use the
# first imputed data set. The complete-case estimates (effects_v2_full.csv) are a sensitivity
# analysis (table S2).
d <- readRDS(file.path(DATA_DIR, "sample_v2_before_cc.rds")) %>% mutate(year = factor(year))
W <- readRDS(file.path(DATA_DIR, "weightit_v2_mi1.rds"))
d_imp1 <- readRDS(file.path(DATA_DIR, "analytic_v2_mi1.rds"))
res <- read_csv(file.path(RES_DIR, "effects_v2_mi.csv"), show_col_types = FALSE)
res_cc <- read_csv(file.path(RES_DIR, "effects_v2_full.csv"), show_col_types = FALSE)
flow <- read_csv(file.path(RES_DIR, "flow.csv"), show_col_types = FALSE)

r2 <- function(x, k = 2) formatC(round(x, k), format = "f", digits = k)
ci_txt <- function(e, lo, hi, k) paste0(round(e, k), " (", round(lo, k), " a ", round(hi, k), ")")

# ---- Table S1 and Table 2 (effects) ------------------------------------------------------
s1 <- res %>% transmute(
  `Tiempo (meses)` = as.character(time),
  `Riesgo (Tto = 0) (por 1000 nacidos vivos)` = r2(1000 * risk0),
  `Riesgo (Tto = 1) (por 1000 nacidos vivos)` = r2(1000 * risk1),
  `RR (IC95%)` = ci_txt(rr, rr_lo, rr_hi, 3),
  `DR (IC95%) (por 1000 nacidos vivos)` = ci_txt(1000 * rd, 1000 * rd_lo, 1000 * rd_hi, 2))
s1 <- bind_rows(tibble(`Tiempo (meses)` = "0", `Riesgo (Tto = 0) (por 1000 nacidos vivos)` = "0.00",
                       `Riesgo (Tto = 1) (por 1000 nacidos vivos)` = "0.00", `RR (IC95%)` = "1 (1 a 1)",
                       `DR (IC95%) (por 1000 nacidos vivos)` = "0 (0 a 0)"), s1)
write.csv(s1, file.path(RES_DIR, "tableS1_effects.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")

t2_block <- function(m, title) {
  r <- res[res$time == m, ]
  tibble(Desenlaces = c(title, "Ningún seguro", "Solo SIS"),
         `Riesgo estimado por 1000` = c(NA, r2(1000 * r$risk0), r2(1000 * r$risk1)),
         `RR (IC95%)` = c(NA, "1.0 (referencia)", ci_txt(r$rr, r$rr_lo, r$rr_hi, 3)),
         `RD (IC95%) por 1000` = c(NA, "0 (referencia)", ci_txt(1000 * r$rd, 1000 * r$rd_lo, 1000 * r$rd_hi, 2)))
}
t2 <- bind_rows(t2_block(1, "Mortalidad neonatal (1 mes)"), t2_block(12, "Mortalidad infantil a 12 meses"))
write.csv(t2, file.path(RES_DIR, "table2_effects.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")

# Table S2: complete-case sensitivity analysis, same layout as Table S1
s2 <- res_cc %>% transmute(
  `Tiempo (meses)` = as.character(time),
  `Riesgo (Tto = 0) (por 1000 nacidos vivos)` = r2(1000 * risk0),
  `Riesgo (Tto = 1) (por 1000 nacidos vivos)` = r2(1000 * risk1),
  `RR (IC95%)` = ci_txt(rr, rr_lo, rr_hi, 3),
  `DR (IC95%) (por 1000 nacidos vivos)` = ci_txt(1000 * rd, 1000 * rd_lo, 1000 * rd_hi, 2))
write.csv(s2, file.path(RES_DIR, "tableS2_effects_complete_cases.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")

# Table S4: sensitivity analysis before DU 017-2019 (interviews up to October 2019; decision 12)
f_du <- file.path(RES_DIR, "effects_v2_mi_preDU.csv")
if (file.exists(f_du)) {
  inf_du <- read_csv(file.path(RES_DIR, "sensitivity_preDU_info.csv"), show_col_types = FALSE)
  s4 <- read_csv(f_du, show_col_types = FALSE) %>% filter(time %in% c(1, 6, 12)) %>%
    transmute(`Tiempo (meses)` = as.character(time),
              `Riesgo (Tto = 0) (por 1000 nacidos vivos)` = r2(1000 * risk0),
              `Riesgo (Tto = 1) (por 1000 nacidos vivos)` = r2(1000 * risk1),
              `RR (IC95%)` = ci_txt(rr, rr_lo, rr_hi, 3),
              `DR (IC95%) (por 1000 nacidos vivos)` = ci_txt(1000 * rd, 1000 * rd_lo, 1000 * rd_hi, 2),
              n = inf_du$n, `Muertes neonatales sin seguro / SIS` = paste0(inf_du$neo_none, " / ", inf_du$neo_sis),
              `Muertes < 12 m sin seguro / SIS` = paste0(inf_du$d12_none, " / ", inf_du$d12_sis))
  write.csv(s4, file.path(RES_DIR, "tableS4_effects_preDU.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
}

# ---- Table 1 and crude outcomes (survey-weighted, by exposure) -----------------------------
d <- d %>% mutate(
  group = factor(tto, levels = 0:1, labels = c("Ningún seguro", "Solo Seguro SIS")),
  edadg = cut(age, c(14, 19, 24, 29, 34, 39, 44, 49), labels = c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")),
  area = factor(urban, 0:1, c("Rural", "Urbano")),
  educ_es = factor(educ, c("None", "Primary", "Secondary", "Higher"), c("No educación", "Primaria", "Secundaria", "Superior")),
  ocup = forcats::fct_na_value_to_level(factor(working, 0:1, c("No trabaja", "Trabaja")), "Dato perdido (imputado)"),
  etnia = forcats::fct_na_value_to_level(factor(tongue, c("Spanish", "Quechua", "Aymara/other native"),
                 c("Castellano", "Quechua", "Aymara/Otras lenguas originarias")), "Dato perdido (imputado)"),
  rique = factor(wealth_q, levels(wealth_q), c("Muy pobre (quintil 1)", "Pobre", "Medio", "Rico", "Muy rico (quintil 5)")),
  marital_es = factor(marital, levels(marital), c("Actualmente casada/conviviente", "Anteriormente casada/conviviente", "Nunca casada/conviviente")),
  tipo_nac = factor(multiple, 0:1, c("Nacimiento único", "Nacimiento múltiple")),
  sexo = factor(male, 0:1, c("Mujer", "Varón")),
  # outcome v2: death before 12 completed months (b7 <= 11); follow-up censored at 12 months
  dead12 = as.numeric(dead == 1 & age_death_m <= 11),
  fu12 = if_else(dead == 1 & age_death_m <= 11, age_death_m, pmin(age_m, 12)))
des <- svydesign(ids = ~psu, strata = ~strata, weights = ~wt_v005, data = d, nest = TRUE)

grp_n <- table(d$group)
grp_p <- prop.table(svytable(~group, des)) * 100
hdr <- paste0(levels(d$group), "\nn = ", grp_n, " (", round(grp_p, 1), "%)")

cat_rows <- function(var, label) {
  tab_n <- table(d[[var]], d$group)
  tab_p <- prop.table(svytable(as.formula(paste0("~", var, "+group")), des), 2) * 100
  lv <- rownames(tab_n)
  body <- tibble(Characteristic = lv,
                 a = paste0(format(tab_n[, 1], big.mark = ",", trim = TRUE), " (", r2(tab_p[lv, 1]), ")"),
                 b = paste0(format(tab_n[, 2], big.mark = ",", trim = TRUE), " (", r2(tab_p[lv, 2]), ")"))
  bind_rows(tibble(Characteristic = label, a = "", b = ""), body)
}
cont_row <- function(var, label, k = 1) {
  m <- svyby(as.formula(paste0("~", var)), ~group, des, svymean)
  v <- svyby(as.formula(paste0("~", var)), ~group, des, svyvar)
  tibble(Characteristic = label,
         a = paste0(formatC(m[1, 2], format = "f", digits = k, big.mark = ","), " ± ", formatC(sqrt(v[1, 2]), format = "f", digits = k, big.mark = ",")),
         b = paste0(formatC(m[2, 2], format = "f", digits = k, big.mark = ","), " ± ", formatC(sqrt(v[2, 2]), format = "f", digits = k, big.mark = ",")))
}
t1 <- bind_rows(
  cont_row("age", "Edad"),
  cat_rows("edadg", "Grupo etario"),
  cat_rows("region", "Region politica"),
  cat_rows("area", "Área de residencia"),
  cat_rows("educ_es", "Nivel educativo alcanzado"),
  cat_rows("ocup", "Trabaja"),
  cat_rows("etnia", "Etnicidad"),
  cont_row("wealth_rank", "Percentil de riqueza dentro de la ronda (0-1)", 2),
  cat_rows("rique", "Quintil de riqueza (INEI, por ronda: V190)"),
  cat_rows("marital_es", "Estado marital"),
  cat_rows("year", "Año de estudio"),
  cont_row("age_m", "Edad del niño en meses cumplidos (b19)"),
  cat_rows("tipo_nac", "Tipo de nacimiento del niño"),
  cat_rows("parity_cat", "Orden de nacimiento (paridad)"),
  cat_rows("sexo", "Sexo del niño"))
names(t1) <- c("Characteristic", hdr)
write.csv(t1, file.path(RES_DIR, "table1.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")

fu <- function(g) { x <- d$fu12[d$group == g]; c(sprintf("%.1f ± %.1f", mean(x), sd(x)),
  sprintf("%.1f (%.1f, %.1f)", median(x), quantile(x, .25), quantile(x, .75)), sprintf("%.1f, %.1f", min(x), max(x))) }
crude <- bind_rows(
  cat_rows("dead12", "x")[3, ] %>% mutate(Characteristic = "Fallecido antes de los 12 meses (b7 <= 11)"),
  tibble(Characteristic = "Tiempo de observación (meses, censurado a 12)", a = "", b = ""),
  tibble(Characteristic = c("Mean ± SD", "Median (IQR)", "Range"), a = fu("Ningún seguro"), b = fu("Solo Seguro SIS")))
names(crude) <- c("Characteristic", hdr)
write.csv(crude, file.path(RES_DIR, "crude_outcomes.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")

# ---- Figures (English) -------------------------------------------------------------------
save_fig <- function(p, name, w = 12, h = 6) ggsave(file.path(FIG_DIR, name), p, device = "png", scale = 2,
                                                   width = w, height = h, units = "cm", dpi = 600, bg = "white")
arm_lab <- c("No health insurance", "SIS only")

p_cs <- bal.plot(W, var.name = "prop.score", which = "both", type = "histogram", mirror = TRUE,
                 sample.names = c("Unweighted", "Weighted (ATT)")) +
  scale_fill_discrete(labels = arm_lab, name = "Treatment") +
  labs(x = "Propensity score", y = "Proportion", title = "Common support")
save_fig(p_cs, "plot_common_support.png")

covs_lab <- c(age = "Maternal age", urban = "Urban residence", working = "Mother working",
              wealth_rank = "Wealth (within-round percentile)", multiple = "Multiple birth",
              male = "Male child")
p_love <- love.plot(W, stats = c("mean.diffs", "ks.statistics"), binary = "std", abs = TRUE,
                    drop.distance = TRUE, thresholds = c(m = .1, ks = .1), var.order = "unadjusted",
                    sample.names = c("Unweighted", "IPT-weighted (ATT)"), var.names = covs_lab,
                    title = "Covariate balance", position = "bottom")
save_fig(p_love, "love_plot.png", w = 15, h = 14)

W$covs$wealth_rank <- d_imp1$wealth_rank
for (v in c("age", "wealth_rank")) {
  p <- bal.plot(W, var.name = v, which = "both", type = "ecdf",
                sample.names = c("Unweighted", "Weighted (ATT)")) +
    scale_color_discrete(labels = arm_lab, name = "Treatment") +
    labs(x = covs_lab[[v]], y = "Cumulative proportion", title = paste("Balance:", tolower(covs_lab[[v]])))
  save_fig(p, paste0("plot_balance_", v, ".png"))
}

pr <- bind_rows(tibble(time = 0, risk0 = 0, risk1 = 0, rr = 1, rr_lo = 1, rr_hi = 1, rd = 0, rd_lo = 0, rd_hi = 0),
                res %>% select(time, risk0, risk1, rr, rr_lo, rr_hi, rd, rd_lo, rd_hi))
p_risk <- ggplot(pr, aes(time)) +
  geom_step(aes(y = 1000 * risk0, colour = arm_lab[1])) + geom_step(aes(y = 1000 * risk1, colour = arm_lab[2])) +
  scale_x_continuous(breaks = 0:12) +
  labs(x = "Age (months)", y = "Cumulative mortality\n(per 1000 live births)", colour = NULL) +
  theme_classic() + theme(legend.position = "bottom")
p_rr <- ggplot(filter(pr, time > 0), aes(time)) +
  geom_ribbon(aes(ymin = rr_lo, ymax = rr_hi), fill = "grey70", alpha = 0.4) + geom_line(aes(y = rr)) +
  geom_hline(yintercept = 1, linetype = 2, colour = "red") + scale_x_continuous(breaks = 1:12) +
  scale_y_log10() + labs(x = "Age (months)", y = "Risk ratio (95% CI, log scale)") + theme_classic()
p_rd <- ggplot(filter(pr, time > 0), aes(time)) +
  geom_ribbon(aes(ymin = 1000 * rd_lo, ymax = 1000 * rd_hi), fill = "grey70", alpha = 0.4) + geom_line(aes(y = 1000 * rd)) +
  geom_hline(yintercept = 0, linetype = 2, colour = "red") + scale_x_continuous(breaks = 1:12) +
  labs(x = "Age (months)", y = "Risk difference (95% CI)\nper 1000 live births") + theme_classic()
p_eff <- (p_risk / (p_rr | p_rd)) + plot_annotation(tag_levels = "A")
save_fig(p_eff, "plot_effects.png", w = 12, h = 12)

# ---- Figure 1: STROBE flow (F2-05) ------------------------------------------------------
fv2 <- flow %>% filter(version == "v2", year == "Total", step_no <= 10) %>% arrange(step_no)
n_imp <- sum(is.na(d$working) | is.na(d$tongue))
lab_step <- c("Births in the 5 years before the interview", "Last live birth (midx = 1)",
              "Child aged 12 months or less at the interview", "Completed interview of the mother", "Mother aged 15 years or older", "Mother tongue not foreign",
              "Mother with SIS only or no health insurance", "Complete survey design variables",
              "Complete outcome and follow-up",
              paste0("Analytic sample\\n(mother tongue or work status missing and\\nmultiply imputed: n = ", format(n_imp, big.mark = ","), ")"))
excl_lab <- c(NA, "Not the last birth", "Child older than 12 months", "Incomplete interview", "Mother aged 12-14", "Foreign mother tongue",
              "Other insurance or missing insurance", "Missing design variables", "Missing outcome",
              NA)   # step 10 excludes nobody: missing covariates are imputed (decision 10)
fmt <- function(x) format(x, big.mark = ",", trim = TRUE)
q <- function(x) paste0("\"", x, "\"")          # Graphviz double-quoted labels (labels contain ')
nodes <- paste0("m", seq_along(lab_step), " [label = ", q(paste0(lab_step, "\\nn = ", fmt(fv2$n))), "]", collapse = "\n")
ex <- which(diff(fv2$n) != 0) + 1
enodes <- paste0("e", ex, " [label = ", q(paste0(excl_lab[ex], "\\nn = ", fmt(-diff(fv2$n)[ex - 1]))),
                 ", fillcolor = \"#f2f2f2\"]", collapse = "\n")
edges <- paste0("m", seq_len(length(lab_step) - 1), " -> m", seq_along(lab_step)[-1], collapse = "\n")
eedges <- paste0("m", ex - 1, " -> e", ex, collapse = "\n")
ranks <- paste0("{rank = same; m", ex - 1, "; e", ex, "}", collapse = "\n")
gv <- paste0("digraph flow { graph [rankdir = TB, nodesep = 0.4, ranksep = 0.25, fontname = Helvetica]\n",
             "node [shape = box, style = filled, fillcolor = white, fontname = Helvetica, fontsize = 10, width = 3.4]\n",
             nodes, "\n", enodes, "\n", edges, "\n", eedges, "\n", ranks, "\n}")
writeLines(gv, file.path(FIG_DIR, "figure1_flow.gv"))
svg <- export_svg(grViz(gv))
rsvg_png(charToRaw(svg), file.path(FIG_DIR, "figure1_flow.png"), width = 2400)
message("Tables and figures written.")
