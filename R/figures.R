# Figures of the article: greyscale, Arial, 7-8 pt at final size; widths of 84 mm (one column) to 180 mm.
# Each figure is written as PDF (vector), TIFF (1200 dpi, LZW) and PNG (300 dpi); every function
# returns the paths of its files.

FONT <- "Arial"
BASE <- 7.5          # pt at final size
GREY <- "grey45"
GRP <- c("No SIS during pregnancy", "SIS during pregnancy")                     # tto = 0, 1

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

save_figure <- function(p, name, dir, w_mm, h_mm) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(dir, paste0(name, c(".pdf", ".tiff", ".png")))
  ggsave(f[1], p, width = w_mm, height = h_mm, units = "mm", device = cairo_pdf)
  ggsave(f[2], p, width = w_mm, height = h_mm, units = "mm", dpi = 1200,
         device = ragg::agg_tiff, compression = "lzw", bg = "white")
  ggsave(f[3], p, width = w_mm, height = h_mm, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
  f
}

fmt_n <- function(x) format(x, big.mark = ",", trim = TRUE)
f2 <- function(x, k = 2) { x <- round(x, k); x[x == 0] <- 0; formatC(x, format = "f", digits = k) }   # no "-0.0"

# ---- Forest plot: RR and RD at months 1 and 12 ------------------------------------------------
figure_forest <- function(fo, dir) {
  library(patchwork)
  # layout: y runs downwards; per outcome a header, the primary row, then each section with a title
  block <- function(m, y0) {
    x <- fo %>% filter(month == m) %>% arrange(match(analysis, FOREST_ROWS$analysis))
    rows <- list(); hd <- list(); y <- y0
    hd[[1]] <- tibble(y = y, txt = x$outcome[1], face = "bold"); y <- y + 1
    for (s in unique(x$section)) {
      if (nzchar(s)) { hd[[length(hd) + 1]] <- tibble(y = y, txt = paste0("  ", s), face = "italic"); y <- y + 1 }
      xs <- x %>% filter(section == s)
      rows[[length(rows) + 1]] <- xs %>% mutate(y = y + seq_len(nrow(xs)) - 1); y <- y + nrow(xs)
    }
    list(rows = bind_rows(rows), heads = bind_rows(hd), next_y = y + 0.6)
  }
  b1 <- block(1, 1); b12 <- block(12, b1$next_y)
  lay <- bind_rows(b1$rows, b12$rows) %>% mutate(primary = analysis == "primary")
  heads <- bind_rows(b1$heads, b12$heads)
  YL <- c(max(lay$y) + 0.6, 0.4)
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
    geom_text(data = heads, aes(x = 0, y = y, label = txt, fontface = face), hjust = 0,
              size = BASE / .pt, family = FONT) +
    geom_text(data = lay, aes(x = 0.06, y = y, label = analysis_label,
                              fontface = if_else(primary, "bold", "plain")),
              hjust = 0, size = BASE / .pt, family = FONT) +
    scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + ys + labs(title = "Analysis") +
    coord_cartesian(clip = "off") + col_theme
  p_d0 <- txt_col(sprintf("%d / %s", lay$deaths0, fmt_n(lay$n0)), "Deaths / n,\nnot affiliated", hjust = 0.5, x = 0.5)
  p_d1 <- txt_col(sprintf("%d / %s", lay$deaths1, fmt_n(lay$n1)), "Deaths / n,\naffiliated", hjust = 0.5, x = 0.5)
  whisk <- function(est, lo, hi, null, log = FALSE, xlab, breaks, lims) {
    p <- ggplot(lay, aes(y = y)) +
      geom_vline(xintercept = null, linewidth = 0.3, linetype = "dashed", colour = GREY) +
      geom_errorbar(aes(xmin = .data[[lo]], xmax = .data[[hi]]), width = 0.3, linewidth = 0.35, orientation = "y") +
      geom_point(aes(x = .data[[est]], shape = primary), size = 1.8, fill = "black", stroke = 0.4) +
      scale_shape_manual(values = c(`TRUE` = 15, `FALSE` = 21), guide = "none") + ys +
      labs(x = xlab, y = NULL, title = " ") + theme_hpp() +
      theme(axis.line.y = element_blank(), axis.ticks.y = element_blank(), axis.text.y = element_blank(),
            plot.title = element_text(size = BASE), plot.margin = margin(1, 2, 1, 2, "mm"))
    if (log) p + scale_x_log10(breaks = breaks, labels = breaks, limits = lims) +
      annotation_logticks(sides = "b", linewidth = 0.2, short = unit(0.5, "mm"), mid = unit(0.8, "mm"), long = unit(1, "mm"))
    else p + scale_x_continuous(breaks = breaks, limits = lims, labels = function(x) gsub("-", "\u2212", x))
  }
  # axis ranges from the data: RR on powers of 2, RD on multiples of 10 per 1000
  rr_lims <- 2^c(floor(log2(min(lay$rr_lo))), ceiling(log2(max(lay$rr_hi))))
  rr_brk <- 2^seq(log2(rr_lims[1]), log2(rr_lims[2]), by = if (diff(log2(rr_lims)) > 4) 2 else 1)
  rd_lims <- c(floor(min(lay$rd_lo) / 10) * 10, ceiling(max(lay$rd_hi) / 10) * 10)
  p_rr <- whisk("rr", "rr_lo", "rr_hi", 1, TRUE, "Risk ratio (log scale)", rr_brk, rr_lims)
  p_rd <- whisk("rd", "rd_lo", "rd_hi", 0, FALSE, "Risk difference per 1000", pretty(rd_lims, 4), range(pretty(rd_lims, 4)))
  p_rrt <- txt_col(sprintf("%s (%s to %s)", f2(lay$rr), f2(lay$rr_lo), f2(lay$rr_hi)), "RR (95% CI)", hjust = 0.5, x = 0.5)
  p_rdt <- txt_col(gsub("-", "\u2212", sprintf("%s (%s to %s)", f2(lay$rd, 1), f2(lay$rd_lo, 1), f2(lay$rd_hi, 1))), "RD per 1000 (95% CI)", hjust = 0.5, x = 0.5)
  p_forest <- p_lab + p_d0 + p_d1 + p_rr + p_rrt + p_rd + p_rdt +
    plot_layout(nrow = 1, widths = c(2.9, 1.45, 1.45, 1.75, 1.75, 1.75, 1.8))
  save_figure(p_forest, "fig_forest", dir, 180, 112)
}

# ---- Cumulative risk (A), RR (B) and RD (C) by month, primary analysis ------------------------
figure_cumulative_risk <- function(effects, dir) {
  library(patchwork)
  prim <- effects %>% filter(subset == "2010-2024", window == 12) %>% arrange(time)
  stopifnot(nrow(prim) == 12, !anyNA(prim$rr_bc_lo))
  cr <- bind_rows(tibble(time = 0, risk0 = 0, risk0_lo = 0, risk0_hi = 0, risk1 = 0, risk1_lo = 0, risk1_hi = 0),
                  prim %>% transmute(time, risk0, risk0_lo = risk0_bc_lo, risk0_hi = risk0_bc_hi,
                                     risk1, risk1_lo = risk1_bc_lo, risk1_hi = risk1_bc_hi))
  arm_lab <- c("SIS during pregnancy (observed)", "No SIS during pregnancy (counterfactual)")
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
    theme(legend.position = "top", legend.justification = "left")
  effm <- prim %>% transmute(time, rr, rr_lo = rr_bc_lo, rr_hi = rr_bc_hi,
                             rd = 1000 * rd, rd_lo = 1000 * rd_bc_lo, rd_hi = 1000 * rd_bc_hi)
  band <- function(e, lo, hi, null, ylab, log = FALSE) {
    p <- ggplot(effm, aes(time)) +
      geom_ribbon(aes(ymin = .data[[lo]], ymax = .data[[hi]]), fill = "grey80") +
      geom_hline(yintercept = null, linetype = "dashed", linewidth = 0.3, colour = GREY) +
      geom_line(aes(y = .data[[e]]), linewidth = 0.45) + geom_point(aes(y = .data[[e]]), size = 0.8) +
      scale_x_continuous(breaks = seq(1, 12, 1)) + labs(x = "Age (months)", y = ylab) + theme_hpp()
    if (log) p + scale_y_log10(breaks = c(0.3, 0.4, 0.5, 0.7, 1, 1.3), labels = c(0.3, 0.4, 0.5, 0.7, 1, 1.3)) else
      p + scale_y_continuous(labels = function(x) gsub("-", "\u2212", x))
  }
  p_b <- band("rr", "rr_lo", "rr_hi", 1, "Risk ratio (log scale)", TRUE)
  p_c <- band("rd", "rd_lo", "rd_hi", 0, "Risk difference per 1000")
  p_cum <- p_a / (p_b | p_c) + plot_annotation(tag_levels = "A") + plot_layout(heights = c(1.1, 1))
  save_figure(p_cum, "fig_cumrisk", dir, 174, 130)
}

# ---- Covariate balance, primary analysis -------------------------------------------------------
figure_love <- function(bal, dir) {
  gorder <- c("Mother", "Education", "Mother tongue", "Marital status", "Household", "Child", "Birth order",
              "Survey round", "Department")
  bl <- bal %>% mutate(group = factor(group, gorder)) %>% group_by(group) %>%
    arrange(abs(smd_un), .by_group = TRUE) %>% ungroup() %>% mutate(label = factor(term, term, label)) %>%
    select(group, label, smd_un, smd_w, ks_un, ks_w) %>%
    pivot_longer(c(smd_un, smd_w, ks_un, ks_w), names_to = c("stat", "sample"), names_sep = "_") %>%
    mutate(value = abs(value),
           stat = factor(stat, c("smd", "ks"), c("Absolute standardized mean difference", "Kolmogorov–Smirnov statistic")),
           sample = factor(sample, c("un", "w"), c("Survey weights only", "Weighted (ATT × survey weights)")))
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
  save_figure(p_love, "fig_love", dir, 174, 215)
}

# ---- Propensity scores before and after weighting, primary analysis ----------------------------
figure_support <- function(W, dir) {
  sw <- W$s.weights
  tr <- as.numeric(W$treat)
  cs <- bind_rows(tibble(ps = W$ps, tto = tr, w = sw, sample = "Survey weights only"),
                  tibble(ps = W$ps, tto = tr, w = sw * W$weights, sample = "Weighted (ATT × survey weights)")) %>%
    mutate(bin = cut(ps, seq(0, 1, 0.025), include.lowest = TRUE), mid = (as.numeric(bin) - 0.5) * 0.025) %>%
    group_by(sample, tto) %>% mutate(p = w / sum(w)) %>% group_by(sample, tto, mid) %>%
    summarise(p = sum(p), .groups = "drop") %>%
    mutate(group = factor(tto, 1:0, rev(GRP)), p = if_else(tto == 1, p, -p))
  p_cs <- ggplot(cs, aes(mid, p, fill = group)) +
    geom_col(width = 0.025, colour = "white", linewidth = 0.1) + geom_hline(yintercept = 0, linewidth = 0.3) +
    facet_wrap(~sample, nrow = 1) + scale_fill_manual(values = c("grey25", "grey65")) +
    scale_y_continuous(labels = function(x) f2(abs(x))) + scale_x_continuous(limits = c(0, 1)) +
    labs(x = "Propensity score (probability of SIS affiliation during pregnancy)", y = "Proportion of group") +
    theme_hpp() + theme(legend.position = "bottom")
  save_figure(p_cs, "fig_support", dir, 174, 75)
}

# ---- Weighted cumulative distribution of maternal age and wealth, primary analysis ---------------
figure_ecdf <- function(W, d, dir) {
  sw <- W$s.weights
  wecdf <- function(x, w) { o <- order(x); tibble(x = x[o], F = cumsum(w[o]) / sum(w)) }
  ec <- bind_rows(lapply(c("age", "wealth_rank"), function(v) bind_rows(lapply(c("Survey weights only", "Weighted (ATT × survey weights)"), function(s) {
    ww <- if (s == "Survey weights only") sw else sw * W$weights
    bind_rows(lapply(0:1, function(g) wecdf(d[[v]][d$tto == g], ww[d$tto == g]) %>%
                       mutate(group = GRP[g + 1]))) %>% mutate(sample = s, var = v)
  }))))
  ec <- ec %>% mutate(var = factor(var, c("age", "wealth_rank"), c("Maternal age (years)", "Household wealth (within-round percentile)")),
                      group = factor(group, rev(GRP)))
  p_ec <- ggplot(ec, aes(x, F, linetype = group, colour = group)) + geom_step(linewidth = 0.4) +
    facet_grid(sample ~ var, scales = "free_x") +
    scale_colour_manual(values = c("black", "grey50")) + scale_linetype_manual(values = c("solid", "22")) +
    labs(x = NULL, y = "Cumulative proportion") + theme_hpp() + theme(legend.position = "bottom")
  save_figure(p_ec, "fig_ecdf", dir, 174, 110)
}

# ---- Flow diagram (STROBE), primary window -------------------------------------------------------
figure_flow <- function(flow, events, d, dir) {
  flow <- flow %>% filter(year == "Total")
  n_at <- function(k, v = "window 12") flow$n[flow$version == v & flow$step_no == k]
  ev <- function(s, w) events %>% filter(subset == s, window == w)
  lines_x <- function(lbl, n) paste0(sprintf("\\l  %s: %s", lbl, fmt_n(n))[n > 0], collapse = "")
  box <- function(id, txt, fill = "white") sprintf('%s [label = "%s", fillcolor = "%s"]', id, txt, fill)
  x4_n <- n_at(8) - n_at(11)      # missing design variables, outcome or covariates after S413
  gv <- paste(
    "digraph flow { graph [rankdir = TB, nodesep = 0.3, ranksep = 0.22, fontname = Arial, splines = ortho]",
    "node [shape = box, style = filled, fontname = Arial, fontsize = 9, width = 3.3, margin = \"0.12,0.06\", penwidth = 0.8]",
    "edge [arrowsize = 0.6, penwidth = 0.8]",
    box("a", sprintf("Births in the 5 years before the interview,\\nENDES 2010–2024\\nn = %s", fmt_n(n_at(1)))),
    box("b", sprintf("Last live birth of each woman\\nn = %s", fmt_n(n_at(2)))),
    box("c", sprintf("Last live birth aged 12 months or less\\nat the interview (mother–child dyads)\\nn = %s", fmt_n(n_at(3)))),
    box("d", sprintf("Eligible dyads, mother with SIS only\\nor no health insurance at the interview\\nn = %s", fmt_n(n_at(7)))),
    box("e", sprintf("Analytic sample (primary analysis)\\nn = %s\\nSIS during pregnancy: %s\\nNo SIS during pregnancy: %s",
                     fmt_n(n_at(11)), fmt_n(sum(d$tto == 1)), fmt_n(sum(d$tto == 0)))),
    box("x1", sprintf("Not the last birth: n = %s", fmt_n(n_at(1) - n_at(2))), "#EEEEEE"),
    box("x2", sprintf("Older than 12 months at the interview: n = %s", fmt_n(n_at(2) - n_at(3))), "#EEEEEE"),
    box("x3", sprintf("Excluded: n = %s%s\\l", fmt_n(n_at(3) - n_at(7)),
                      lines_x(c("Incomplete interview", "Mother aged 12–14 years", "Foreign mother tongue",
                                "Other insurance at the interview"),
                              c(n_at(3) - n_at(4), n_at(4) - n_at(5), n_at(5) - n_at(6), n_at(6) - n_at(7)))), "#EEEEEE"),
    box("x4", sprintf("Excluded: n = %s%s\\l", fmt_n(n_at(7) - n_at(11)),
                      lines_x(c("No answer on SIS during pregnancy\\l  (2020–2021; shortened telephone\\l  questionnaire)",
                                "Missing design variables, outcome\\l  or covariates"),
                              c(n_at(7) - n_at(8), x4_n))), "#EEEEEE"),
    box("s1", sprintf("By SIS eligibility regime:\\nrounds 2010–2014, n = %s\\nrounds 2015–2024, n = %s\\n(of which 2015–2019, n = %s)",
                      fmt_n(ev("2010-2014", 12)$n), fmt_n(ev("2015-2024", 12)$n), fmt_n(ev("2015-2019", 12)$n)), "white"),
    box("s2", sprintf("Sensitivity analysis, same criteria:\\nlast live births aged\\n23 months or less, n = %s\\n35 months or less, n = %s",
                      fmt_n(n_at(11, "window 23")), fmt_n(n_at(11, "window 35"))), "white"),
    "x1 [width = 2.6] x2 [width = 2.6] x3 [width = 2.6] x4 [width = 2.6] s1 [width = 2.3, style = \"filled,dashed\"] s2 [width = 2.6, style = \"filled,dashed\"]",
    "a -> b -> c -> d -> e",
    "a -> x1 b -> x2 c -> x3 d -> x4",
    "e -> s1 [style = dashed] e -> s2 [style = invis]",
    "{rank = same; a; x1} {rank = same; b; x2} {rank = same; c; x3} {rank = same; d; x4} {rank = same; s1; s2}",
    "}", sep = "\n")
  stopifnot(ev("2010-2024", 23)$n == n_at(11, "window 23"), ev("2010-2024", 35)$n == n_at(11, "window 35"))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(dir, paste0("fig_flow", c(".pdf", ".tiff", ".png")))
  svg <- charToRaw(DiagrammeRsvg::export_svg(DiagrammeR::grViz(gv)))
  rsvg::rsvg_pdf(svg, f[1])
  rsvg::rsvg_png(svg, f[3], width = 2100)                                  # about 300 dpi at 174 mm
  tmp <- tempfile(fileext = ".png"); rsvg::rsvg_png(svg, tmp, width = 8220)  # 1200 dpi at 174 mm
  img <- png::readPNG(tmp)
  ragg::agg_tiff(f[2], width = dim(img)[2], height = dim(img)[1], res = 1200, compression = "lzw", background = "white")
  grid::grid.raster(img); grDevices::dev.off()
  f
}
