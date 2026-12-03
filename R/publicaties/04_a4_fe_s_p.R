# 04_a4_fe_s_p.R ------------------------------------------------------------
# A4 IJzer, zwavel en fosfor in het slib:
#   * molaire Fe/S en Fe/P in de vaste fase (destructie B-Ware en XRF) en in
#     het poriewater;
#   * vrij ijzer = Fe_tot - S_tot (bovengrens voor Fe gebonden als FeS; in veen
#     is een deel van de S organisch, dus dit is een ondergrens voor vrij Fe);
#   * vergelijking destructie met XRF (Bland-Altman op log10-schaal) voor Fe, P
#     en S;
#   * poriewater-P tegen Fe/P in de vaste fase en in het poriewater (nalevering);
#   * poriewater-Fe (opgelost Fe2+) per regio en tegen de zwavel in het slib
#     (destructie en XRF), het poriewater-S, de redoxpotentiaal en Cl; Spearman
#     over alle sloten en binnen gebieden; ICC gebied; Fe en Fe/P in het
#     poriewater per klasse van poriewater-S. Dit onderbouwt het oost-west-
#     verschil: in het ijzerrijke, zwavelarme oosten blijft Fe2+ in oplossing
#     en bindt het P (Fe/P poriewater > 1); in het zwavelrijke westen wordt het
#     Fe als sulfide vastgelegd (Smolders & Roelofs 1993; Smolders et al. 2006).
#
# Uitvoer: figures/a4_fe_s_p_ratios.png, figures/a4_bland_altman.png,
#   figures/a4_porewater_p.png, figures/a4_porewater_fe.png,
#   tables/a4_fe_s_p_summary.csv, tables/a4_bland_altman.csv,
#   tables/a4_free_fe.csv, tables/a4_correlations.csv,
#   tables/a4_porewater_fe.csv, tables/a4_porewater_fe_correlations.csv,
#   (SharePoint) publicaties/a4_fe_s_p_site.rds

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
suppressPackageStartupMessages({ library(lme4); library(patchwork) })
tb <- laad_pub_data()

sed <- campagne(tb$dt_sed, tb)
pw  <- campagne(tb$dt_pw, tb)[, .(site_id, pw_P, pw_Fe, pw_S, pw_Cl)]
bank <- campagne(tb$dt_bank, tb)[layer == 'top', .(site_id, bank_Fe_P = xrf_Fe / xrf_P, bank_Fe_S = xrf_Fe / xrf_S)]
d <- Reduce(function(x, y) merge(x, y, by = 'site_id'), list(sed, pw, bank))
d[, `:=`(
  Fe_S_dest = dest_Fe / dest_S, Fe_P_dest = dest_Fe / dest_P,
  Fe_S_xrf  = xrf_Fe / xrf_S,   Fe_P_xrf  = xrf_Fe / xrf_P,
  Fe_S_pw   = pw_Fe / pw_S,     Fe_P_pw   = pw_Fe / pw_P,
  free_Fe   = pmax(dest_Fe - dest_S, 0),           # mol/kg, ondergrens
  free_Fe_share = pmax(dest_Fe - dest_S, 0) / dest_Fe,
  free_Fe_xrf = pmax(xrf_Fe - xrf_S, 0),           # zelfde op XRF-basis (S in XRF lager)
  free_Fe_share_xrf = pmax(xrf_Fe - xrf_S, 0) / xrf_Fe,
  S_over_Fe_dest = dest_S / dest_Fe
)]
saveRDS(d, paste0(pub_dir, 'a4_fe_s_p_site.rds'))

# Tabellen ------------------------------------------------------------------
ratio_vars <- c('Fe_S_dest', 'Fe_S_xrf', 'Fe_S_pw', 'Fe_P_dest', 'Fe_P_xrf', 'Fe_P_pw', 'free_Fe', 'free_Fe_share',
                'free_Fe_xrf', 'free_Fe_share_xrf')
dl <- melt(d, id.vars = c('site_id', 'area', 'region'), measure.vars = ratio_vars, variable.name = 'variable')[is.finite(value)]
vat <- function(x, by) x[, .(n = .N, median = median(value), q25 = quantile(value, .25), q75 = quantile(value, .75)), by = by]
ratio_summary <- rbindlist(list(vat(dl, 'variable')[, region := 'all'], vat(dl, c('variable', 'region'))), use.names = TRUE, fill = TRUE)
ratio_test <- dl[, .(p_west_vs_east = wilcox.test(value ~ region, exact = FALSE)$p.value), by = variable]
ratio_test[, p_holm := p.adjust(p_west_vs_east, 'holm')]
free_fe <- d[, .(n = .N, share_fe_excess = mean(dest_Fe > dest_S), median_free_fe = median(free_Fe),
                 median_free_share = median(free_Fe_share), share_Fe_P_pw_lt1 = mean(Fe_P_pw < 1, na.rm = TRUE)), by = region]
free_fe <- rbindlist(list(d[, .(n = .N, share_fe_excess = mean(dest_Fe > dest_S), median_free_fe = median(free_Fe),
                                median_free_share = median(free_Fe_share), share_Fe_P_pw_lt1 = mean(Fe_P_pw < 1, na.rm = TRUE))][, region := 'all'],
                          free_fe), use.names = TRUE, fill = TRUE)

#' Bland-Altman-statistiek op log10-schaal (XRF tegen destructie)
#'
#' @param x Destructie (mol/kg).
#' @param y XRF (mol/kg).
#' @return data.table met bias (factor), grenzen van overeenstemming en
#'   Spearman-correlatie.
bland_altman <- function(x, y) {
  ok <- is.finite(x) & is.finite(y) & x > 0 & y > 0
  dif <- log10(y[ok]) - log10(x[ok])
  data.table(n = sum(ok), bias_factor = 10^mean(dif), loa_low = 10^(mean(dif) - 1.96 * sd(dif)),
             loa_high = 10^(mean(dif) + 1.96 * sd(dif)), rho = cor(x[ok], y[ok], method = 'spearman'))
}
ba <- rbindlist(list(
  bland_altman(d$dest_Fe, d$xrf_Fe)[, element := 'Fe'],
  bland_altman(d$dest_P, d$xrf_P)[, element := 'P'],
  bland_altman(d$dest_S, d$xrf_S)[, element := 'S']
))
# Nalevering: poriewater-P tegen Fe/P (Spearman)
cors <- d[, .(
  rho_pwP_FeP_dest = cor(pw_P, Fe_P_dest, method = 'spearman', use = 'complete.obs'),
  rho_pwP_FeP_pw = cor(pw_P, Fe_P_pw, method = 'spearman', use = 'complete.obs'),
  rho_pwP_PAL = cor(pw_P, P_AL, method = 'spearman', use = 'complete.obs'),
  rho_pwP_freeFe = cor(pw_P, free_Fe, method = 'spearman', use = 'complete.obs'),
  rho_FeP_sed_bank = cor(Fe_P_xrf, bank_Fe_P, method = 'spearman', use = 'complete.obs'),
  n = .N
), by = region]

# Poriewater-Fe en zwavel (oost-west) -----------------------------------------
phys <- campagne(tb$dt_phys, tb)[, .(site_id, redox_ph7)]
d <- merge(d, phys, by = 'site_id', all.x = TRUE)
d[, pw_S_class := cut(pw_S, c(-Inf, 100, 500, Inf), labels = c('S < 100', 'S 100-500', 'S > 500'))]

#' Samenvatting van het poriewater-Fe voor een groep sloten
#'
#' @param x Subset van `d`.
#' @return data.table met n, mediaan en IQR van Fe (umol/l), aandeel > 100
#'   umol/l, mediaan Fe/S en Fe/P in het poriewater, aandeel Fe/P > 1 en
#'   mediaan poriewater-P.
pwfe_vat <- function(x) {
  x[is.finite(pw_Fe), .(n = .N, median_pw_Fe = median(pw_Fe), q25 = quantile(pw_Fe, .25), q75 = quantile(pw_Fe, .75),
                        share_pw_Fe_gt100 = mean(pw_Fe > 100), median_Fe_S_pw = median(Fe_S_pw, na.rm = TRUE),
                        median_Fe_P_pw = median(Fe_P_pw, na.rm = TRUE), share_Fe_P_pw_gt1 = mean(Fe_P_pw > 1, na.rm = TRUE),
                        median_pw_P = median(pw_P, na.rm = TRUE))]
}
pw_fe <- rbindlist(list(
  pwfe_vat(d)[, `:=`(region = 'all', pw_S_class = 'all')],
  d[, pwfe_vat(.SD), by = region][, pw_S_class := 'all'],
  d[!is.na(pw_S_class), pwfe_vat(.SD), by = .(region, pw_S_class)]
), use.names = TRUE, fill = TRUE)
pw_fe[, p_west_vs_east := wilcox.test(pw_Fe ~ region, d[is.finite(pw_Fe)], exact = FALSE)$p.value]
m_icc <- lme4::lmer(log1p(pw_Fe) ~ 1 + (1 | area), d[is.finite(pw_Fe)])
v_icc <- as.data.frame(lme4::VarCorr(m_icc))$vcov
pw_fe[, icc_area := v_icc[1] / sum(v_icc)]

#' Spearman-correlatie van log(1 + poriewater-Fe) met een variabele, over alle
#' sloten en binnen gebieden (per gebied gecentreerd)
#'
#' @param k Kolomnaam in `d`.
#' @param log_y Logaritme (log1p) van de variabele nemen voor het centreren.
#' @return data.table met n, rho, p, rho_within en p_within.
spearman_pwfe <- function(k, log_y = TRUE) {
  z <- d[, .(area, x = log1p(pw_Fe), y = get(k))][is.finite(x) & is.finite(y)]
  if (log_y) z[, y := log1p(y)]
  t1 <- suppressWarnings(cor.test(z$x, z$y, method = 'spearman'))
  z[, `:=`(xc = x - mean(x), yc = y - mean(y)), by = area]
  t2 <- suppressWarnings(cor.test(z$xc, z$yc, method = 'spearman'))
  data.table(variable = k, n = nrow(z), rho = unname(t1$estimate), p = t1$p.value,
             rho_within = unname(t2$estimate), p_within = t2$p.value)
}
pw_fe_cor <- rbindlist(list(
  spearman_pwfe('dest_S'), spearman_pwfe('xrf_S'), spearman_pwfe('pw_S'), spearman_pwfe('dest_Fe'),
  spearman_pwfe('xrf_Fe'), spearman_pwfe('redox_ph7', log_y = FALSE), spearman_pwfe('pw_Cl'), spearman_pwfe('pw_P')
))
pw_fe_cor[, `:=`(p_holm = p.adjust(p, 'holm'), p_within_holm = p.adjust(p_within, 'holm'))]

fwrite(merge(ratio_summary, ratio_test, by = 'variable', all.x = TRUE), 'tables/a4_fe_s_p_summary.csv', sep = ';', dec = ',')
fwrite(pw_fe, 'tables/a4_porewater_fe.csv', sep = ';', dec = ',')
fwrite(pw_fe_cor, 'tables/a4_porewater_fe_correlations.csv', sep = ';', dec = ',')
fwrite(ba, 'tables/a4_bland_altman.csv', sep = ';', dec = ',')
fwrite(free_fe, 'tables/a4_free_fe.csv', sep = ';', dec = ',')
fwrite(cors, 'tables/a4_correlations.csv', sep = ';', dec = ',')

# Figuren -------------------------------------------------------------------
labels_var <- c(Fe_S_dest = 'Fe/S solid (digestion)', Fe_S_pw = 'Fe/S pore water',
                Fe_P_dest = 'Fe/P solid (digestion)', Fe_P_pw = 'Fe/P pore water')
pl <- dl[variable %in% names(labels_var)]
pl[, variable := factor(variable, levels = names(labels_var), labels = labels_var)]
ref <- data.table(variable = factor(labels_var, levels = labels_var), yint = c(1, 1, 10, 1))
p_a4 <- ggplot(pl, aes(x = region, y = value, fill = region)) +
  geom_hline(data = ref, aes(yintercept = yint), colour = palette_nmi()[['nmi_dgrey']], linetype = 'dashed') +
  geom_boxplot(outlier.size = 0.5, outlier.alpha = 0.4, linewidth = 0.3) +
  facet_wrap(~variable, nrow = 1) +
  scale_fill_manual(values = kleuren_regio, guide = 'none') +
  scale_x_discrete(labels = c(west = 'West', east = 'East')) +
  scale_y_log10(labels = scales::label_number(drop0trailing = TRUE)) +
  labs(x = NULL, y = 'Molar ratio',
       caption = 'Dashed: Fe/S = 1 (all Fe as FeS); Fe/P solid = 10; Fe/P pore water = 1 (indicative)')
ggsave_nmi('figures/a4_fe_s_p_ratios.png', plot = p_a4, width = 16, height = 9, units = 'cm', dpi = 300)

bal <- rbindlist(list(
  d[, .(site_id, region, element = 'Fe', dest = dest_Fe, xrf = xrf_Fe)],
  d[, .(site_id, region, element = 'P', dest = dest_P, xrf = xrf_P)],
  d[, .(site_id, region, element = 'S', dest = dest_S, xrf = xrf_S)]
))[is.finite(dest) & is.finite(xrf) & dest > 0 & xrf > 0]
bal[, `:=`(mean_log = (log10(dest) + log10(xrf)) / 2, diff_log = log10(xrf) - log10(dest))]
ba_lines <- ba[, .(element, bias = log10(bias_factor), lo = log10(loa_low), hi = log10(loa_high))]
p_a4b <- ggplot(bal, aes(x = mean_log, y = diff_log, colour = region)) +
  geom_hline(yintercept = 0, colour = palette_nmi()[['nmi_dgrey']]) +
  geom_hline(data = ba_lines, aes(yintercept = bias), linetype = 'dashed', colour = palette_nmi()[['nmi_dgreen']]) +
  geom_hline(data = ba_lines, aes(yintercept = lo), linetype = 'dotted', colour = palette_nmi()[['nmi_dgreen']]) +
  geom_hline(data = ba_lines, aes(yintercept = hi), linetype = 'dotted', colour = palette_nmi()[['nmi_dgreen']]) +
  geom_point(size = 1, alpha = 0.6) +
  facet_wrap(~element, scales = 'free_x') +
  scale_colour_manual(values = kleuren_regio, name = 'Region', labels = c(west = 'West', east = 'East')) +
  labs(x = 'Mean of log10(XRF) and log10(digestion) (mol/kg)', y = 'log10(XRF) - log10(digestion)',
       caption = 'Dashed: mean bias; dotted: 95% limits of agreement')
ggsave_nmi('figures/a4_bland_altman.png', plot = p_a4b, width = 16, height = 8, units = 'cm', dpi = 300)

p_a4c <- ggplot(d[is.finite(Fe_P_pw) & pw_P > 0], aes(x = Fe_P_pw, y = pw_P, colour = region)) +
  geom_vline(xintercept = 1, colour = palette_nmi()[['nmi_dgrey']], linetype = 'dashed') +
  geom_point(size = 1.2, alpha = 0.6) +
  scale_colour_manual(values = kleuren_regio, name = 'Region', labels = c(west = 'West', east = 'East')) +
  scale_x_log10() + scale_y_log10() +
  labs(x = 'Fe/P in pore water (mol/mol)', y = 'Pore-water P (umol/l)')
ggsave_nmi('figures/a4_porewater_p.png', plot = p_a4c, width = 16, height = 10, units = 'cm', dpi = 300)

dfe <- d[is.finite(pw_Fe) & is.finite(dest_S) & dest_S > 0]
p_a4d_a <- ggplot(dfe, aes(x = dest_S * 1000, y = pmax(pw_Fe, 1), colour = region)) +
  geom_point(size = 1.2, alpha = 0.6) +
  scale_colour_manual(values = kleuren_regio, name = 'Region', labels = c(west = 'West', east = 'East')) +
  scale_x_log10() + scale_y_log10() +
  labs(x = 'S in sludge (mmol/kg, digestion)', y = 'Pore-water Fe (umol/l)', tag = 'A') +
  grid_lines_nmi(TRUE, 'xy')
p_a4d_b <- ggplot(dfe[is.finite(Fe_P_pw) & Fe_P_pw > 0], aes(x = dest_S * 1000, y = Fe_P_pw, colour = region)) +
  geom_hline(yintercept = 1, colour = palette_nmi()[['nmi_dgrey']], linetype = 'dashed') +
  geom_point(size = 1.2, alpha = 0.6) +
  scale_colour_manual(values = kleuren_regio, name = 'Region', labels = c(west = 'West', east = 'East')) +
  scale_x_log10() + scale_y_log10(labels = scales::label_number(drop0trailing = TRUE)) +
  labs(x = 'S in sludge (mmol/kg, digestion)', y = 'Fe/P in pore water (mol/mol)', tag = 'B') +
  grid_lines_nmi(TRUE, 'xy')
p_a4d <- (p_a4d_a + p_a4d_b + plot_layout(guides = 'collect')) & theme(legend.position = 'bottom')
ggsave_nmi('figures/a4_porewater_fe.png', plot = p_a4d, width = 16, height = 9, units = 'cm', dpi = 300)

message('A4: n sloten = ', nrow(d))
print(pw_fe[, .(region, pw_S_class, n, median_pw_Fe = round(median_pw_Fe), q25 = round(q25), q75 = round(q75),
                share_gt100 = round(share_pw_Fe_gt100, 2), Fe_P_pw = round(median_Fe_P_pw, 2), share_FeP_gt1 = round(share_Fe_P_pw_gt1, 2),
                pw_P = round(median_pw_P), p_region = signif(p_west_vs_east, 2), icc = round(icc_area, 2))])
print(pw_fe_cor[, .(variable, n, rho = round(rho, 2), p_holm = signif(p_holm, 2), rho_within = round(rho_within, 2), p_within_holm = signif(p_within_holm, 2))])
print(ratio_summary[, .(variable, region, n, median = signif(median, 3), q25 = signif(q25, 3), q75 = signif(q75, 3))])
print(ratio_test); print(ba); print(free_fe); print(cors)
