# 04_a4_fe_s_p.R ------------------------------------------------------------
# A4 IJzer, zwavel en fosfor in het slib:
#   * molaire Fe/S en Fe/P in de vaste fase (destructie B-Ware en XRF) en in
#     het poriewater;
#   * vrij ijzer = Fe_tot - S_tot (bovengrens voor Fe gebonden als FeS; in veen
#     is een deel van de S organisch, dus dit is een ondergrens voor vrij Fe);
#   * vergelijking destructie met XRF (Bland-Altman op log10-schaal) voor Fe, P
#     en S;
#   * poriewater-P tegen Fe/P in de vaste fase en in het poriewater (nalevering).
#
# Uitvoer: figures/a4_fe_s_p_ratios.png, figures/a4_bland_altman.png,
#   figures/a4_porewater_p.png, tables/a4_fe_s_p_summary.csv,
#   tables/a4_bland_altman.csv, tables/a4_free_fe.csv, tables/a4_correlations.csv,
#   (SharePoint) publicaties/a4_fe_s_p_site.rds

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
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

fwrite(merge(ratio_summary, ratio_test, by = 'variable', all.x = TRUE), 'tables/a4_fe_s_p_summary.csv', sep = ';', dec = ',')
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

message('A4: n sloten = ', nrow(d))
print(ratio_summary[, .(variable, region, n, median = signif(median, 3), q25 = signif(q25, 3), q75 = signif(q75, 3))])
print(ratio_test); print(ba); print(free_fe); print(cors)
