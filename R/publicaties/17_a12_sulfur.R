# 17_a12_sulfur.R -----------------------------------------------------------
# A12 Zwavel in het profiel oever -> slib (rol van pyriet):
#   * S/Ti en S/TOC in de oeverlagen 0-25 en 25-50 cm en S/Ti in het slib;
#     S-verarming van de toplaag t.o.v. de ondergrond r_S = (S/Ti)top / (S/Ti)sub
#     (< 1: de geoxideerde toplaag heeft zwavel verloren, zoals bij oxidatie van
#     pyriet en organisch S boven de grondwaterstand);
#   * S/Fe in het slib (destructie): 1 = alle Fe als FeS, 2 = alle Fe als FeS2;
#   * Fe/S in de oeverlagen (XRF);
#   * sulfaatoverschot in het poriewater t.o.v. zeewater: S - 0,052 x Cl
#     (umol/l; totaal-S als bovengrens voor sulfaat);
#   * Spearman-correlaties over alle sloten en binnen gebieden (per gebied
#     gecentreerd): r_S en S ondergrond tegen drooglegging, slib-S tegen
#     oever-S, sulfaatoverschot tegen oever-S, EF_S tegen 1/r_S.
#
# Geen directe pyrietbepaling (AVS/CRS) beschikbaar: totaal-S omvat ook
# organisch S. XRF meet S ongeveer 0,58 x de destructie (A4); verhoudingen
# binnen één methode (XRF oever tegen XRF slib) zijn daar ongevoelig voor.
#
# Uitvoer: figures/a12_sulfur_profile.png, tables/a12_sulfur_summary.csv,
#   tables/a12_sulfur_shares.csv, tables/a12_sulfur_peat.csv,
#   tables/a12_sulfur_correlations.csv,
#   (SharePoint) publicaties/a12_sulfur_site.rds

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
suppressPackageStartupMessages(library(patchwork))
tb <- laad_pub_data()

zeewater_S_Cl <- 0.052   # SO4/Cl in zeewater (mol/mol), zelfde waarde als A10

bank <- dcast(campagne(tb$dt_bank, tb), site_id ~ layer,
              value.var = c('xrf_S', 'xrf_Fe', 'xrf_Ti', 'TOC', 'pH_CaCl2'))
sed  <- campagne(tb$dt_sed, tb)[, .(site_id, area, region, sed_S = xrf_S, sed_Ti = xrf_Ti,
                                    dest_S, dest_Fe, sed_pH = pH_CaCl2)]
pw   <- campagne(tb$dt_pw, tb)[, .(site_id, pw_S, pw_Cl)]
phys <- campagne(tb$dt_phys, tb)[, .(site_id, drainage_depth)]
peat <- tb$dt_peat[, .(site_id, trophic, mineral)]
d <- Reduce(function(x, y) merge(x, y, by = 'site_id', all.x = TRUE), list(sed, bank, pw, phys, peat))

d[, `:=`(
  S_Ti_top = xrf_S_top / xrf_Ti_top,
  S_Ti_sub = xrf_S_sub / xrf_Ti_sub,
  S_Ti_sed = sed_S / sed_Ti,
  S_TOC_top = xrf_S_top / TOC_top,
  S_TOC_sub = xrf_S_sub / TOC_sub,
  Fe_S_top = xrf_Fe_top / xrf_S_top,
  Fe_S_sub = xrf_Fe_sub / xrf_S_sub,
  S_Fe_sed = dest_S / dest_Fe,
  S_Cl_pw = pw_S / pw_Cl,
  S_excess_pw = pw_S - zeewater_S_Cl * pw_Cl
)]
d[, `:=`(r_S = S_Ti_top / S_Ti_sub, EF_S_top = S_Ti_sed / S_Ti_top, EF_S_sub = S_Ti_sed / S_Ti_sub)]
saveRDS(d, paste0(pub_dir, 'a12_sulfur_site.rds'))

# Tabellen ------------------------------------------------------------------
vars <- c('xrf_S_top', 'xrf_S_sub', 'sed_S', 'S_Ti_top', 'S_Ti_sub', 'S_Ti_sed', 'S_TOC_top', 'S_TOC_sub',
          'r_S', 'EF_S_top', 'EF_S_sub', 'Fe_S_top', 'Fe_S_sub', 'S_Fe_sed', 'S_Cl_pw', 'S_excess_pw',
          'pH_CaCl2_top', 'pH_CaCl2_sub', 'sed_pH')
dl <- melt(d, id.vars = c('site_id', 'area', 'region'), measure.vars = vars, variable.name = 'variable')[is.finite(value)]
vat <- function(x, by) x[, .(n = .N, median = median(value), q25 = quantile(value, .25), q75 = quantile(value, .75)), by = by]
s_summary <- rbindlist(list(vat(dl, 'variable')[, region := 'all'], vat(dl, c('variable', 'region'))),
                       use.names = TRUE, fill = TRUE)
s_test <- dl[, .(p_west_vs_east = wilcox.test(value ~ region, exact = FALSE)$p.value), by = variable]
s_test[, p_holm := p.adjust(p_west_vs_east, 'holm')]
s_summary <- merge(s_summary, s_test, by = 'variable', all.x = TRUE)

#' Aandelen en gepaarde toets per groep
#'
#' @param x data.table met de kolommen uit `d`.
#' @return data.table met het aandeel sloten met r_S < 1, S/Fe slib > 1 en > 2,
#'   S/Cl poriewater boven zeewater, en de gepaarde Wilcoxon-toets van log S/Ti
#'   toplaag tegen ondergrond.
aandelen <- function(x) {
  ok <- is.finite(x$S_Ti_top) & is.finite(x$S_Ti_sub)
  x[, .(n = .N,
        share_rS_lt1 = mean(r_S < 1, na.rm = TRUE),
        share_S_gt_Fe_sed = mean(S_Fe_sed > 1, na.rm = TRUE),
        share_S_gt_2Fe_sed = mean(S_Fe_sed > 2, na.rm = TRUE),
        share_SCl_gt_sea = mean(S_Cl_pw > zeewater_S_Cl, na.rm = TRUE),
        p_paired_top_sub = wilcox.test(log(x$S_Ti_top[ok]), log(x$S_Ti_sub[ok]), paired = TRUE)$p.value)]
}
s_shares <- rbindlist(list(aandelen(d)[, region := 'all'],
                           d[, aandelen(.SD), by = region]), use.names = TRUE, fill = TRUE)

s_peat <- d[!is.na(trophic) & !is.na(mineral), .(
  n = .N, S_sub = median(xrf_S_sub), S_TOC_sub = median(S_TOC_sub), r_S = median(r_S),
  pH_sub = median(pH_CaCl2_sub)
), keyby = .(trophic, mineral)]
s_peat_test <- d[!is.na(mineral), wilcox.test(xrf_S_sub ~ mineral, exact = FALSE)$p.value]

#' Spearman-correlatie over alle sloten en binnen gebieden
#'
#' @param x,y Kolomnamen in `d`.
#' @param log_x,log_y Logaritme nemen vóór het centreren binnen gebieden.
#' @return data.table met rho en p, totaal en binnen gebied (per gebied
#'   gecentreerde waarden).
spearman_binnen <- function(x, y, log_x = FALSE, log_y = FALSE) {
  z <- d[, .(area, x = get(x), y = get(y))][is.finite(x) & is.finite(y)]
  if (log_x) z[, x := log(x)]
  if (log_y) z[, y := log(y)]
  t1 <- suppressWarnings(cor.test(z$x, z$y, method = 'spearman'))
  z[, `:=`(xc = x - mean(x), yc = y - mean(y)), by = area]
  t2 <- suppressWarnings(cor.test(z$xc, z$yc, method = 'spearman'))
  data.table(x = x, y = y, n = nrow(z), rho = unname(t1$estimate), p = t1$p.value,
             rho_within = unname(t2$estimate), p_within = t2$p.value)
}
s_cor <- rbindlist(list(
  spearman_binnen('drainage_depth', 'r_S', log_y = TRUE),
  spearman_binnen('drainage_depth', 'xrf_S_sub', log_y = TRUE),
  spearman_binnen('xrf_S_top', 'sed_S', TRUE, TRUE),
  spearman_binnen('xrf_S_sub', 'sed_S', TRUE, TRUE),
  spearman_binnen('xrf_S_sub', 'S_excess_pw', log_x = TRUE),
  spearman_binnen('xrf_S_sub', 'pH_CaCl2_sub', log_x = TRUE),
  spearman_binnen('r_S', 'EF_S_top', TRUE, TRUE)
))
s_cor[, p_holm := p.adjust(p, 'holm')][, p_within_holm := p.adjust(p_within, 'holm')]

fwrite(s_summary, 'tables/a12_sulfur_summary.csv', sep = ';', dec = ',')
fwrite(s_shares, 'tables/a12_sulfur_shares.csv', sep = ';', dec = ',')
fwrite(s_peat, 'tables/a12_sulfur_peat.csv', sep = ';', dec = ',')
fwrite(s_cor, 'tables/a12_sulfur_correlations.csv', sep = ';', dec = ',')

# Figuur --------------------------------------------------------------------
comp_labels <- c(S_Ti_top = 'Bank 0-25 cm', S_Ti_sub = 'Bank 25-50 cm', S_Ti_sed = 'Sludge')
pa <- dl[variable %in% names(comp_labels)]
pa[, variable := factor(variable, levels = names(comp_labels), labels = comp_labels)]
p_a <- ggplot(pa, aes(x = variable, y = value, fill = region)) +
  geom_boxplot(outlier.size = 0.5, outlier.alpha = 0.4, linewidth = 0.3,
               position = position_dodge(width = 0.8), width = 0.7) +
  scale_fill_manual(values = kleuren_regio, name = 'Region', labels = c(west = 'West', east = 'East')) +
  scale_y_log10(labels = scales::label_number(drop0trailing = TRUE)) +
  labs(x = NULL, y = 'S/Ti (mol/mol, XRF)', tag = 'A')

pb <- dl[variable == 'S_Fe_sed']
ref_b <- data.table(y = c(1, 2), label = c('FeS', 'FeS[2]'))
p_b <- ggplot(pb, aes(x = region, y = value, fill = region)) +
  geom_hline(data = ref_b, aes(yintercept = y), colour = palette_nmi()[['nmi_dgrey']], linetype = 'dashed') +
  geom_boxplot(outlier.size = 0.5, outlier.alpha = 0.4, linewidth = 0.3, width = 0.5) +
  # labels rechts van de boxen, zodat ze niet achter een box vallen
  geom_text(data = ref_b, aes(x = 2.75, y = y, label = label), inherit.aes = FALSE, parse = TRUE,
            hjust = 1, vjust = -0.4, size = 3, colour = palette_nmi()[['nmi_dgrey']]) +
  scale_fill_manual(values = kleuren_regio, guide = 'none') +
  scale_x_discrete(labels = c(west = 'West', east = 'East'), expand = expansion(add = c(0.6, 0.8))) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = 'S/Fe in sludge (mol/mol)', tag = 'B')

p_a12 <- p_a + p_b + plot_layout(widths = c(2.2, 1))
ggsave_nmi('figures/a12_sulfur_profile.png', plot = p_a12, width = 16, height = 9, units = 'cm', dpi = 300)

message('A12: n sloten = ', nrow(d), '; Wilcoxon S onder: veen vs mineraalrijk p = ', signif(s_peat_test, 2))
print(s_summary[, .(variable, region, n, median = signif(median, 3), q25 = signif(q25, 3), q75 = signif(q75, 3),
                    p_holm = signif(p_holm, 2))])
print(s_shares); print(s_peat); print(s_cor)
