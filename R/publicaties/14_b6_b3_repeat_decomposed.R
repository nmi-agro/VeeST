# 14_b6_b3_repeat_decomposed.R ----------------------------------------------
# B6 Herhaalbaarheid van de draagkracht in WP2 (2024, 2025, 2026, zelfde
#   locaties): ICC per sectie en dieptebin uit log(weerstand) ~ 1 + (1 | sloot)
#   + (1 | jaar); mediane verandering per jaar.
# B3 Veraarding: dikte van de veraarde laag (dkvalg, cm) tegen de
#   indringingsweerstand van oever en perceel en tegen de trofieklasse.
#
# Uitvoer: figures/b6_repeatability.png, figures/b3_decomposed_layer.png,
#   tables/b6_icc.csv, tables/b6_year_change.csv, tables/b3_decomposed_layer.csv

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
suppressPackageStartupMessages({ library(lme4) })
tb <- laad_pub_data()

# B6 ------------------------------------------------------------------------------
wp2 <- tb$dt_site[wp == 'WP2', .(site_id, area, region)]
pen <- merge(tb$dt_pen$bins, wp2, by = 'site_id')[resistance > 0]
pen[, depth_bin := factor(depth_bin, levels = c('[0,10]', '(10,20]', '(20,30]', '(30,40]', '(40,50]', '(50,85]'),
                          labels = c('0-10', '10-20', '20-30', '30-40', '40-50', '50-85'))]
icc <- pen[, {
  m <- lme4::lmer(log(resistance) ~ 1 + (1 | site_id) + (1 | year), REML = TRUE)
  vc <- as.data.table(lme4::VarCorr(m))[, .(grp, vcov)]
  v <- setNames(vc$vcov, vc$grp)
  .(n_obs = .N, n_sites = uniqueN(site_id), icc_site = v[['site_id']] / sum(v), share_year = v[['year']] / sum(v),
    share_residual = v[['Residual']] / sum(v), cv_within = sqrt(exp(v[['Residual']]) - 1))
}, by = .(section, depth_bin)][order(section, depth_bin)]
yr <- dcast(pen, site_id + section + depth_bin ~ year, value.var = 'resistance')
yr_change <- yr[, .(n_24_25 = sum(!is.na(`2024`) & !is.na(`2025`)), ratio_25_24 = median(`2025` / `2024`, na.rm = TRUE),
                    n_24_26 = sum(!is.na(`2024`) & !is.na(`2026`)), ratio_26_24 = median(`2026` / `2024`, na.rm = TRUE),
                    p_26_24 = wilcox.test(log(`2026` / `2024`), exact = FALSE)$p.value), by = .(section, depth_bin)]
yr_change[, p_holm := p.adjust(p_26_24, 'holm')]
fwrite(icc, 'tables/b6_icc.csv', sep = ';', dec = ',')
fwrite(yr_change, 'tables/b6_year_change.csv', sep = ';', dec = ',')

labels_sectie <- c(bank = 'Bank', edge = 'Edge', field = 'Field')
icc_l <- melt(icc, id.vars = c('section', 'depth_bin'), measure.vars = c('icc_site', 'share_year', 'share_residual'), variable.name = 'component')
icc_l[, component := factor(component, levels = c('icc_site', 'share_year', 'share_residual'),
                            labels = c('between ditches (ICC)', 'between years', 'residual'))]
p_b6 <- ggplot(icc_l, aes(x = depth_bin, y = value, fill = component)) +
  geom_col(width = 0.7, colour = 'white', linewidth = 0.3) +
  facet_wrap(~section, labeller = labeller(section = labels_sectie)) +
  scale_fill_manual(values = c('between ditches (ICC)' = palette_nmi()[['nmi_dgreen']], 'between years' = palette_nmi()[['nmi_lgreen']],
                               'residual' = palette_nmi()[['nmi_dgrey']]), name = NULL) +
  scale_y_continuous(labels = scales::label_percent(), expand = expansion(mult = c(0, 0.02))) +
  labs(x = 'Depth (cm)', y = 'Share of variance (WP2 ditches, 2024-2026)') +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave_nmi('figures/b6_repeatability.png', plot = p_b6, width = 16, height = 9, units = 'cm', dpi = 300)

# B3 ------------------------------------------------------------------------------
phys <- campagne(tb$dt_phys, tb)[!is.na(decomposed_layer_cm), .(site_id, area, region, decomposed_layer_cm, drainage_depth)]
bc   <- campagne(tb$dt_pen$summary, tb)[, .(site_id, bc_bank, bc_field, bc_field_deep)]
peat <- tb$dt_peat[, .(site_id, trophic, mineral, peat_thickness_cm)]
b3 <- Reduce(function(x, y) merge(x, y, by = 'site_id'), list(phys, bc, peat))
b3_class <- b3[!is.na(trophic), .(n = .N, median_cm = median(decomposed_layer_cm), q25 = quantile(decomposed_layer_cm, .25), q75 = quantile(decomposed_layer_cm, .75)), by = trophic][order(trophic)]
b3_test <- b3[!is.na(trophic), .(p_kruskal_trophic = kruskal.test(decomposed_layer_cm, trophic)$p.value,
                                 p_wilcox_mineral = wilcox.test(decomposed_layer_cm ~ mineral, exact = FALSE)$p.value)]
b3_cor <- rbindlist(lapply(c('bc_bank', 'bc_field', 'bc_field_deep', 'drainage_depth', 'peat_thickness_cm'), function(k) {
  ok <- is.finite(b3[[k]])
  ct <- cor.test(b3$decomposed_layer_cm[ok], b3[[k]][ok], method = 'spearman', exact = FALSE)
  data.table(variable = k, n = sum(ok), rho = ct$estimate, p = ct$p.value)
}))
b3_cor[, p_holm := p.adjust(p, 'holm')]
fwrite(rbindlist(list(b3_class[, .(item = paste('trophic', trophic), n, value = median_cm, q25, q75)],
                      b3_cor[, .(item = paste('rho', variable), n, value = rho, q25 = NA_real_, q75 = NA_real_, p = p_holm)]), fill = TRUE),
       'tables/b3_decomposed_layer.csv', sep = ';', dec = ',')

kleuren_trofie <- c(poor = palette_nmi()[['nmi_orange']], intermediate = palette_nmi()[['nmi_dgrey']], rich = palette_nmi()[['nmi_dgreen']])
p_b3 <- ggplot(b3[!is.na(trophic)], aes(x = decomposed_layer_cm, y = bc_field_deep, colour = trophic)) +
  geom_point(size = 1.3, alpha = 0.7) +
  scale_colour_manual(values = kleuren_trofie, name = 'Peat trophic class') +
  scale_y_log10() +
  labs(x = 'Thickness of the decomposed (humified) peat layer (cm)', y = 'Field penetration resistance 50-85 cm (MPa)')
ggsave_nmi('figures/b3_decomposed_layer.png', plot = p_b3, width = 16, height = 10, units = 'cm', dpi = 300)

message('B6: n WP2-sloten = ', uniqueN(pen$site_id), '; B3: n sloten met veraarde laag = ', nrow(b3))
print(icc[, .(section, depth_bin, n_obs, n_sites, icc_site = round(icc_site, 2), share_year = round(share_year, 2), cv_within = round(cv_within, 2))])
print(yr_change[, .(section, depth_bin, n_24_26, ratio_26_24 = round(ratio_26_24, 2), p_holm = signif(p_holm, 2))])
print(b3_class); print(b3_test); print(b3_cor)
