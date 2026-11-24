# 09_a9_wp2_change.R --------------------------------------------------------
# A9 WP2-herhaalmetingen 2024-2026 op dezelfde locaties: verandering van P-AL in
# het slib (log-ratio 2026/2024) tegen de verandering in redox en
# watertemperatuur binnen de sloot. Daarnaast P-totaal en poriewater-P.
# Beheer (Behandeling) wordt alleen als kleur getoond; de beheereffecten zelf
# staan in rapport_WP2_VeeST.qmd. Model: delta log P-AL ~ delta redox +
# delta temperatuur + (1 | gebied); Spearman-correlaties als controle.
#
# Uitvoer: figures/a9_wp2_change.png, tables/a9_wp2_change_summary.csv,
#   tables/a9_wp2_change_model.csv

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
suppressPackageStartupMessages({ library(lme4); library(lmerTest) })
tb <- laad_pub_data()

site <- tb$dt_site[wp == 'WP2', .(site_id, area, region, treatment)]
sed  <- tb$dt_sed[year %in% c(2024, 2026), .(site_id, year, P_AL, P_tot = dest_P * 1000)]
pw   <- tb$dt_pw[year %in% c(2024, 2026), .(site_id, year, pw_P)]
phys <- tb$dt_phys[year %in% c(2024, 2026), .(site_id, year, redox_ph7, water_temp, water_depth, sludge_thickness, date)]
d <- Reduce(function(x, y) merge(x, y, by = c('site_id', 'year'), all = TRUE), list(sed, pw, phys))
d <- merge(d, site, by = 'site_id')
w <- dcast(d, site_id + area + region + treatment ~ year, value.var = c('P_AL', 'P_tot', 'pw_P', 'redox_ph7', 'water_temp', 'water_depth', 'sludge_thickness', 'date'))
w[, `:=`(
  d_log_P_AL = log(P_AL_2026 / P_AL_2024), d_log_P_tot = log(P_tot_2026 / P_tot_2024), d_log_pw_P = log(pw_P_2026 / pw_P_2024),
  d_redox = redox_ph7_2026 - redox_ph7_2024, d_temp = water_temp_2026 - water_temp_2024,
  d_depth = water_depth_2026 - water_depth_2024, d_sludge = sludge_thickness_2026 - sludge_thickness_2024,
  d_days = as.numeric(as.Date(date_2026) - as.Date(date_2024))
)]
w[, beheer := fcase(grepl('NVO', treatment), 'NVO', grepl('AF', treatment), 'fenced', grepl('^M', treatment), 'minimal', default = 'regular')]
saveRDS(w, paste0(pub_dir, 'a9_wp2_change_site.rds'))

# Samenvatting van de veranderingen en toetsen ---------------------------------
vars <- c('d_log_P_AL', 'd_log_P_tot', 'd_log_pw_P', 'd_redox', 'd_temp', 'd_depth', 'd_sludge')
dl <- melt(w, id.vars = c('site_id', 'area', 'region'), measure.vars = vars)[is.finite(value)]
summ <- dl[, .(n = .N, median = median(value), q25 = quantile(value, .25), q75 = quantile(value, .75),
               p_vs_0 = wilcox.test(value, exact = FALSE)$p.value), by = variable]
summ[, p_holm := p.adjust(p_vs_0, 'holm')]
cors <- rbindlist(lapply(c('d_log_P_AL', 'd_log_P_tot', 'd_log_pw_P'), function(y) {
  rbindlist(lapply(c('d_redox', 'd_temp', 'd_depth', 'd_sludge'), function(x) {
    ok <- is.finite(w[[y]]) & is.finite(w[[x]])
    ct <- cor.test(w[[y]][ok], w[[x]][ok], method = 'spearman', exact = FALSE)
    data.table(response = y, predictor = x, n = sum(ok), rho = ct$estimate, p = ct$p.value)
  }))
}))
cors[, p_holm := p.adjust(p, 'holm'), by = response]
# Gemengd model
dm <- w[is.finite(d_log_P_AL) & is.finite(d_redox) & is.finite(d_temp)]
dm[, `:=`(z_redox = as.numeric(scale(d_redox)), z_temp = as.numeric(scale(d_temp)))]
m <- lmerTest::lmer(d_log_P_AL ~ z_redox + z_temp + (1 | area), data = dm)
cf <- as.data.table(summary(m)$coefficients, keep.rownames = 'term')
setnames(cf, c('term', 'estimate', 'se', 'df', 't', 'p'))
cf[, n := nrow(dm)]
fwrite(summ, 'tables/a9_wp2_change_summary.csv', sep = ';', dec = ',')
fwrite(rbindlist(list(cors, cf[, .(response = 'd_log_P_AL (mixed model)', predictor = term, n, rho = estimate, p, p_holm = NA_real_)]), use.names = TRUE, fill = TRUE),
       'tables/a9_wp2_change_model.csv', sep = ';', dec = ',')

# Figuur -------------------------------------------------------------------------
pl <- melt(w[is.finite(d_log_P_AL)], id.vars = c('site_id', 'region', 'beheer', 'd_log_P_AL'), measure.vars = c('d_redox', 'd_temp'))
pl[, variable := factor(variable, levels = c('d_redox', 'd_temp'), labels = c('Change in sludge redox (mV, pH 7)', 'Change in water temperature (K)'))]
p_a9 <- ggplot(pl, aes(x = value, y = d_log_P_AL)) +
  geom_hline(yintercept = 0, colour = palette_nmi()[['nmi_dgrey']], linetype = 'dashed') +
  geom_vline(xintercept = 0, colour = palette_nmi()[['nmi_dgrey']], linetype = 'dashed') +
  geom_point(aes(colour = beheer), size = 1.6, alpha = 0.8) +
  geom_smooth(method = 'lm', se = TRUE, colour = palette_nmi()[['nmi_dgreen']], fill = palette_nmi()[['nmi_lgreen']], alpha = 0.25, linewidth = 0.6) +
  facet_wrap(~variable, scales = 'free_x') +
  scale_col_nmi(name = 'Management') +
  labs(x = NULL, y = 'log(P-AL sludge 2026 / 2024)')
ggsave_nmi('figures/a9_wp2_change.png', plot = p_a9, width = 16, height = 9, units = 'cm', dpi = 300)

message('A9: n WP2-sloten met P-AL in 2024 en 2026 = ', sum(is.finite(w$d_log_P_AL)))
print(summ[, .(variable, n, median = signif(median, 3), q25 = signif(q25, 3), q75 = signif(q75, 3), p_holm = signif(p_holm, 2))])
print(cors[, .(response, predictor, n, rho = round(rho, 2), p_holm = signif(p_holm, 2))])
print(cf)
