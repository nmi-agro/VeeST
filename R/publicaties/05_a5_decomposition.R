# 05_a5_decomposition.R -----------------------------------------------------
# A5 Afbraakindicatoren:
#   * C/P (molair) van slib (C geschat uit organische stof) tegen de oever
#     (TOC); C/N alleen voor de oever (geen N-totaal in het slib);
#   * verlies of winst van C, P, Fe, S en Ca ten opzichte van Ti vergeleken met
#     wat het mengmodel (A2, twee bronnen) voorspelt: ratio observed/expected
#     = (X/Ti)_slib / (f_top (X/Ti)_top + f_sub (X/Ti)_sub). Kleiner dan 1 =
#     netto verlies (afbraak, uitspoeling), groter dan 1 = netto ophoping.
#
# Uitvoer: figures/a5_cp_ratio.png, figures/a5_observed_expected.png,
#   tables/a5_decomposition_summary.csv, tables/a5_observed_expected.csv,
#   (SharePoint) publicaties/a5_site.rds

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
tb <- laad_pub_data()
mix <- readRDS(paste0(pub_dir, 'a2_mix_site.rds'))[, .(site_id, f_top = f_top2, f_sub = f_sub2)]

sed <- campagne(tb$dt_sed, tb)[, .(site_id, area, region, campaign_year, compartment = 'sludge',
                                   C = C_est, P = xrf_P, N = NA_real_, Ti = xrf_Ti, Fe = xrf_Fe, S = xrf_S, Ca = xrf_Ca, OM_pct)]
bank <- campagne(tb$dt_bank, tb)[, .(site_id, area, region, campaign_year, compartment = fifelse(layer == 'top', 'bank_top', 'bank_sub'),
                                     C = TOC, P = xrf_P, N = TOC / CN, Ti = xrf_Ti, Fe = xrf_Fe, S = xrf_S, Ca = xrf_Ca, OM_pct = NA_real_)]
d <- rbindlist(list(sed, bank))
d[, `:=`(C_P = C / P, C_N = C / N, C_Ti = C / Ti)]
d[, compartment := factor(compartment, levels = c('sludge', 'bank_top', 'bank_sub'))]

# Observed / expected ten opzichte van het mengmodel ----------------------------
el <- c('C', 'P', 'Fe', 'S', 'Ca')
w <- dcast(melt(d[, c('site_id', 'compartment', 'Ti', el), with = FALSE], id.vars = c('site_id', 'compartment', 'Ti')),
           site_id + variable ~ compartment, value.var = c('value', 'Ti'))
w <- merge(w, mix, by = 'site_id')
w[, obs_exp := (value_sludge / Ti_sludge) / (f_top * value_bank_top / Ti_bank_top + f_sub * value_bank_sub / Ti_bank_sub)]
w <- merge(w, tb$dt_site[, .(site_id, area, region)], by = 'site_id')[is.finite(obs_exp) & obs_exp > 0]
w[, variable := factor(variable, levels = el)]
saveRDS(list(ratios = d, obs_exp = w), paste0(pub_dir, 'a5_site.rds'))

# Tabellen ------------------------------------------------------------------
rl <- melt(d, id.vars = c('site_id', 'region', 'compartment'), measure.vars = c('C_P', 'C_N', 'C_Ti'), variable.name = 'ratio')[is.finite(value)]
vat <- function(x, by) x[, .(n = .N, median = median(value), q25 = quantile(value, .25), q75 = quantile(value, .75)), by = by]
dec_summary <- rbindlist(list(vat(rl, c('ratio', 'compartment'))[, region := 'all'], vat(rl, c('ratio', 'compartment', 'region'))), use.names = TRUE, fill = TRUE)
cp_w <- dcast(rl[ratio == 'C_P'], site_id ~ compartment, value.var = 'value')
cp_test <- cp_w[, .(n = sum(complete.cases(sludge, bank_top)), median_ratio_sludge_top = median(sludge / bank_top, na.rm = TRUE),
                    p_top = wilcox.test(log(sludge), log(bank_top), paired = TRUE, exact = FALSE)$p.value,
                    median_ratio_sludge_sub = median(sludge / bank_sub, na.rm = TRUE),
                    p_sub = wilcox.test(log(sludge), log(bank_sub), paired = TRUE, exact = FALSE)$p.value)]
oe_summary <- w[, {
  p <- wilcox.test(log(obs_exp), mu = 0, exact = FALSE)$p.value
  .(n = .N, median = median(obs_exp), q25 = quantile(obs_exp, .25), q75 = quantile(obs_exp, .75), share_lt1 = mean(obs_exp < 1), p_vs_1 = p)
}, by = variable]
oe_summary[, p_holm := p.adjust(p_vs_1, 'holm')]
oe_region <- w[, .(n = .N, median = median(obs_exp), q25 = quantile(obs_exp, .25), q75 = quantile(obs_exp, .75)), by = .(variable, region)]
fwrite(dec_summary, 'tables/a5_decomposition_summary.csv', sep = ';', dec = ',')
fwrite(cp_test, 'tables/a5_cp_tests.csv', sep = ';', dec = ',')
fwrite(rbindlist(list(oe_summary[, region := 'all'], oe_region), use.names = TRUE, fill = TRUE), 'tables/a5_observed_expected.csv', sep = ';', dec = ',')

# Figuren -------------------------------------------------------------------
labels_comp <- c(sludge = 'Sludge', bank_top = 'Bank 0-25 cm', bank_sub = 'Bank 25-50 cm')
kleuren_comp <- c(sludge = palette_nmi()[['nmi_dgrey']], bank_top = kleuren_laag[['top']], bank_sub = kleuren_laag[['sub']])
p_a5 <- ggplot(rl[ratio %in% c('C_P', 'C_N')], aes(x = compartment, y = value, fill = compartment)) +
  geom_boxplot(outlier.size = 0.5, outlier.alpha = 0.4, linewidth = 0.3) +
  facet_wrap(~ratio, scales = 'free_y', labeller = labeller(ratio = c(C_P = 'C/P (mol/mol)', C_N = 'C/N (mol/mol)'))) +
  scale_fill_manual(values = kleuren_comp, guide = 'none') +
  scale_x_discrete(labels = labels_comp) +
  scale_y_log10(labels = scales::label_number(drop0trailing = TRUE)) +
  labs(x = NULL, y = 'Molar ratio', caption = 'Sludge C estimated from loss on ignition (OM/1.72); no total N in sludge')
ggsave_nmi('figures/a5_cp_ratio.png', plot = p_a5, width = 16, height = 9, units = 'cm', dpi = 300)

p_a5b <- ggplot(w, aes(x = variable, y = obs_exp, fill = region)) +
  geom_hline(yintercept = 1, colour = palette_nmi()[['nmi_dgrey']], linetype = 'dashed') +
  geom_boxplot(outlier.size = 0.5, outlier.alpha = 0.4, linewidth = 0.3) +
  scale_fill_manual(values = kleuren_regio, name = 'Region', labels = c(west = 'West', east = 'East')) +
  scale_x_discrete(labels = c(C = 'C*')) +
  scale_y_log10(breaks = c(0.1, 0.3, 1, 3, 10), labels = scales::label_number(drop0trailing = TRUE)) +
  labs(x = NULL, y = 'Observed / expected (X/Ti) from bank mixing',
       caption = 'Expected from the two-source mixing model (A2); < 1 net loss, > 1 net gain. * C estimated from LOI')
ggsave_nmi('figures/a5_observed_expected.png', plot = p_a5b, width = 16, height = 10, units = 'cm', dpi = 300)

message('A5: n sloten = ', uniqueN(d$site_id))
print(dec_summary[region == 'all', .(ratio, compartment, n, median = round(median, 1), q25 = round(q25, 1), q75 = round(q75, 1))])
print(cp_test)
print(oe_summary[, .(variable, n, median = round(median, 2), q25 = round(q25, 2), q75 = round(q75, 2), share_lt1 = round(share_lt1, 2), p_holm = signif(p_holm, 2))])
print(oe_region[, .(variable, region, n, median = round(median, 2))])
