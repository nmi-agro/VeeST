# 08_a10_assendelft.R -------------------------------------------------------
# A10 Mariene kwel in Assendelft: molaire Mg/Cl, Na/Cl en S/Cl (sulfaat) in het
# poriewater van het slib, Cl zelf, en P in oever en slib (P-AL, P-totaal,
# poriewater-P) voor Assendelft tegenover de rest van de dataset en tegenover
# de overige westelijke gebieden. Referentie: zeewaterverhoudingen Mg/Cl 0,097,
# Na/Cl 0,86 en SO4/Cl 0,052 (mol/mol). Toetsen: Wilcoxon, Holm-correctie.
#
# Uitvoer: figures/a10_assendelft_ratios.png, figures/a10_assendelft_p.png,
#   tables/a10_assendelft.csv

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
tb <- laad_pub_data()
zeewater <- c(Mg_Cl = 0.097, Na_Cl = 0.86, S_Cl = 0.052)

sed  <- campagne(tb$dt_sed, tb)[, .(site_id, area, region, P_AL_sludge = P_AL, P_tot_sludge = dest_P * 1000, xrf_Ca_sludge = xrf_Ca)]
pw   <- campagne(tb$dt_pw, tb)[, .(site_id, Cl = pw_Cl, Mg_Cl = pw_Mg / pw_Cl, Na_Cl = pw_Na / pw_Cl, S_Cl = pw_S / pw_Cl, pw_P)]
bank <- campagne(tb$dt_bank, tb)[layer == 'top', .(site_id, P_AL_bank = P_AL, P_tot_bank = xrf_P * 1000, Mg_exch_bank = Mg_exch, Ca_exch_bank = Ca_exch)]
d <- Reduce(function(x, y) merge(x, y, by = 'site_id'), list(sed, pw, bank))
d[, group := fcase(area == 'Assendelft', 'Assendelft', region == 'west', 'other west', default = 'east')]
d[, group := factor(group, levels = c('Assendelft', 'other west', 'east'))]
vars <- c('Cl', 'Mg_Cl', 'Na_Cl', 'S_Cl', 'P_AL_sludge', 'P_tot_sludge', 'pw_P', 'P_AL_bank', 'P_tot_bank', 'Mg_exch_bank', 'Ca_exch_bank')
dl <- melt(d, id.vars = c('site_id', 'area', 'group'), measure.vars = vars)[is.finite(value)]
tab <- dl[, .(n = .N, median = median(value), q25 = quantile(value, .25), q75 = quantile(value, .75)), by = .(variable, group)]
tests <- dl[, .(
  p_vs_rest = wilcox.test(value[group == 'Assendelft'], value[group != 'Assendelft'], exact = FALSE)$p.value,
  p_vs_other_west = wilcox.test(value[group == 'Assendelft'], value[group == 'other west'], exact = FALSE)$p.value
), by = variable]
tests[, `:=`(p_holm_rest = p.adjust(p_vs_rest, 'holm'), p_holm_other_west = p.adjust(p_vs_other_west, 'holm'))]
tab_w <- dcast(tab, variable ~ group, value.var = c('n', 'median', 'q25', 'q75'))
fwrite(merge(tab_w, tests, by = 'variable'), 'tables/a10_assendelft.csv', sep = ';', dec = ',')

labels_var <- c(Cl = 'Cl (umol/l)', Mg_Cl = 'Mg/Cl', Na_Cl = 'Na/Cl', S_Cl = 'S/Cl')
ref <- data.table(variable = factor(names(zeewater), levels = names(labels_var)), yint = zeewater)
kleuren_groep <- c('Assendelft' = palette_nmi()[['nmi_orange']], 'other west' = palette_nmi()[['nmi_turkois']], 'east' = palette_nmi()[['nmi_dgrey']])
p_a10 <- ggplot(dl[variable %in% names(labels_var)], aes(x = group, y = value, fill = group)) +
  geom_hline(data = ref, aes(yintercept = yint), colour = palette_nmi()[['nmi_blue']], linetype = 'dashed') +
  geom_boxplot(outlier.size = 0.5, outlier.alpha = 0.4, linewidth = 0.3) +
  facet_wrap(~variable, nrow = 1, scales = 'free_y', labeller = labeller(variable = labels_var)) +
  scale_fill_manual(values = kleuren_groep, guide = 'none') +
  scale_y_log10(labels = scales::label_number(drop0trailing = TRUE)) +
  labs(x = NULL, y = 'Pore water (molar ratio or concentration)', caption = 'Dashed: seawater ratio') +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave_nmi('figures/a10_assendelft_ratios.png', plot = p_a10, width = 16, height = 9, units = 'cm', dpi = 300)

labels_p <- c(P_AL_sludge = 'P-AL sludge', P_tot_sludge = 'Total P sludge', pw_P = 'Pore-water P (umol/l)', P_AL_bank = 'P-AL bank 0-25', P_tot_bank = 'Total P bank 0-25')
p_a10b <- ggplot(dl[variable %in% names(labels_p)], aes(x = group, y = value, fill = group)) +
  geom_boxplot(outlier.size = 0.5, outlier.alpha = 0.4, linewidth = 0.3) +
  facet_wrap(~variable, nrow = 1, scales = 'free_y', labeller = labeller(variable = labels_p)) +
  scale_fill_manual(values = kleuren_groep, guide = 'none') +
  scale_y_log10(labels = scales::label_number(drop0trailing = TRUE)) +
  labs(x = NULL, y = 'P (mmol/kg unless stated)') +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave_nmi('figures/a10_assendelft_p.png', plot = p_a10b, width = 16, height = 9, units = 'cm', dpi = 300)

message('A10: Assendelft n = ', d[group == 'Assendelft', .N], ', other west n = ', d[group == 'other west', .N], ', east n = ', d[group == 'east', .N])
print(dcast(tab[, .(variable, group, med = signif(median, 3))], variable ~ group, value.var = 'med'))
print(tests[, .(variable, p_holm_rest = signif(p_holm_rest, 2), p_holm_other_west = signif(p_holm_other_west, 2))])
