# 10_b1_depth_models.R ------------------------------------------------------
# B1 Draagkracht (indringingsweerstand, MPa) per dieptelaag voor oever, insteek
# en perceel in relatie tot de veenchemie van de laag 25-50 cm (C/N,
# uitwisselbaar Ca, TOC), de veendikte (RWS/NOBV-kaart), de drooglegging en de
# meetdatum (dag van het jaar), met gebied als random effect:
#   log(weerstand) ~ z(CN) + z(Ca_exch) + z(TOC) + z(log veendikte) +
#     z(drooglegging) + z(dag) + (1 | gebied), per sectie en dieptebin.
# Beschrijvend: mediaan en IQR per trofieklasse (arm / midden / rijk) en
# mineraalklasse per dieptebin, vergeleken met het bestaande resultaat
# (perceel 50-85 cm: 0,55 / 0,49 / 0,44 MPa).
#
# Uitvoer: figures/b1_depth_profiles.png, figures/b1_depth_coefs.png,
#   tables/b1_profiles_by_class.csv, tables/b1_depth_models.csv,
#   (SharePoint) publicaties/b1_site_bins.rds

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
suppressPackageStartupMessages({ library(lme4); library(lmerTest); library(performance) })
tb <- laad_pub_data()

pen  <- campagne(tb$dt_pen$bins, tb)
bank <- campagne(tb$dt_bank, tb)[layer == 'sub', .(site_id, CN, Ca_exch, TOC_gkg = TOC * mm[['C']])]
phys <- campagne(tb$dt_phys, tb)[, .(site_id, drainage_depth, date, undercut_cm, sludge_thickness, slope_above)]
peat <- tb$dt_peat[, .(site_id, trophic, mineral, peat_class, peat_thickness_cm)]
d <- Reduce(function(x, y) merge(x, y, by = 'site_id'), list(pen, bank, phys, peat))
d[, doy := as.integer(format(as.Date(date), '%j'))]
d[, depth_bin := factor(depth_bin, levels = c('[0,10]', '(10,20]', '(20,30]', '(30,40]', '(40,50]', '(50,85]'),
                        labels = c('0-10', '10-20', '20-30', '30-40', '40-50', '50-85'))]
saveRDS(d, paste0(pub_dir, 'b1_site_bins.rds'))

# Beschrijvend per klasse ----------------------------------------------------------
#' Mediaan en IQR per sectie, dieptebin en klasse
#'
#' @param kol Naam van de klassekolom.
#' @return data.table.
prof_by <- function(kol) {
  dd <- d[!is.na(get(kol))]
  dd[, class := as.character(get(kol))]
  out <- dd[, .(n = .N, median = median(resistance), q25 = quantile(resistance, .25), q75 = quantile(resistance, .75)),
            by = .(section, depth_bin, class)]
  out[, class_type := kol]
  out[]
}
prof <- prof_by('trophic')
profiles <- rbindlist(list(prof, prof_by('mineral'), prof_by('region')))
kw <- d[!is.na(trophic), .(p_kruskal_trophic = kruskal.test(resistance, trophic)$p.value,
                           p_wilcox_mineral = wilcox.test(resistance ~ mineral, exact = FALSE)$p.value), by = .(section, depth_bin)]
kw[, `:=`(p_holm_trophic = p.adjust(p_kruskal_trophic, 'holm'), p_holm_mineral = p.adjust(p_wilcox_mineral, 'holm')), by = section]
fwrite(profiles, 'tables/b1_profiles_by_class.csv', sep = ';', dec = ',')
fwrite(kw, 'tables/b1_class_tests.csv', sep = ';', dec = ',')

# Gemengde modellen per sectie en dieptebin ------------------------------------------
pred <- c('CN', 'Ca_exch', 'TOC_gkg', 'log_peat', 'drainage_depth', 'doy')
label_pred <- c(CN = 'C/N (25-50 cm)', Ca_exch = 'Exchangeable Ca (25-50 cm)', TOC_gkg = 'TOC (25-50 cm)',
                log_peat = 'log peat thickness', drainage_depth = 'Drainage depth', doy = 'Day of year')
d[, log_peat := log(pmax(peat_thickness_cm, 5))]
dm <- d[complete.cases(d[, c('resistance', pred), with = FALSE]) & resistance > 0]
dm[, (paste0('z_', pred)) := lapply(.SD, function(x) as.numeric(scale(x))), .SDcols = pred]

#' Gemengd model voor één sectie en dieptebin
#'
#' @param dd Subset van de data.
#' @return data.table met gestandaardiseerde effecten, BI, p en R2.
pas_bin <- function(dd) {
  f <- as.formula(paste('log(resistance) ~', paste(paste0('z_', pred), collapse = ' + '), '+ (1 | area)'))
  m <- lmerTest::lmer(f, data = dd, REML = TRUE)
  cf <- as.data.table(summary(m)$coefficients, keep.rownames = 'term')[term != '(Intercept)']
  setnames(cf, c('term', 'estimate', 'se', 'df', 't', 'p'))
  ci <- confint(m, method = 'Wald')[cf$term, ]
  r2 <- performance::r2_nakagawa(m)
  cf[, `:=`(ci_low = ci[, 1], ci_high = ci[, 2], predictor = sub('^z_', '', term), n = nrow(dd),
            r2_marginal = r2$R2_marginal, r2_conditional = r2$R2_conditional)]
  cf[, p_holm := p.adjust(p, 'holm')]
  cf[]
}
models <- dm[, pas_bin(.SD), by = .(section, depth_bin), .SDcols = c('resistance', 'area', paste0('z_', pred))]
models[, label := label_pred[predictor]]
fwrite(models[, .(section, depth_bin, predictor, label, n, estimate, se, ci_low, ci_high, p, p_holm, r2_marginal, r2_conditional)],
       'tables/b1_depth_models.csv', sep = ';', dec = ',')

# Figuren ---------------------------------------------------------------------------
kleuren_trofie <- c(poor = palette_nmi()[['nmi_orange']], intermediate = palette_nmi()[['nmi_dgrey']], rich = palette_nmi()[['nmi_dgreen']])
labels_sectie <- c(bank = 'Bank', edge = 'Edge', field = 'Field')
pp <- prof[, depth_mid := c(5, 15, 25, 35, 45, 67.5)[as.integer(depth_bin)]]
pp[, class := factor(class, levels = c('poor', 'intermediate', 'rich'))]
p_b1 <- ggplot(pp, aes(x = median, y = depth_mid, colour = class, fill = class)) +
  geom_ribbon(aes(xmin = q25, xmax = q75), alpha = 0.15, colour = NA, orientation = 'y') +
  geom_path(linewidth = 0.8) + geom_point(size = 1.6) +
  facet_wrap(~section, labeller = labeller(section = labels_sectie)) +
  scale_y_reverse(breaks = c(5, 15, 25, 35, 45, 67.5), labels = c('0-10', '10-20', '20-30', '30-40', '40-50', '50-85')) +
  scale_colour_manual(values = kleuren_trofie, name = 'Peat trophic class', aesthetics = c('colour', 'fill')) +
  labs(x = 'Penetration resistance (MPa), median and IQR', y = 'Depth (cm)')
ggsave_nmi('figures/b1_depth_profiles.png', plot = p_b1, width = 16, height = 10, units = 'cm', dpi = 300)

models[, label := factor(label, levels = label_pred)]
models[, sig := fifelse(p_holm < 0.05, 'p < 0.05 (Holm)', 'n.s.')]
p_b1b <- ggplot(models, aes(x = depth_bin, y = estimate, colour = label, group = label)) +
  geom_hline(yintercept = 0, colour = palette_nmi()[['nmi_dgrey']], linetype = 'dashed') +
  geom_line(linewidth = 0.6) +
  geom_point(aes(shape = sig), size = 2, fill = 'white') +
  facet_wrap(~section, labeller = labeller(section = labels_sectie)) +
  scale_col_nmi(name = NULL) +
  scale_shape_manual(values = c('p < 0.05 (Holm)' = 16, 'n.s.' = 21), name = NULL) +
  labs(x = 'Depth (cm)', y = 'Standardised effect on log resistance') +
  theme(legend.position = 'bottom', legend.box = 'vertical', axis.text.x = element_text(angle = 30, hjust = 1))
ggsave_nmi('figures/b1_depth_coefs.png', plot = p_b1b, width = 16, height = 11, units = 'cm', dpi = 300)

message('B1: n sloten = ', uniqueN(d$site_id), ', in modellen = ', uniqueN(dm$site_id))
print(dcast(prof[section == 'field', .(depth_bin, class, med = round(median, 2))], depth_bin ~ class, value.var = 'med'))
print(dcast(prof[section == 'bank', .(depth_bin, class, med = round(median, 2))], depth_bin ~ class, value.var = 'med'))
print(kw)
print(models[p_holm < 0.05, .(section, depth_bin, predictor, est = round(estimate, 3), p_holm = signif(p_holm, 2), r2m = round(r2_marginal, 2), r2c = round(r2_conditional, 2))])
print(unique(models[, .(section, depth_bin, n, r2m = round(r2_marginal, 2), r2c = round(r2_conditional, 2))]))
