# 10b_b1_mineral_texture.R ---------------------------------------------------
# Uitbreiding van B1: draagkracht (indringingsweerstand, MPa) per dieptelaag
# van oever, insteek en perceel in relatie tot de minerale bijmenging van de
# oever, apart voor de oeverlagen 0-25 en 25-50 cm. Twee maten:
#   * TOC (g/kg): hoeveelheid minerale bijmenging (laag TOC = veel mineraal);
#   * Si/Al (mol/mol, XRF): soort bijmenging. Kwarts (zand) bevat geen Al,
#     kleimineralen hebben Si/Al ~1-3, dus hoog Si/Al = zandiger, laag =
#     kleiiger. Gecontroleerd tegen het kleigehalte van de minerale delen
#     (Z_CLAY_SA, LiaB-schatting). In bijna puur veen drijft biogeen Si
#     (diatomeeën, fytolieten) Si/Al op; daarom ook een variant met alleen
#     mineraalrijke monsters (TOC < 300 g/kg).
# Mineraaltype per oeverlaag: veen (TOC >= 300 g/kg, grens als in de
# veentypering), kleiig (TOC < 300 en Si/Al < 4) of zandig (TOC < 300 en
# Si/Al >= 4; 4 ligt rond de mediaan van de mineraalrijke monsters).
#
# Analyses per sectie en dieptebin, gebied als random effect:
#   1. continu, per oeverlaag:
#      log(weerstand) ~ z(TOC) + z(log Si/Al) + z(drooglegging) + z(dag) + (1 | gebied)
#   2. klassen, per oeverlaag voor het mineraaltype:
#      log(weerstand) ~ mineraaltype + voedselrijkdom + veendikteklasse +
#        z(drooglegging) + z(dag) + (1 | gebied)
#      F-toets per term (type III, Satterthwaite) en paarsgewijze verschillen
#      (emmeans, Tukey binnen het model, als verhouding van de weerstand).
#   3. ongecorrigeerd: Kruskal-Wallis per klasse (zoals in 10_b1).
#   4. gevoeligheid: zelfde termen (plus TOC 0-25 cm) zonder gebied, met regio
#      als vast effect (lm), naast het gemengde model met gebied.
# Holm-correctie over de zes dieptebins per sectie, oeverlaag en term.
# Veendikteklassen als in scripts/fig_veendikte.R: < 120, 120-300, >= 300 cm.
#
# Uitvoer (geen data per sloot, niets naar SharePoint):
#   tables/b1b_sial_clay_check.csv, tables/b1b_mineral_types.csv,
#   tables/b1b_class_crosstab.csv, tables/b1b_profiles_by_class.csv,
#   tables/b1b_class_tests_unadjusted.csv, tables/b1b_continuous_models.csv,
#   tables/b1b_class_models_anova.csv, tables/b1b_class_models_pairs.csv,
#   tables/b1b_area_sensitivity.csv,
#   figures/b1b_profiles_mineral_type.png, figures/b1b_coefs_toc_sial.png,
#   figures/b1b_class_tests.png

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
suppressPackageStartupMessages({ library(lme4); library(lmerTest); library(emmeans) })
tb <- laad_pub_data()

grens_toc  <- 300   # g C/kg, als in de veentypering
grens_sial <- 4     # mol/mol, rond de mediaan van de mineraalrijke monsters
niveaus_type <- c('peat', 'clayey', 'sandy')
niveaus_vd   <- c('< 120 cm', '120-300 cm', '>= 300 cm')

# Data -----------------------------------------------------------------------------
bank <- campagne(tb$dt_bank, tb)[, .(site_id, layer, TOC_gkg = TOC * mm[['C']], SiAl = xrf_Si / xrf_Al, clay_pct)]
bank[, mineral_type := factor(fcase(TOC_gkg >= grens_toc, 'peat', SiAl < grens_sial, 'clayey', default = 'sandy'),
                              levels = niveaus_type)]

# Controle Si/Al als zandindicator: samenhang met klei (% van minerale delen)
check <- rbind(
  bank[, .(subset = 'all', n = sum(complete.cases(SiAl, clay_pct)),
           rho_sial_clay = cor(SiAl, clay_pct, method = 'spearman', use = 'complete.obs'),
           rho_sial_toc = cor(SiAl, TOC_gkg, method = 'spearman', use = 'complete.obs'),
           rho_clay_toc = cor(clay_pct, TOC_gkg, method = 'spearman', use = 'complete.obs')), by = layer],
  bank[TOC_gkg < grens_toc, .(subset = 'TOC < 300 g/kg', n = sum(complete.cases(SiAl, clay_pct)),
           rho_sial_clay = cor(SiAl, clay_pct, method = 'spearman', use = 'complete.obs'),
           rho_sial_toc = cor(SiAl, TOC_gkg, method = 'spearman', use = 'complete.obs'),
           rho_clay_toc = cor(clay_pct, TOC_gkg, method = 'spearman', use = 'complete.obs')), by = layer]
)
fwrite(check, 'tables/b1b_sial_clay_check.csv', sep = ';', dec = ',')
types <- bank[, .(n = .N, TOC_gkg = median(TOC_gkg), SiAl = median(SiAl), clay_pct = median(clay_pct, na.rm = TRUE)),
              keyby = .(layer, mineral_type)]
fwrite(types, 'tables/b1b_mineral_types.csv', sep = ';', dec = ',')

bw <- dcast(bank, site_id ~ layer, value.var = c('TOC_gkg', 'SiAl', 'mineral_type'))
for (k in c('mineral_type_top', 'mineral_type_sub')) set(bw, j = k, value = factor(bw[[k]], levels = niveaus_type))

pen  <- campagne(tb$dt_pen$bins, tb)[, .(site_id, area, region, section, depth_bin, resistance)]
phys <- campagne(tb$dt_phys, tb)[, .(site_id, drainage_depth, date)]
peat <- tb$dt_peat[, .(site_id, trophic, peat_thickness_cm)]
peat[, vd_class := factor(fcase(peat_thickness_cm < 120, niveaus_vd[1], peat_thickness_cm < 300, niveaus_vd[2],
                                peat_thickness_cm >= 300, niveaus_vd[3]), levels = niveaus_vd)]
d <- Reduce(function(x, y) merge(x, y, by = 'site_id'), list(pen, bw, phys, peat))
d[, doy := as.integer(format(as.Date(date), '%j'))]
d[, depth_bin := factor(depth_bin, levels = c('[0,10]', '(10,20]', '(20,30]', '(30,40]', '(40,50]', '(50,85]'),
                        labels = c('0-10', '10-20', '20-30', '30-40', '40-50', '50-85'))]
d <- d[resistance > 0]
sites <- unique(d[, .(site_id, region, trophic, vd_class, mineral_type_top, mineral_type_sub)])

# Samenhang tussen de klassen (aantallen sloten)
kruis <- rbindlist(lapply(c('mineral_type_top', 'mineral_type_sub'), function(k) {
  rbind(sites[, .N, by = .(type = get(k), other = paste0('trophic: ', trophic))],
        sites[, .N, by = .(type = get(k), other = paste0('peat thickness: ', vd_class))],
        sites[, .N, by = .(type = get(k), other = paste0('region: ', region))])[, layer := sub('mineral_type_', '', k)]
}))
kruis <- dcast(kruis, layer + other ~ type, value.var = 'N', fill = 0)
fwrite(kruis, 'tables/b1b_class_crosstab.csv', sep = ';', dec = ',')

# 3. Beschrijvend en ongecorrigeerd per klasse ------------------------------------------
klassen <- c(mineral_type_top = 'mineral type (bank 0-25 cm)', mineral_type_sub = 'mineral type (bank 25-50 cm)',
             trophic = 'trophic class', vd_class = 'peat thickness class')
prof <- rbindlist(lapply(names(klassen), function(k) {
  d[!is.na(get(k)), .(n = .N, median = median(resistance), q25 = quantile(resistance, .25), q75 = quantile(resistance, .75)),
    by = .(section, depth_bin, class = as.character(get(k)))][, class_type := k]
}))
fwrite(prof, 'tables/b1b_profiles_by_class.csv', sep = ';', dec = ',')
kw <- rbindlist(lapply(names(klassen), function(k) {
  d[!is.na(get(k)), .(p = kruskal.test(resistance, get(k))$p.value), by = .(section, depth_bin)][, class_type := k]
}))
kw[, p_holm := p.adjust(p, 'holm'), by = .(section, class_type)]
fwrite(kw, 'tables/b1b_class_tests_unadjusted.csv', sep = ';', dec = ',')

# 1. Continue modellen: TOC en Si/Al per oeverlaag -----------------------------------------
cont_pred <- c('TOC', 'logSiAl', 'drainage_depth', 'doy')

#' Gemengd model met TOC en Si/Al van één oeverlaag
#'
#' @param dd Subset (één sectie, dieptebin en oeverlaag), kolommen resistance,
#'   area en de voorspellers in `cont_pred`.
#' @return data.table met gestandaardiseerde effecten, BI en p.
pas_cont <- function(dd) {
  dd <- dd[complete.cases(dd[, c('resistance', cont_pred), with = FALSE])]
  dd[, (paste0('z_', cont_pred)) := lapply(.SD, function(x) as.numeric(scale(x))), .SDcols = cont_pred]
  f <- as.formula(paste('log(resistance) ~', paste(paste0('z_', cont_pred), collapse = ' + '), '+ (1 | area)'))
  m <- lmerTest::lmer(f, data = dd, REML = TRUE)
  cf <- as.data.table(summary(m)$coefficients, keep.rownames = 'term')[term != '(Intercept)']
  setnames(cf, c('term', 'estimate', 'se', 'df', 't', 'p'))
  ci <- confint(m, method = 'Wald')[cf$term, , drop = FALSE]
  cf[, `:=`(ci_low = ci[, 1], ci_high = ci[, 2], predictor = sub('^z_', '', term), n = nrow(dd))]
  cf[]
}
cont <- rbindlist(lapply(c('top', 'sub'), function(l) {
  dl <- copy(d)
  dl[, `:=`(TOC = get(paste0('TOC_gkg_', l)), logSiAl = log(get(paste0('SiAl_', l))))]
  alle <- dl[, pas_cont(.SD), by = .(section, depth_bin), .SDcols = c('resistance', 'area', cont_pred)][, subset := 'all']
  mr <- dl[TOC < grens_toc, pas_cont(.SD), by = .(section, depth_bin), .SDcols = c('resistance', 'area', cont_pred)][, subset := 'TOC < 300 g/kg']
  rbind(alle, mr)[, layer := l]
}))
cont[, p_holm := p.adjust(p, 'holm'), by = .(section, layer, subset, predictor)]
fwrite(cont[, .(layer, subset, section, depth_bin, predictor, n, estimate, se, ci_low, ci_high, p, p_holm)],
       'tables/b1b_continuous_models.csv', sep = ';', dec = ',')

# 2. Klassenmodellen: mineraaltype + voedselrijkdom + veendikte -----------------------------
#' Gemengd model met mineraaltype, voedselrijkdom en veendikteklasse
#'
#' @param dd Subset (één sectie en dieptebin) met kolom `mtype`.
#' @return list(anova = F-toetsen per term, pairs = paarsgewijze verhoudingen).
pas_klasse <- function(dd) {
  dd <- dd[complete.cases(dd[, .(resistance, mtype, trophic, vd_class, drainage_depth, doy)])]
  dd[, `:=`(z_drainage = as.numeric(scale(drainage_depth)), z_doy = as.numeric(scale(doy)))]
  m <- lmerTest::lmer(log(resistance) ~ mtype + trophic + vd_class + z_drainage + z_doy + (1 | area),
                      data = dd, REML = TRUE, contrasts = list(mtype = 'contr.sum', trophic = 'contr.sum', vd_class = 'contr.sum'))
  a <- as.data.table(anova(m, type = 3), keep.rownames = 'term')
  setnames(a, c('term', 'sumsq', 'meansq', 'numdf', 'dendf', 'F', 'p'))
  a[, n := nrow(dd)]
  pr <- rbindlist(lapply(c('mtype', 'trophic', 'vd_class'), function(f) {
    e <- summary(pairs(emmeans(m, f, type = 'response'), reverse = TRUE), infer = TRUE)
    e <- as.data.table(e)
    data.table(term = f, contrast = as.character(e$contrast), ratio = e$ratio,
               ci_low = e$lower.CL, ci_high = e$upper.CL, p_tukey = e$p.value)
  }))
  list(anova = a, pairs = pr)
}
emm_options(lmer.df = 'satterthwaite', msg.interaction = FALSE)
klasse_res <- list(); paren <- list()
for (l in c('top', 'sub')) {
  d[, mtype := get(paste0('mineral_type_', l))]
  for (s in levels(d$section)) for (b in levels(d$depth_bin)) {
    r <- pas_klasse(d[section == s & depth_bin == b])
    klasse_res[[length(klasse_res) + 1]] <- r$anova[, `:=`(layer = l, section = s, depth_bin = b)]
    paren[[length(paren) + 1]] <- r$pairs[, `:=`(layer = l, section = s, depth_bin = b)]
  }
}
d[, mtype := NULL]
an <- rbindlist(klasse_res)
an[, p_holm := p.adjust(p, 'holm'), by = .(layer, section, term)]
pairs_dt <- rbindlist(paren)
fwrite(an[, .(layer, section, depth_bin, term, n, numdf, dendf, F, p, p_holm)],
       'tables/b1b_class_models_anova.csv', sep = ';', dec = ',')
fwrite(pairs_dt[, .(layer, section, depth_bin, term, contrast, ratio, ci_low, ci_high, p_tukey)],
       'tables/b1b_class_models_pairs.csv', sep = ';', dec = ',')

# 4. Gevoeligheid: met of zonder gebied als random effect ----------------------------------
# Voedselrijkdom en veendikte verschillen vooral tussen gebieden. Het random effect
# voor gebied neemt dat verschil grotendeels over; zonder gebied (wel regio als vast
# effect) blijft het tussen-gebiedsverschil in de termen zitten.
gevoelig <- rbindlist(lapply(levels(d$section), function(s) rbindlist(lapply(levels(d$depth_bin), function(b) {
  dd <- d[section == s & depth_bin == b & complete.cases(trophic, vd_class, mineral_type_sub, TOC_gkg_top, drainage_depth, doy)]
  dd[, `:=`(z_drainage = as.numeric(scale(drainage_depth)), z_doy = as.numeric(scale(doy)), z_toc_top = as.numeric(scale(TOC_gkg_top)))]
  f_vast <- log(resistance) ~ mineral_type_sub + trophic + vd_class + z_toc_top + z_drainage + z_doy
  a_lm <- car::Anova(lm(update(f_vast, . ~ . + region), data = dd, contrasts = list(mineral_type_sub = 'contr.sum', trophic = 'contr.sum', vd_class = 'contr.sum')), type = 3)
  a_mm <- anova(lmerTest::lmer(update(f_vast, . ~ . + (1 | area)), data = dd, REML = TRUE), type = 3)
  v <- as.data.frame(lme4::VarCorr(lme4::lmer(log(resistance) ~ 1 + (1 | area), data = dd)))$vcov
  termen <- c('mineral_type_sub', 'trophic', 'vd_class', 'z_toc_top')
  data.table(section = s, depth_bin = b, n = nrow(dd), icc_area = v[1] / sum(v), term = termen,
             p_lm_region = a_lm[termen, 'Pr(>F)'], p_mixed_area = a_mm[termen, 'Pr(>F)'])
}))))
gevoelig[, `:=`(p_holm_lm_region = p.adjust(p_lm_region, 'holm'), p_holm_mixed_area = p.adjust(p_mixed_area, 'holm')),
         by = .(section, term)]
fwrite(gevoelig, 'tables/b1b_area_sensitivity.csv', sep = ';', dec = ',')

# Figuren ---------------------------------------------------------------------------
labels_sectie <- c(bank = 'Bank', edge = 'Edge', field = 'Field')
kleuren_type <- c(peat = palette_nmi()[['nmi_brown']], clayey = palette_nmi()[['nmi_blue']], sandy = palette_nmi()[['nmi_orange']])
rasterlijnen <- theme(panel.grid.major = element_line(colour = 'grey85', linewidth = 0.3))
diepte_mid <- c(5, 15, 25, 35, 45, 67.5)

n_type <- melt(sites[, .(site_id, top = mineral_type_top, sub = mineral_type_sub)], id.vars = 'site_id',
               variable.name = 'layer', value.name = 'class')[, .N, keyby = .(layer, class)]
lab_laag <- n_type[, .(lab = sprintf('Type from %s\n(peat %d, clayey %d, sandy %d)', labels_laag[as.character(layer[1])],
                                     N[class == 'peat'], N[class == 'clayey'], N[class == 'sandy'])), by = layer]
pp <- prof[class_type %in% c('mineral_type_top', 'mineral_type_sub')]
pp[, `:=`(layer = sub('mineral_type_', '', class_type), depth_mid = diepte_mid[as.integer(depth_bin)],
          class = factor(class, levels = niveaus_type))]
pp[, layer_lab := factor(lab_laag$lab[match(layer, lab_laag$layer)], levels = lab_laag$lab[match(c('top', 'sub'), lab_laag$layer)])]
st <- an[term == 'mtype', .(layer, section, depth_bin, p_holm)]
st[, `:=`(lab = fcase(p_holm < 0.001, '***', p_holm < 0.01, '**', p_holm < 0.05, '*', default = ''),
          depth_mid = diepte_mid[match(depth_bin, levels(d$depth_bin))])]
st[, layer_lab := factor(lab_laag$lab[match(layer, lab_laag$layer)], levels = levels(pp$layer_lab))]
st[, section := factor(section, levels = levels(d$section))]
x_ster <- pp[, .(x = max(q75) * 1.05), by = section]
st <- merge(st, x_ster, by = 'section')

p1 <- ggplot(pp, aes(x = median, y = depth_mid, colour = class, fill = class)) +
  geom_ribbon(aes(xmin = q25, xmax = q75), alpha = 0.12, colour = NA, orientation = 'y') +
  geom_path(linewidth = 0.8) + geom_point(size = 1.5) +
  geom_text(data = st, aes(x = x, y = depth_mid, label = lab), inherit.aes = FALSE, size = 3.2, hjust = 1) +
  facet_grid(layer_lab ~ section, scales = 'free_x', labeller = labeller(section = labels_sectie)) +
  scale_y_reverse(breaks = diepte_mid, labels = levels(d$depth_bin)) +
  scale_colour_manual(values = kleuren_type, name = 'Bank mineral type', aesthetics = c('colour', 'fill')) +
  labs(x = 'Penetration resistance (MPa), median and IQR', y = 'Depth (cm)',
       caption = paste0('Peat: TOC >= 300 g/kg; clayey: TOC < 300 and Si/Al < 4; sandy: TOC < 300 and Si/Al >= 4.\n',
                        'Stars: mineral type in mixed model with trophic class, peat thickness class, drainage depth,\n',
                        'day of year and area (random); Holm over depth bins. * p < 0.05, ** p < 0.01, *** p < 0.001.')) +
  rasterlijnen + theme(plot.caption = element_text(hjust = 0, size = 7))
ggsave_nmi('figures/b1b_profiles_mineral_type.png', plot = p1, width = 16, height = 15, units = 'cm', dpi = 300)

cc <- cont[predictor %in% c('TOC', 'logSiAl')]
cc[, `:=`(pred_lab = factor(fifelse(predictor == 'TOC', 'TOC', 'log Si/Al'), levels = c('TOC', 'log Si/Al')),
          layer_lab = factor(labels_laag[layer], levels = labels_laag),
          sig = factor(fifelse(p_holm < 0.05, 'p < 0.05 (Holm)', 'n.s.'), levels = c('p < 0.05 (Holm)', 'n.s.')),
          subset = factor(subset, levels = c('all', 'TOC < 300 g/kg')))]
p2 <- ggplot(cc, aes(x = depth_bin, y = estimate, colour = pred_lab, group = interaction(pred_lab, subset))) +
  geom_hline(yintercept = 0, colour = palette_nmi()[['nmi_dgrey']], linetype = 'dashed') +
  geom_pointrange(aes(ymin = ci_low, ymax = ci_high, shape = sig, linetype = subset),
                  position = position_dodge(width = 0.6), size = 0.25, fill = 'white') +
  facet_grid(layer_lab ~ section, labeller = labeller(section = labels_sectie)) +
  scale_colour_manual(values = c(TOC = palette_nmi()[['nmi_brown']], 'log Si/Al' = palette_nmi()[['nmi_orange']]), name = NULL) +
  scale_shape_manual(values = c('p < 0.05 (Holm)' = 16, 'n.s.' = 21), name = NULL, drop = FALSE) +
  scale_linetype_manual(values = c(all = 'solid', 'TOC < 300 g/kg' = 'dotted'), name = 'Samples') +
  labs(x = 'Depth (cm)', y = 'Standardised effect on log resistance (95% CI)') +
  guides(colour = guide_legend(order = 1), shape = guide_legend(order = 2), linetype = guide_legend(order = 3)) +
  rasterlijnen + theme(legend.position = 'bottom', legend.box = 'horizontal', legend.text = element_text(size = 8),
                       legend.title = element_text(size = 8), axis.text.x = element_text(angle = 30, hjust = 1))
ggsave_nmi('figures/b1b_coefs_toc_sial.png', plot = p2, width = 16, height = 11, units = 'cm', dpi = 300)

# p-waarden: ongecorrigeerd (Kruskal-Wallis) naast het gemengde model. Voedselrijkdom
# en veendikte uit het model met het mineraaltype van 25-50 cm.
term_lab <- c(mtype_top = 'Mineral type 0-25 cm', mtype_sub = 'Mineral type 25-50 cm',
              trophic = 'Trophic class', vd_class = 'Peat thickness class')
at <- rbind(
  kw[, .(term = sub('mineral_type_', 'mtype_', class_type), section = as.character(section),
         depth_bin = as.character(depth_bin), p_holm, analysis = 'Unadjusted (Kruskal-Wallis)')],
  an[term == 'mtype', .(term = paste0('mtype_', layer), section, depth_bin, p_holm, analysis = 'Mixed model')],
  an[layer == 'sub' & term %in% c('trophic', 'vd_class'), .(term, section, depth_bin, p_holm, analysis = 'Mixed model')]
)
at[, `:=`(term_lab = factor(term_lab[term], levels = rev(term_lab)),
          analysis = factor(analysis, levels = c('Unadjusted (Kruskal-Wallis)', 'Mixed model')),
          cat = cut(p_holm, c(0, 0.001, 0.01, 0.05, 0.1, 1.01), labels = c('< 0.001', '< 0.01', '< 0.05', '< 0.1', 'n.s.'), right = FALSE),
          section = factor(section, levels = levels(d$section)), depth_bin = factor(depth_bin, levels = levels(d$depth_bin)))]
p3 <- ggplot(at, aes(x = depth_bin, y = term_lab, fill = cat)) +
  geom_tile(colour = 'white') +
  geom_text(aes(label = fcase(p_holm < 0.001, '<.001', p_holm < 0.01, sub('^0', '', sprintf('%.3f', p_holm)), default = sprintf('%.2f', p_holm)),
                colour = cat %in% c('< 0.001', '< 0.01')), size = 2.1,
            show.legend = FALSE) +
  facet_grid(analysis ~ section, labeller = labeller(section = labels_sectie, analysis = label_wrap_gen(16))) +
  scale_fill_manual(values = c('< 0.001' = palette_nmi()[['nmi_dgreen']], '< 0.01' = '#5E9A3A', '< 0.05' = palette_nmi()[['nmi_lgreen']],
                               '< 0.1' = '#CFE7B9', 'n.s.' = 'grey95'), name = 'p (Holm)', drop = FALSE) +
  scale_colour_manual(values = c('TRUE' = 'white', 'FALSE' = 'black')) +
  labs(x = 'Depth (cm)', y = NULL,
       caption = paste0('Mixed model: log(resistance) ~ mineral type + trophic class + peat thickness class + drainage depth\n',
                        '+ day of year + (1 | area), F-test per term (type III). Holm over the six depth bins.')) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1), plot.caption = element_text(hjust = 0, size = 7),
        legend.text = element_text(size = 8), legend.title = element_text(size = 8))
ggsave_nmi('figures/b1b_class_tests.png', plot = p3, width = 16, height = 11, units = 'cm', dpi = 300)

# Samenvatting in de console ---------------------------------------------------------------
message('B1b: n sloten = ', uniqueN(d$site_id))
print(check); print(types); print(kruis)
print(dcast(an[term %in% names(term_lab), .(layer, section, depth_bin, term, p = signif(p_holm, 2))],
            layer + term + section ~ depth_bin, value.var = 'p'))
print(dcast(kw[, .(class_type, section, depth_bin, p = signif(p_holm, 2))], class_type + section ~ depth_bin, value.var = 'p'))
print(dcast(cont[predictor %in% c('TOC', 'logSiAl'), .(layer, subset, predictor, section, depth_bin, est = round(estimate, 2), p = signif(p_holm, 2))],
            layer + subset + predictor + section ~ depth_bin, value.var = c('est', 'p')))
print(pairs_dt[p_tukey < 0.05, .(layer, section, depth_bin, term, contrast, ratio = round(ratio, 2), p = signif(p_tukey, 2))])
for (k in names(klassen)) print(dcast(prof[class_type == k, .(section, depth_bin, class, m = round(median, 2))],
                                      section + depth_bin ~ class, value.var = 'm'))
print(dcast(gevoelig[, .(section, depth_bin, term, lm = signif(p_holm_lm_region, 2), mm = signif(p_holm_mixed_area, 2))],
            term + section ~ depth_bin, value.var = c('lm', 'mm')))
print(unique(gevoelig[, .(section, depth_bin, icc = round(icc_area, 2))]))
