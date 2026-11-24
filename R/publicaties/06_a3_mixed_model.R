# 06_a3_mixed_model.R -------------------------------------------------------
# A3 Gemengd model voor de P-verrijking van het slib:
#   log(EF_P) en log(P-AL slib) ~ redox + waterdiepte + slibdikte +
#     watertemperatuur + log(EF_Fe) + log(C/P) + log(Ca/Cl) + log(Mg/Cl) +
#     log(S/Cl) + drooglegging + (1 | gebied)
# Predictoren gestandaardiseerd (z-scores); collineariteit met VIF; marginale en
# conditionele R2 (Nakagawa). Vooraf gekozen hoofdeffecten (H2, H3): redox,
# watertemperatuur, waterdiepte en log(EF_Fe), ongecorrigeerd; de overige
# termen Holm-gecorrigeerd. Binnen-gebiedseffecten: model met per gebied
# gecentreerde predictoren plus de gebiedsgemiddelden (Mundlak).
# EF_P en EF_Fe: drager Ti, oevertoplaag (A1). S/Cl in poriewater: totaal-S
# als maat voor sulfaat. Cl, Ca, Mg, S: poriewater umol/l.
#
# Uitvoer: figures/a3_mixed_model_coefs.png, tables/a3_mixed_model_coefs.csv,
#   tables/a3_mixed_model_within.csv, tables/a3_mixed_model_fit.csv, tables/a3_vif.csv

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
suppressPackageStartupMessages({ library(lme4); library(lmerTest); library(performance); library(car) })
tb <- laad_pub_data()

ef <- readRDS(paste0(pub_dir, 'a1_ef_site.rds'))[carrier == 'Ti' & layer == 'top' & element %in% c('P', 'Fe')]
ef_w <- dcast(ef, site_id ~ element, value.var = 'ef')
setnames(ef_w, c('P', 'Fe'), c('EF_P', 'EF_Fe'))
sed  <- campagne(tb$dt_sed, tb)[, .(site_id, area, region, campaign_year, P_AL, C_P = C_est / xrf_P)]
pw   <- campagne(tb$dt_pw, tb)[, .(site_id, Ca_Cl = pw_Ca / pw_Cl, Mg_Cl = pw_Mg / pw_Cl, S_Cl = pw_S / pw_Cl)]
phys <- campagne(tb$dt_phys, tb)[, .(site_id, redox_ph7, water_depth, sludge_thickness, water_temp, drainage_depth)]
d <- Reduce(function(x, y) merge(x, y, by = 'site_id'), list(sed, ef_w, pw, phys))
d[, `:=`(log_EF_P = log(EF_P), log_P_AL = log(P_AL), log_EF_Fe = log(EF_Fe), log_C_P = log(C_P),
         log_Ca_Cl = log(Ca_Cl), log_Mg_Cl = log(Mg_Cl), log_S_Cl = log(S_Cl))]
pred <- c('redox_ph7', 'water_depth', 'sludge_thickness', 'water_temp', 'log_EF_Fe', 'log_C_P',
          'log_Ca_Cl', 'log_Mg_Cl', 'log_S_Cl', 'drainage_depth')
vooraf <- c('redox_ph7', 'water_temp', 'water_depth', 'log_EF_Fe')
label_pred <- c(redox_ph7 = 'Redox sludge (mV, pH 7)', water_depth = 'Water depth', sludge_thickness = 'Sludge thickness',
                water_temp = 'Water temperature', log_EF_Fe = 'log EF Fe', log_C_P = 'log C/P sludge',
                log_Ca_Cl = 'log Ca/Cl pore water', log_Mg_Cl = 'log Mg/Cl pore water', log_S_Cl = 'log S/Cl pore water',
                drainage_depth = 'Drainage depth')
d <- d[complete.cases(d[, c('log_EF_P', 'log_P_AL', pred), with = FALSE])]
d[, (paste0('z_', pred)) := lapply(.SD, function(x) as.numeric(scale(x))), .SDcols = pred]
# Binnen-gebied (Mundlak): per gebied gecentreerd en gebiedsgemiddelde
d[, (paste0('w_', pred)) := lapply(.SD, function(x) x - mean(x)), .SDcols = paste0('z_', pred), by = area]
d[, (paste0('b_', pred)) := lapply(.SD, mean), .SDcols = paste0('z_', pred), by = area]
message('A3: n sloten met complete gegevens = ', nrow(d), ' in ', uniqueN(d$area), ' gebieden')

#' Pas het gemengde model toe op een responsvariabele
#'
#' @param resp Naam van de respons.
#' @param d Data.
#' @return list met model, coefficiententabel, VIF en R2.
pas_model <- function(resp, d) {
  f <- as.formula(paste(resp, '~', paste(paste0('z_', pred), collapse = ' + '), '+ (1 | area)'))
  m <- lmerTest::lmer(f, data = d, REML = TRUE)
  v <- car::vif(lm(as.formula(paste(resp, '~', paste(paste0('z_', pred), collapse = ' + '))), data = d))
  cf <- as.data.table(summary(m)$coefficients, keep.rownames = 'term')[term != '(Intercept)']
  setnames(cf, c('term', 'estimate', 'se', 'df', 't', 'p'))
  ci <- confint(m, method = 'Wald')[cf$term, ]
  cf[, `:=`(ci_low = ci[, 1], ci_high = ci[, 2], predictor = sub('^z_', '', term), response = resp)]
  cf[, prespecified := predictor %in% vooraf]
  cf[prespecified == FALSE, p_holm := p.adjust(p, 'holm')]
  cf[prespecified == TRUE, p_holm := p]
  cf[, vif := v[term]]
  r2 <- performance::r2_nakagawa(m)
  fw <- as.formula(paste(resp, '~', paste(c(paste0('w_', pred), paste0('b_', pred)), collapse = ' + '), '+ (1 | area)'))
  mw <- lmerTest::lmer(fw, data = d, REML = TRUE)
  cw <- as.data.table(summary(mw)$coefficients, keep.rownames = 'term')[grepl('^w_', term)]
  setnames(cw, c('term', 'estimate_within', 'se_within', 'df', 't', 'p_within'))
  cw[, `:=`(predictor = sub('^w_', '', term), response = resp)]
  list(model = m, coefs = cf, r2 = data.table(response = resp, n = nrow(d), n_area = uniqueN(d$area),
                                               r2_marginal = r2$R2_marginal, r2_conditional = r2$R2_conditional,
                                               icc_area = performance::icc(m)$ICC_adjusted),
       within = cw[, .(response, predictor, estimate_within, se_within, p_within)])
}

fits <- lapply(c('log_EF_P', 'log_P_AL'), pas_model, d = d)
coefs <- rbindlist(lapply(fits, `[[`, 'coefs'))
fit_tab <- rbindlist(lapply(fits, `[[`, 'r2'))
within <- rbindlist(lapply(fits, `[[`, 'within'))
coefs <- merge(coefs, within, by = c('response', 'predictor'))
coefs[, label := label_pred[predictor]]
fwrite(coefs[, .(response, predictor, label, prespecified, estimate, se, ci_low, ci_high, p, p_holm, vif,
                 estimate_within, se_within, p_within)], 'tables/a3_mixed_model_coefs.csv', sep = ';', dec = ',')
fwrite(fit_tab, 'tables/a3_mixed_model_fit.csv', sep = ';', dec = ',')
fwrite(coefs[response == 'log_EF_P', .(predictor, label, vif = round(vif, 2))], 'tables/a3_vif.csv', sep = ';', dec = ',')

# Figuur: gestandaardiseerde effecten met 95%-BI, beide responsen ------------------
coefs[, response := factor(response, levels = c('log_EF_P', 'log_P_AL'), labels = c('log EF P (sludge vs bank 0-25 cm)', 'log P-AL sludge'))]
coefs[, label := factor(label, levels = rev(label_pred))]
coefs[, sig := fifelse(p_holm < 0.05, 'p < 0.05', 'n.s.')]
coefs[, type := fifelse(prespecified, 'pre-specified', 'exploratory (Holm)')]
p_a3 <- ggplot(coefs, aes(x = estimate, y = label, colour = sig, shape = type)) +
  geom_vline(xintercept = 0, colour = palette_nmi()[['nmi_dgrey']], linetype = 'dashed') +
  geom_errorbar(aes(xmin = ci_low, xmax = ci_high), width = 0.25, orientation = 'y') +
  geom_point(size = 2.2, fill = 'white') +
  facet_wrap(~response) +
  scale_colour_manual(values = c('p < 0.05' = palette_nmi()[['nmi_dgreen']], 'n.s.' = palette_nmi()[['nmi_dgrey']]), name = NULL) +
  scale_shape_manual(values = c('pre-specified' = 16, 'exploratory (Holm)' = 21), name = NULL) +
  labs(x = 'Standardised effect (per SD of the predictor) with 95% CI', y = NULL) +
  theme(legend.position = 'bottom')
ggsave_nmi('figures/a3_mixed_model_coefs.png', plot = p_a3, width = 16, height = 10, units = 'cm', dpi = 300)

print(fit_tab)
print(coefs[, .(response, predictor, est = round(estimate, 3), ci = sprintf('%.3f to %.3f', ci_low, ci_high),
                p_holm = signif(p_holm, 2), vif = round(vif, 1), est_within = round(estimate_within, 3), p_within = signif(p_within, 2))])
