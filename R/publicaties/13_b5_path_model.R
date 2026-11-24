# 13_b5_path_model.R --------------------------------------------------------
# B5 Padmodel (piecewiseSEM) van veentype naar slib:
#   draagkracht oever ~ C/N + Ca_exch + TOC (25-50 cm) + log(veendikte)
#   onderholling     ~ draagkracht oever + talud + waterdiepte
#   slibdikte        ~ onderholling + draagkracht oever + waterdiepte
# Elke vergelijking is een lineair gemengd model met gebied als random effect
# (nlme::lme), responsen op log-schaal, predictoren gestandaardiseerd.
# Rapportage: gestandaardiseerde padcoefficienten, Fisher's C (tests of
# directed separation), R2 per vergelijking.
#
# Uitvoer: figures/b5_path_model.png, tables/b5_path_coefs.csv, tables/b5_path_fit.csv

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
suppressPackageStartupMessages({ library(nlme); library(piecewiseSEM) })
tb <- laad_pub_data()

bank <- campagne(tb$dt_bank, tb)[layer == 'sub', .(site_id, CN, Ca_exch, TOC_gkg = TOC * mm[['C']])]
phys <- campagne(tb$dt_phys, tb)[, .(site_id, undercut_cm, sludge_thickness, water_depth, slope_above, drainage_depth)]
bc   <- campagne(tb$dt_pen$summary, tb)[, .(site_id, area, region, bc_bank, bc_field_deep)]
peat <- tb$dt_peat[, .(site_id, peat_thickness_cm)]
d <- Reduce(function(x, y) merge(x, y, by = 'site_id'), list(bc, bank, phys, peat))
d <- d[complete.cases(d) & bc_bank > 0 & sludge_thickness > 0]
d[, `:=`(log_bc_bank = log(bc_bank), log_undercut = log(undercut_cm + 1), log_sludge = log(sludge_thickness),
         log_peat = log(pmax(peat_thickness_cm, 5)))]
zcols <- c('CN', 'Ca_exch', 'TOC_gkg', 'log_peat', 'slope_above', 'water_depth', 'log_bc_bank', 'log_undercut', 'log_sludge')
dz <- copy(d)
dz[, (zcols) := lapply(.SD, function(x) as.numeric(scale(x))), .SDcols = zcols]
dz <- as.data.frame(dz)

sem <- piecewiseSEM::psem(
  nlme::lme(log_bc_bank ~ CN + Ca_exch + TOC_gkg + log_peat, random = ~ 1 | area, data = dz, method = 'ML'),
  nlme::lme(log_undercut ~ log_bc_bank + slope_above + water_depth, random = ~ 1 | area, data = dz, method = 'ML'),
  nlme::lme(log_sludge ~ log_undercut + log_bc_bank + water_depth, random = ~ 1 | area, data = dz, method = 'ML'),
  data = dz
)
s0 <- summary(sem, .progressBar = FALSE)
fit0 <- data.table(model = 'hypothesised', n = nrow(dz), fisher_C = s0$Cstat$Fisher.C[1], df = s0$Cstat$df[1], p = s0$Cstat$P.Value[1])
# De d-separatietoets van het hypothesemodel wijst op ontbrekende directe paden
# van de veenchemie en de veendikte naar de slibdikte; het herziene model neemt
# die op (gerapporteerd naast het hypothesemodel).
sem <- piecewiseSEM::psem(
  nlme::lme(log_bc_bank ~ CN + Ca_exch + TOC_gkg + log_peat, random = ~ 1 | area, data = dz, method = 'ML'),
  nlme::lme(log_undercut ~ log_bc_bank + slope_above + water_depth, random = ~ 1 | area, data = dz, method = 'ML'),
  nlme::lme(log_sludge ~ log_undercut + log_bc_bank + water_depth + Ca_exch + TOC_gkg + log_peat, random = ~ 1 | area, data = dz, method = 'ML'),
  data = dz
)
s <- summary(sem, .progressBar = FALSE)
coefs <- as.data.table(s$coefficients)
setnames(coefs, old = names(coefs), new = make.names(names(coefs)))
fit <- rbindlist(list(fit0, data.table(model = 'revised', n = nrow(dz), fisher_C = s$Cstat$Fisher.C[1], df = s$Cstat$df[1], p = s$Cstat$P.Value[1])))
r2 <- as.data.table(s$R2)
fwrite(coefs, 'tables/b5_path_coefs.csv', sep = ';', dec = ',')
fwrite(fit, 'tables/b5_path_fit.csv', sep = ';', dec = ',')
fwrite(r2[, .(response = Response, r2_marginal = Marginal, r2_conditional = Conditional)], 'tables/b5_path_r2.csv', sep = ';', dec = ',')
dsep <- as.data.table(s$dTable)
if (nrow(dsep)) fwrite(dsep, 'tables/b5_path_dsep.csv', sep = ';', dec = ',')

# Figuur: padcoefficienten als dot-plot per respons (padddiagram wordt in de tekst getekend)
pc <- coefs[, .(response = Response, predictor = Predictor, estimate = as.numeric(Estimate), se = as.numeric(Std.Error), p = as.numeric(P.Value))]
label_var <- c(CN = 'C/N (25-50 cm)', Ca_exch = 'Exchangeable Ca', TOC_gkg = 'TOC (25-50 cm)', log_peat = 'log peat thickness',
               slope_above = 'Bank slope', water_depth = 'Water depth', log_bc_bank = 'log bank bearing capacity',
               log_undercut = 'log undercutting', log_sludge = 'log sludge thickness')
label_resp <- c(log_bc_bank = 'Response: bank bearing capacity', log_undercut = 'Response: undercutting', log_sludge = 'Response: sludge thickness')
pc[, `:=`(response = factor(label_resp[response], levels = label_resp),
          predictor = factor(label_var[predictor], levels = rev(label_var)), sig = fifelse(p < 0.05, 'p < 0.05', 'n.s.'))]
p_b5 <- ggplot(pc, aes(x = estimate, y = predictor, colour = sig)) +
  geom_vline(xintercept = 0, colour = palette_nmi()[['nmi_dgrey']], linetype = 'dashed') +
  geom_errorbar(aes(xmin = estimate - 1.96 * se, xmax = estimate + 1.96 * se), width = 0.25, orientation = 'y') +
  geom_point(size = 2.2) +
  facet_wrap(~response, ncol = 1, scales = 'free_y') +
  scale_colour_manual(values = c('p < 0.05' = palette_nmi()[['nmi_dgreen']], 'n.s.' = palette_nmi()[['nmi_dgrey']]), name = NULL) +
  labs(x = 'Standardised path coefficient with 95% CI', y = NULL) +
  theme(legend.position = 'bottom')
ggsave_nmi('figures/b5_path_model.png', plot = p_b5, width = 16, height = 14, units = 'cm', dpi = 300)

message('B5: n sloten = ', nrow(dz))
print(pc[, .(response, predictor, est = round(estimate, 3), se = round(se, 3), p = signif(p, 2))])
print(fit); print(r2)
if (nrow(dsep)) print(dsep)
