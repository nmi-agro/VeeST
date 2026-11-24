# 16_a11_vegetation_threshold.R ---------------------------------------------
# A11 Kantelpunt van P-AL in het slib voor ondergedoken waterplanten, berekend
# in het artikel zelf (niet ontleend aan het modelleringsrapport):
#   (1) soortenaantal ondergedoken planten (zone 1) ~ broken-stick in
#       log2(P-AL) met gebied als random effect (Poisson-GLMM); knikpunt via
#       rasterzoeken, profiel-likelihood 95%-BI (deviantie <= min + 3,84),
#       AIC tegen een lineair en een nulmodel;
#   (2) aanwezigheid van ondergedoken vegetatie ~ log2(P-AL) + (1 | gebied)
#       (logistische GLMM); P-AL bij kans 0,5 (ED50) met parametrische bootstrap;
#       gevoeligheid: + waterdiepte;
#   (3) bovengrens van de bedekking: 90e-percentiel kwantielregressie met
#       hinge in log2(P-AL), knikpunt via rasterzoeken, bootstrap over sloten.
# Eenheden: mmol P/kg en mg P2O5/100 g (1 mmol P/kg = 7,097 mg P2O5/100 g).
#
# Uitvoer: figures/a11_vegetation_threshold.png,
#   tables/a11_vegetation_threshold.csv, tables/a11_vegetation_classes.csv

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
suppressPackageStartupMessages({ library(lme4); library(quantreg); library(patchwork) })
set.seed(2026)
tb <- laad_pub_data()
abio <- laad_abio()
f_p2o5 <- mm[['P']] * 2.2914 / 10   # mmol P/kg -> mg P2O5/100 g

veg <- sleutel(abio)[, `:=`(n_subm = kol(abio, '^n_soorten_sub_zone1$'),
                             cover_subm = kol(abio, '^waterzone_1_subm_tot_perc$'))]
sed  <- campagne(tb$dt_sed, tb)[, .(site_id, area, region, P_AL)]
phys <- campagne(tb$dt_phys, tb)[, .(site_id, water_depth)]
v    <- campagne(veg, tb)[, .(site_id, n_subm, cover_subm)]
d <- Reduce(function(x, y) merge(x, y, by = 'site_id'), list(sed, v, phys))
d <- d[!is.na(P_AL) & !is.na(n_subm) & !is.na(cover_subm)]
d[, `:=`(x = log2(P_AL), present = as.integer(n_subm > 0 | cover_subm > 0), P_AL_mg = P_AL * f_p2o5)]
d[, z_depth := as.numeric(scale(water_depth))]
n_sloten <- nrow(d)
message('A11: n sloten = ', n_sloten, ', met ondergedoken vegetatie: ', sum(d$present))

# (1) Broken-stick Poisson-GLMM voor het soortenaantal ------------------------------
grid <- seq(quantile(d$x, 0.05), quantile(d$x, 0.95), length.out = 61)
ctrl <- glmerControl(optimizer = 'bobyqa')

#' Broken-stick model voor een gegeven knikpunt
#'
#' @param b Knikpunt op de log2-schaal.
#' @param dd Data.
#' @return glmerMod.
fit_bs <- function(b, dd = d) {
  dd <- copy(dd)[, hinge := pmax(0, x - b)]
  suppressWarnings(glmer(n_subm ~ x + hinge + (1 | area), data = dd, family = poisson, control = ctrl))
}
m_null <- glmer(n_subm ~ 1 + (1 | area), data = d, family = poisson, control = ctrl)
m_lin  <- glmer(n_subm ~ x + (1 | area), data = d, family = poisson, control = ctrl)
dev <- sapply(grid, function(b) -2 * as.numeric(logLik(fit_bs(b))))
b_hat <- grid[which.min(dev)]
ci_b  <- range(grid[dev <= min(dev) + qchisq(0.95, 1)])
m_bs  <- fit_bs(b_hat)
cf    <- fixef(m_bs)
aic_bs <- AIC(m_bs) + 2   # knikpunt als extra parameter
res_species <- data.table(
  method = 'broken-stick Poisson GLMM', response = 'number of submerged species', n = n_sloten,
  threshold_mmol = 2^b_hat, ci_low_mmol = 2^ci_b[1], ci_high_mmol = 2^ci_b[2],
  slope_below = cf[['x']], slope_above = cf[['x']] + cf[['hinge']],
  aic_null = AIC(m_null), aic_linear = AIC(m_lin), aic_threshold = aic_bs,
  p_hinge = summary(m_bs)$coefficients['hinge', 'Pr(>|z|)'])

# (2) Logistische GLMM voor aanwezigheid --------------------------------------------
m_pres <- glmer(present ~ x + (1 | area), data = d, family = binomial, control = ctrl)

#' P-AL (log2) waarbij de kans op aanwezigheid een gegeven waarde heeft
#'
#' @param m Logistisch glmerMod met predictor x (populatieniveau).
#' @param p Kans (0,5 = ED50; 0,8 = ED80, begin van de daling).
#' @return Numeriek (log2 P-AL).
ed <- function(m, p = 0.5) { b <- fixef(m); (qlogis(p) - b[['(Intercept)']]) / b[['x']] }
ed_both <- function(m) c(ed50 = ed(m, 0.5), ed80 = ed(m, 0.8))
boot_pres <- bootMer(m_pres, ed_both, nsim = 300, seed = 2026)
ci_ed50 <- quantile(boot_pres$t[, 'ed50'], c(0.025, 0.975), na.rm = TRUE)
ci_ed80 <- quantile(boot_pres$t[, 'ed80'], c(0.025, 0.975), na.rm = TRUE)
m_pres_d <- glmer(present ~ x + z_depth + (1 | area), data = d, family = binomial, control = ctrl)
m_pres0  <- glmer(present ~ 1 + (1 | area), data = d, family = binomial, control = ctrl)
# Logistisch broken-stick model: constante kans tot het knikpunt, daarna daling
fit_bs_pres <- function(b, dd = d) {
  dd <- copy(dd)[, hinge := pmax(0, x - b)]
  suppressWarnings(glmer(present ~ hinge + (1 | area), data = dd, family = binomial, control = ctrl))
}
dev_p <- sapply(grid, function(b) -2 * as.numeric(logLik(fit_bs_pres(b))))
b_pres <- grid[which.min(dev_p)]
ci_bp  <- range(grid[dev_p <= min(dev_p) + qchisq(0.95, 1)])
m_bs_pres <- fit_bs_pres(b_pres)
res_pres <- rbindlist(list(
  data.table(method = 'logistic GLMM, ED50', response = 'presence of submerged vegetation', n = n_sloten,
             threshold_mmol = 2^ed(m_pres, 0.5), ci_low_mmol = 2^ci_ed50[[1]], ci_high_mmol = 2^ci_ed50[[2]],
             slope_below = fixef(m_pres)[['x']], slope_above = NA_real_,
             aic_null = AIC(m_pres0), aic_linear = AIC(m_pres), aic_threshold = NA_real_,
             p_hinge = summary(m_pres)$coefficients['x', 'Pr(>|z|)']),
  data.table(method = 'logistic GLMM, ED80', response = 'presence of submerged vegetation', n = n_sloten,
             threshold_mmol = 2^ed(m_pres, 0.8), ci_low_mmol = 2^ci_ed80[[1]], ci_high_mmol = 2^ci_ed80[[2]],
             slope_below = fixef(m_pres)[['x']], slope_above = NA_real_,
             aic_null = NA_real_, aic_linear = NA_real_, aic_threshold = NA_real_, p_hinge = NA_real_),
  data.table(method = 'logistic GLMM + water depth, ED50', response = 'presence of submerged vegetation', n = n_sloten,
             threshold_mmol = 2^ed(m_pres_d, 0.5), ci_low_mmol = NA_real_, ci_high_mmol = NA_real_,
             slope_below = fixef(m_pres_d)[['x']], slope_above = fixef(m_pres_d)[['z_depth']],
             aic_null = NA_real_, aic_linear = AIC(m_pres_d), aic_threshold = NA_real_,
             p_hinge = summary(m_pres_d)$coefficients['x', 'Pr(>|z|)']),
  data.table(method = 'broken-stick logistic GLMM (flat, then decline)', response = 'presence of submerged vegetation', n = n_sloten,
             threshold_mmol = 2^b_pres, ci_low_mmol = 2^ci_bp[1], ci_high_mmol = 2^ci_bp[2],
             slope_below = 0, slope_above = fixef(m_bs_pres)[['hinge']],
             aic_null = AIC(m_pres0), aic_linear = AIC(m_pres), aic_threshold = AIC(m_bs_pres) + 2,
             p_hinge = summary(m_bs_pres)$coefficients['hinge', 'Pr(>|z|)'])))

# (3) Kwantielregressie (tau = 0,9) van de bedekking met hinge ----------------------

#' Lineaire kwantielregressie van de bedekking op log2(P-AL)
#'
#' Bovengrens (tau = 0,9) van de bedekking als 'limiting factor'-relatie
#' (Cade & Noon 2003). Kengetal: de P-AL waar de 90e-percentiellijn de
#' nul-bedekking bereikt (x-intercept), met bootstrap over sloten binnen gebieden.
#' @param dd Data.
#' @param tau Kwantiel.
#' @return c(slope, x0) met x0 op de log2-schaal.
rq_fit <- function(dd, tau = 0.9) {
  m <- suppressWarnings(rq(cover_subm ~ x, tau = tau, data = dd))
  cf <- coef(m)
  c(slope = cf[['x']], x0 = -cf[['(Intercept)']] / cf[['x']])
}
rq_hat <- rq_fit(d)
m_rq <- rq(cover_subm ~ x, tau = 0.9, data = d)
boot_rq <- replicate(500, {
  idx <- d[, .(i = sample(.I, .N, replace = TRUE)), by = area]$i
  rq_fit(d[idx])
})
ci_rq <- quantile(boot_rq['x0', ], c(0.025, 0.975), na.rm = TRUE)
ci_rq_slope <- quantile(boot_rq['slope', ], c(0.025, 0.975), na.rm = TRUE)
res_cover <- data.table(
  method = 'quantile regression (tau = 0.9), x-intercept', response = 'cover of submerged vegetation', n = n_sloten,
  threshold_mmol = 2^rq_hat[['x0']], ci_low_mmol = 2^ci_rq[[1]], ci_high_mmol = 2^ci_rq[[2]],
  slope_below = rq_hat[['slope']], slope_above = NA_real_,
  aic_null = NA_real_, aic_linear = NA_real_, aic_threshold = NA_real_, p_hinge = NA_real_)
message('A11: helling 90e percentiel bedekking per verdubbeling P-AL: ', round(rq_hat[['slope']], 1),
        ' (95% BI ', round(ci_rq_slope[[1]], 1), ' tot ', round(ci_rq_slope[[2]], 1), ' %)')

res <- rbindlist(list(res_species, res_pres, res_cover))
res[, `:=`(threshold_mg_p2o5 = threshold_mmol * f_p2o5, ci_low_mg_p2o5 = ci_low_mmol * f_p2o5,
           ci_high_mg_p2o5 = ci_high_mmol * f_p2o5)]
fwrite(res, 'tables/a11_vegetation_threshold.csv', sep = ';', dec = ',')

# Beschrijvend: aanwezigheid en soortenaantal per P-AL-klasse rond het knikpunt ----
thr <- 2^b_hat
d[, pal_class := cut(P_AL, c(0, thr / 2, thr, 2 * thr, Inf),
                     labels = c('< 0.5 x threshold', '0.5-1 x threshold', '1-2 x threshold', '> 2 x threshold'))]
klassen <- d[, .(n = .N, share_present_pct = 100 * mean(present), median_species = median(n_subm),
                 median_cover_pct = median(cover_subm), q75_cover_pct = quantile(cover_subm, 0.75)),
             by = pal_class][order(pal_class)]
fwrite(klassen, 'tables/a11_vegetation_classes.csv', sep = ';', dec = ',')

# Figuur -----------------------------------------------------------------------------
xs <- seq(min(d$x), max(d$x), length.out = 200)
pred_bs <- data.table(x = xs, hinge = pmax(0, xs - b_hat))
pred_bs[, y := exp(cf[['(Intercept)']] + cf[['x']] * x + cf[['hinge']] * hinge)]
pred_pr <- data.table(x = xs)[, y := plogis(fixef(m_pres)[['(Intercept)']] + fixef(m_pres)[['x']] * x)]
pred_pr_bs <- data.table(x = xs, hinge = pmax(0, xs - b_pres))
pred_pr_bs[, y := plogis(fixef(m_bs_pres)[['(Intercept)']] + fixef(m_bs_pres)[['hinge']] * hinge)]
pred_rq <- data.table(x = xs)[, y := pmax(0, coef(m_rq)[['(Intercept)']] + coef(m_rq)[['x']] * x)]
d[, pal_bin := cut(x, quantile(x, seq(0, 1, 0.1)), include.lowest = TRUE)]
bins <- d[, .(x = mean(x), y = mean(present), n = .N), by = pal_bin]
col_line <- palette_nmi()[['nmi_dgreen']]
x_scale <- function() scale_x_continuous(
  name = 'P-AL of the sludge (mmol P per kg)', breaks = log2(c(1, 2, 4, 8, 16, 32)), labels = c(1, 2, 4, 8, 16, 32),
  sec.axis = sec_axis(~ 2^. * f_p2o5, name = 'P-AL (mg P2O5 per 100 g)', breaks = c(10, 25, 50, 100, 200)))
col_scale <- scale_colour_manual(values = kleuren_regio, name = NULL, labels = c(west = 'West', east = 'East'))
band <- function(ci) annotate('rect', xmin = ci[1], xmax = ci[2], ymin = -Inf, ymax = Inf, alpha = 0.12, fill = col_line)
p1 <- ggplot(d, aes(x = x)) + band(ci_b) +
  geom_jitter(aes(y = n_subm, colour = region), width = 0, height = 0.15, size = 1.1, alpha = 0.6) +
  geom_line(data = pred_bs, aes(y = y), colour = col_line, linewidth = 0.9) +
  geom_vline(xintercept = b_hat, colour = col_line, linetype = 'dashed') +
  labs(y = 'Submerged species (n)', subtitle = 'A  Broken-stick Poisson model') + x_scale() + col_scale
p2 <- ggplot(d, aes(x = x)) + band(ci_bp) +
  geom_point(data = bins, aes(y = y, size = n), colour = palette_nmi()[['nmi_dgrey']], alpha = 0.8) +
  geom_line(data = pred_pr, aes(y = y), colour = col_line, linewidth = 0.9) +
  geom_line(data = pred_pr_bs, aes(y = y), colour = palette_nmi()[['nmi_orange']], linewidth = 0.7, linetype = 'dotted') +
  geom_vline(xintercept = b_pres, colour = col_line, linetype = 'dashed') +
  geom_vline(xintercept = c(ed(m_pres, 0.8), ed(m_pres, 0.5)), colour = palette_nmi()[['nmi_dgrey']], linetype = 'dotted') +
  scale_size_area(max_size = 4, guide = 'none') +
  labs(y = 'Share with submerged vegetation',
       subtitle = 'B  Logistic (solid) and broken-stick (dotted) models; grey lines ED80 and ED50') + x_scale()
p3 <- ggplot(d, aes(x = x)) + band(ci_rq) +
  geom_point(aes(y = cover_subm, colour = region), size = 1.1, alpha = 0.6) +
  geom_line(data = pred_rq, aes(y = y), colour = col_line, linewidth = 0.9) +
  geom_vline(xintercept = rq_hat[['x0']], colour = col_line, linetype = 'dashed') +
  labs(y = 'Submerged cover (%)', subtitle = 'C  90th-percentile quantile regression (upper envelope)') + x_scale() + col_scale
p_a11 <- (p1 / p2 / p3) + plot_layout(guides = 'collect') & theme(legend.position = 'bottom')
ggsave_nmi('figures/a11_vegetation_threshold.png', plot = p_a11, width = 16, height = 20, units = 'cm', dpi = 300)

print(res[, .(method, threshold_mmol = round(threshold_mmol, 2), ci = paste(round(ci_low_mmol, 2), round(ci_high_mmol, 2)),
              mg_p2o5 = round(threshold_mg_p2o5, 1), aic_linear = round(aic_linear, 1),
              aic_threshold = round(aic_threshold, 1), p = signif(p_hinge, 2))])
print(klassen)
