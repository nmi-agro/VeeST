# 19_b7_field_predictors.R ---------------------------------------------------
# B7 Draagkracht tegen vier eigenschappen van het veenprofiel, als aanvulling
# op de klassen van B1: C/N en TOC van de oeverlaag 25-50 cm, veendikte
# (RWS/NOBV-kaart) en dikte van de veraarde laag (veldschatting). Per sectie
# en diepte (oever 10-50, perceel 0-20 en perceel 50-85 cm):
#   * spreidingsdiagrammen met regio als kleur en Spearman rho over alle sloten;
#   * Spearman per regio;
#   * gemengd model log(weerstand) ~ z(predictor) + (1 | gebied), per predictor
#     afzonderlijk; C/N en veendikte op log-schaal (veendikte minimaal 5 cm).
# C/N = gemeten TOC / totaal-N (A_N_RT, liab-schatting), kolom CN in dt_bank
# (sinds 3 dec 2026; de gerapporteerde A_CN_OF staat als CN_reported).
#
# Uitvoer: figures/b7_field_predictors.png, tables/b7_field_predictors.csv

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
suppressPackageStartupMessages({ library(lme4); library(lmerTest); library(patchwork) })
tb <- laad_pub_data()

pen <- campagne(tb$dt_pen$bins, tb)[is.finite(resistance) & resistance > 0]
r020 <- pen[section == 'field' & depth_bin %in% c('[0,10]', '(10,20]'), .(resistance = mean(resistance)), by = site_id]
bc <- campagne(tb$dt_pen$summary, tb)[, .(site_id, bc_bank, bc_field_deep)]
resp <- rbindlist(list(
  bc[, .(site_id, section = 'Bank 10-50 cm', resistance = bc_bank)],
  r020[, .(site_id, section = 'Field 0-20 cm', resistance)],
  bc[, .(site_id, section = 'Field 50-85 cm', resistance = bc_field_deep)]
))[is.finite(resistance) & resistance > 0]
resp[, section := factor(section, levels = c('Bank 10-50 cm', 'Field 0-20 cm', 'Field 50-85 cm'))]

bank <- campagne(tb$dt_bank, tb)[layer == 'sub', .(site_id, area, region, CN, TOC_gkg = TOC * mm[['C']])]
phys <- campagne(tb$dt_phys, tb)[, .(site_id, decomposed_layer_cm)]
peat <- tb$dt_peat[, .(site_id, peat_thickness_cm)]
pred <- Reduce(function(x, y) merge(x, y, by = 'site_id', all.x = TRUE), list(bank, phys, peat))
d <- merge(resp, pred, by = 'site_id')
saveRDS(d, paste0(pub_dir, 'b7_site.rds'))

label_pred <- c(CN = 'C/N bank 25-50 cm (-)', TOC_gkg = 'TOC bank 25-50 cm (g/kg)',
                peat_thickness_cm = 'Peat thickness (cm)', decomposed_layer_cm = 'Decomposed layer (cm)')
long <- melt(d, id.vars = c('site_id', 'area', 'region', 'section', 'resistance'), measure.vars = names(label_pred),
             variable.name = 'predictor', value.name = 'x')[is.finite(x)]
# schaal voor het model: C/N en veendikte op log-schaal
long[, xt := fifelse(predictor == 'CN', log(x), fifelse(predictor == 'peat_thickness_cm', log(pmax(x, 5)), x))]

# Statistiek ----------------------------------------------------------------
#' Spearman-correlatie met p-waarde
#'
#' @param x,y Numerieke vectoren.
#' @return list met rho en p.
sp <- function(x, y) {
  ct <- suppressWarnings(cor.test(x, y, method = 'spearman', exact = FALSE))
  list(rho = unname(ct$estimate), p = ct$p.value)
}
stats <- long[, {
  z <- as.numeric(scale(xt))
  m <- lmerTest::lmer(log(resistance) ~ z + (1 | area), REML = TRUE)
  cf <- summary(m)$coefficients['z', ]
  r2 <- performance::r2_nakagawa(m)
  a <- sp(x, resistance); w <- sp(x[region == 'west'], resistance[region == 'west']); e <- sp(x[region == 'east'], resistance[region == 'east'])
  .(n = .N, n_west = sum(region == 'west'), n_east = sum(region == 'east'),
    rho_all = a$rho, p_all = a$p, rho_west = w$rho, p_west = w$p, rho_east = e$rho, p_east = e$p,
    effect_per_sd = unname(cf[['Estimate']]), se = unname(cf[['Std. Error']]), p_mixed = unname(cf[['Pr(>|t|)']]),
    r2_marginal = r2$R2_marginal, r2_conditional = r2$R2_conditional)
}, by = .(section, predictor)]
stats[, `:=`(p_all_holm = p.adjust(p_all, 'holm'), p_mixed_holm = p.adjust(p_mixed, 'holm')), by = section]
stats[, label := label_pred[as.character(predictor)]]
fwrite(stats[order(section, predictor)], 'tables/b7_field_predictors.csv', sep = ';', dec = ',')

# Figuur --------------------------------------------------------------------
stats[, ann := sprintf('rho = %.2f%s', rho_all, fcase(p_all_holm < 0.001, '***', p_all_holm < 0.01, '**', p_all_holm < 0.05, '*', default = ''))]
#' Kolom van de figuur: één predictor, drie secties onder elkaar
#'
#' @param p Predictornaam.
#' @param left y-aslabel en striplabels tonen.
#' @return ggplot.
kolom <- function(p, left, right) {
  dd <- long[predictor == p]
  g <- ggplot(dd, aes(x = x, y = resistance, colour = region)) +
    geom_point(size = 1, alpha = 0.55) +
    geom_smooth(aes(group = 1), method = 'lm', formula = y ~ x, se = FALSE, colour = palette_nmi()[['nmi_dgrey']], linewidth = 0.6) +
    geom_text(data = stats[predictor == p], aes(x = Inf, y = Inf, label = ann), inherit.aes = FALSE,
              hjust = 1.05, vjust = 1.4, size = 2.6, colour = palette_nmi()[['nmi_dgrey']]) +
    facet_grid(section ~ ., scales = 'free_y') +
    scale_colour_manual(values = kleuren_regio, name = 'Region', labels = c(west = 'West', east = 'East')) +
    scale_y_log10() +
    labs(x = label_pred[[p]], y = if (left) 'Penetration resistance (MPa)' else NULL) +
    grid_lines_nmi(TRUE, 'xy') +
    theme(axis.title = element_text(size = 8), axis.text = element_text(size = 7), strip.text = element_text(size = 8))
  if (p == 'peat_thickness_cm') g <- g + scale_x_log10()
  if (!right) g <- g + theme(strip.text.y = element_blank())
  g
}
cols <- lapply(seq_along(label_pred), function(i) kolom(names(label_pred)[i], i == 1, i == length(label_pred)))
p_b7 <- wrap_plots(cols, nrow = 1, guides = 'collect') &
  theme(legend.position = 'bottom')
ggsave_nmi('figures/b7_field_predictors.png', plot = p_b7, width = 18, height = 14, units = 'cm', dpi = 300)

message('B7: n sloten = ', uniqueN(d$site_id))
print(stats[order(section, predictor), .(section, predictor, n, rho_all = round(rho_all, 2), p_all_holm = signif(p_all_holm, 2),
                                         rho_west = round(rho_west, 2), rho_east = round(rho_east, 2),
                                         effect_per_sd = round(effect_per_sd, 2), p_mixed_holm = signif(p_mixed_holm, 2),
                                         r2m = round(r2_marginal, 2))])
