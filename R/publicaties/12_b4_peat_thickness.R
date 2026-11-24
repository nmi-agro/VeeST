# 12_b4_peat_thickness.R ----------------------------------------------------
# B4 Veendikte en het oost-westverschil in de draagkracht van het perceel op
# 50-85 cm:
#   * veendikte per sloot uit de RWS/NOBV-veendiktekaart (100 m-raster) als
#     mediaan binnen 50, 100 en 250 m rond het startpunt (gevoeligheid);
#   * log(weerstand perceel 50-85) ~ regio, ~ regio + log(veendikte), ~ regio +
#     log(veendikte) + trofie, met gebied als random effect; aandeel van de
#     variantie dat regio verklaart met en zonder veendikte (bestaand: 27% ->
#     13%; binnen west rho = -0,22);
#   * Spearman binnen de regio's.
# De BRO-boringen als controle zijn niet opgenomen (geen lokale download; zie
# scripts/fig_veendikte.R voor de bron van de kaart).
#
# Uitvoer: figures/b4_peat_thickness.png, tables/b4_peat_thickness_radius.csv,
#   tables/b4_peat_thickness_models.csv, tables/b4_peat_thickness_area.csv

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
suppressPackageStartupMessages({ library(lme4); library(lmerTest); library(performance); library(terra); library(sf) })
tb <- laad_pub_data()

tif <- paste0(veest_workspace(), 'GIS/veendikte_kaart_RWS_NOBV_2024.tif')
r <- terra::rast(tif)
site <- tb$dt_site[selected == TRUE & is.finite(lat) & is.finite(lon), .(site_id, area, region, lat, lon)]
pt <- sf::st_transform(sf::st_as_sf(site, coords = c('lon', 'lat'), crs = 4326), terra::crs(r))
for (b in c(50, 100, 250)) {
  site[, (paste0('peat_', b)) := 100 * terra::extract(r, terra::vect(sf::st_buffer(pt, b)), fun = median, na.rm = TRUE)[, 2]]
}
site[, peat_point := 100 * terra::extract(r, terra::vect(pt))[, 2]]
bc <- campagne(tb$dt_pen$summary, tb)[, .(site_id, bc_field_deep, bc_bank)]
peat <- tb$dt_peat[, .(site_id, trophic, mineral)]
d <- Reduce(function(x, y) merge(x, y, by = 'site_id'), list(site, bc, peat))[is.finite(bc_field_deep) & bc_field_deep > 0]
saveRDS(d, paste0(pub_dir, 'b4_site.rds'))

# Gevoeligheid straal --------------------------------------------------------------
rad <- rbindlist(lapply(c('peat_point', 'peat_50', 'peat_100', 'peat_250'), function(k) {
  x <- d[[k]]
  data.table(variable = k, n = sum(is.finite(x)), median = median(x, na.rm = TRUE), q25 = quantile(x, .25, na.rm = TRUE), q75 = quantile(x, .75, na.rm = TRUE),
             rho_bc_field_deep = cor(x, d$bc_field_deep, method = 'spearman', use = 'complete.obs'),
             rho_vs_100m = cor(x, d$peat_100, method = 'spearman', use = 'complete.obs'))
}))
area_tab <- d[, .(n = .N, median_peat_cm = median(peat_100), q25 = quantile(peat_100, .25), q75 = quantile(peat_100, .75),
                  median_bc_field_deep = median(bc_field_deep)), by = .(region, area)][order(region, -median_peat_cm)]
within <- d[, .(n = .N, rho = cor(peat_100, bc_field_deep, method = 'spearman'),
                p = cor.test(peat_100, bc_field_deep, method = 'spearman', exact = FALSE)$p.value), by = region]

# Modellen ---------------------------------------------------------------------------
d[, `:=`(log_bc = log(bc_field_deep), log_peat = log(pmax(peat_100, 5)))]
m_r  <- lmerTest::lmer(log_bc ~ region + (1 | area), data = d)
m_rp <- lmerTest::lmer(log_bc ~ region + log_peat + (1 | area), data = d)
m_p  <- lmerTest::lmer(log_bc ~ log_peat + (1 | area), data = d)
m_rpt <- lmerTest::lmer(log_bc ~ region + log_peat + trophic + (1 | area), data = d[!is.na(trophic)])
vat_model <- function(m, naam) {
  cf <- as.data.table(summary(m)$coefficients, keep.rownames = 'term')[term != '(Intercept)']
  setnames(cf, c('term', 'estimate', 'se', 'df', 't', 'p'))
  r2 <- performance::r2_nakagawa(m)
  cf[, `:=`(model = naam, n = nobs(m), r2_marginal = r2$R2_marginal, r2_conditional = r2$R2_conditional, effect_pct = 100 * (exp(estimate) - 1))]
  cf[]
}
models <- rbindlist(list(vat_model(m_r, 'region'), vat_model(m_p, 'peat'), vat_model(m_rp, 'region + peat'), vat_model(m_rpt, 'region + peat + trophic')))
# Variantie-aandeel van regio: R2 marginaal van het regiomodel, en van regio bovenop veendikte
r2_region_alone <- performance::r2_nakagawa(m_r)$R2_marginal
r2_region_given_peat <- performance::r2_nakagawa(m_rp)$R2_marginal - performance::r2_nakagawa(m_p)$R2_marginal
fwrite(rad, 'tables/b4_peat_thickness_radius.csv', sep = ';', dec = ',')
fwrite(models, 'tables/b4_peat_thickness_models.csv', sep = ';', dec = ',')
fwrite(area_tab, 'tables/b4_peat_thickness_area.csv', sep = ';', dec = ',')
fwrite(within, 'tables/b4_peat_thickness_within_region.csv', sep = ';', dec = ',')

# Figuur -------------------------------------------------------------------------------
p_b4 <- ggplot(d, aes(x = peat_100, y = bc_field_deep, colour = region)) +
  geom_point(size = 1.3, alpha = 0.6) +
  geom_smooth(method = 'lm', se = TRUE, aes(fill = region), alpha = 0.2, linewidth = 0.7) +
  scale_colour_manual(values = kleuren_regio, name = 'Region', labels = c(west = 'West', east = 'East'), aesthetics = c('colour', 'fill')) +
  scale_x_log10(breaks = c(10, 30, 100, 300, 1000)) + scale_y_log10() +
  labs(x = 'Peat thickness (cm, RWS/NOBV map, median within 100 m)', y = 'Field penetration resistance 50-85 cm (MPa)')
ggsave_nmi('figures/b4_peat_thickness.png', plot = p_b4, width = 16, height = 10, units = 'cm', dpi = 300)

message('B4: n sloten = ', nrow(d))
print(rad[, .(variable, n, median = round(median), q25 = round(q25), q75 = round(q75), rho_bc = round(rho_bc_field_deep, 2), rho_vs_100m = round(rho_vs_100m, 2))])
print(within)
print(models[, .(model, term, est = round(estimate, 3), effect_pct = round(effect_pct, 1), p = signif(p, 2), r2m = round(r2_marginal, 2), r2c = round(r2_conditional, 2))])
message('R2 regio alleen: ', round(100 * r2_region_alone, 1), '%; regio bovenop veendikte: ', round(100 * r2_region_given_peat, 1), '%')
