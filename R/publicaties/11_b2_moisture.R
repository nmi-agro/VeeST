# 11_b2_moisture.R ----------------------------------------------------------
# B2 Vochttoestand als covariaat: neerslagsom 14 en 30 dagen voor de meetdatum
# (KNMI-daggegevens van het dichtstbijzijnde automatische weerstation, RH in
# 0,1 mm) en de meetdatum zelf. Toets: voegt neerslag iets toe aan het model
# van B1 voor de perceeltoplaag (0-10 en 10-20 cm) en de laag 50-85 cm?
# KNMI-data worden eenmalig opgehaald (script-API daggegevens) en gecachet op
# SharePoint (publicaties/knmi_rh.rds).
#
# Uitvoer: figures/b2_precipitation.png, tables/b2_precipitation_models.csv,
#   tables/b2_precipitation_summary.csv

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
suppressPackageStartupMessages({ library(lme4); library(lmerTest); library(performance) })
tb <- laad_pub_data()

stations <- data.table(
  stn = c(210, 235, 240, 249, 260, 267, 269, 270, 273, 278, 279, 344, 348, 356),
  naam = c('Valkenburg', 'De Kooy', 'Schiphol', 'Berkhout', 'De Bilt', 'Stavoren', 'Lelystad', 'Leeuwarden',
           'Marknesse', 'Heino', 'Hoogeveen', 'Rotterdam', 'Cabauw', 'Herwijnen'),
  lat = c(52.171, 52.928, 52.318, 52.644, 52.100, 52.898, 52.458, 53.224, 52.703, 52.435, 52.750, 51.962, 51.970, 51.859),
  lon = c(4.430, 4.781, 4.790, 4.979, 5.180, 5.384, 5.520, 5.752, 5.888, 6.259, 6.574, 4.447, 4.926, 5.146)
)

#' Haal KNMI-dagneerslag op (script-API) en cache het resultaat
#'
#' @param start,end Datums (yyyymmdd).
#' @param cache Pad naar het rds-cachebestand.
#' @return data.table met stn, date, rh_mm.
haal_knmi <- function(start = '20240101', end = format(Sys.Date(), '%Y%m%d'),
                      cache = paste0(pub_dir, 'knmi_rh.rds')) {
  if (file.exists(cache)) return(as.data.table(readRDS(cache)))
  resp <- httr::POST('https://www.daggegevens.knmi.nl/klimatologie/daggegevens',
                     body = list(stns = paste(stations$stn, collapse = ':'), vars = 'RH', start = start, end = end, fmt = 'json'),
                     encode = 'form')
  httr::stop_for_status(resp)
  js <- jsonlite::fromJSON(httr::content(resp, as = 'text', encoding = 'UTF-8'))
  out <- as.data.table(js)[, .(stn = as.integer(station_code), date = as.Date(substr(date, 1, 10)), rh_mm = as.numeric(RH) / 10)]
  out[rh_mm < 0, rh_mm := 0.025]   # -1 = < 0,05 mm
  saveRDS(out, cache)
  out[]
}

#' Neerslagsom in de n dagen voor een datum
#'
#' @param knmi KNMI-tabel.
#' @param stn Station.
#' @param datum Meetdatum.
#' @param n Aantal dagen terug.
#' @return Som in mm.
neerslag_som <- function(knmi, stn, datum, n) {
  mapply(function(s, d) knmi[stn == s & date >= d - n & date < d, sum(rh_mm, na.rm = TRUE)], stn, datum)
}

knmi <- haal_knmi()
site <- tb$dt_site[, .(site_id, lat, lon)]
# Dichtstbijzijnde station (grootcirkelafstand)
afst <- function(lat1, lon1, lat2, lon2) {
  r <- pi / 180
  6371 * acos(pmin(1, sin(lat1 * r) * sin(lat2 * r) + cos(lat1 * r) * cos(lat2 * r) * cos((lon2 - lon1) * r)))
}
site[, stn := sapply(seq_len(.N), function(i) stations$stn[which.min(afst(lat[i], lon[i], stations$lat, stations$lon))])]
site[, stn_km := sapply(seq_len(.N), function(i) min(afst(lat[i], lon[i], stations$lat, stations$lon)))]

d <- readRDS(paste0(pub_dir, 'b1_site_bins.rds'))
d <- merge(d, site[, .(site_id, stn, stn_km)], by = 'site_id')
d[, date := as.Date(date)]
d[, `:=`(rh14 = neerslag_som(knmi, stn, date, 14), rh30 = neerslag_som(knmi, stn, date, 30))]
saveRDS(d[, .(site_id, year, section, depth_bin, date, stn, stn_km, rh14, rh30)], paste0(pub_dir, 'b2_precipitation_site.rds'))

summ <- unique(d[, .(site_id, year, date, rh14, rh30, stn_km)])[, .(n = .N, median_rh14 = median(rh14), q25_rh14 = quantile(rh14, .25), q75_rh14 = quantile(rh14, .75),
                                                                    median_rh30 = median(rh30), q25_rh30 = quantile(rh30, .25), q75_rh30 = quantile(rh30, .75),
                                                                    median_station_km = median(stn_km)), by = year][order(year)]

# Modellen: B1-model met en zonder neerslag ------------------------------------------
pred <- c('CN', 'Ca_exch', 'TOC_gkg', 'log_peat', 'drainage_depth', 'doy')
d[, log_peat := log(pmax(peat_thickness_cm, 5))]
dm <- d[complete.cases(d[, c('resistance', pred, 'rh14', 'rh30'), with = FALSE]) & resistance > 0]
dm[, (paste0('z_', c(pred, 'rh14', 'rh30'))) := lapply(.SD, function(x) as.numeric(scale(x))), .SDcols = c(pred, 'rh14', 'rh30')]
toets_neerslag <- function(dd) {
  basis <- paste('log(resistance) ~', paste(paste0('z_', pred), collapse = ' + '), '+ (1 | area)')
  m0 <- lme4::lmer(as.formula(basis), data = dd, REML = FALSE)
  m14 <- lme4::lmer(as.formula(paste(basis, '+ z_rh14')), data = dd, REML = FALSE)
  m30 <- lme4::lmer(as.formula(paste(basis, '+ z_rh30')), data = dd, REML = FALSE)
  cf14 <- summary(lmerTest::as_lmerModLmerTest(m14))$coefficients['z_rh14', ]
  cf30 <- summary(lmerTest::as_lmerModLmerTest(m30))$coefficients['z_rh30', ]
  data.table(n = nrow(dd),
             est_rh14 = cf14[['Estimate']], p_rh14 = cf14[['Pr(>|t|)']], dAIC_rh14 = AIC(m14) - AIC(m0),
             est_rh30 = cf30[['Estimate']], p_rh30 = cf30[['Pr(>|t|)']], dAIC_rh30 = AIC(m30) - AIC(m0),
             r2m_base = performance::r2_nakagawa(m0)$R2_marginal, r2m_rh30 = performance::r2_nakagawa(m30)$R2_marginal)
}
mod <- dm[, toets_neerslag(.SD), by = .(section, depth_bin), .SDcols = c('resistance', 'area', paste0('z_', c(pred, 'rh14', 'rh30')))]
mod[, `:=`(p_holm_rh14 = p.adjust(p_rh14, 'holm'), p_holm_rh30 = p.adjust(p_rh30, 'holm'))]
fwrite(summ, 'tables/b2_precipitation_summary.csv', sep = ';', dec = ',')
fwrite(mod, 'tables/b2_precipitation_models.csv', sep = ';', dec = ',')

# Figuur: perceel 0-10 cm en 50-85 cm tegen neerslag 30 dagen ------------------------
pl <- d[section == 'field' & depth_bin %in% c('0-10', '50-85') & resistance > 0]
p_b2 <- ggplot(pl, aes(x = rh30, y = resistance, colour = region)) +
  geom_point(size = 1.2, alpha = 0.6) +
  geom_smooth(method = 'lm', se = TRUE, colour = palette_nmi()[['nmi_dgreen']], fill = palette_nmi()[['nmi_lgreen']], alpha = 0.25, linewidth = 0.6) +
  facet_wrap(~depth_bin, labeller = labeller(depth_bin = c('0-10' = 'Field 0-10 cm', '50-85' = 'Field 50-85 cm')), scales = 'free_y') +
  scale_colour_manual(values = kleuren_regio, name = 'Region', labels = c(west = 'West', east = 'East')) +
  scale_y_log10() +
  labs(x = 'Precipitation in the 30 days before measurement (mm, nearest KNMI station)', y = 'Penetration resistance (MPa)')
ggsave_nmi('figures/b2_precipitation.png', plot = p_b2, width = 16, height = 9, units = 'cm', dpi = 300)

message('B2: KNMI-stations ', uniqueN(site$stn), ', mediane afstand ', round(median(site$stn_km), 1), ' km')
print(summ)
print(mod[, .(section, depth_bin, n, est_rh14 = round(est_rh14, 3), p_holm_rh14 = signif(p_holm_rh14, 2), dAIC14 = round(dAIC_rh14, 1),
              est_rh30 = round(est_rh30, 3), p_holm_rh30 = signif(p_holm_rh30, 2), dAIC30 = round(dAIC_rh30, 1))])

# Controle: veranderen de veenchemie-effecten van B1 als neerslag wordt toegevoegd? ---
# Perceel, alle dieptebins: coefficienten van C/N, Ca_exch, TOC en log veendikte
# in het B1-model zonder en met z_rh30 naast elkaar.
veen_termen <- c('z_CN', 'z_Ca_exch', 'z_TOC_gkg', 'z_log_peat')
vergelijk_termen <- function(dd) {
  basis <- paste('log(resistance) ~', paste(paste0('z_', pred), collapse = ' + '), '+ (1 | area)')
  m0 <- lmerTest::lmer(as.formula(basis), data = dd, REML = FALSE)
  m30 <- lmerTest::lmer(as.formula(paste(basis, '+ z_rh30')), data = dd, REML = FALSE)
  c0 <- summary(m0)$coefficients[veen_termen, ]; c30 <- summary(m30)$coefficients[veen_termen, ]
  data.table(term = sub('^z_', '', veen_termen), n = nrow(dd),
             est_base = c0[, 'Estimate'], p_base = c0[, 'Pr(>|t|)'],
             est_rh30 = c30[, 'Estimate'], p_rh30 = c30[, 'Pr(>|t|)'])
}
termen <- dm[section == 'field', vergelijk_termen(.SD), by = depth_bin,
             .SDcols = c('resistance', 'area', paste0('z_', c(pred, 'rh30')))]
termen[, `:=`(p_holm_base = p.adjust(p_base, 'holm'), p_holm_rh30 = p.adjust(p_rh30, 'holm')), by = term]
fwrite(termen, 'tables/b2_peat_terms_with_precip.csv', sep = ';', dec = ',')
print(termen[, .(depth_bin, term, est_base = round(est_base, 3), p_holm_base = signif(p_holm_base, 2),
                 est_rh30 = round(est_rh30, 3), p_holm_rh30 = signif(p_holm_rh30, 2))])
