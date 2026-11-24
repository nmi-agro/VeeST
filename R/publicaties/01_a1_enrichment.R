# 01_a1_enrichment.R --------------------------------------------------------
# A1 Verrijkingsfactoren van het slib ten opzichte van de oever:
#   EF_X = (X / drager)_slib / (X / drager)_oever
# voor X = P, Fe, S, Ca, Mn en C, met Ti als drager en Al en Nb als controle,
# ten opzichte van de toplaag (0-25 cm) en de laag 25-50 cm. XRF-gehalten in
# mol/kg; C in het slib geschat uit organische stof (C_est), in de oever TOC.
#
# Uitvoer: figures/a1_enrichment_factors.png, figures/a1_enrichment_carriers.png,
#   tables/a1_enrichment_summary.csv, tables/a1_enrichment_region.csv,
#   tables/a1_enrichment_area.csv, tables/a1_enrichment_year.csv en
#   (SharePoint) output/rapport/publicaties/a1_ef_site.rds

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
tb <- laad_pub_data()

elements <- c('P', 'Fe', 'S', 'Ca', 'Mn', 'C')
carriers <- c('Ti', 'Al', 'Nb')

#' Verrijkingsfactoren per sloot, laag, drager en element
#'
#' @param tb Uitvoer van [laad_pub_data()].
#' @return data.table (lang) met ef en log_ef.
bereken_ef <- function(tb) {
  sed <- campagne(tb$dt_sed, tb)[, .(
    site_id, area, region, campaign_year,
    P = xrf_P, Fe = xrf_Fe, S = xrf_S, Ca = xrf_Ca, Mn = xrf_Mn, C = C_est,
    Ti = xrf_Ti, Al = xrf_Al, Nb = xrf_Nb / 1000
  )]
  bank <- campagne(tb$dt_bank, tb)[, .(
    site_id, layer,
    P = xrf_P, Fe = xrf_Fe, S = xrf_S, Ca = xrf_Ca, Mn = xrf_Mn, C = TOC,
    Ti = xrf_Ti, Al = xrf_Al, Nb = xrf_Nb / 1000
  )]
  sed_l <- melt(sed, id.vars = c('site_id', 'area', 'region', 'campaign_year'),
                variable.name = 'var', value.name = 'sed')
  bank_l <- melt(bank, id.vars = c('site_id', 'layer'), variable.name = 'var', value.name = 'bank')
  m <- merge(sed_l, bank_l, by = c('site_id', 'var'), allow.cartesian = TRUE)
  out <- rbindlist(lapply(carriers, function(cr) {
    d <- m[var == cr, .(site_id, layer, sed_c = sed, bank_c = bank)]
    x <- merge(m[var %in% elements], d, by = c('site_id', 'layer'))
    x[, .(site_id, area, region, campaign_year, layer, carrier = cr, element = var,
          ef = (sed / sed_c) / (bank / bank_c))]
  }))
  out <- out[is.finite(ef) & ef > 0]
  out[, log_ef := log(ef)]
  out[, element := factor(element, levels = elements)]
  out[, layer := factor(layer, levels = c('top', 'sub'))]
  out[, carrier := factor(carrier, levels = carriers)]
  out[]
}

#' Samenvatting: mediaan, IQR, aandeel > 1 en toets tegen 1
#'
#' @param ef Uitvoer van [bereken_ef()].
#' @param by Groeperingskolommen.
#' @return data.table.
vat_ef_samen <- function(ef, by) {
  ef[, {
    w <- if (.N >= 5) wilcox.test(log_ef, mu = 0, exact = FALSE)$p.value else NA_real_
    .(n = .N, median = median(ef), q25 = quantile(ef, 0.25), q75 = quantile(ef, 0.75),
      share_gt1 = mean(ef > 1), p_vs_1 = w)
  }, by = by][order(mget(by))]
}

ef <- bereken_ef(tb)
saveRDS(ef, paste0(pub_dir, 'a1_ef_site.rds'))

# Tabellen ------------------------------------------------------------------
ef_summary <- vat_ef_samen(ef, c('carrier', 'layer', 'element'))
ef_summary[, p_holm := p.adjust(p_vs_1, 'holm'), by = .(carrier, layer)]
ef_region  <- vat_ef_samen(ef[carrier == 'Ti'], c('layer', 'element', 'region'))
ef_region_test <- ef[carrier == 'Ti', .(
  p_west_vs_east = wilcox.test(log_ef ~ region, exact = FALSE)$p.value
), by = .(layer, element)]
ef_region_test[, p_holm := p.adjust(p_west_vs_east, 'holm'), by = layer]
ef_area    <- vat_ef_samen(ef[carrier == 'Ti'], c('layer', 'element', 'region', 'area'))[n >= 3]
ef_year    <- vat_ef_samen(ef[carrier == 'Ti'], c('layer', 'element', 'campaign_year'))
# Overeenstemming tussen dragers (Spearman, per element en laag)
ef_w <- dcast(ef, site_id + layer + element ~ carrier, value.var = 'log_ef')
ef_carrier_cor <- ef_w[, .(rho_Ti_Al = cor(Ti, Al, method = 'spearman', use = 'complete.obs'),
                           rho_Ti_Nb = cor(Ti, Nb, method = 'spearman', use = 'complete.obs'),
                           n = sum(complete.cases(Ti, Al, Nb))), by = .(layer, element)]

fwrite(ef_summary, 'tables/a1_enrichment_summary.csv', sep = ';', dec = ',')
fwrite(merge(ef_region, ef_region_test, by = c('layer', 'element')), 'tables/a1_enrichment_region.csv', sep = ';', dec = ',')
fwrite(ef_area, 'tables/a1_enrichment_area.csv', sep = ';', dec = ',')
fwrite(ef_year, 'tables/a1_enrichment_year.csv', sep = ';', dec = ',')
fwrite(ef_carrier_cor, 'tables/a1_enrichment_carrier_agreement.csv', sep = ';', dec = ',')

# Figuren -------------------------------------------------------------------
label_element <- c(P = 'P', Fe = 'Fe', S = 'S', Ca = 'Ca', Mn = 'Mn', C = 'C*')
p_a1 <- ggplot(ef[carrier == 'Ti'], aes(x = element, y = ef, fill = region)) +
  geom_hline(yintercept = 1, colour = palette_nmi()[['nmi_dgrey']], linetype = 'dashed') +
  geom_boxplot(outlier.size = 0.6, outlier.alpha = 0.5, linewidth = 0.3) +
  facet_wrap(~layer, labeller = labeller(layer = labels_laag)) +
  scale_fill_manual(values = kleuren_regio, name = 'Region',
                    labels = c(west = 'West', east = 'East (Fryslân, Overijssel, Eemland)')) +
  scale_x_discrete(labels = label_element) +
  scale_y_log10(breaks = c(0.1, 0.3, 1, 3, 10, 30), labels = scales::label_number(drop0trailing = TRUE)) +
  labs(x = NULL, y = 'Enrichment factor (X/Ti sludge : X/Ti bank)',
       caption = '* C: sludge C estimated from loss on ignition (OM/1.72), bank TOC measured')
ggsave_nmi('figures/a1_enrichment_factors.png', plot = p_a1, width = 16, height = 10, units = 'cm', dpi = 300)

p_a1b <- ggplot(ef[layer == 'top'], aes(x = carrier, y = ef, fill = carrier)) +
  geom_hline(yintercept = 1, colour = palette_nmi()[['nmi_dgrey']], linetype = 'dashed') +
  geom_boxplot(outlier.size = 0.6, outlier.alpha = 0.5, linewidth = 0.3) +
  facet_wrap(~element, nrow = 1, labeller = labeller(element = label_element)) +
  scale_fill_nmi(name = 'Carrier element') +
  scale_y_log10(breaks = c(0.1, 0.3, 1, 3, 10, 30), labels = scales::label_number(drop0trailing = TRUE)) +
  labs(x = NULL, y = 'Enrichment factor vs bank 0-25 cm') +
  theme(legend.position = 'none')
ggsave_nmi('figures/a1_enrichment_carriers.png', plot = p_a1b, width = 16, height = 8, units = 'cm', dpi = 300)

# Korte samenvatting in de console ---------------------------------------------
message('A1: n sloten = ', uniqueN(ef$site_id))
print(ef_summary[carrier == 'Ti', .(layer, element, n, median = round(median, 2), q25 = round(q25, 2), q75 = round(q75, 2), share_gt1 = round(share_gt1, 2), p_holm = signif(p_holm, 2))])
print(ef_region[layer == 'top', .(element, region, n, median = round(median, 2), q25 = round(q25, 2), q75 = round(q75, 2))])
print(ef_region_test)
print(ef_carrier_cor)
print(ef_year[layer == 'top', .(element, campaign_year, n, median = round(median, 2))])
