# 03_a6_p_pools.R -----------------------------------------------------------
# A6 Operationele P-fractionering in slib en oever (mmol P/kg droge stof):
#   poriewater-P (alleen slib, omgerekend met het vochtgehalte), P-CaCl2,
#   P-AL en P-totaal (slib: destructie en XRF; oever: XRF).
# Afgeleid: reactief aandeel P_AL / P_tot, niet-reactief P_tot - P_AL en
# P_CaCl2 / P_AL. Sloten met kalkrijk (XRF-Ca > 1,25 mol/kg, ca. 5% Ca,
# ongeveer het 90e percentiel) of brak (poriewater Cl > 8.500 umol/l, ca.
# 300 mg/l) slib worden gemarkeerd: daar lost P-AL ook calciumfosfaat op.
# Fosfaatverzadiging (PSI, molair P / (Fe + Al) in Mehlich-3; geen oxalaat)
# alleen voor de oever in campagne 2024.
#
# Uitvoer: figures/a6_p_pools.png, figures/a6_p_reactive.png,
#   tables/a6_p_pools_summary.csv, tables/a6_p_pools_region.csv,
#   tables/a6_p_pools_tests.csv, tables/a6_psi_bank.csv,
#   (SharePoint) publicaties/a6_p_pools_site.rds

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
tb <- laad_pub_data()
ca_grens <- 1.25    # mol Ca/kg, kalkrijk
cl_grens <- 8500    # umol Cl/l poriewater, brak

sed  <- campagne(tb$dt_sed, tb)
bank <- campagne(tb$dt_bank, tb)
pw   <- campagne(tb$dt_pw, tb)[, .(site_id, pw_P, pw_Cl, pw_Ca)]
sed  <- merge(sed, pw, by = 'site_id')

#' P-pools van het slib in mmol/kg droge stof
#'
#' @param sed Slibtabel met poriewater (pw_P in umol/l, moisture_pct in %).
#' @return data.table (lang) per pool.
pools_slib <- function(sed) {
  sed[, water_l_per_kg := moisture_pct / (100 - moisture_pct)]   # l water per kg DS
  sed[, `:=`(
    P_porewater = pw_P / 1000 * water_l_per_kg,
    P_CaCl2 = P_CaCl2, P_AL = P_AL,
    P_total_dest = dest_P * 1000, P_total_xrf = xrf_P * 1000
  )]
  sed[, `:=`(
    reactive_share = P_AL / P_total_dest,
    nonreactive = P_total_dest - P_AL,
    CaCl2_over_AL = P_CaCl2 / P_AL,
    calcareous = xrf_Ca > ca_grens,
    brackish = pw_Cl > cl_grens
  )]
  sed[, compartment := 'sludge']
  sed[, .(site_id, area, region, campaign_year, compartment, P_porewater, P_CaCl2, P_AL, P_total_dest,
          P_total_xrf, reactive_share, nonreactive, CaCl2_over_AL, calcareous, brackish)]
}

#' P-pools van de oever in mmol/kg droge stof (P-totaal uit XRF)
#'
#' @param bank Oevertabel.
#' @return data.table.
pools_oever <- function(bank) {
  bank[, `:=`(P_total_xrf = xrf_P * 1000, P_porewater = NA_real_, P_total_dest = NA_real_)]
  bank[, `:=`(reactive_share = P_AL / P_total_xrf, nonreactive = P_total_xrf - P_AL,
              CaCl2_over_AL = P_CaCl2 / P_AL, calcareous = xrf_Ca > ca_grens, brackish = NA)]
  bank[, compartment := fifelse(layer == 'top', 'bank_top', 'bank_sub')]
  bank[, .(site_id, area, region, campaign_year, compartment, P_porewater, P_CaCl2, P_AL, P_total_dest,
           P_total_xrf, reactive_share, nonreactive, CaCl2_over_AL, calcareous, brackish)]
}

pools <- rbindlist(list(pools_slib(sed), pools_oever(bank)))
pools[, compartment := factor(compartment, levels = c('sludge', 'bank_top', 'bank_sub'))]
saveRDS(pools, paste0(pub_dir, 'a6_p_pools_site.rds'))

# Tabellen ------------------------------------------------------------------
pool_vars <- c('P_porewater', 'P_CaCl2', 'P_AL', 'P_total_dest', 'P_total_xrf', 'reactive_share', 'nonreactive', 'CaCl2_over_AL')
pools_l <- melt(pools, id.vars = c('site_id', 'area', 'region', 'compartment', 'calcareous', 'brackish'),
                measure.vars = pool_vars, variable.name = 'pool')[is.finite(value)]
vat <- function(d, by) d[, .(n = .N, median = median(value), q25 = quantile(value, 0.25), q75 = quantile(value, 0.75)), by = by]
pools_summary <- vat(pools_l, c('pool', 'compartment'))
pools_region  <- vat(pools_l, c('pool', 'compartment', 'region'))
# Kalkrijk / brak: aandeel sloten en reactief aandeel in die groep
flag_tab <- pools[compartment == 'sludge', .(
  n = .N, n_calcareous = sum(calcareous, na.rm = TRUE), n_brackish = sum(brackish, na.rm = TRUE),
  reactive_share_other = median(reactive_share[!calcareous & !brackish], na.rm = TRUE),
  reactive_share_calcareous = median(reactive_share[calcareous %in% TRUE], na.rm = TRUE),
  reactive_share_brackish = median(reactive_share[brackish %in% TRUE], na.rm = TRUE)
), by = region]
# Gepaarde toetsen slib tegen oever (toplaag), Holm
w <- dcast(pools_l[compartment != 'bank_sub'], site_id + pool ~ compartment, value.var = 'value')
tests <- w[!is.na(sludge) & !is.na(bank_top), .(
  n = .N, median_sludge = median(sludge), median_bank_top = median(bank_top),
  ratio_median = median(sludge / bank_top),
  p = wilcox.test(log(sludge), log(bank_top), paired = TRUE, exact = FALSE)$p.value
), by = pool]
tests[, p_holm := p.adjust(p, 'holm')]
# Fosfaatverzadiging oever (Mehlich-3, 2024)
psi <- bank[!is.na(P_M3) & !is.na(Fe_M3) & !is.na(Al_M3), .(site_id, area, region, layer,
            psi = P_M3 / (Fe_M3 + Al_M3))]
psi_tab <- psi[, .(n = .N, median = median(psi), q25 = quantile(psi, 0.25), q75 = quantile(psi, 0.75)), by = .(layer, region)]

fwrite(pools_summary, 'tables/a6_p_pools_summary.csv', sep = ';', dec = ',')
fwrite(pools_region, 'tables/a6_p_pools_region.csv', sep = ';', dec = ',')
fwrite(tests, 'tables/a6_p_pools_tests.csv', sep = ';', dec = ',')
fwrite(flag_tab, 'tables/a6_p_pools_flags.csv', sep = ';', dec = ',')
fwrite(psi_tab, 'tables/a6_psi_bank.csv', sep = ';', dec = ',')

# Figuren -------------------------------------------------------------------
labels_comp <- c(sludge = 'Sludge', bank_top = 'Bank 0-25 cm', bank_sub = 'Bank 25-50 cm')
kleuren_comp <- c(sludge = palette_nmi()[['nmi_dgrey']], bank_top = kleuren_laag[['top']], bank_sub = kleuren_laag[['sub']])
labels_pool <- c(P_porewater = 'Pore water', P_CaCl2 = 'CaCl2', P_AL = 'AL', P_total_dest = 'Total (digestion)', P_total_xrf = 'Total (XRF)')
p_a6 <- ggplot(pools_l[pool %in% names(labels_pool)], aes(x = pool, y = value, fill = compartment)) +
  geom_boxplot(outlier.size = 0.5, outlier.alpha = 0.4, linewidth = 0.3) +
  scale_fill_manual(values = kleuren_comp, labels = labels_comp, name = NULL) +
  scale_x_discrete(labels = labels_pool) +
  scale_y_log10(breaks = c(0.001, 0.01, 0.1, 1, 10, 100), labels = scales::label_number(drop0trailing = TRUE)) +
  labs(x = NULL, y = 'P pool (mmol P/kg dry matter)')
ggsave_nmi('figures/a6_p_pools.png', plot = p_a6, width = 16, height = 10, units = 'cm', dpi = 300)

react <- pools[!is.na(reactive_share)]
react[, group := fcase(calcareous %in% TRUE & brackish %in% TRUE, 'calcareous & brackish',
                       calcareous %in% TRUE, 'calcareous', brackish %in% TRUE, 'brackish', default = 'other')]
p_a6b <- ggplot(react, aes(x = compartment, y = reactive_share, fill = region)) +
  geom_boxplot(outlier.shape = NA, linewidth = 0.3) +
  geom_point(data = react[group != 'other'], aes(shape = group), position = position_jitterdodge(jitter.width = 0.15),
             size = 1.2, alpha = 0.7) +
  scale_fill_manual(values = kleuren_regio, name = 'Region', labels = c(west = 'West', east = 'East')) +
  scale_shape_manual(values = c(calcareous = 1, brackish = 2, `calcareous & brackish` = 8), name = 'Flag') +
  scale_x_discrete(labels = labels_comp) +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0, 1)) +
  labs(x = NULL, y = 'Reactive P (P-AL / total P)',
       caption = 'Sludge: total P from digestion; bank: total P from XRF') +
  theme(legend.position = 'right')
ggsave_nmi('figures/a6_p_reactive.png', plot = p_a6b, width = 16, height = 10, units = 'cm', dpi = 300)

message('A6: n sloten = ', uniqueN(pools$site_id))
print(pools_summary[, .(pool, compartment, n, median = signif(median, 3), q25 = signif(q25, 3), q75 = signif(q75, 3))])
print(tests[, .(pool, n, median_sludge = signif(median_sludge, 3), median_bank_top = signif(median_bank_top, 3), ratio_median = round(ratio_median, 2), p_holm = signif(p_holm, 2))])
print(flag_tab)
print(psi_tab)
