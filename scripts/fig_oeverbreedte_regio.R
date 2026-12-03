# Figuur oeverbreedtes per regio (eindrapport figuur 0-4 / 3-9) -------------------
# Gemiddelde breedte per zone, gestapeld: links de waterzone (1) en de
# onderwateroever (2a), samen de breedte onder de waterlijn; rechts de vochtige
# oever (2b) en het droge oevertalud (3), samen de oever boven de waterlijn.
# Foutbalk = gemiddelde ± SD van de som per sloot. Alleen de WP1-analyseselectie
# (193 sloten); regio uit regio_lookup (functions_veest.R), Eemland bij west.
# De oorspronkelijke figuur in het rapport is buiten de repo gemaakt; dit script
# vervangt die (20-11-2026).
# Standalone: leest abio_proj.rds.
# Uitvoer: output/AlleGebieden/Eindrapportage/oeverbreedte_regio.png en
#   output/figuren_v2/oeverbreedte_regio_v2.png

library(data.table)
library(ggplot2)

library(NMI.Themes)
source('scripts/functions/functions_veest.R', encoding = 'UTF-8')
script_naam <- 'scripts/fig_oeverbreedte_regio.R'

workspace <- paste0(Sys.getenv('NMI-SITE'), '/O 1900 - O 2000/1922.N.23 VeeST vwsloot vd toekomst/05. Data/')
abio <- as.data.table(readRDS(paste0(workspace, 'output/rapport/abio_proj.rds')))
sel <- abio[MeenemenDataAnalyse_totaal == 'ja']
sel[, regio := bepaal_regio(Gebiedsnaam)]
controleer_aantallen(sel, script_naam, 'oeverbreedte_regio.png (selectie)')

zones <- c(waterzone_1_breedte_cm = 'Waterzone (1)', oeverzone_2a_breedte_cm = 'Onderwateroever (2a)',
           oeverzone_2b_breedte_cm = 'Vochtige oever (2b)', terzone_3_breedte_cm = 'Droog oevertalud (3)')
panelen <- list('Onder de waterlijn (zone 1 + 2a)' = names(zones)[1:2],
                'Boven de waterlijn (zone 2b + 3)' = names(zones)[3:4])
nmi <- palette_nmi()
kleuren_zone <- setNames(c(nmi[['nmi_turkois']], nmi[['nmi_lgreen']], nmi[['nmi_dgreen']], nmi[['nmi_brown']]), zones)

#' Gemiddelde breedte per zone en regio voor één paneel
#'
#' @param kol Kolomnamen van de zones in het paneel.
#' @param paneel Paneeltitel.
#' @return list met `zone` (gemiddelde per zone en regio), `som` (gemiddelde en
#'   SD van de som per sloot) en `n` (aantal sloten per regio).
breedte_paneel <- function(kol, paneel) {
  d <- sel[complete.cases(sel[, ..kol]), c('SlootID', 'Gebiedsnaam', 'regio', kol), with = FALSE]
  d[, som := rowSums(.SD), .SDcols = kol]
  lang <- melt(d, id.vars = c('SlootID', 'regio'), measure.vars = kol, variable.name = 'zone', value.name = 'cm')
  list(
    data = d,
    zone = lang[, .(cm = mean(cm)), by = .(regio, zone)][, `:=`(zone = factor(zones[as.character(zone)], levels = rev(zones)), paneel = paneel)],
    som = d[, .(gem = mean(som), sd = sd(som), n = .N), by = regio][, paneel := paneel]
  )
}
res <- Map(breedte_paneel, panelen, names(panelen))
for (p in names(res)) {
  controleer_aantallen(res[[p]]$data, script_naam, paste0('oeverbreedte_regio.png: ', p),
                       subset_reden = 'sloten met een breedte voor beide zones van het paneel')
}
som <- rbindlist(lapply(res, `[[`, 'som'))
print(som)

# y-labels met n per regio (unieke sloten met alle vier de zones gemeten of per paneel)
n_lab <- som[, .(lab = paste0(regio, '\n(n = ', paste(unique(n), collapse = '/'), ' sloten)')), by = regio]
lab_regio <- setNames(n_lab$lab, as.character(n_lab$regio))

zone_dt <- rbindlist(lapply(res, `[[`, 'zone'))
zone_dt[, paneel := factor(paneel, levels = names(panelen))]
som[, paneel := factor(paneel, levels = names(panelen))]
p_oever <- ggplot(zone_dt, aes(y = regio, x = cm, fill = zone)) +
  geom_col(width = 0.7) +
  geom_errorbar(data = som, aes(y = regio, xmin = pmax(gem - sd, 0), xmax = gem + sd), inherit.aes = FALSE,
                width = 0.25, colour = nmi[['nmi_dgrey']], orientation = 'y') +
  facet_wrap(~ paneel, scales = 'free_x') +
  scale_y_discrete(limits = rev(regio_niveaus), labels = lab_regio) +
  scale_x_continuous(labels = scales::label_number(big.mark = '.', decimal.mark = ','),
                     expand = expansion(mult = c(0, 0.05))) +
  scale_fill_manual(values = kleuren_zone, breaks = unname(zones), name = NULL) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(x = 'Breedte (cm)', y = NULL,
       caption = 'Gemiddelde breedte per zone; foutbalk = gemiddelde ± SD van de som per sloot. WP1-analyseselectie.') +
  theme_NMI(base_size = 11) + hulplijnen_nmi(as = 'x') +
  theme(legend.position = 'bottom')
bewaar_figuur(p_oever, 'output/AlleGebieden/Eindrapportage/oeverbreedte_regio.png', width = 18, height = 8)
