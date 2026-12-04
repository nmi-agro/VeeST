# Presentatiefiguren: draagkracht (indringingsweerstand) over diepte per
# C/N-klasse van het veen, op de ruwe penetrometermetingen (per cm).
#
# Drie figuren (groot lettertype, geen oost/west, geen toetsen):
#  1. draagkracht_cn_oever_presentatie.png   oever, grijze ruwe metingen + lijn per klasse
#  2. draagkracht_cn_perceel_presentatie.png perceel, idem
#  3. draagkracht_cn_oever_perceel_presentatie.png oever en perceel als twee facets
#     (lijnen, zonder ruwe metingen), y-as circa twee keer zo lang als de x-as
# In alle drie: lichtblauwe band = drooglegging P10-P90 van de sloten in de figuur.
#
# Data:
#  - penetrometer_ruw.rds (data_import_ppr.R): ruwe metingen per cm na de filters
#    (vlakke trajecten weg), kolommen SlootID, jaar, sectie, Diept, indringingsweerstand
#  - veentypering_sloot.rds (fig_veentypering.R): C/N-klasse per sloot (cn_klasse,
#    tertielen van C/N = TOC / N-totaal van de laag 25-50 cm; selectie == TRUE)
#  - abio_proj.rds: selectierij per sloot (SlootID x jaar met MeenemenDataAnalyse_totaal == 'ja')
# Lijnen: per sloot en cm eerst het gemiddelde over de trajecten, daarna het
# gemiddelde per C/N-klasse (alleen dieptes met n >= 5 sloten).

library(data.table)
library(ggplot2)
library(NMI.Themes)
source('scripts/functions/functions_veest.R', encoding = 'UTF-8')  # bewaar_figuur, controleer_aantallen

script_naam <- 'fig_draagkracht_presentatie.R'
workspace <- paste0(Sys.getenv('NMI-SITE'), '/O 1900 - O 2000/1922.N.23 VeeST vwsloot vd toekomst/05. Data/')
rds_dir <- paste0(workspace, 'output/rapport/')
out_dir <- paste0(workspace, 'output/AlleGebieden/veentypering/presentatie/')
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

nmi <- NMI.Themes::palette_nmi()
kleuren_cn <- c(hoog = nmi[['nmi_orange']], midden = nmi[['nmi_dgrey']], laag = nmi[['nmi_dgreen']])
lab_cn <- c(hoog = 'hoog', midden = 'midden', laag = 'laag')
nl_num <- scales::label_number(decimal.mark = ',', big.mark = '.')
kritieke_draagkracht <- 0.5  # MPa, beweiding

## 1) data -------------------------------------------------------------------
pen <- readRDS(paste0(rds_dir, 'penetrometer_ruw.rds'))
vt <- as.data.table(readRDS(paste0(rds_dir, 'veentypering_sloot.rds')))
abio <- as.data.table(readRDS(paste0(rds_dir, 'abio_proj.rds')))
sel <- abio[MeenemenDataAnalyse_totaal == 'ja' & !is.na(SlootID) & !is.na(Gebiedsnaam),
            .(SlootID, Gebiedsnaam, jaar = as.character(jaar), drglg = suppressWarnings(as.numeric(drglg)))]
stopifnot(!anyDuplicated(sel$SlootID))

grenzen <- quantile(vt[selectie == TRUE & !is.na(cn_klasse), CN_OR_50], c(1 / 3, 2 / 3))  # tertielgrenzen als in fig_veentypering.R

dk <- merge(pen[sectie %in% c('oever', 'perceel') & Diept <= 80], sel, by = c('SlootID', 'jaar'))  # alleen de selectierij per sloot
dk <- merge(dk, vt[selectie == TRUE & !is.na(cn_klasse), .(SlootID, cn_klasse)], by = 'SlootID')
dk[, cn_klasse := factor(cn_klasse, levels = c('hoog', 'midden', 'laag'))]
dk[, sectie := factor(sectie, levels = c('oever', 'perceel'))]
# Drooglegging (m, selectierij) van de sloten in de figuur: P10-P90 in cm
drglg_band <- unique(dk[, .(SlootID)])[sel, on = 'SlootID', nomatch = NULL][!is.na(drglg), .(p10 = quantile(drglg, 0.1) * 100, p90 = quantile(drglg, 0.9) * 100, n = .N)]
message('drooglegging P10-P90: ', round(drglg_band$p10), '-', round(drglg_band$p90), ' cm (n = ', drglg_band$n, ')')
message('ruwe metingen: ', nrow(dk), ' | sloten: ', uniqueN(dk$SlootID), ' | per klasse: ',
        paste(dk[, uniqueN(SlootID), by = cn_klasse][, paste0(cn_klasse, ' ', V1)], collapse = ', '))

# Per sloot en cm het gemiddelde over de trajecten, daarna per klasse
per_sloot <- dk[, .(weerstand = mean(indringingsweerstand)), by = .(SlootID, sectie, cn_klasse, Diept)]
gem <- per_sloot[, .(gem = mean(weerstand), n = .N), by = .(sectie, cn_klasse, Diept)][n >= 5]
x_max <- as.numeric(quantile(dk$indringingsweerstand, 0.98))

n_sloten <- function(d) uniqueN(d$SlootID)
f1 <- function(x) format(round(x, 1), decimal.mark = ',', nsmall = 1)
caption_basis <- function(d) sprintf(paste0(
  'C/N-klasse van het veen (laag 25–50 cm, C/N = TOC / N-totaal) in drie even grote\n',
  'klassen: laag bij C/N ≤ %s, hoog bij C/N > %s. %d sloten, per sloot de meting uit de\n',
  'analyseselectie; lijnen = gemiddelde per klasse (n ≥ 5 sloten); lichtblauw = drooglegging P10–P90.'),
  f1(grenzen[1]), f1(grenzen[2]), n_sloten(d))

## 2) figuren ----------------------------------------------------------------
#' Draagkracht over diepte per C/N-klasse
#'
#' @param secties Secties in de figuur ('oever', 'perceel' of beide).
#' @param punten TRUE: ruwe metingen als grijze punten op de achtergrond.
#' @param base_size Basislettergrootte (groot voor presentaties).
#' @return ggplot
figuur_cn <- function(secties, punten = TRUE, base_size = 20) {
  d <- dk[sectie %in% secties]
  g <- gem[sectie %in% secties]
  p <- ggplot() +
    geom_rect(data = drglg_band, aes(xmin = -Inf, xmax = Inf, ymin = p10, ymax = p90), fill = 'lightblue', alpha = 0.35)
  if (punten) {
    p <- p + geom_point(data = d, aes(x = indringingsweerstand, y = Diept), colour = 'grey70', alpha = 0.25, size = 0.7,
                        position = position_jitter(width = 0, height = 0.4, seed = 1))
  }
  p <- p + geom_vline(xintercept = kritieke_draagkracht, colour = 'red', linewidth = 1.3) +
    # label in de lege strook onder 80 cm, rechts van de lijn
    annotate('label', x = kritieke_draagkracht + 0.02, y = 86,
             label = if (length(secties) > 1) 'kritieke draagkracht\n(0,5 MPa)' else 'kritieke draagkracht (0,5 MPa)',
             colour = 'red', size = base_size / 3.4, hjust = 0, vjust = 0.5, linewidth = 0, fill = 'white', fontface = 'bold', lineheight = 0.85)
  p <- p + geom_path(data = g, aes(x = gem, y = Diept, colour = cn_klasse), linewidth = 1.8)
  if (length(secties) > 1) {
    p <- p + facet_wrap(~ sectie, labeller = labeller(sectie = c(oever = 'Oever', perceel = 'Perceel')))
  }
  p +
    scale_colour_manual(values = kleuren_cn, labels = lab_cn, name = 'C/N-klasse veen (laag = sterker veraard)',
                        guide = guide_legend(order = 1, override.aes = list(linewidth = 2))) +
    scale_y_reverse(name = 'Diepte (cm)', breaks = seq(0, 80, 20), limits = c(if (length(secties) > 1) 93 else 90, 0), expand = expansion(mult = c(0, 0.03))) +
    scale_x_continuous(name = 'Indringingsweerstand (MPa)', labels = nl_num, breaks = seq(0, 10, 1)) +
    coord_cartesian(xlim = c(0, x_max)) +
    labs(title = if (length(secties) > 1) 'Draagkracht oever en perceel' else paste0('Draagkracht ', secties),
         caption = caption_basis(d)) +
    theme_NMI(base_size = base_size) + hulplijnen_nmi(as = 'xy') +
    (if (length(secties) > 1) theme(strip.text = element_text(face = 'bold', size = base_size), panel.spacing.x = unit(0.8, 'cm')) else theme()) +
    theme(legend.position = 'bottom', legend.box = 'vertical', legend.spacing.y = unit(0, 'cm'), legend.title.position = 'top',
          legend.key.width = unit(1.4, 'cm'),
          legend.title = element_text(size = base_size * 0.85), legend.text = element_text(size = base_size * 0.85),
          plot.caption = element_text(size = base_size * if (length(secties) > 1) 0.38 else 0.45, hjust = 0, lineheight = 1.05),
          plot.title = element_text(size = base_size * 1.15),
          panel.grid.minor = element_blank(),
          panel.border = element_rect(colour = 'grey60', fill = NA))
}

p_oever <- figuur_cn('oever')
p_perceel <- figuur_cn('perceel')
p_samen <- figuur_cn(c('oever', 'perceel'), punten = FALSE) + theme(aspect.ratio = 2)

controleer_aantallen(dk, script_naam, 'draagkracht_cn_presentatie (oever/perceel/samen)',
                     subset_reden = 'sloten met C/N-klasse en minstens één penetrometermeting in oever of perceel')
bewaar_figuur(p_oever, paste0(out_dir, 'draagkracht_cn_oever_presentatie.png'), width = 20, height = 22)
bewaar_figuur(p_perceel, paste0(out_dir, 'draagkracht_cn_perceel_presentatie.png'), width = 20, height = 22)
bewaar_figuur(p_samen, paste0(out_dir, 'draagkracht_cn_oever_perceel_presentatie.png'), width = 24, height = 30)
