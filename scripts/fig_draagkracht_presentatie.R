# Presentatiefiguren: draagkracht (indringingsweerstand) over diepte per
# C/N-klasse van het veen, op de ruwe penetrometermetingen (per cm).
#
# Drie figuren (groot lettertype, geen oost/west, geen toetsen):
#  1. draagkracht_cn_oever_presentatie.png   oever, grijze ruwe metingen + één lijn
#     (gemiddelde van alle sloten), x-as tot 0,6 MPa
#  2. draagkracht_cn_perceel_presentatie.png perceel, idem (x-as tot P98)
#  3. draagkracht_cn_oever_perceel_presentatie.png oever en perceel als twee facets
#     met een lijn per C/N-klasse (zonder ruwe metingen), eigen x-as per facet
#     (oever tot 0,6 MPa), y-as circa twee keer zo lang als de x-as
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
gem_alle <- per_sloot[, .(gem = mean(weerstand), n = .N), by = .(sectie, Diept)][n >= 5]  # alle sloten samen
x_max <- as.numeric(quantile(dk$indringingsweerstand, 0.98))

n_sloten <- function(d) uniqueN(d$SlootID)
f1 <- function(x) format(round(x, 1), decimal.mark = ',', nsmall = 1)
caption_cn <- function(d) sprintf(paste0(
  'C/N-klasse van het veen (laag 25–50 cm, C/N = TOC / N-totaal) in drie even grote\n',
  'klassen: laag bij C/N ≤ %s, hoog bij C/N > %s. %d sloten, per sloot de meting uit de\n',
  'analyseselectie; lijnen = gemiddelde per klasse (n ≥ 5 sloten); lichtblauw = drooglegging P10–P90.'),
  f1(grenzen[1]), f1(grenzen[2]), n_sloten(d))
caption_alle <- function(d, x_lim) sprintf(paste0(
  '%d sloten, per sloot de meting uit de analyseselectie; grijze punten = alle metingen per cm%s;\n',
  'lijn = gemiddelde van alle sloten (per sloot eerst gemiddeld over de trajecten);\n',
  'lichtblauw = drooglegging P10–P90.'),
  n_sloten(d), if (x_lim < x_max) sprintf('\n(%d%% van de metingen > %s MPa valt buiten beeld)', round(100 * mean(d$indringingsweerstand > x_lim)), f1(x_lim)) else '')
x_as <- c(oever = 0.6, perceel = x_max)  # x-as per sectie: oever ingezoomd, perceel tot P98

## 2) figuren ----------------------------------------------------------------
#' Draagkracht over diepte: lijn per C/N-klasse of één lijn voor alle sloten
#'
#' @param secties Secties in de figuur ('oever', 'perceel' of beide); bij beide
#'   twee facets met elk een eigen x-as (`x_as`).
#' @param punten TRUE: ruwe metingen als grijze punten op de achtergrond.
#' @param per_klasse TRUE: lijn per C/N-klasse; FALSE: één lijn (alle sloten).
#' @param base_size Basislettergrootte (groot voor presentaties).
#' @return ggplot
figuur_cn <- function(secties, punten = TRUE, per_klasse = TRUE, base_size = 20) {
  d <- dk[sectie %in% secties]
  samen <- length(secties) > 1
  # label kritieke draagkracht: rechts van de lijn, of links als de x-as kort is
  lab_rood <- data.table(sectie = factor(secties, levels(dk$sectie)), x_lim = x_as[secties])
  lab_rood[, `:=`(x = fifelse(x_lim < 1.5, kritieke_draagkracht - 0.02, kritieke_draagkracht + 0.02), hjust = fifelse(x_lim < 1.5, 1, 0),
                  label = if (samen || x_as[secties[1]] < 1.5) 'kritieke draagkracht\n(0,5 MPa)' else 'kritieke draagkracht (0,5 MPa)')]
  p <- ggplot() +
    geom_rect(data = drglg_band, aes(xmin = -Inf, xmax = Inf, ymin = p10, ymax = p90), fill = 'lightblue', alpha = 0.35)
  if (punten) {
    p <- p + geom_point(data = d, aes(x = indringingsweerstand, y = Diept), colour = 'grey70', alpha = 0.25, size = 0.7,
                        position = position_jitter(width = 0, height = 0.4, seed = 1))
  }
  p <- p + geom_vline(xintercept = kritieke_draagkracht, colour = 'red', linewidth = 1.3) +
    geom_label(data = lab_rood, aes(x = x, y = 86, label = label, hjust = hjust), colour = 'red', size = base_size / 3.4, vjust = 0.5,
               linewidth = 0, fill = 'white', fontface = 'bold', lineheight = 0.85)
  if (per_klasse) {
    p <- p + geom_path(data = gem[sectie %in% secties], aes(x = gem, y = Diept, colour = cn_klasse), linewidth = 1.8) +
      scale_colour_manual(values = kleuren_cn, labels = lab_cn, name = 'C/N-klasse veen (laag = sterker veraard)',
                          guide = guide_legend(order = 1, override.aes = list(linewidth = 2)))
  } else {
    p <- p + geom_path(data = gem_alle[sectie %in% secties], aes(x = gem, y = Diept, colour = 'gemiddelde van alle sloten'), linewidth = 2) +
      scale_colour_manual(values = c('gemiddelde van alle sloten' = nmi[['nmi_dgreen']]), name = NULL,
                          guide = guide_legend(override.aes = list(linewidth = 2)))
  }
  # x-as per sectie: bij twee facets via geom_blank en scales = 'free_x'
  p <- p + geom_blank(data = data.table(sectie = factor(secties, levels(dk$sectie)), x = x_as[secties]), aes(x = x, y = 0)) +
    geom_blank(data = data.table(sectie = factor(secties, levels(dk$sectie)), x = 0), aes(x = x, y = 0))
  if (samen) p <- p + facet_wrap(~ sectie, scales = 'free_x', labeller = labeller(sectie = c(oever = 'Oever', perceel = 'Perceel')))
  x_lim <- x_as[secties[1]]
  p +
    scale_y_reverse(name = 'Diepte (cm)', breaks = seq(0, 80, 20), limits = c(if (samen) 93 else 90, 0), expand = expansion(mult = c(0, 0.03))) +
    scale_x_continuous(name = 'Indringingsweerstand (MPa)', labels = nl_num, breaks = if (samen || x_lim <= 1) seq(0, 10, 0.2) else seq(0, 10, 1),
                       expand = expansion(mult = c(0, 0.02)), oob = scales::oob_keep) +
    (if (samen) coord_cartesian() else coord_cartesian(xlim = c(0, x_lim))) +
    labs(title = if (samen) 'Draagkracht oever en perceel' else paste0('Draagkracht ', secties),
         caption = if (per_klasse) caption_cn(d) else caption_alle(d, x_lim)) +
    theme_NMI(base_size = base_size) + hulplijnen_nmi(as = 'xy') +
    (if (samen) theme(strip.text = element_text(face = 'bold', size = base_size), panel.spacing.x = unit(0.8, 'cm')) else theme()) +
    theme(legend.position = 'bottom', legend.box = 'vertical', legend.spacing.y = unit(0, 'cm'), legend.title.position = 'top',
          legend.key.width = unit(1.4, 'cm'),
          legend.title = element_text(size = base_size * 0.85), legend.text = element_text(size = base_size * 0.85),
          plot.caption = element_text(size = base_size * if (samen) 0.38 else 0.45, hjust = 0, lineheight = 1.05),
          plot.title = element_text(size = base_size * 1.15),
          panel.grid.minor = element_blank(),
          panel.border = element_rect(colour = 'grey60', fill = NA))
}

p_oever <- figuur_cn('oever', per_klasse = FALSE)
p_perceel <- figuur_cn('perceel', per_klasse = FALSE)
p_samen <- figuur_cn(c('oever', 'perceel'), punten = FALSE) + theme(aspect.ratio = 2)

controleer_aantallen(dk, script_naam, 'draagkracht_cn_presentatie (oever/perceel/samen)',
                     subset_reden = 'sloten met C/N-klasse en minstens één penetrometermeting in oever of perceel')
bewaar_figuur(p_oever, paste0(out_dir, 'draagkracht_cn_oever_presentatie.png'), width = 20, height = 22)
bewaar_figuur(p_perceel, paste0(out_dir, 'draagkracht_cn_perceel_presentatie.png'), width = 20, height = 22)
bewaar_figuur(p_samen, paste0(out_dir, 'draagkracht_cn_oever_perceel_presentatie.png'), width = 24, height = 30)
