# Figuur per gebied: doorzicht, maximale waterdiepte en slibdikte per sloot
# (losgemaakt van visualisatiesEnExport.R, zodat het op abio_proj.rds draait).
#
# Per sloot de selectierij (MeenemenDataAnalyse_totaal == 'ja'). Balken naar
# beneden vanaf het wateroppervlak: doorzicht (m), maximale waterdiepte (m,
# max_wtd) en daaronder de slibdikte (m, max_slib = slibpeiling - waterdiepte,
# maximum over de profielpunten; zie data_import_ppr.R). De onderkant van de
# rode balk is dus max_wtd + max_slib.
#
# Gebruik: Rscript scripts/fig_watdte_zicht_gebied.R [gebiedcode ...]
#   zonder argument: GWV_DR; 'alle' = alle gebieden met minstens één sloot.
# Uitvoer: output/<gebied>/abiotiek/<gebied>_watdte_zicht.png (+ output/figuren_v2)

library(data.table)
library(ggplot2)
library(NMI.Themes)
source('scripts/functions/functions_veest.R', encoding = 'UTF-8')  # bewaar_figuur

workspace <- paste0(Sys.getenv('NMI-SITE'), '/O 1900 - O 2000/1922.N.23 VeeST vwsloot vd toekomst/05. Data/')
abio <- as.data.table(readRDS(paste0(workspace, 'output/rapport/abio_proj.rds')))
num <- function(x) suppressWarnings(as.numeric(x))
nl_num <- scales::label_number(decimal.mark = ',', big.mark = '.')

d_alle <- abio[MeenemenDataAnalyse_totaal == 'ja' & !is.na(SlootID) & !is.na(gebied),
               .(SlootID, SlootID_kort, gebied, Gebiedsnaam, jaar, Sloot_nr = num(Sloot_nr),
                 max_slib = num(max_slib), max_wtd = num(max_wtd), doorzicht = num(doorzicht2_mid_cm) / 100)]
stopifnot(!anyDuplicated(d_alle$SlootID))

kleuren <- c('doorzicht (m)' = 'darkblue', 'maximale waterdiepte (m)' = 'skyblue', 'slibdikte (m)' = '#C0504D')

#' Figuur doorzicht, waterdiepte en slibdikte voor één gebiedcode
#'
#' @param code Gebiedcode (kolom `gebied` in abio_proj, bijv. 'GWV_DR').
#' @return ggplot (onzichtbaar); schrijft het png.
figuur_watdte_zicht <- function(code) {
  d <- d_alle[gebied == code & !is.na(max_wtd)]
  if (nrow(d) == 0L) { message(code, ': geen sloten met waterdiepte'); return(invisible(NULL)) }
  # x-as: slootnummer; bij dubbele nummers binnen het gebied de korte SlootID
  d[, x := if (anyDuplicated(Sloot_nr)) SlootID_kort else format(Sloot_nr, drop0trailing = TRUE, decimal.mark = ',')]
  d[, x := factor(x, levels = x[order(Gebiedsnaam, Sloot_nr)])]
  d[, slibdiepte := max_wtd + fifelse(is.na(max_slib), 0, max_slib)]
  lang <- rbind(d[, .(x, Gebiedsnaam, jaar, wat = 'slibdikte (m)', y = slibdiepte)],
                d[, .(x, Gebiedsnaam, jaar, wat = 'maximale waterdiepte (m)', y = max_wtd)],
                d[!is.na(doorzicht), .(x, Gebiedsnaam, jaar, wat = 'doorzicht (m)', y = doorzicht)])
  lang[, wat := factor(wat, names(kleuren))]
  p <- ggplot(lang, aes(x = x, y = -y, fill = wat)) +
    geom_col(data = lang[wat == 'slibdikte (m)'], alpha = 0.7, width = 0.8) +
    geom_col(data = lang[wat == 'maximale waterdiepte (m)'], alpha = 0.8, width = 0.8) +
    geom_col(data = lang[wat == 'doorzicht (m)'], alpha = 0.8, width = 0.8) +
    facet_grid(. ~ Gebiedsnaam, space = 'free_x', scales = 'free_x') +
    scale_fill_manual(values = kleuren, breaks = rev(names(kleuren)), name = NULL) +
    scale_y_continuous(labels = function(v) nl_num(-v)) +
    labs(x = 'Slootnummer', y = 'Diepte onder wateroppervlak (m)',
         title = 'Doorzicht, waterdiepte en slibdikte',
         caption = paste0('Per sloot de meting uit de analyseselectie (jaar ', paste(sort(unique(d$jaar)), collapse = ', '), ').\n',
                          'Slibdikte = slibpeiling min waterdiepte, maximum over de profielpunten; waterdiepte = maximum over het profiel.')) +
    theme_NMI(base_size = 12) +
    theme(legend.position = 'bottom', panel.grid.major.x = element_blank(),
          strip.text = element_text(face = 'bold'), panel.border = element_rect(colour = 'grey60', fill = NA),
          plot.caption = element_text(hjust = 0, size = 8), plot.caption.position = 'plot')
  uit <- paste0(workspace, 'output/', code, '/abiotiek/')
  bewaar_figuur(p, paste0(uit, code, '_watdte_zicht.png'), width = 25, height = 15)
  invisible(p)
}

args <- commandArgs(trailingOnly = TRUE)
codes <- if (length(args) == 0L) 'GWV_DR' else if (identical(args, 'alle')) sort(unique(d_alle$gebied)) else args
for (code in codes) figuur_watdte_zicht(code)
