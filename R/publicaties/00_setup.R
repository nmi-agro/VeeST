# 00_setup.R ----------------------------------------------------------------
# Gemeenschappelijke setup voor de publicatiescripts: data, stijl, mappen en
# de vaste selectie van sloten (afgesproken 14-11-2026).
#
#   * 230 sloten met XRF in slib en beide oeverlagen, één rij per sloot uit het
#     campagnejaar (WP1: 2024 of 2025; WP2: nulmeting 2024).
#   * Regio: east = Fryslân, Overijssel en Eemland; west = overige gebieden.
#   * WP2-paren 2024/2026 (zelfde locaties) alleen voor meetruis en verandering.

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(NMI.Themes)
})
theme_set(theme_NMI())
source('R/publicaties/00_data_mapping.R', encoding = 'UTF-8')

dir.create('figures', showWarnings = FALSE)
dir.create('tables', showWarnings = FALSE)
# Tussenresultaten per sloot blijven op SharePoint (geen locatiegegevens in git)
pub_dir <- paste0(veest_workspace(), 'output/rapport/publicaties/')
dir.create(pub_dir, showWarnings = FALSE, recursive = TRUE)

# Vaste kleuren per regio en per oeverlaag (zelfde kleur in alle figuren)
kleuren_regio <- c(west = palette_nmi()[['nmi_turkois']], east = palette_nmi()[['nmi_orange']])
kleuren_laag  <- c(top = palette_nmi()[['nmi_lgreen']], sub = palette_nmi()[['nmi_brown']])
labels_laag   <- c(top = 'bank 0-25 cm', sub = 'bank 25-50 cm')

#' Laad alle tabellen en pas de vaste selectie toe
#'
#' @param cache Pad naar een rds-cache van de tabellen (sneller dan SharePoint).
#' @param vernieuw Opnieuw uit abio_proj.rds opbouwen.
#' @return list met dt_site (alle 237 sloten, kolom `selected`), de overige
#'   tabellen en `sel`: vector met de 230 geselecteerde site_id's.
laad_pub_data <- function(cache = paste0(pub_dir, 'veest_tabellen.rds'), vernieuw = FALSE) {
  if (file.exists(cache) && !vernieuw) {
    tb <- readRDS(cache)
  } else {
    tb <- maak_veest_tabellen(laad_abio())
    saveRDS(tb, cache)
  }
  # Eén WP2-sloot heeft alleen in 2026 slibchemie; die valt buiten de campagnes
  tb$dt_site[, selected := flag_xrf_complete & campaign_year %in% c(2024L, 2025L)]
  tb$sel <- tb$dt_site[selected == TRUE, site_id]
  tb
}

#' Beperk een tabel tot de selectie en het campagnejaar
#'
#' @param dt Tabel met site_id en year.
#' @param tb Uitvoer van [laad_pub_data()].
#' @return data.table met alleen de geselecteerde sloten in hun campagnejaar,
#'   aangevuld met area, region en campaign_year.
campagne <- function(dt, tb) {
  s <- tb$dt_site[selected == TRUE, .(site_id, area, region, region_noeem, wp, campaign_year)]
  merge(dt, s, by = 'site_id')[year == campaign_year]
}

#' Getallen in Engelse notatie voor figuren
nummer <- scales::label_number(accuracy = 0.1, big.mark = ',')

#' Mediaan en interkwartielafstand als tekst
#'
#' @param x Numerieke vector.
#' @param digits Aantal decimalen.
#' @return Character, bv. '1.8 (1.2-2.6)'.
med_iqr <- function(x, digits = 2) {
  q <- quantile(x, c(0.25, 0.5, 0.75), na.rm = TRUE)
  sprintf(paste0('%.', digits, 'f (%.', digits, 'f-%.', digits, 'f)'), q[2], q[1], q[3])
}

#' Lichte hulplijnen bovenop theme_NMI()
#'
#' Zelfde als `hulplijnen_nmi()` in scripts/functions/functions_veest.R: de
#' huisstijl heeft geen rasterlijnen, maar in figuren waarin waarden of
#' grenswaarden afgelezen moeten worden willen we ze wel (bewuste afwijking).
#'
#' @param log_axis TRUE voor een log-as: dan ook lichte tussenlijnen.
#' @param axis Waarde-as: 'y' (staande boxplots), 'x' (liggend) of 'xy'
#'   (spreidingsdiagram).
#' @return Een `ggplot2::theme()`-object, toe te voegen na `theme_NMI()`.
grid_lines_nmi <- function(log_axis = FALSE, axis = c('y', 'x', 'xy')) {
  axis <- match.arg(axis)
  major <- ggplot2::element_line(colour = 'grey85', linewidth = 0.3)
  minor <- if (log_axis) ggplot2::element_line(colour = 'grey93', linewidth = 0.2) else ggplot2::element_blank()
  none <- ggplot2::element_blank()
  ggplot2::theme(
    panel.grid.major.y = if (grepl('y', axis)) major else none,
    panel.grid.minor.y = if (grepl('y', axis)) minor else none,
    panel.grid.major.x = if (grepl('x', axis)) major else none,
    panel.grid.minor.x = if (grepl('x', axis)) minor else none
  )
}
