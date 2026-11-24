# 15_b1_threshold_share.R ---------------------------------------------------
# B1 aanvulling: aandeel sloten waar de indringingsweerstand onder de
# kritieke grens voor beweiding ligt (0,5 MPa; ter controle ook 0,6 MPa),
# per sectie en dieptebin, in totaal, per trofieklasse en per regio.
# Basis: de dieptebins per sloot uit 10_b1_depth_models.R (b1_site_bins.rds).
#
# Uitvoer: tables/b1_threshold_share.csv

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
d <- readRDS(paste0(pub_dir, 'b1_site_bins.rds'))
d <- d[resistance > 0]

#' Aandeel onder een grens per groep
#'
#' @param dd Dieptebins per sloot.
#' @param groep Naam van de groepskolom, of NULL voor het totaal.
#' @param grens Grens in MPa.
#' @return data.table met n en aandeel (%).
aandeel <- function(dd, groep = NULL, grens = 0.5) {
  dd <- if (is.null(groep)) copy(dd)[, class := 'all'] else dd[!is.na(get(groep))][, class := as.character(get(groep))]
  out <- dd[, .(n = .N, n_below = sum(resistance < grens), share_pct = 100 * mean(resistance < grens)),
            by = .(section, depth_bin, class)]
  out[, `:=`(group = if (is.null(groep)) 'all' else groep, threshold_mpa = grens)]
  out[]
}
share <- rbindlist(lapply(c(0.5, 0.6), function(g) rbindlist(list(
  aandeel(d, NULL, g), aandeel(d, 'trophic', g), aandeel(d, 'region', g), aandeel(d, 'mineral', g)))))
setcolorder(share, c('threshold_mpa', 'group', 'class', 'section', 'depth_bin', 'n', 'n_below', 'share_pct'))
fwrite(share, 'tables/b1_threshold_share.csv', sep = ';', dec = ',')

print(share[threshold_mpa == 0.5 & section == 'field' & depth_bin %in% c('0-10', '50-85'),
            .(group, class, depth_bin, n, share_pct = round(share_pct))])
print(share[threshold_mpa == 0.5 & section == 'bank' & group == 'all', .(depth_bin, n, share_pct = round(share_pct))])
