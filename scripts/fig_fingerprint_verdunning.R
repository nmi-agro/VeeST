# Fingerprint-boxplots per compartiment (slib, oever 0-25, oever 25-50 cm),
# oost tegen west, voor de bijlage over herkomst en samenstelling van het slib.
#
# Per parameter alleen de vormen die inhoudelijk zinvol zijn:
# - 'per kg droge stof' (zoals gemeten);
# - 'per kg minerale delen' (waarde / (1 - OS)) voor elementen die vooral in
#   de minerale fractie zitten (Si, Al, Ti, Ga, Mg, Fe) en voor Ca en de
#   zware metalen (binden aan klei en organische stof);
# - 'per kg organische stof' (waarde / OS) voor fosfor, stikstof, zwavel, Ca en
#   de zware metalen.
# Verhoudingen (Fe/P, Fe/S) en pH worden niet gecorrigeerd ('zoals gemeten').
#
# Elk paneel heeft een eigen y-as (één ggplot per parameter x vorm, samengezet
# met patchwork), met hulplijnen. Log-as als de waarden positief zijn en meer
# dan een factor 30 uiteenlopen. Referentielijnen: Fe/P = 1 en 3 (mol/mol;
# grenzen voor P-nalevering die voor poriewater worden gebruikt) en
# Fe/S = 1 (mol/mol; alleen als referentie, geen norm).
#
# XRF-kolommen heten naar het oxide (Fe2O3, P2O5, SO3, ...) maar bevatten het
# totaal van het element (g Fe/kg enz.); labels tonen daarom het element.
# Fe/P en Fe/S uit XRF worden hier herberekend met de molmassa van het element
# (Fe 55,85; P 30,97; S 32,06). In abio_proj van vóór 23-11-2026 was S gedeeld
# door 30,97 (slib) resp. 32,97 (oever).
#
# Let op bij de correctie:
# - OS slib = gloeiverlies (B-WARE); OS oever = TOC x 1,72 (lab). Dat zijn
#   verschillende methoden; OS wordt afgetopt op 99%.
# - 'per kg minerale delen' is instabiel bij bijna puur veen (OS > 90%).
# Per sloot de meting uit de WP1-analyseselectie (193 sloten, één rij per sloot).
# Standalone: leest abio_proj.rds, hoeft niet na main_veest.R.

library(data.table)
library(ggplot2)
library(patchwork)
library(NMI.Themes)
source('scripts/functions/functions_veest.R', encoding = 'UTF-8')  # bepaal_regio, kleuren_regio, label_regio_n, bewaar_figuur

workspace <- paste0(Sys.getenv('NMI-SITE'), '/O 1900 - O 2000/1922.N.23 VeeST vwsloot vd toekomst/05. Data/')
rds_dir <- paste0(workspace, 'output/rapport/')
out_dir <- paste0(workspace, 'output/AlleGebieden/fingerprints/')
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

abio <- as.data.table(readRDS(paste0(rds_dir, 'abio_proj.rds')))
abio <- abio[MeenemenDataAnalyse_totaal == 'ja' & !is.na(SlootID) & !is.na(Gebiedsnaam)]  # WP1-analyseselectie (193)
stopifnot(!anyDuplicated(abio$SlootID))

lagen <- c(SB = 'slib', OR_25 = 'oever\n0–25 cm', OR_50 = 'oever\n25–50 cm', PW = 'poriewater\nslib')
os_cols <- c(SB = 'OS gehalte_%_SB', OR_25 = 'OS_perc_OR_25', OR_50 = 'OS_perc_OR_50')
vorm_lab <- c(dm = 'per kg droge stof', min = 'per kg minerale delen', os = 'per kg organische stof', gem = 'zoals gemeten')
# getallen zonder overbodige decimalen (log-as: 0,01 / 1 / 100)
nl_num <- function(x) ifelse(is.na(x), NA_character_, vapply(x, function(v) {
  if (is.na(v)) return(NA_character_)
  formatC(signif(v, 3), format = 'fg', digits = 3, big.mark = '.', decimal.mark = ',')
}, character(1)))
num <- function(x) suppressWarnings(as.numeric(x))

# Molaire Fe/P en Fe/S uit XRF (totaal element, zie kop)
for (l in c('SB', 'OR_25', 'OR_50')) {
  fe <- num(abio[[paste0('Fe2O3_xrf_g/kg_', l)]]) / 55.85
  abio[, (paste0('feP_XRF_', l)) := fe / (num(get(paste0('P2O5_xrf_g/kg_', l))) / 30.97)]
  abio[, (paste0('feS_XRF_', l)) := fe / (num(get(paste0('SO3_xrf_g/kg_', l))) / 32.06)]
}

# Eén rij per sloot (selectierij), numeriek, met regio; OS afgetopt op 99%
basis_per_sloot <- function(kolommen) {
  kol <- intersect(unique(c(kolommen, unname(os_cols))), names(abio))
  d <- abio[, c('SlootID', 'Gebiedsnaam', kol), with = FALSE]
  for (cc in kol) set(d, j = cc, value = num(d[[cc]]))
  d[, regio := bepaal_regio(Gebiedsnaam)]
  for (cc in intersect(os_cols, names(d))) set(d, j = cc, value = pmin(d[[cc]], 99))
  d
}

#' Fingerprint-boxplots met een eigen y-as per paneel
#'
#' @param sel named list per parameter: list(stam = kolomnaam zonder
#'   laagsuffix, label = kolomkop, vormen = deelset van c('dm', 'min', 'os')
#'   of 'gem', lagen = laagcodes (standaard slib en oever), ref = waarden voor
#'   referentielijnen (optioneel)).
#' @param bestand bestandsnaam (zonder pad) van de png.
plot_verdunning <- function(sel, bestand) {
  lagen_van <- function(s) if (is.null(s$lagen)) c('SB', 'OR_25', 'OR_50') else s$lagen
  kolommen <- unlist(lapply(sel, function(s) paste0(s$stam, '_', lagen_van(s))))
  d <- basis_per_sloot(kolommen)
  long <- rbindlist(lapply(names(sel), function(nm) {
    s <- sel[[nm]]
    rbindlist(lapply(lagen_van(s), function(l) {
      kol <- paste0(s$stam, '_', l)
      if (!kol %in% names(d)) { message('  ontbreekt: ', kol); return(NULL) }
      x <- d[[kol]]; os <- if (l %in% names(os_cols)) d[[os_cols[[l]]]] / 100 else NA_real_
      rbindlist(lapply(s$vormen, function(v) {
        w <- switch(v, dm = x, gem = x, min = x / (1 - os), os = x / os)
        data.table(par = nm, laag = l, regio = d$regio, SlootID = d$SlootID, vorm = v, waarde = w)
      }))
    }))
  }))
  long <- long[is.finite(waarde)]
  long[, laag := factor(lagen[laag], levels = lagen)]
  vormen <- intersect(names(vorm_lab), unique(long$vorm))
  pars <- names(sel)

  tst <- long[, .(p = tryCatch(suppressWarnings(wilcox.test(waarde ~ regio))$p.value, error = function(e) NA_real_),
                  y = max(waarde)), by = .(par, vorm, laag)]
  tst[, lab := fifelse(is.na(p), '', fifelse(p < 0.001, '***', fifelse(p < 0.01, '**', fifelse(p < 0.05, '*', 'n.s.'))))]
  legenda <- label_regio_n(d$regio, d$SlootID, eenheid = 'sloten')

  cel <- function(pp, vv, top, links) {
    dd <- long[par == pp & vorm == vv]
    if (nrow(dd) == 0L) return(plot_spacer())
    s <- sel[[pp]]
    log_as <- all(dd$waarde > 0) && max(dd$waarde) / min(dd$waarde) > 30
    dd[, kop := s$label][, rij := vorm_lab[[vv]]]
    tt <- tst[par == pp & vorm == vv][, `:=`(kop = s$label, rij = vorm_lab[[vv]])]
    if (log_as) tt[, y := y * 1.25] else tt[, y := y + 0.04 * diff(range(dd$waarde))]
    g <- ggplot(dd, aes(x = laag, y = waarde, fill = regio))
    if (!is.null(s$ref)) g <- g + geom_hline(yintercept = s$ref, colour = palette_nmi()[['nmi_dgrey']],
                                             linetype = 'dashed', linewidth = 0.4)
    g <- g +
      geom_boxplot(outlier.size = 0.5, outlier.alpha = 0.4, width = 0.7) +
      geom_text(data = tt, aes(x = laag, y = y, label = lab), inherit.aes = FALSE, size = 2.6) +
      facet_wrap(~ kop) +
      scale_fill_manual(values = kleuren_regio, name = NULL, labels = legenda, drop = FALSE) +
      labs(x = NULL, y = if (links) vorm_lab[[vv]] else NULL) +
      theme_NMI(base_size = 9) + hulplijnen_nmi(log_as) +
      theme(strip.text = element_text(face = 'bold', size = 8), axis.text.x = element_text(size = 7),
            axis.title.y = element_text(size = 8, face = 'bold'), legend.position = 'top')
    if (!top) g <- g + theme(strip.text.x = element_blank(), strip.background.x = element_blank())
    lim <- if (!is.null(s$ref)) range(c(dd$waarde, s$ref)) else NULL
    if (log_as) {
      g + scale_y_log10(labels = nl_num, breaks = scales::breaks_log(6), expand = expansion(mult = c(0.05, 0.12))) +
        expand_limits(y = lim) + annotation_logticks(sides = 'l', linewidth = 0.2, short = unit(0.05, 'cm'), mid = unit(0.08, 'cm'), long = unit(0.12, 'cm'))
    } else {
      g + scale_y_continuous(labels = nl_num, breaks = scales::breaks_extended(6), expand = expansion(mult = c(0.05, 0.12))) +
        expand_limits(y = lim)
    }
  }
  bestaat <- function(pp, vv) nrow(long[par == pp & vorm == vv]) > 0L
  cellen <- list()
  for (i in seq_along(vormen)) for (j in seq_along(pars)) {
    vv <- vormen[i]; pp <- pars[j]
    top <- !any(vapply(vormen[seq_len(i - 1)], bestaat, logical(1), pp = pp))
    links <- !any(vapply(pars[seq_len(j - 1)], function(q) bestaat(q, vv), logical(1)))
    cellen[[length(cellen) + 1L]] <- cel(pp, vv, top, links)
  }
  ref_txt <- unique(unlist(lapply(sel, function(s) if (!is.null(s$ref)) s$label)))
  p <- wrap_plots(cellen, ncol = length(pars), byrow = TRUE, guides = 'collect') +
    plot_annotation(
      caption = paste0('Per sloot de meting uit de analyseselectie. Elk paneel heeft een eigen y-as; bij een groot bereik een log-as.',
                       '\nWilcoxon west tegen noordoost per laag: *** p < 0,001, ** p < 0,01, * p < 0,05, n.s. niet significant.',
                       if (length(ref_txt)) '\nGrijze stippellijnen: Fe/P = 1 en 3 mol/mol, Fe/S = 1 mol/mol (referentie).' else ''),
      theme = theme(plot.caption = element_text(hjust = 0, size = 8))) &
    theme(legend.position = 'top')
  controleer_aantallen(d, 'scripts/fig_fingerprint_verdunning.R', bestand,
                       subset_reden = 'per element alleen sloten met meting; aantallen per laag kunnen lager zijn')
  bewaar_figuur(p, paste0(out_dir, bestand), width = 3 + 4.2 * length(pars), height = 4 + 5 * length(vormen))
  invisible(p)
}

# kolomnaam = oxide, label = element: de XRF-waarden zijn het totaal van het
# element (g Fe/kg enz.), ook al heet de kolom naar het oxide
xrf <- function(kol, eenheid = 'g/kg', label = kol, vormen = c('dm', 'min')) {
  list(stam = paste0(kol, '_xrf_', eenheid), label = paste0(label, ' totaal (', eenheid, ')'), vormen = vormen)
}
alle3 <- c('dm', 'min', 'os')

selecties <- list(
  # lithogene elementen: per kg droge stof en per kg minerale delen
  verdunning_minerale_delen = list(
    Si = xrf('SiO2', label = 'Si'), Al = xrf('Al2O3', label = 'Al'),
    Ti = xrf('TiO2', label = 'Ti'), Ga = xrf('Ga', 'mg/kg'), Mg = xrf('MgO', label = 'Mg')),
  # Ca bindt aan klei en organische stof; S zit vooral organisch/als sulfide
  verdunning_ca_mg_fe_s = list(
    Ca = xrf('CaO', label = 'Ca', vormen = alle3), Mg = xrf('MgO', label = 'Mg'),
    Fe = xrf('Fe2O3', label = 'Fe'), S = xrf('SO3', label = 'S', vormen = c('dm', 'os'))),
  # zware metalen binden aan klei en organische stof (+ pH, niet gecorrigeerd)
  verdunning_metalen = list(
    Zn = xrf('Zn', 'mg/kg', vormen = alle3), Pb = xrf('Pb', 'mg/kg', vormen = alle3),
    Cu = xrf('Cu', 'mg/kg', vormen = alle3), Ni = xrf('Ni', 'mg/kg', vormen = alle3),
    pH = list(stam = 'pH_CC', label = 'pH-CaCl2 (–)', vormen = 'gem')),
  # fosfor: per kg droge stof en per kg organische stof
  verdunning_fosfor = list(
    P = xrf('P2O5', label = 'P', vormen = c('dm', 'os')),
    PAL = list(stam = 'P-AL mg p2o5/100g', label = 'P-AL (mg P2O5/100 g)', vormen = c('dm', 'os')),
    PCC = list(stam = 'P_CC_mg/kg', label = 'P-CaCl2 (mg/kg)', vormen = c('dm', 'os'))),
  # stikstof (CaCl2): per kg droge stof en per kg organische stof
  verdunning_stikstof = list(
    NH4 = list(stam = 'N-NH4_CC_mg/kg', label = 'N-NH4 CaCl2 (mg/kg)', vormen = c('dm', 'os')),
    NO3 = list(stam = 'N-NO3_CC_mg/kg', label = 'N-NO3 CaCl2 (mg/kg)', vormen = c('dm', 'os'))),
  # verhoudingen (mol/mol), zoals gemeten, met referentielijnen
  verdunning_fe_p_fe_s = list(
    feP_pw = list(stam = 'feP', label = 'Fe/P poriewater (mol/mol)', vormen = 'gem', lagen = 'PW', ref = c(1, 3)),
    feP_xrf = list(stam = 'feP_XRF', label = 'Fe/P totaal, XRF (mol/mol)', vormen = 'gem', ref = c(1, 3)),
    feP_cc = list(stam = 'feP_CC', label = 'Fe/P CaCl2 (mol/mol)', vormen = 'gem', ref = c(1, 3)),
    feS_xrf = list(stam = 'feS_XRF', label = 'Fe/S totaal, XRF (mol/mol)', vormen = 'gem', ref = 1),
    feS_cc = list(stam = 'feS_CC', label = 'Fe/S CaCl2 (mol/mol)', vormen = 'gem', ref = 1))
)

for (nm in names(selecties)) {
  message('== ', nm)
  plot_verdunning(selecties[[nm]], paste0(nm, '.png'))
}
