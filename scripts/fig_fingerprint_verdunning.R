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
# (Fe 55,85; P 30,97; S 32,06). Fe/S in de vaste fase van het slib ook uit de
# B-WARE-destructie (Fe en S in mmol/kg DW; alleen slib). In abio_proj van vóór 23-11-2026 was S gedeeld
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
# Molaire Fe/S in de vaste fase uit de destructie (B-WARE, mmol/kg DW; alleen
# slib). Destructie geeft circa 0,7 x het XRF-Fe (silicaat-Fe lost niet op) en
# circa 1,7 x het XRF-S, dus Fe/S uit destructie ligt systematisch lager.
abio[, feS_DEST_SB := num(`Fe_mmol/kg DW_SB`) / num(`S_mmol/kg DW_SB`)]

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
#'   of 'gem', lagen = laagcodes (standaard slib en oever), zoom = TRUE voor een
#'   lineaire as ingezoomd op P1–P99 (boxplot op alle waarden), ref = waarden voor
#'   referentielijnen (optioneel), bron = optioneel named list van
#'   meetmethoden, elk list(stam, lagen), die samen in één paneel komen,
#'   gescheiden door een verticale lijn; de naam van de methode komt onder de
#'   laag op de x-as).
#' @param bestand bestandsnaam (zonder pad) van de png.
#' @param verhouding TRUE: extra rij met de verhouding slib / oeverlaag (0-25 en
#'   25-50 cm) per sloot, op de vorm van de eerste rij, met een lijn op 1 en per
#'   regio het aandeel sloten waar het slib het meest op de toplaag lijkt
#'   (kleinste |ln(slib / oeverlaag)|).
plot_verdunning <- function(sel, bestand, verhouding = FALSE) {
  lagen_van <- function(s) if (is.null(s$lagen)) c('SB', 'OR_25', 'OR_50') else s$lagen
  # per parameter de meetmethoden: list(methode = list(stam, lagen)); zonder
  # `bron` één methode zonder naam
  bronnen_van <- function(s) if (is.null(s$bron)) list(list(stam = s$stam, lagen = lagen_van(s))) else s$bron
  kolommen <- unlist(lapply(sel, function(s) lapply(bronnen_van(s), function(b) paste0(b$stam, '_', b$lagen))))
  d <- basis_per_sloot(kolommen)
  # x-label: laag, bij meerdere methoden met de methode eronder
  laag_label <- function(l, methode) {
    if (is.null(methode)) return(lagen[[l]])
    paste0(lagen[[l]], '\n', methode)
  }
  long <- rbindlist(lapply(names(sel), function(nm) {
    s <- sel[[nm]]; br <- bronnen_van(s)
    rbindlist(lapply(seq_along(br), function(i) {
      b <- br[[i]]; methode <- names(br)[i]
      rbindlist(lapply(b$lagen, function(l) {
        kol <- paste0(b$stam, '_', l)
        if (!kol %in% names(d)) { message('  ontbreekt: ', kol); return(NULL) }
        x <- d[[kol]]; os <- if (l %in% names(os_cols)) d[[os_cols[[l]]]] / 100 else NA_real_
        rbindlist(lapply(s$vormen, function(v) {
          w <- switch(v, dm = x, gem = x, min = fifelse(os > 0.9, NA_real_, x / (1 - os)), os = x / os)
          data.table(par = nm, laag = laag_label(l, methode), groep = i, regio = d$regio, SlootID = d$SlootID, vorm = v, waarde = w)
        }))
      }))
    }))
  }))
  long <- long[is.finite(waarde)]
  long[, laag := factor(laag, levels = unique(c(unname(lagen), laag)))]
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
    zoom <- isTRUE(s$zoom)
    log_as <- !zoom && all(dd$waarde > 0) && max(dd$waarde) / min(dd$waarde) > 30
    q_zoom <- quantile(dd$waarde, c(0.01, 0.99))
    dd[, kop := s$label][, rij := vorm_lab[[vv]]]
    tt <- tst[par == pp & vorm == vv][, `:=`(kop = s$label, rij = vorm_lab[[vv]])]
    if (log_as) tt[, y := y * 1.25] else if (zoom) tt[, y := q_zoom[2] + 0.04 * diff(q_zoom)] else tt[, y := y + 0.04 * diff(range(dd$waarde))]
    g <- ggplot(dd, aes(x = laag, y = waarde, fill = regio))
    # scheidingslijn tussen meetmethoden in hetzelfde paneel
    if (uniqueN(dd$groep) > 1L) {
      n_per_groep <- dd[, .(n = uniqueN(laag)), keyby = groep]$n
      g <- g + geom_vline(xintercept = cumsum(n_per_groep)[-length(n_per_groep)] + 0.5, colour = 'grey60', linewidth = 0.4)
    }
    if (!is.null(s$ref)) g <- g + geom_hline(yintercept = s$ref, colour = palette_nmi()[['nmi_dgrey']],
                                             linetype = 'dashed', linewidth = 0.4)
    g <- g +
      geom_boxplot(outlier.size = 0.5, outlier.alpha = 0.4, width = 0.7, median.colour = 'white', median.linewidth = 0.9) +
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
      g <- g + scale_y_continuous(labels = nl_num, breaks = scales::breaks_extended(6), expand = expansion(mult = c(0.05, 0.12))) +
        expand_limits(y = lim)
      if (zoom) g + coord_cartesian(ylim = c(q_zoom[1] - 0.03 * diff(q_zoom), q_zoom[2] + 0.1 * diff(q_zoom))) else g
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
  # Extra rij: verhouding slib / oeverlaag per sloot (zelfde vorm als de eerste rij)
  aandeel_txt <- NULL
  if (verhouding) {
    vv <- vormen[1]
    w <- dcast(long[vorm == vv & laag %in% unname(lagen[c('SB', 'OR_25', 'OR_50')])], par + SlootID + regio ~ laag, value.var = 'waarde')
    setnames(w, unname(lagen[c('SB', 'OR_25', 'OR_50')]), c('slib', 'o25', 'o50'))
    w[, `:=`(r25 = slib / o25, r50 = slib / o50)]
    verh <- melt(w, id.vars = c('par', 'SlootID', 'regio'), measure.vars = c('r25', 'r50'), variable.name = 'laag', value.name = 'waarde')[is.finite(waarde) & waarde > 0]
    verh[, laag := factor(laag, c('r25', 'r50'), c('slib /\n0–25 cm', 'slib /\n25–50 cm'))]
    # aandeel sloten waar het slib het meest op de toplaag lijkt (beide verhoudingen bekend)
    aandeel <- w[is.finite(r25) & is.finite(r50) & r25 > 0 & r50 > 0,
                 .(n = .N, top = mean(abs(log(r25)) < abs(log(r50))), p = binom.test(sum(abs(log(r25)) < abs(log(r50))), .N)$p.value), by = .(par, regio)]
    aandeel[, lab := sprintf('%s: %d%% toplaag%s', regio, round(100 * top), fifelse(p < 0.05, '*', ''))]
    aandeel_txt <- aandeel[, .(txt = paste(lab, collapse = '\n')), by = par]
    cel_verh <- function(pp, links) {
      dd <- verh[par == pp]
      if (nrow(dd) == 0L) return(plot_spacer())
      s <- sel[[pp]]
      dd[, kop := s$label]
      tt <- aandeel_txt[par == pp][, kop := s$label]
      q_v <- quantile(dd$waarde, c(0.01, 0.99)); y_top <- max(q_v[2], 1) * 2.2
      g <- ggplot(dd, aes(x = laag, y = waarde, fill = regio)) +
        geom_hline(yintercept = 1, colour = palette_nmi()[['nmi_dgrey']], linetype = 'dashed', linewidth = 0.4) +
        geom_boxplot(outlier.size = 0.5, outlier.alpha = 0.4, width = 0.7, median.colour = 'white', median.linewidth = 0.9) +
        geom_text(data = tt, aes(x = 1.5, y = y_top, label = txt), inherit.aes = FALSE, size = 2.3, vjust = 1, lineheight = 0.9) +
        facet_wrap(~ kop) +
        scale_fill_manual(values = kleuren_regio, name = NULL, labels = legenda, drop = FALSE) +
        scale_y_log10(labels = nl_num, breaks = scales::breaks_log(6), expand = expansion(mult = c(0.05, 0.05))) +
        coord_cartesian(ylim = c(min(q_v[1], 1) / 1.15, y_top * 1.1)) +
        annotation_logticks(sides = 'l', linewidth = 0.2, short = unit(0.05, 'cm'), mid = unit(0.08, 'cm'), long = unit(0.12, 'cm')) +
        labs(x = NULL, y = if (links) 'verhouding slib / oeverlaag' else NULL) +
        theme_NMI(base_size = 9) + hulplijnen_nmi(TRUE) +
        theme(strip.text.x = element_blank(), strip.background.x = element_blank(), axis.text.x = element_text(size = 7),
              axis.title.y = element_text(size = 8, face = 'bold'), legend.position = 'top')
      g
    }
    for (j in seq_along(pars)) cellen[[length(cellen) + 1L]] <- cel_verh(pars[j], j == 1L)
  }
  ref_txt <- unique(unlist(lapply(sel, function(s) if (!is.null(s$ref)) s$label)))
  # paneelbreedte naar het aantal lagen op de x-as (minimaal 3, ruimte voor de kop)
  breedtes <- pmax(long[, .(n = uniqueN(laag)), by = par][match(pars, par), n], 3)
  p <- wrap_plots(cellen, ncol = length(pars), byrow = TRUE, guides = 'collect', widths = breedtes) +
    plot_annotation(
      caption = paste0('Per sloot de meting uit de analyseselectie. Elk paneel heeft een eigen y-as; bij een groot bereik een log-as.',
                       '\nWilcoxon west tegen noordoost per laag: *** p < 0,001, ** p < 0,01, * p < 0,05, n.s. niet significant.',
                       if (length(ref_txt)) '\nGrijze stippellijnen: Fe/P = 1 en 3 mol/mol, Fe/S = 1 mol/mol (referentie).' else '',
                       if (verhouding) paste0('\nOnderste rij: verhouding slib / oeverlaag per sloot (lijn = 1, gelijke samenstelling). Tekst: aandeel sloten waarvan het slib',
                                              '\nhet meest op de toplaag (0–25 cm) lijkt (kleinste |ln(slib / oeverlaag)|); * = afwijkend van 50% (binomiale toets, p < 0,05).',
                                              '\nPer kg minerale delen: waarde / (1 – OS); OS slib = gloeiverlies, OS oever = TOC x 1,72; monsters met OS > 90% weggelaten.',
                                              '\nAssen ingezoomd op 1–99% van de waarden (boxplots op alle waarden).') else ''),
      theme = theme(plot.caption = element_text(hjust = 0, size = 8))) &
    theme(legend.position = 'top')
  controleer_aantallen(d, 'scripts/fig_fingerprint_verdunning.R', bestand,
                       subset_reden = 'per element alleen sloten met meting; aantallen per laag kunnen lager zijn')
  bewaar_figuur(p, paste0(out_dir, bestand), width = 3 + 1.4 * sum(breedtes), height = 4 + 5 * (length(vormen) + verhouding))
  invisible(p)
}

# kolomnaam = oxide, label = element: de XRF-waarden zijn het totaal van het
# element (g Fe/kg enz.), ook al heet de kolom naar het oxide
xrf <- function(kol, eenheid = 'g/kg', label = kol, vormen = c('dm', 'min')) {
  list(stam = paste0(kol, '_xrf_', eenheid), label = paste0(label, ' totaal (', eenheid, ')'), vormen = vormen)
}
alle3 <- c('dm', 'min', 'os')

# verdunning_fe_p_fe_s.png (E.22), fe_p_s_totaal.png (E.7) en minerale_delen_per_kg_mineraal.png (E.6, apart
# hieronder) staan in het eindrapport; de figuren
# verdunning_minerale_delen, _ca_mg_fe_s, _metalen, _fosfor en _stikstof zijn
# vervallen (3 dec 2026).
selecties <- list(
  # Fe, P en S totaal (XRF) zoals gemeten, west en noordoost naast elkaar (E.7; 4 dec 2026,
  # voorheen in fig_fe_p_s_oever_slib.R met gepaarde toets oever tegen slib)
  fe_p_s_totaal = list(
    Fe = xrf('Fe2O3', label = 'Fe', vormen = 'gem'), P = xrf('P2O5', label = 'P', vormen = 'gem'),
    S = xrf('SO3', label = 'S', vormen = 'gem')),
  # verhoudingen (mol/mol), zoals gemeten, met referentielijnen
  verdunning_fe_p_fe_s = list(
    # Fe/P: opgelost in het poriewater van het slib naast het CaCl2-extract van slib en oever (4 dec 2026)
    feP = list(label = 'Fe/P (mol/mol)', vormen = 'gem', ref = c(1, 3),
               bron = list(opgelost = list(stam = 'feP', lagen = 'PW'),
                           CaCl2 = list(stam = 'feP_CC', lagen = c('SB', 'OR_25', 'OR_50')))),
    feP_xrf = list(stam = 'feP_XRF', label = 'Fe/P totaal, XRF (mol/mol)', vormen = 'gem', ref = c(1, 3)),
    feS_tot = list(label = 'Fe/S totaal (mol/mol)', vormen = 'gem', ref = 1,
                   bron = list(destructie = list(stam = 'feS_DEST', lagen = 'SB'),
                               XRF = list(stam = 'feS_XRF', lagen = c('SB', 'OR_25', 'OR_50')))),
    PAL = list(stam = 'P-AL mg p2o5/100g', label = 'P-AL (mg P2O5/100 g)', vormen = 'gem'))
)

for (nm in names(selecties)) {
  message('== ', nm)
  plot_verdunning(selecties[[nm]], paste0(nm, '.png'))
}

# Lithogene elementen per kg minerale delen (E.6), met de verhouding slib / oeverlaag
# eronder: op welke oeverlaag lijkt het slib het meest? (4 dec 2026; voorheen in fig_fe_p_s_oever_slib.R)
message('== minerale_delen_per_kg_mineraal')
zoom_min <- function(...) c(xrf(..., vormen = 'min'), zoom = TRUE)
plot_verdunning(list(Si = zoom_min('SiO2', label = 'Si'), Al = zoom_min('Al2O3', label = 'Al'), Ti = zoom_min('TiO2', label = 'Ti'),
                     Ga = zoom_min('Ga', 'mg/kg'), Mg = zoom_min('MgO', label = 'Mg')),
                'minerale_delen_per_kg_mineraal.png', verhouding = TRUE)
