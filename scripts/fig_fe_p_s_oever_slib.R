# IJzer, fosfor en zwavel in slib, oever en poriewater: slib tegen oever, west
# tegen noordoost. Voor de bijlage over herkomst en samenstelling van het slib
# en om de lage Fe/P in het poriewater (west) te verklaren.
#
# Figuren (map fingerprints):
# - fe_p_s_oever_slib.png: Fe/S totaal (XRF), Fe/P poriewater slib en CaCl2
#   (slib en oever), P-AL.
# - fe_p_s_totaal.png: Fe, P en S totaal (XRF).
# - poriewater_fe_p_s.png: opgelost Fe, P, S en Fe/P, Fe/S in het poriewater
#   van het slib.
#
# Opzet figuren met lagen (slib, oever 0-25, oever 25-50 cm):
# - Eén rij per parameter met een eigen y-as; west en noordoost als aparte
#   facets met dezelfde y-as.
# - Oever tegen slib: gepaarde Wilcoxon binnen de sloot (alleen sloten met
#   beide metingen), per regio en oeverlaag; sterren boven de oeverbox.
# - West tegen noordoost: Wilcoxon per laag; resultaat onder de laagnaam.
# - Holm-correctie per figuur en toetsfamilie (gepaard / regio).
# Poriewater is alleen in het slib gemeten: daar alleen west tegen noordoost.
#
# Referentielijnen (grijs gestippeld): Fe/P = 1 en 3 mol/mol (grenzen voor
# P-nalevering uit poriewater) en Fe/S = 1 mol/mol (Fe en S 1:1 zoals in FeS;
# referentie, geen norm).
#
# XRF-kolommen heten naar het oxide maar bevatten het totaal van het element
# (g Fe/kg, g S/kg). Fe/S wordt hier herberekend met Fe 55,85 en S 32,06 g/mol
# (in abio_proj van vóór 23-11-2026 was S gedeeld door 30,97 / 32,97).
# S in poriewater is totaal opgelost S (ICP), grotendeels sulfaat; sulfide is
# niet apart gemeten.
#
# Per sloot de meting uit de WP1-analyseselectie (193 sloten, één rij per sloot).
# Standalone: leest abio_proj.rds. Schrijft figuren via bewaar_figuur() en
# toetsen/correlaties naar output/.

library(data.table)
library(ggplot2)
library(patchwork)
library(NMI.Themes)
source('scripts/functions/functions_veest.R', encoding = 'UTF-8')  # bepaal_regio, kleuren_regio, label_regio_n, bewaar_figuur, hulplijnen_nmi

workspace <- paste0(Sys.getenv('NMI-SITE'), '/O 1900 - O 2000/1922.N.23 VeeST vwsloot vd toekomst/05. Data/')
rds_dir <- paste0(workspace, 'output/rapport/')
out_dir <- paste0(workspace, 'output/AlleGebieden/fingerprints/')

num <- function(x) suppressWarnings(as.numeric(x))
abio <- as.data.table(readRDS(paste0(rds_dir, 'abio_proj.rds')))
abio <- abio[MeenemenDataAnalyse_totaal == 'ja' & !is.na(SlootID) & !is.na(Gebiedsnaam)]
stopifnot(!anyDuplicated(abio$SlootID))
abio[, regio := factor(bepaal_regio(Gebiedsnaam), levels = names(kleuren_regio))]

# Fe/S XRF uit het totaal van het element
for (l in c('SB', 'OR_25', 'OR_50')) {
  abio[, (paste0('feS_XRF_', l)) := (num(get(paste0('Fe2O3_xrf_g/kg_', l))) / 55.85) /
                                     (num(get(paste0('SO3_xrf_g/kg_', l))) / 32.06)]
}

# Lithogene elementen per kg minerale delen: waarde / (1 - OS/100). Monsters
# met OS > 90% krijgen NA: daar wordt de omrekening instabiel (Si tot 3.000
# g/kg, terwijl zuiver SiO2 467 g Si/kg bevat). OS slib = gloeiverlies, OS
# oever = TOC x 1,72 (lab): verschillende methoden, dus vergelijk slib en
# oever met enige voorzichtigheid.
mineraal <- c(Si = 'SiO2_xrf_g/kg', Al = 'Al2O3_xrf_g/kg', Ti = 'TiO2_xrf_g/kg', Ga = 'Ga_xrf_mg/kg', Mg = 'MgO_xrf_g/kg')
os_cols <- c(SB = 'OS gehalte_%_SB', OR_25 = 'OS_perc_OR_25', OR_50 = 'OS_perc_OR_50')
for (el in names(mineraal)) for (l in names(os_cols)) {
  os <- num(abio[[os_cols[[l]]]]) / 100; os[os > 0.9] <- NA_real_
  abio[, (paste0(el, '_min_', l)) := num(get(paste0(mineraal[[el]], '_', l))) / (1 - os)]
}

lagen <- c(SB = 'slib', OR_25 = 'oever\n0–25 cm', OR_50 = 'oever\n25–50 cm', PW = 'poriewater\nslib')
drie <- c('SB', 'OR_25', 'OR_50')
ref_kleur <- palette_nmi()[['nmi_dgrey']]
strip_lab <- label_regio_n(abio$regio, abio$SlootID, eenheid = 'sloten')

sterren <- function(p) fifelse(is.na(p), '', fifelse(p < 0.001, '***', fifelse(p < 0.01, '**', fifelse(p < 0.05, '*', 'n.s.'))))
nl_num <- function(x) ifelse(is.na(x), NA_character_, vapply(x, function(v) {
  if (is.na(v)) return(NA_character_)
  formatC(signif(v, 3), format = 'fg', digits = 3, big.mark = '.', decimal.mark = ',')
}, character(1)))

#' Lange tabel (par, laag, SlootID, regio, waarde) voor een lijst parameters
#'
#' @param params named list per parameter: list(stam = kolomnaam zonder
#'   laagsuffix, lagen = laagcodes, label = astitel, ref = referentielijnen).
maak_long <- function(params) {
  rbindlist(lapply(names(params), function(nm) {
    s <- params[[nm]]
    rbindlist(lapply(s$lagen, function(l) {
      stam <- if (length(s$stam) > 1) s$stam[[l]] else s$stam  # stam per laag mogelijk
      abio[, .(par = nm, laag = l, SlootID, Gebiedsnaam, regio, waarde = num(get(paste0(stam, '_', l))))]
    }))
  }))[is.finite(waarde)]
}

#' Gepaarde toets oever tegen slib en toets west tegen noordoost per laag
toets_lagen <- function(long) {
  breed <- dcast(long[laag %in% drie], par + SlootID + regio ~ laag, value.var = 'waarde')
  oever <- intersect(c('OR_25', 'OR_50'), names(breed))
  gepaard <- if (length(oever) && 'SB' %in% names(breed)) rbindlist(lapply(oever, function(l) {
    breed[!is.na(SB) & !is.na(get(l)), {
      x <- get(l); dif <- x - SB
      .(toets = 'oever - slib (gepaard)', laag = l, n = .N, med_slib = median(SB), med_oever = median(x),
        med_verschil = median(dif), aandeel_oever_hoger = mean(dif > 0),
        p = if (.N >= 5) suppressWarnings(wilcox.test(x, SB, paired = TRUE))$p.value else NA_real_)
    }, by = .(par, regio)]
  })) else data.table()
  regio_t <- long[, .(toets = 'noordoost - west', n = .N,
                      med_west = median(waarde[regio == 'West']), med_noordoost = median(waarde[regio == 'Noordoost']),
                      p = suppressWarnings(wilcox.test(waarde ~ regio))$p.value), by = .(par, laag)]
  regio_t[, med_verschil := med_noordoost - med_west]
  if (nrow(gepaard)) gepaard[, `:=`(p_holm = p.adjust(p, 'holm'))][, sig := sterren(p_holm)]
  regio_t[, p_holm := p.adjust(p, 'holm')][, sig := sterren(p_holm)]
  list(gepaard = gepaard, regio = regio_t)
}

#' y-schaal: log-as als alle waarden positief zijn en > factor 30 uiteenlopen;
#' met `zoom` (c(min, max)) een lineaire as die op dat bereik is ingezoomd
#' (boxplotstatistiek blijft op alle waarden gebaseerd).
y_schaal <- function(g, waarden, ref, zoom = NULL) {
  log_as <- is.null(zoom) && all(waarden > 0) && max(waarden) / min(waarden) > 30
  lim <- if (!is.null(ref)) range(c(waarden, ref)) else NULL
  g <- g + theme_NMI(base_size = 9) + hulplijnen_nmi(log_as) + expand_limits(y = lim)
  if (!is.null(zoom)) {
    g + scale_y_continuous(labels = nl_num, breaks = scales::breaks_extended(5)) + coord_cartesian(ylim = zoom)
  } else if (log_as) {
    g + scale_y_log10(labels = nl_num, breaks = scales::breaks_log(6), expand = expansion(mult = c(0.05, 0.12))) +
      annotation_logticks(sides = 'l', linewidth = 0.2, short = unit(0.05, 'cm'), mid = unit(0.08, 'cm'), long = unit(0.12, 'cm'))
  } else {
    g + scale_y_continuous(labels = nl_num, breaks = scales::breaks_extended(6), expand = expansion(mult = c(0.05, 0.12)))
  }
}

ref_lagen <- function(g, ref) {
  if (is.null(ref)) return(g)
  g + geom_hline(yintercept = ref, colour = ref_kleur, linetype = 'dashed', linewidth = 0.4) +
    geom_text(data = data.frame(y = ref, lab = nl_num(ref)), aes(x = 0.45, y = y, label = lab),
              inherit.aes = FALSE, hjust = 0, vjust = -0.4, size = 2.5, colour = ref_kleur)
}

caption_ref <- function(params) {
  heeft <- vapply(params, function(s) !is.null(s$ref), logical(1))
  if (!any(heeft)) return('')
  '\nGrijze stippellijnen: Fe/P = 1 en 3 mol/mol (grenzen voor P-nalevering uit poriewater); Fe/S = 1 mol/mol (referentie).'
}

#' Figuur met lagen: één rij per parameter, west en noordoost als facets
#'
#' @param params zie maak_long().
#' @param bestand bestandsnaam (zonder pad) van de png.
#' @param extra extra regel(s) voor het onderschrift.
#' @return Onzichtbaar de toetsresultaten (data.table).
figuur_lagen <- function(params, bestand, extra = '', hoogte_rij = 6.7, zoom = FALSE) {
  long <- maak_long(params)
  tt <- toets_lagen(long)
  rij <- function(nm) {
    s <- params[[nm]]
    dd <- long[par == nm][, laag := factor(laag, levels = s$lagen)]
    log_as <- !zoom && all(dd$waarde > 0) && max(dd$waarde) / min(dd$waarde) > 30
    # zoom: as op 1-99% van de waarden, sterren net boven dat bereik
    zl <- if (zoom) unname(quantile(dd$waarde, c(0.01, 0.99))) else NULL
    if (zoom) zl[2] <- zl[2] + 0.12 * diff(zl)
    rt <- tt$regio[par == nm]
    laaglab <- if (is.null(s$laaglabels)) lagen[s$lagen] else s$laaglabels[s$lagen]
    xlab <- setNames(paste0(laaglab, '\nW–NO ', rt$sig[match(s$lagen, rt$laag)]), s$lagen)
    g <- ref_lagen(ggplot(dd, aes(x = laag, y = waarde, fill = regio)), s$ref)
    # optionele verticale scheiding tussen methoden (bijv. poriewater | CaCl2)
    if (!is.null(s$scheiding)) g <- g + geom_vline(xintercept = s$scheiding, colour = 'grey60', linewidth = 0.3)
    g <- g + geom_boxplot(outlier.size = 0.6, outlier.alpha = 0.4, width = 0.6)
    if (nrow(tt$gepaard) && nm %in% tt$gepaard$par) {
      gt <- tt$gepaard[par == nm, .(regio, laag = factor(laag, levels = s$lagen), sig)]
      gt <- merge(gt, dd[, .(y = max(waarde)), by = .(regio, laag)], by = c('regio', 'laag'))
      gt[, y := if (zoom) zl[2] - 0.05 * diff(zl) else if (log_as) y * 1.3 else y + 0.05 * diff(range(dd$waarde))]
      g <- g + geom_text(data = gt, aes(x = laag, y = y, label = sig), inherit.aes = FALSE, size = 2.8)
    }
    g <- g + facet_wrap(~ regio, labeller = as_labeller(strip_lab)) +
      scale_fill_manual(values = kleuren_regio, guide = 'none') +
      scale_x_discrete(labels = xlab) + labs(x = NULL, y = s$label)
    y_schaal(g, dd$waarde, s$ref, zoom = zl) +
      theme(axis.title.y = element_text(size = 8, face = 'bold'), axis.text.x = element_text(size = 7.5))
  }
  p <- wrap_plots(lapply(names(params), rij), ncol = 1) +
    plot_annotation(
      caption = paste0(
        'Per sloot de meting uit de analyseselectie; aantallen per laag kunnen lager zijn door ontbrekende metingen.',
        '\nSterren boven de oever: verschil met het slib in dezelfde sloot (gepaarde Wilcoxon). Onder de laag (W–NO):',
        '\nverschil west tegen noordoost (Wilcoxon). Holm-gecorrigeerd: *** p < 0,001, ** p < 0,01, * p < 0,05, n.s. niet significant.',
        caption_ref(params), extra),
      theme = theme(plot.caption = element_text(hjust = 0, size = 7.5)))
  controleer_aantallen(abio, 'scripts/fig_fe_p_s_oever_slib.R', bestand)
  bewaar_figuur(p, paste0(out_dir, bestand), width = 16, height = 2 + hoogte_rij * length(params))
  invisible(rbind(tt$gepaard, tt$regio, fill = TRUE)[, figuur := bestand])
}

#' Figuur poriewater slib: één paneel per parameter, west tegen noordoost
figuur_poriewater <- function(params, bestand, ncol = 3) {
  long <- maak_long(params)
  tt <- toets_lagen(long)$regio
  paneel <- function(nm) {
    s <- params[[nm]]
    dd <- long[par == nm]
    log_as <- all(dd$waarde > 0) && max(dd$waarde) / min(dd$waarde) > 30
    t1 <- tt[par == nm]
    lab <- data.frame(x = 1.5, y = if (log_as) max(dd$waarde) * 1.6 else max(dd$waarde) + 0.06 * diff(range(dd$waarde)),
                      sig = t1$sig)
    dd[, kop := s$label]
    g <- ref_lagen(ggplot(dd, aes(x = regio, y = waarde, fill = regio)), s$ref) +
      geom_boxplot(outlier.size = 0.6, outlier.alpha = 0.4, width = 0.6) +
      geom_text(data = lab, aes(x = x, y = y, label = sig), inherit.aes = FALSE, size = 2.8) +
      facet_wrap(~ kop) +
      scale_fill_manual(values = kleuren_regio, guide = 'none') +
      scale_x_discrete(labels = sub(' \\(', '\n(', strip_lab)) + labs(x = NULL, y = NULL)
    y_schaal(g, dd$waarde, s$ref) + theme(strip.text = element_text(face = 'bold', size = 8), axis.text.x = element_text(size = 7))
  }
  p <- wrap_plots(lapply(names(params), paneel), ncol = ncol) +
    plot_annotation(
      caption = paste0(
        'Poriewater van het slib, per sloot de meting uit de analyseselectie. Wilcoxon west tegen noordoost, Holm-gecorrigeerd:',
        '\n*** p < 0,001, ** p < 0,01, * p < 0,05, n.s. niet significant. S = totaal opgelost S (ICP), grotendeels sulfaat; sulfide niet apart gemeten.',
        caption_ref(params)),
      theme = theme(plot.caption = element_text(hjust = 0, size = 7.5)))
  controleer_aantallen(abio, 'scripts/fig_fe_p_s_oever_slib.R', bestand)
  bewaar_figuur(p, paste0(out_dir, bestand), width = 16, height = 2 + 6 * ceiling(length(params) / ncol))
  invisible(tt[, figuur := bestand])
}

# Figuren ----------------------------------------------------------------------
toetsen <- rbind(
  figuur_lagen(list(
    feS_XRF = list(stam = 'feS_XRF', lagen = drie, label = 'Fe/S totaal, XRF (mol/mol)', ref = 1),
    # Fe/P: poriewater (alleen slib) naast CaCl2-extract (slib en oever)
    feP     = list(stam = c(PW = 'feP', SB = 'feP_CC', OR_25 = 'feP_CC', OR_50 = 'feP_CC'),
                   lagen = c('PW', drie), label = 'Fe/P (mol/mol)', ref = c(1, 3), scheiding = 1.5,
                   laaglabels = c(PW = 'slib\nporiewater', SB = 'slib\nCaCl2',
                                  OR_25 = 'oever 0–25\nCaCl2', OR_50 = 'oever 25–50\nCaCl2')),
    PAL     = list(stam = 'P-AL mg p2o5/100g', lagen = drie, label = 'P-AL (mg P2O5/100 g)')),
    'fe_p_s_oever_slib.png',
    extra = paste0('\nFe/P: poriewater is alleen in het slib gemeten; het CaCl2-extract in slib en oever.',
                   '\nSterren bij de oever vergelijken CaCl2 in de oever met CaCl2 in het slib.')),
  figuur_lagen(list(
    Fe_XRF = list(stam = 'Fe2O3_xrf_g/kg', lagen = drie, label = 'Fe totaal, XRF (g/kg)'),
    P_XRF  = list(stam = 'P2O5_xrf_g/kg', lagen = drie, label = 'P totaal, XRF (g/kg)'),
    S_XRF  = list(stam = 'SO3_xrf_g/kg', lagen = drie, label = 'S totaal, XRF (g/kg)')),
    'fe_p_s_totaal.png'),
  figuur_poriewater(list(
    Fe_PW  = list(stam = 'Fe_µmol/l', lagen = 'PW', label = 'Fe opgelost (µmol/l)'),
    P_PW   = list(stam = 'P_µmol/l', lagen = 'PW', label = 'P opgelost (µmol/l)'),
    S_PW   = list(stam = 'S_µmol/l', lagen = 'PW', label = 'S opgelost (µmol/l)'),
    feP_PW = list(stam = 'feP', lagen = 'PW', label = 'Fe/P (mol/mol)', ref = c(1, 3)),
    feS_PW = list(stam = 'feS', lagen = 'PW', label = 'Fe/S (mol/mol)', ref = 1)),
    'poriewater_fe_p_s.png'),
  figuur_lagen(setNames(lapply(names(mineraal), function(el) {
    e <- if (el == 'Ga') 'mg/kg' else 'g/kg'
    list(stam = mineraal[[el]], lagen = drie, label = paste0(el, ' totaal (', e, ')'))
  }), names(mineraal)), 'minerale_delen_droge_stof.png', hoogte_rij = 4.8, zoom = TRUE,
  extra = '\nPer kg droge stof (zoals gemeten, XRF; totaal van het element). y-as ingezoomd op 1–99% van de waarden.'),
  figuur_lagen(setNames(lapply(names(mineraal), function(el) {
    e <- if (el == 'Ga') 'mg/kg min.' else 'g/kg min.'
    list(stam = paste0(el, '_min'), lagen = drie, label = paste0(el, ' (', e, ')'))
  }), paste0(names(mineraal), '_min')), 'minerale_delen_per_kg_mineraal.png', hoogte_rij = 4.8, zoom = TRUE,
  extra = paste0('\nPer kg minerale delen: waarde / (1 - OS); monsters met OS > 90% weggelaten. y-as ingezoomd op 1–99% van de waarden.',
                 '\nOS slib = gloeiverlies, OS oever = TOC x 1,72 (verschillende methoden).')),
  fill = TRUE)
setcolorder(toetsen, c('figuur', 'par', 'toets', 'regio', 'laag', 'n'))
fwrite(toetsen, 'output/fe_p_s_oever_slib_toetsen.csv', sep = ';', dec = ',', bom = TRUE)

# Samenhang met Fe/P in het poriewater (Spearman, totaal en per regio) ---------
verklarend <- c(
  'Fe opgelost poriewater' = 'Fe_µmol/l_PW', 'P opgelost poriewater' = 'P_µmol/l_PW',
  'S opgelost poriewater' = 'S_µmol/l_PW', 'Fe totaal slib (XRF)' = 'Fe2O3_xrf_g/kg_SB',
  'S totaal slib (XRF)' = 'SO3_xrf_g/kg_SB', 'P totaal slib (XRF)' = 'P2O5_xrf_g/kg_SB',
  'Fe/S totaal slib (XRF)' = 'feS_XRF_SB', 'Fe/P CaCl2 slib' = 'feP_CC_SB',
  'P-AL slib' = 'P-AL mg p2o5/100g_SB', 'OS slib' = 'OS gehalte_%_SB', 'pH poriewater' = 'pH_PW')
cor_tab <- rbindlist(lapply(names(verklarend), function(v) {
  rbindlist(lapply(list('Alle' = levels(abio$regio), 'West' = 'West', 'Noordoost' = 'Noordoost'), function(r) {
    d <- abio[regio %in% r, .(y = num(feP_PW), x = num(get(verklarend[[v]])))][is.finite(x) & is.finite(y)]
    ct <- suppressWarnings(cor.test(d$x, d$y, method = 'spearman'))
    data.table(variabele = v, n = nrow(d), rho = unname(ct$estimate), p = ct$p.value)
  }), idcol = 'groep')
}))
cor_tab[, p_holm := p.adjust(p, 'holm'), by = groep]
fwrite(cor_tab, 'output/feP_poriewater_correlaties.csv', sep = ';', dec = ',', bom = TRUE)
print(dcast(cor_tab, variabele ~ groep, value.var = 'rho')[, lapply(.SD, function(z) if (is.numeric(z)) round(z, 2) else z)])

# Lijkt het slib meer op de oever 0-25 of 25-50 cm? ----------------------------
# Per sloot en element de afstand |ln(slib / oeverlaag)|; het slib 'lijkt op de
# toplaag' als de afstand tot 0-25 cm kleiner is dan tot 25-50 cm. 'Alle 5'
# gebruikt de euclidische afstand over de ln-verhoudingen van de vijf
# elementen samen (alleen sloten met alle metingen). Binomiale toets tegen 50%.
lijkt_op <- function(stammen, basis) {
  d <- abio[, c('SlootID', 'regio', unlist(lapply(stammen, paste0, '_', drie))), with = FALSE]
  per_el <- rbindlist(lapply(names(stammen), function(el) {
    s <- stammen[[el]]
    d[, .(SlootID, regio, element = el,
          r25 = log(num(get(paste0(s, '_SB'))) / num(get(paste0(s, '_OR_25')))),
          r50 = log(num(get(paste0(s, '_SB'))) / num(get(paste0(s, '_OR_50')))))]
  }))[is.finite(r25) & is.finite(r50)]
  samen <- per_el[, .(element = 'Alle 5', r25 = sqrt(sum(r25^2)), r50 = sqrt(sum(r50^2)), n_el = .N), by = .(SlootID, regio)][n_el == length(stammen)]
  x <- rbind(per_el, samen[, !'n_el'])
  x[, toplaag := abs(r25) < abs(r50)]
  res <- x[, .(n = .N, aandeel_toplaag = mean(toplaag),
               p = binom.test(sum(toplaag), .N)$p.value,
               med_slib_t_o_0_25 = exp(median(r25)), med_slib_t_o_25_50 = exp(median(r50))), by = .(regio, element)]
  res[element == 'Alle 5', `:=`(med_slib_t_o_0_25 = NA, med_slib_t_o_25_50 = NA)]
  res[, `:=`(basis = basis, p_holm = p.adjust(p, 'holm'))]
}
lijkt <- rbind(lijkt_op(as.list(mineraal), 'per kg droge stof'),
               lijkt_op(setNames(as.list(paste0(names(mineraal), '_min')), names(mineraal)), 'per kg minerale delen'))
setcolorder(lijkt, c('basis', 'regio', 'element'))
fwrite(lijkt, 'output/slib_lijkt_op_oeverlaag.csv', sep = ';', dec = ',', bom = TRUE)
print(lijkt[, lapply(.SD, function(z) if (is.numeric(z)) signif(z, 2) else z)])
