# IJzer, fosfor en zwavel in slib, oever en poriewater: tabellen voor de
# bijlage over herkomst en samenstelling van het slib en om de lage Fe/P in het
# poriewater (west) te verklaren.
#
# Sinds 4 dec 2026 maakt dit script geen figuren meer; de figuren
# fe_p_s_totaal.png, minerale_delen_per_kg_mineraal.png en verdunning_fe_p_fe_s.png
# komen uit scripts/fig_fingerprint_verdunning.R (fe_p_s_oever_slib.png is vervallen).
# Hier blijven: de Spearman-correlaties met Fe/P in het poriewater
# (output/feP_poriewater_correlaties.csv) en de toets op welke oeverlaag het slib
# het meest lijkt (output/slib_lijkt_op_oeverlaag.csv).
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

# Figuren: alle figuren van dit script zijn vervallen of verhuisd naar
# scripts/fig_fingerprint_verdunning.R (fe_p_s_totaal.png, minerale_delen_per_kg_mineraal.png,
# verdunning_fe_p_fe_s.png; 4 dec 2026). Hier blijven de toetsen en tabellen.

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
