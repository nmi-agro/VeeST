# Controle en herberekening van aantallen en kerngetallen in het eindrapport ----
# Rekent de rapportwaarden die van aantallen of de regio-indeling afhangen
# opnieuw uit op de WP1-analyseselectie (MeenemenDataAnalyse_totaal == "ja":
# 193 sloten in 35 gebieden; west 150 sloten / 28 gebieden incl. Eemland,
# noordoost 43 / 7) en telt de WP2-vergelijkingen. Regio uit regio_lookup
# (scripts/functions/functions_veest.R).
#
# Draai eerst scripts/fig_veentypering.R en scripts/fig_veendikte.R (die
# schrijven veentypering_sloot.rds en veendikte_sloot.rds met kolom `selectie`).
# Standalone: leest rds-bestanden uit output/rapport op SharePoint en de
# WP2-locatietabel (wp_locaties_naam_correcties.xlsx) uit de VIPNL-map.
#
# Uitvoer (in de repo, niet in git):
#   output/controle_herberekening.csv  één regel per kerngetal: onderdeel,
#     rapportlocatie, grootheid, oude rapportwaarde, nieuwe waarde, n, toelichting
#   output/controle_aantallen.csv      via controleer_aantallen(): n sloten,
#     gebieden en per regio per analyse (stopt bij > 193 of afwijkende regio-n)
#
# Draagkracht: een ontbrekende bak is NA (fill = NA in data_import_ppr.R,
# 20-11-2026); 0 MPa is een echte meting en telt mee. De bakken (50,85] en
# (40,85] zijn feitelijk 50-80 en 40-80 cm (meetdiepte max. 80 cm).

library(data.table)
source('scripts/functions/functions_veest.R', encoding = 'UTF-8')
script_naam <- 'scripts/controle_aantallen_rapport.R'

workspace <- paste0(Sys.getenv('NMI-SITE'), '/O 1900 - O 2000/1922.N.23 VeeST vwsloot vd toekomst/05. Data/')
rds_dir <- paste0(workspace, 'output/rapport/')
vipnl_dir <- 'C:/Users/LauraMoria/Stichting Veenweiden Innovatiecentrum/VIPNL Themas - VIPNL Veenweidensloot/D. Data en analyse/'

num <- function(x) suppressWarnings(as.numeric(x))
#' Penetrometerwaarden (ontbrekende bak is al NA; 0 MPa is een echte meting)
num_dk <- num
r2 <- function(x, d = 2) round(x, d)
pfmt <- function(p) ifelse(is.na(p), NA_character_, ifelse(p < 0.001, '< 0,001', format(signif(p, 2), decimal.mark = ',', scientific = FALSE)))

abio <- as.data.table(readRDS(paste0(rds_dir, 'abio_proj.rds')))
sel <- abio[MeenemenDataAnalyse_totaal == 'ja']
sel[, regio := bepaal_regio(Gebiedsnaam)]
stopifnot(!anyDuplicated(sel$SlootID))  # één rij per sloot

uit <- list()
#' Voeg een kerngetal toe aan de herberekening
#'
#' @param onderdeel Thema (bijv. "Veentypering").
#' @param locatie Plek in het rapport (hoofdstuk, figuur of tabel).
#' @param grootheid Wat er geteld of berekend is.
#' @param nieuw Nieuwe waarde (getal of tekst).
#' @param oud Waarde in het rapport (versie 19-11-2026, of zoals in de opdracht).
#' @param n Aantal sloten waarop de nieuwe waarde berust.
#' @param toelichting Korte toelichting.
voeg <- function(onderdeel, locatie, grootheid, nieuw, oud = NA, n = NA, toelichting = '') {
  uit[[length(uit) + 1L]] <<- data.table(onderdeel = onderdeel, rapportlocatie = locatie, grootheid = grootheid,
                                         oud = as.character(oud), nieuw = as.character(nieuw), n = as.integer(n),
                                         toelichting = toelichting)
}

## 1. Basisaantallen WP1 ------------------------------------------------------------
controleer_aantallen(sel, script_naam, 'WP1-analyseselectie')
voeg('Basis', 'H2 methode', 'sloten WP1', nrow(sel), 193)
voeg('Basis', 'H2 methode', 'gebieden WP1', uniqueN(sel$Gebiedsnaam), 35)
for (r in regio_niveaus) {
  voeg('Basis', 'H2 / figuur 0-2, 2-1', paste('sloten', r), sel[regio == r, .N], c(West = 150, Noordoost = 43)[[r]])
  voeg('Basis', 'H2 / figuur 0-2, 2-1', paste('gebieden', r), sel[regio == r, uniqueN(Gebiedsnaam)], c(West = 28, Noordoost = 7)[[r]])
}

## 2. Veentypering (Bijlage E) ---------------------------------------------------------
vt <- as.data.table(readRDS(paste0(rds_dir, 'veentypering_sloot.rds')))
stopifnot('selectie' %in% names(vt))
vt <- vt[selectie == TRUE]
vt[, regio := bepaal_regio(Gebiedsnaam)]
vt_t <- vt[!is.na(trofie)]
controleer_aantallen(vt_t, script_naam, 'Bijlage E veentypering (met typering)',
                     subset_reden = 'sloten zonder C/N of uitwisselbaar Ca in 25-50 cm hebben geen typering')
tert <- function(x) quantile(x, c(1 / 3, 2 / 3), na.rm = TRUE)
# C/N = TOC / totaal-N (CN_OR_50, 3 dec 2026)
g_cn <- tert(vt$CN_OR_50); g_ca <- tert(vt$`CA_CO_mmol+/kg_OR_50`)
voeg('Veentypering', 'Bijlage E, punt 1', 'grenzen C/N', paste(r2(g_cn, 1), collapse = ' en '), '12,5 en 16,7 (TOC/N, 3-12; gerapporteerde C/N gaf 11 en 12,5)')
voeg('Veentypering', 'Bijlage E, punt 1', 'grenzen Ca (mmol+/kg)', paste(round(g_ca), collapse = ' en '), '384 en 590 (19-11: 394 en 592)')
n_tr <- table(vt_t$trofie)
voeg('Veentypering', 'Bijlage E, punt 1', 'arm / midden / rijk', paste(n_tr, collapse = ' / '), '76 / 58 / 96 (= 230)', sum(n_tr))
n_mi <- table(vt_t$mineraal)
voeg('Veentypering', 'Bijlage E, punt 2', 'mineraalrijk / veen', paste(n_mi[['mineraalrijk']], n_mi[['veen']], sep = ' / '), '90 / 140 (19-11: 82 / 106)', sum(n_mi))
voeg('Veentypering', 'Bijlage E, punt 1', 'sloten zonder typering', nrow(vt) - nrow(vt_t), NA, nrow(vt),
     'geen C/N of uitwisselbaar Ca in de laag 25-50 cm')

kaart <- sel[, .(SlootID, veentype = as.character(veentype))]
vk <- merge(vt_t[, .(SlootID, trofie, mineraal)], kaart, by = 'SlootID')
kt <- vk[, .(n = .N, arm = 100 * mean(trofie == 'arm'), midden = 100 * mean(trofie == 'midden'),
             rijk = 100 * mean(trofie == 'rijk'), mineraalrijk = 100 * mean(mineraal == 'mineraalrijk')), by = veentype][order(-n)]
oud_kt <- c(broekveen = '98 sloten: 63% rijk, 11% arm', veenmosveen = '43 sloten: 67% arm, 5% rijk',
            zeggeveen_rietzeggeveen_broekveen = '81 sloten: 38% arm, 25% midden, 37% rijk')
for (v in names(oud_kt)) {
  k <- kt[veentype == v]
  voeg('Veentypering', 'Bijlage E, bodemkaart', paste('kaarttype', v),
       sprintf('%d sloten: %.0f%% arm, %.0f%% midden, %.0f%% rijk', k$n, k$arm, k$midden, k$rijk), oud_kt[[v]], k$n)
}
hoofd <- kt[veentype %in% names(oud_kt)]
voeg('Veentypering', 'Bijlage E, bodemkaart', 'aandeel mineraalrijk per kaarttype (broek/zegge/veenmos)',
     paste0(paste(round(hoofd$mineraalrijk), collapse = '/'), '% (bereik ', round(min(hoofd$mineraalrijk)), '-', round(max(hoofd$mineraalrijk)), '%)'),
     '35-40%', sum(hoofd$n),
     sprintf('Fisher kaarttype x mineraal p = %s', pfmt(fisher.test(table(vk[veentype %in% names(oud_kt), .(veentype, mineraal)]))$p.value)))

## 3. Voedselrijkdom per regio (Bijlage E) ---------------------------------------------
for (r in regio_niveaus) {
  d <- vt_t[regio == r]
  voeg('Voedselrijkdom per regio', 'Bijlage E, oost en west', paste('n sloten met typering', r), nrow(d),
       c(West = '185 (19-11: 150)', Noordoost = '46 (19-11: 43)')[[r]], nrow(d),
       'het rapport noemt het totaal aantal sloten per regio; met typering zijn het er minder')
  voeg('Voedselrijkdom per regio', 'Bijlage E, oost en west', paste('% arm / % rijk', r),
       sprintf('%.0f%% / %.0f%%', 100 * mean(d$trofie == 'arm'), 100 * mean(d$trofie == 'rijk')),
       c(West = '25% / 48%', Noordoost = '63% / 17%')[[r]], nrow(d))
  voeg('Voedselrijkdom per regio', 'Bijlage E, oost en west', paste('% mineraalrijk', r),
       sprintf('%.0f%%', 100 * mean(d$mineraal == 'mineraalrijk')), c(West = '38%', Noordoost = '41%')[[r]], nrow(d))
}

## 4. Herkomst slib (Bijlage E) ---------------------------------------------------------
hs <- vt[is.finite(delta_clr)]
controleer_aantallen(hs, script_naam, 'Bijlage E herkomst slib', subset_reden = 'sloten met XRF in slib en beide oeverlagen')
bt <- binom.test(sum(hs$delta_clr < 0), nrow(hs))
voeg('Herkomst slib', 'Bijlage E, herkomst slib', 'n sloten', nrow(hs), 230, nrow(hs))
voeg('Herkomst slib', 'Bijlage E, herkomst slib', '% lijkt op toplaag / op 25-50 cm',
     sprintf('%.0f%% / %.0f%% (p %s)', 100 * mean(hs$delta_clr < 0), 100 * mean(hs$delta_clr > 0), pfmt(bt$p.value)),
     '58% / 42% (p < 0,001)', nrow(hs))
for (r in regio_niveaus) {
  voeg('Herkomst slib', 'Bijlage E, herkomst slib', paste('% lijkt op 25-50 cm,', r),
       sprintf('%.0f%%', 100 * hs[regio == r, mean(delta_clr > 0)]), '42% (beide regio\'s)', hs[regio == r, .N])
}
voeg('Herkomst slib', 'Bijlage E, herkomst slib', 'Kruskal-Wallis tussen gebieden (delta_clr)',
     pfmt(kruskal.test(delta_clr ~ factor(Gebiedsnaam), hs)$p.value), '0,32', nrow(hs))
sa <- sel[, .(SlootID, sb = num(`SiO2_xrf_g/kg_SB`) / num(`Al2O3_xrf_g/kg_SB`),
              top = num(`SiO2_xrf_g/kg_OR_25`) / num(`Al2O3_xrf_g/kg_OR_25`),
              sub = num(`SiO2_xrf_g/kg_OR_50`) / num(`Al2O3_xrf_g/kg_OR_50`))][is.finite(sb) & is.finite(top) & is.finite(sub)]
rk <- sa[, lapply(.SD, frank), .SDcols = c('sb', 'top', 'sub')]
partieel <- function(y, x, z) cor(resid(lm(y ~ z)), resid(lm(x ~ z)))
voeg('Herkomst slib', 'Bijlage E, herkomst slib', 'Spearman Si/Al slib ~ toplaag / ~ 25-50 cm',
     sprintf('%.2f / %.2f', cor(rk$sb, rk$top), cor(rk$sb, rk$sub)), '0,83 / 0,72', nrow(sa))
voeg('Herkomst slib', 'Bijlage E, herkomst slib', 'idem partieel (gecorrigeerd voor andere laag)',
     sprintf('%.2f / %.2f', partieel(rk$sb, rk$top, rk$sub), partieel(rk$sb, rk$sub, rk$top)), '0,64 / 0,30', nrow(sa))

## 5. Veentype x slootvorm en onderholling (Tabel E.1) ----------------------------------
vorm_vars <- c(max_wtd = 'Waterdiepte (m)', breedtewl = 'Waterbreedte (m)', max_slib = 'Slibdikte (m)',
               tldk_oevrwtr_graden = 'Taludhoek boven water (graden)', tldk_wtrwtr_graden = 'Taludhoek onder water (graden)',
               tldk_vastbodem_graden = 'Taludhoek vaste bodem (graden)', holleoever = 'Onderholling (cm)', drglg = 'Drooglegging (m)')
vf <- merge(vt_t[, .(SlootID, Gebiedsnaam, regio, trofie, mineraal)],
            sel[, c('SlootID', names(vorm_vars)), with = FALSE][, lapply(.SD, num), by = SlootID], by = 'SlootID')
vf_n <- vf[vf[, rowSums(!is.na(.SD)) > 0, .SDcols = names(vorm_vars)]]
controleer_aantallen(vf_n, script_naam, 'Tabel E.1 slootvorm per veentype',
                     subset_reden = 'sloten met typering en minstens één vormkenmerk')
voeg('Slootvorm', 'Bijlage E, tabel E.1', 'n sloten', nrow(vf_n), 227, nrow(vf_n))
tabel_e1 <- rbindlist(lapply(names(vorm_vars), function(v) {
  d <- vf[!is.na(get(v))]
  kw <- function(x) if (uniqueN(x$trofie) > 1 && nrow(x) > 5) kruskal.test(x[[v]], x$trofie)$p.value else NA_real_
  m <- d[, .(med = median(get(v))), keyby = trofie]
  data.table(kenmerk = vorm_vars[[v]], n = nrow(d),
             arm = m[trofie == 'arm', med], midden = m[trofie == 'midden', med], rijk = m[trofie == 'rijk', med],
             p = kw(d), p_west = kw(d[regio == 'West']), p_noordoost = kw(d[regio == 'Noordoost']),
             veen = d[mineraal == 'veen', median(get(v))], mineraalrijk = d[mineraal == 'mineraalrijk', median(get(v))],
             p_mineraal = wilcox.test(d[[v]] ~ d$mineraal, exact = FALSE)$p.value)
}))
for (i in seq_len(nrow(tabel_e1))) {
  t1 <- tabel_e1[i]
  voeg('Slootvorm', 'Bijlage E, tabel E.1', t1$kenmerk,
       sprintf('arm %s, midden %s, rijk %s; p = %s (west %s, noordoost %s)', r2(t1$arm), r2(t1$midden), r2(t1$rijk),
               pfmt(t1$p), pfmt(t1$p_west), pfmt(t1$p_noordoost)), NA, t1$n,
       sprintf('veen %s, mineraalrijk %s (p = %s)', r2(t1$veen), r2(t1$mineraalrijk), pfmt(t1$p_mineraal)))
}

## 6. Draagkracht per regio en voedselrijkdom -------------------------------------------
bak10 <- c('[0,10]' = '0-10', '(10,20]' = '10-20', '(20,30]' = '20-30', '(30,40]' = '30-40', '(40,50]' = '40-50', '(50,85]' = '50-80')
wortel <- c('[0,15]' = '0-15', '(15,40]' = '15-40', '(40,85]' = '40-80')
kol_dk <- c(outer(c('oever_', 'perceel_'), c(names(bak10), names(wortel)), paste0))
dk <- melt(sel[, c('SlootID', 'Gebiedsnaam', 'regio', kol_dk), with = FALSE],
           id.vars = c('SlootID', 'Gebiedsnaam', 'regio'), variable.name = 'kolom', value.name = 'mpa')
dk[, mpa := num_dk(mpa)]
dk <- dk[!is.na(mpa)]
dk[, sectie := sub('_.*', '', kolom)]
dk[, bak := sub('^[a-z]+_', '', kolom)]
dk[, laag := fifelse(bak %in% names(bak10), bak10[bak], wortel[bak])]
dk[, indeling := fifelse(bak %in% names(bak10), '10 cm', 'wortelzone')]
dk <- merge(dk, vt_t[, .(SlootID, trofie, mineraal)], by = 'SlootID', all.x = TRUE)
controleer_aantallen(dk, script_naam, 'Draagkracht per regio (penetrometer)',
                     subset_reden = 'sloten met minstens één penetrometermeting')

ow <- dk[, .(n_west = sum(regio == 'West'), n_no = sum(regio == 'Noordoost'),
             med_west = median(mpa[regio == 'West']), med_no = median(mpa[regio == 'Noordoost']),
             p = wilcox.test(mpa ~ regio, exact = FALSE)$p.value), by = .(indeling, sectie, laag)]
ow[, p_holm := p.adjust(p, 'holm'), by = .(indeling, sectie)]
for (i in seq_len(nrow(ow))) {
  o <- ow[i]
  oud <- if (o$sectie == 'perceel' && o$laag == '50-80') '0,45 (west) vs 0,62 (noordoost), p < 0,001 (laag "50-85")' else NA
  voeg('Draagkracht', 'Bijlage E, draagkracht oost-west', sprintf('mediaan %s %s cm west / noordoost (MPa)', o$sectie, o$laag),
       sprintf('%s / %s (Wilcoxon-Holm p = %s)', r2(o$med_west), r2(o$med_no), pfmt(o$p_holm)), oud, o$n_west + o$n_no,
       sprintf('n = %d west, %d noordoost', o$n_west, o$n_no))
}
for (r in regio_niveaus) {
  d <- dk[sectie == 'oever' & laag %in% c('10-20', '20-30') & regio == r]
  voeg('Draagkracht', 'Bijlage E, draagkracht oost-west', paste('% oever 10-30 cm onder 0,5 MPa,', r),
       paste(d[, .(pct = round(100 * mean(mpa < 0.5))), by = laag]$pct, collapse = '-'), '86-94% (beide regio\'s)', uniqueN(d$SlootID))
}
tr <- dk[!is.na(trofie) & indeling == '10 cm', .(gem = mean(mpa), n = .N), keyby = .(sectie, laag, trofie)]
tr_kw <- dk[!is.na(trofie) & indeling == '10 cm', .(p = kruskal.test(mpa, trofie)$p.value), keyby = .(sectie, laag)]
for (s in c('perceel', 'oever')) for (l in c('0-10', '10-20', '50-80')) {
  x <- tr[sectie == s & laag == l]
  oud <- switch(paste(s, l), 'perceel 0-10' = '1,40 / 1,06 / 0,94', 'perceel 50-80' = '0,55 / 0,49 / 0,44 ("50-85")',
                'oever 10-20' = 'arm/midden 0,24, rijk 0,19 (p = 0,04)', NA)
  voeg('Draagkracht', 'Bijlage E / figuur 3-7, voedselrijkdom', sprintf('gemiddelde %s %s cm arm / midden / rijk (MPa)', s, l),
       sprintf('%s (Kruskal-Wallis p = %s)', paste(r2(x$gem), collapse = ' / '), pfmt(tr_kw[sectie == s & laag == l, p])), oud, sum(x$n))
}
arm_ow <- dk[trofie == 'arm' & sectie == 'perceel' & laag == '50-80']
voeg('Draagkracht', 'Bijlage E, draagkracht oost-west', 'arm veen perceel 50-80 cm: mediaan west / noordoost (MPa)',
     sprintf('%s / %s (p = %s)', r2(arm_ow[regio == 'West', median(mpa)]), r2(arm_ow[regio == 'Noordoost', median(mpa)]),
             pfmt(wilcox.test(mpa ~ regio, arm_ow, exact = FALSE)$p.value)), '0,49 / 0,63', nrow(arm_ow),
     sprintf('n = %d west, %d noordoost', arm_ow[regio == 'West', .N], arm_ow[regio == 'Noordoost', .N]))
n_dk_rt <- dk[!is.na(trofie), .(n = uniqueN(SlootID)), keyby = regio]
voeg('Draagkracht', 'Figuur 0-8 / 3-7', 'n sloten per regio in figuur (typering + penetrometer)',
     paste(n_dk_rt$regio, n_dk_rt$n, collapse = ', '), 'West 181, Noordoost 46 (19-11 bijschrift: 150 / 43)', sum(n_dk_rt$n))

## 7. Veendikte -----------------------------------------------------------------------------
vd <- as.data.table(readRDS(paste0(rds_dir, 'veendikte_sloot.rds')))
stopifnot('selectie' %in% names(vd))
vd <- vd[selectie == TRUE]
vd[, regio := bepaal_regio(Gebiedsnaam)]
vd[, dk_perceel_diep := num_dk(dk_perceel_diep)]
for (r in regio_niveaus) {
  voeg('Veendikte', 'Bijlage E, veendikte', paste('mediaan veendikte (m),', r), r2(vd[regio == r, median(veendikte_cm)] / 100, 1),
       c(West = '3,7', Noordoost = '1,2')[[r]], vd[regio == r, .N])
}
voeg('Veendikte', 'Bijlage E, veendikte', '% oostelijke sloten met veen < 1,2 m',
     round(100 * vd[regio == 'Noordoost', mean(veendikte_cm < 120)]), 'de helft', vd[regio == 'Noordoost', .N])
v2 <- vd[is.finite(dk_perceel_diep)]
sp <- function(d) suppressWarnings(cor.test(d$veendikte_cm, d$dk_perceel_diep, method = 'spearman', exact = FALSE))
voeg('Veendikte', 'Bijlage E, veendikte', 'Spearman veendikte ~ draagkracht perceel 50-80 cm, alle sloten',
     r2(sp(v2)$estimate), '-0,36', nrow(v2))
for (r in regio_niveaus) {
  t <- sp(v2[regio == r])
  voeg('Veendikte', 'Bijlage E, veendikte', paste('idem,', r), sprintf('%s (p = %s)', r2(t$estimate), pfmt(t$p.value)),
       c(West = '-0,22 (p = 0,003)', Noordoost = '-0,24 (p = 0,10), n = 49')[[r]], v2[regio == r, .N])
}
for (r in regio_niveaus) {
  d <- v2[regio == r]
  voeg('Veendikte', 'Bijlage E, veendikte', paste('draagkracht perceel 50-80 cm dun (< 1,2 m) / dik veen (MPa),', r),
       sprintf('%s / %s (n dun = %d, p = %s)', r2(d[veendikte_cm < 120, median(dk_perceel_diep)]), r2(d[veendikte_cm >= 120, median(dk_perceel_diep)]),
               d[veendikte_cm < 120, .N], pfmt(if (d[veendikte_cm < 120, .N] >= 3) wilcox.test(dk_perceel_diep ~ (veendikte_cm < 120), d, exact = FALSE)$p.value else NA)),
       c(West = '0,55 / 0,45 (15 sloten, p = 0,03)', Noordoost = '0,60 / 0,63')[[r]], nrow(d))
}
vm <- readRDS(paste0(rds_dir, 'veendikte_model.rds'))$tabel
reg <- vm[grepl('^regio: ', term)]
voeg('Veendikte', 'Bijlage E, veendikte', 'regio-effect noordoost: alleen regio / met voedselrijkdom + log(veendikte)',
     sprintf('%+.0f%% / %+.0f%% (p = %s)', reg[model == 'regio', effect_pct], reg[model == 'regio + voedselrijkdom + log(veendikte)', effect_pct],
             pfmt(reg[model == 'regio + voedselrijkdom + log(veendikte)', p])),
     '+27% / +13% (p = 0,05)', vm[model == 'regio', n[1]])

## 8. Oeverbreedtes per regio en waarden in de schets (figuur 0-3 / 3-1, 0-4 / 3-9) -----
zones <- c(waterzone_1_breedte_cm = 'zone 1', oeverzone_2a_breedte_cm = 'zone 2a',
           oeverzone_2b_breedte_cm = 'zone 2b', terzone_3_breedte_cm = 'zone 3')
zb <- sel[, c('SlootID', 'Gebiedsnaam', 'regio', names(zones)), with = FALSE][, (names(zones)) := lapply(.SD, num), .SDcols = names(zones)]
for (r in regio_niveaus) {
  d <- zb[regio == r]
  voeg('Oeverbreedte', 'Figuur 0-4 / 3-9', paste('onder waterlijn (1 + 2a) / boven waterlijn (2b + 3), cm,', r),
       sprintf('%.0f / %.0f', d[, mean(waterzone_1_breedte_cm + oeverzone_2a_breedte_cm, na.rm = TRUE)],
               d[, mean(oeverzone_2b_breedte_cm + terzone_3_breedte_cm, na.rm = TRUE)]),
       c(West = 'circa 435 / 122; n = 150', Noordoost = 'circa 240 / 90; n = 43')[[r]], nrow(d),
       'opdracht meldt n omgedraaid (West 43, Noordoost 150); in de versie van 19-11 staan 150 / 43 al goed')
}
ms <- function(x, f = 1, d = 0) { x <- num(x) * f; sprintf('%s ± %s', round(mean(x, na.rm = TRUE), d), round(sd(x, na.rm = TRUE), d)) }
schets <- list(
  list('breedte zone 1 (cm)', sel$waterzone_1_breedte_cm, 1, 0, '426 ± 268'),
  list('breedte zone 2a (cm)', sel$oeverzone_2a_breedte_cm, 1, 0, '35 ± 34'),
  list('breedte zone 2b (cm)', sel$oeverzone_2b_breedte_cm, 1, 0, '46 ± 36 (tekst H3: 47)'),
  list('breedte zone 3 (cm)', sel$terzone_3_breedte_cm, 1, 0, '69 ± 45'),
  list('drooglegging (cm)', sel$drglg, 100, 0, '34 ± 13'),
  list('waterdiepte (cm)', sel$max_wtd, 100, 0, '43 ± 24'),
  list('slibdikte (cm)', sel$max_slib, 100, 0, '82 ± 36'),
  list('onderholling (cm)', sel$holleoever, 1, 0, '26 ± 15'),
  list('taludhoek boven water (graden)', sel$tldk_oevrwtr_graden, 1, 0, '14 ± 10')
)
for (s in schets) voeg('Schets huidige sloot', 'Figuur 0-3 / 3-1', s[[1]], ms(s[[2]], s[[3]], s[[4]]), s[[5]], sum(!is.na(num(s[[2]]))))
oud_dk <- c('oever_[0,15]' = '0,35 ± 0,27', 'oever_(15,40]' = '0,26 ± 0,15', 'oever_(40,85]' = '0,31 ± 0,18 (laag "40-85")',
            'perceel_[0,15]' = '1,20 ± 0,59', 'perceel_(15,40]' = '1,02 ± 0,54', 'perceel_(40,85]' = '0,54 ± 0,24 (laag "40-85")')
for (k in names(oud_dk)) {
  x <- num_dk(sel[[k]])
  voeg('Schets huidige sloot', 'Figuur 0-3 / 3-1', paste('draagkracht', sub('_', ' ', k), '(MPa; laag 40-80 cm)'),
       ms(x, 1, 2), oud_dk[[k]], sum(!is.na(x)), 'ontbrekende bak = NA (fill = NA); onderste laag is 40-80 cm')
}

## 9. P-AL slib en ammonium poriewater per regio (figuur 0-6 / 3-10) -----------------------
for (v in c('P-AL mg p2o5/100g_SB', 'NH4_µmol/l_PW')) {
  d <- sel[!is.na(num(get(v)))]
  controleer_aantallen(d, script_naam, paste('Figuur 0-6 / 3-10:', v), subset_reden = paste('sloten met', v))
  w <- wilcox.test(num(d[[v]]) ~ d$regio, exact = FALSE)$p.value
  voeg('P-AL en NH4 per regio', 'Figuur 0-6 / 3-10', paste('n sloten west / noordoost,', v),
       sprintf('%d / %d (= sloten; 1 monster per sloot in de selectie)', d[regio == 'West', .N], d[regio == 'Noordoost', .N]),
       '243 / 57 (monsters, incl. WP2-herhalingen en uitgesloten sloten)', nrow(d))
  voeg('P-AL en NH4 per regio', 'Figuur 0-6 / 3-10', paste('mediaan west / noordoost,', v),
       sprintf('%s / %s (Wilcoxon p = %s)', r2(median(num(d[regio == 'West'][[v]])), 0), r2(median(num(d[regio == 'Noordoost'][[v]])), 0), pfmt(w)),
       if (v == 'P-AL mg p2o5/100g_SB') '57 / 17 (H3)' else NA, nrow(d))
}

## 10. Deelanalyses Bijlage C (uit opgeslagen modelresultaten) ------------------------------
bg <- as.data.table(readRDS(paste0(rds_dir, 'beheer_gam_summary.rds')))
voeg('Bijlage C', 'Bijlage C, beheer tegenover gebied', 'GAM erosie-/vernattingsindex n', paste(unique(bg$n), collapse = '/'), 161, bg$n[1],
     'complete cases op zes beheervariabelen + coördinaten; NA vooral koebelasting (30), baggermoment (12)')
ps <- as.data.table(readRDS(paste0(rds_dir, 'performance_summary.rds')))
ps[, n_tot := n_train + n_val + n_test]
voeg('Bijlage C', 'Bijlage C, voorspellende modellen', 'XGBoost n (train/val/test)',
     sprintf('%s (%d/%d/%d)', paste(range(ps$n_tot), collapse = '-'), ps$n_train[1], ps$n_val[1], max(ps$n_test)), 193, max(ps$n_tot),
     'complete cases op alle voorspellers; 193 is de selectie, niet de modelinvoer')
gs <- as.data.table(readRDS(paste0(rds_dir, 'gam_summary.rds')))
voeg('Bijlage C', 'Bijlage C, voorspellende modellen', 'GAM top-5 voorspellers n per doel', paste(range(gs$n), collapse = '-'), 'circa 190', max(gs$n))

## 11. WP2-aantallen ------------------------------------------------------------------------
tmp <- tempfile(fileext = '.xlsx')
file.copy(paste0(vipnl_dir, 'analysePlan/wp_locaties_naam_correcties.xlsx'), tmp)
loc <- as.data.table(readxl::read_excel(tmp, sheet = 'locaties'))
mee <- unique(loc[WP == 'WP2', .(SlootID, jaar = as.integer(jaar), MeenemenDataAnalyse_WP2)])
w2 <- abio[WP == 'WP2', .(SlootID, jaar = as.integer(jaar), gebied, Gebiedsnaam, Sloot_nr, Behandeling)]
w2 <- merge(w2, mee, by = c('SlootID', 'jaar'), all.x = TRUE)
w2[, sloot := paste(gebied, Sloot_nr, sep = '_')]
w2[, basis := paste0(ifelse(grepl('^M', Behandeling), 'M', 'R'), ifelse(grepl('AF', Behandeling), '-AF', ''))]
setorder(w2, SlootID, jaar)
vak_tel <- function(d) d[, .(Gebiedsnaam = last(Gebiedsnaam), sloot = last(sloot), basis = last(basis)), by = SlootID]
vak_alle <- vak_tel(w2)
vak_sel <- vak_tel(w2[MeenemenDataAnalyse_WP2 %in% 'ja'])
controleer_aantallen(vak_alle, script_naam, 'WP2 alle vakken', id_kol = 'sloot', max_sloten = 25L,
                     subset_reden = 'WP2: 25 sloten in 7 gebieden (beheerproeven)')
tel_vak <- function(v) paste(sprintf('%s = %d', c('R', 'M', 'M-AF', 'R-AF'),
                                     vapply(c('R', 'M', 'M-AF', 'R-AF'), function(b) sum(v$basis == b), integer(1))), collapse = ', ')
voeg('WP2', 'H2 / Bijlage C, WP2', 'alle WP2: sloten, gebieden, vakken',
     sprintf('%d sloten, %d gebieden, %d vakken (%s)', uniqueN(vak_alle$sloot), uniqueN(vak_alle$Gebiedsnaam), nrow(vak_alle), tel_vak(vak_alle)),
     '25 sloten, 7 gebieden', uniqueN(vak_alle$sloot))
voeg('WP2', 'Bijlage C, WP2 methode', 'analyseselectie WP2: sloten, gebieden, vakken',
     sprintf('%d sloten, %d gebieden, %d vakken (%s)', uniqueN(vak_sel$sloot), uniqueN(vak_sel$Gebiedsnaam), nrow(vak_sel), tel_vak(vak_sel)),
     '49 vakken (R = 14, M = 13, M-AF = 22) in 22 sloten', uniqueN(vak_sel$sloot),
     '25 = alle WP2-sloten; 22 = sloten in de vergelijking (RH_5, SW_3, SW_5 zonder behandelingscontrast)')
vergelijk <- function(a, b, oud) {
  s <- vak_sel[, .(ha = any(basis == a), hb = any(basis == b), Gebiedsnaam = first(Gebiedsnaam)), by = sloot][ha & hb]
  v <- vak_sel[sloot %in% s$sloot & basis %in% c(a, b)]
  voeg('WP2', 'H3 / Bijlage D, WP2 vergelijkingen', paste(a, 'vs', b),
       sprintf('%d sloten, %d gebieden (%s); vakken %s = %d, %s = %d', nrow(s), uniqueN(s$Gebiedsnaam),
               paste(sort(unique(s$Gebiedsnaam)), collapse = ', '), a, sum(v$basis == a), b, sum(v$basis == b)),
       oud, nrow(s), 'maximum over de variabelen; per variabele kan n lager zijn (KW_3_M-AF_W mist 2026)')
}
vergelijk('M-AF', 'M', '13 sloten uit 7 gebieden')
vergelijk('M-AF', 'R', '13 sloten uit 3 gebieden (elders 13 tot 14)')
vergelijk('M', 'R', '5 sloten uit 3 gebieden')
voeg('WP2', 'H3, WP2 per sloot', 'vakken met minimaal beheer (M + M-AF) in de selectie',
     vak_sel[basis %in% c('M', 'M-AF'), .N], '34 (elders 35)', NA,
     '35 in de selectie; 34 met zowel structuur als zone 2a (KW_3_M-AF_W zonder structuur)')

## Wegschrijven -----------------------------------------------------------------------------
res <- rbindlist(uit)
dir.create('output', showWarnings = FALSE)
fwrite(res, 'output/controle_herberekening.csv', sep = ';', bom = TRUE)
fwrite(tabel_e1, 'output/controle_tabel_E1.csv', sep = ';', dec = ',', bom = TRUE)
fwrite(ow, 'output/controle_draagkracht_oost_west.csv', sep = ';', dec = ',', bom = TRUE)
fwrite(kt, 'output/controle_bodemkaart_voedselrijkdom.csv', sep = ';', dec = ',', bom = TRUE)
message('geschreven: output/controle_herberekening.csv (', nrow(res), ' regels) en aanvullende tabellen')
print(res[, .(onderdeel, grootheid, oud, nieuw)], nrows = 200)
