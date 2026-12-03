# Draagkracht over diepte (oever, insteek, perceel) en de minerale bijmenging
# van de oever, voor Bijlage E van het eindrapport. Rapportversie van
# R/publicaties/10b_b1_mineral_texture.R, maar met de rapportselectie (193
# sloten, selectierij per sloot), de rapportregio's (West incl. Eemland,
# Noordoost) en Nederlandse figuren.
#
# Maten per oeverlaag (0-25 en 25-50 cm):
#   * TOC (g/kg): hoeveelheid minerale bijmenging (lager TOC = meer mineraal);
#   * Si/Al (mol/mol, XRF-elementgehalten): soort bijmenging. Kwarts (zand)
#     bevat geen Al, kleimineralen hebben Si/Al ~1-3: hoog Si/Al = zandiger.
#     Controle tegen het kleigehalte van de minerale delen (Z_CLAY_SA, LiaB).
# Mineraaltype: veen (TOC >= 300 g/kg, grens als in de veentypering), kleiig
# (TOC < 300, Si/Al < 4) of zandig (TOC < 300, Si/Al >= 4).
#
# Toetsen per sectie en dieptebak (Holm over de zes dieptebakken):
#   1. ongecorrigeerd: Kruskal-Wallis per klasse (mineraaltype, mengtype,
#      veendikteklasse);
#   2. continu: log(weerstand) ~ z(TOC) + z(log Si/Al) + z(drooglegging) +
#      z(dag van het jaar) + (1 | gebied), per oeverlaag; ook alleen voor
#      mineraalrijke monsters (TOC < 300 g/kg);
#   3. klassen samen: log(weerstand) ~ mineraaltype +
#      veendikteklasse + z(TOC 0-25 cm) + z(drooglegging) + z(dag) + (1 | gebied),
#      F-toets per term (type III); gevoeligheid: zelfde model zonder gebied,
#      met regio als vast effect (lm).
# De C/N-klasse (veraarding) zit bewust niet in de toetsen van de bijmenging
# (3 dec 2026); C/N komt alleen in de figuur per regio (6d). C/N = gemeten
# TOC / totaal-N (kolom CN_OR_50 uit fig_veentypering.R).
#
# Standalone: leest abio_proj.rds, veentypering_sloot.rds en
# veendikte_sloot.rds (rapportmap). Output: vier figuren in de
# veentypering-map (via bewaar_figuur) en tabellen in output/.

library(data.table)
library(ggplot2)
library(NMI.Themes)
suppressPackageStartupMessages({ library(lme4); library(lmerTest) })
source('scripts/functions/functions_veest.R', encoding = 'UTF-8')  # bepaal_regio, hulplijnen_nmi, bewaar_figuur, controleer_aantallen
script_naam <- 'scripts/fig_draagkracht_mineraal.R'

workspace <- paste0(Sys.getenv('NMI-SITE'), '/O 1900 - O 2000/1922.N.23 VeeST vwsloot vd toekomst/05. Data/')
rds_dir <- paste0(workspace, 'output/rapport/')
out_dir <- paste0(workspace, 'output/AlleGebieden/veentypering/')
num <- function(x) suppressWarnings(as.numeric(x))
nl_num <- scales::label_number(decimal.mark = ',', big.mark = '.')
grens_toc <- 300
grens_sial <- 4
mm_si <- 28.085; mm_al <- 26.982
type_niveaus <- c('veen', 'kleiig', 'zandig')
vd_niveaus <- c('< 120 cm', '120–300 cm', '≥ 300 cm')
bakken <- c('[0,10]', '(10,20]', '(20,30]', '(30,40]', '(40,50]', '(50,85]')
bak_lab <- c('0–10', '10–20', '20–30', '30–40', '40–50', '50–80')   # penetrometer meet tot 80 cm
bak_mid <- c(5, 15, 25, 35, 45, 65)
secties <- c(oever = 'Oever', insteek = 'Insteek', perceel = 'Perceel')
laag_lab <- c(top = 'oever 0–25 cm', sub = 'oever 25–50 cm')

## 1) data per sloot (selectierij) ----------------------------------------------------
abio <- as.data.table(readRDS(paste0(rds_dir, 'abio_proj.rds')))
sel <- abio[WP %in% c('WP1', 'WP2') & MeenemenDataAnalyse_totaal == 'ja' & !is.na(SlootID)]
stopifnot(!anyDuplicated(sel$SlootID))
kol_pen <- as.vector(outer(names(secties), bakken, paste, sep = '_'))
d0 <- sel[, c('SlootID', 'Gebiedsnaam', 'drglg', 'datum', kol_pen), with = FALSE]
for (cc in c('drglg', kol_pen)) set(d0, j = cc, value = num(d0[[cc]]))
for (sfx in c(top = 'OR_25', sub = 'OR_50')) {
  l <- names(which(c(top = 'OR_25', sub = 'OR_50') == sfx))
  d0[, (paste0('toc_', l)) := num(sel[[paste0('TOC [g/kg]_', sfx)]])]
  d0[, (paste0('sial_', l)) := (num(sel[[paste0('SiO2_xrf_g/kg_', sfx)]]) / mm_si) / (num(sel[[paste0('Al2O3_xrf_g/kg_', sfx)]]) / mm_al)]
  d0[, (paste0('klei_', l)) := num(sel[[paste0('Z_CLAY_SA_', sfx)]])]
}
for (l in c('top', 'sub')) {
  d0[, (paste0('type_', l)) := factor(fcase(get(paste0('toc_', l)) >= grens_toc, 'veen',
                                            get(paste0('sial_', l)) < grens_sial, 'kleiig',
                                            !is.na(get(paste0('sial_', l))), 'zandig'), levels = type_niveaus)]
}
# Mengtype oeverlaag 0-25 cm: TOC-klasse gecombineerd met de aard van de
# bijmenging (Si/Al: klei of zand); zelfde klassen als de figuur per diepte.
meng_niveaus <- c('veen', 'klei, TOC 150–300', 'klei, TOC < 150', 'zand, TOC 150–300', 'zand, TOC < 150')
d0[, meng_top := factor(fcase(toc_top >= grens_toc, 'veen',
                              toc_top < 150 & sial_top < grens_sial, 'klei, TOC < 150', toc_top < 150 & sial_top >= grens_sial, 'zand, TOC < 150',
                              sial_top < grens_sial, 'klei, TOC 150–300', !is.na(sial_top), 'zand, TOC 150–300'), meng_niveaus)]
vt <-as.data.table(readRDS(paste0(rds_dir, 'veentypering_sloot.rds')))
# C/N-klasse zonder Ca: alleen C/N van de oeverlaag 25-50 cm, met dezelfde
# tertielgrenzen (selectie) als in de veentypering. Lage C/N = sterker veraard
# veen (C gaat bij afbraak sneller verloren dan N; Malmer & Holm 1984, Kuhry &
# Vitt 1996, Leifeld et al. 2020), maar C/N hangt ook af van het veentype
# (plantenresten). Daarom heet de klasse C/N hoog/midden/laag, niet arm/rijk.
# Uitwisselbaar Ca verschilt sterk tussen de regio's, C/N niet (zie fig_veentypering.R, 4c).
# C/N = gemeten TOC / totaal-N (CN_OR_50, berekend in fig_veentypering.R).
cn_grens <- vt[selectie == TRUE, quantile(CN_OR_50, c(1 / 3, 2 / 3), na.rm = TRUE)]
vt <- vt[, .(SlootID, trofie = factor(trofie, c('arm', 'midden', 'rijk')), cn = CN_OR_50,
             trofie_cn = factor(fcase(CN_OR_50 > cn_grens[2], 'hoog', CN_OR_50 > cn_grens[1], 'midden',
                                      !is.na(CN_OR_50), 'laag'), c('hoog', 'midden', 'laag')))]
vd <- as.data.table(readRDS(paste0(rds_dir, 'veendikte_sloot.rds')))[, .(SlootID, veendikte_cm)]
d0 <- merge(merge(d0, vt, by = 'SlootID', all.x = TRUE), vd, by = 'SlootID', all.x = TRUE)
d0[, `:=`(regio = factor(bepaal_regio(Gebiedsnaam), regio_niveaus),
          dag = as.integer(format(as.Date(datum), '%j')),
          vd_klasse = factor(fcase(veendikte_cm < 120, vd_niveaus[1], veendikte_cm < 300, vd_niveaus[2],
                                   veendikte_cm >= 300, vd_niveaus[3]), levels = vd_niveaus))]
controleer_aantallen(d0, script_naam, 'Draagkracht en minerale bijmenging (alle sloten in selectie)')

# lang formaat: één rij per sloot, sectie en dieptebak
d <- melt(d0, id.vars = setdiff(names(d0), kol_pen), measure.vars = kol_pen, variable.name = 'kolom', value.name = 'weerstand')
d[, `:=`(sectie = factor(sub('_.*', '', kolom), names(secties), secties),
         diepte = factor(bak_lab[match(sub('^[a-z]+_', '', kolom), bakken)], bak_lab))]
d <- d[!is.na(weerstand)]
d_log <- d[weerstand > 0]   # 0 MPa (zeer slap, enkele metingen) kan niet in log-modellen
controleer_aantallen(unique(d[, .(SlootID, Gebiedsnaam)]), script_naam, 'Draagkracht en minerale bijmenging (met penetrometer)',
                     subset_reden = 'sloten zonder penetrometermeting vallen af')
message('0 MPa-metingen buiten de log-modellen: ', d[weerstand <= 0, .N])

## 2) controle Si/Al als zandindicator en kenmerken per mineraaltype ---------------------
lang_oever <- rbindlist(lapply(c('top', 'sub'), function(l)
  d0[, .(SlootID, laag = l, toc = get(paste0('toc_', l)), sial = get(paste0('sial_', l)),
         klei = get(paste0('klei_', l)), type = get(paste0('type_', l)))]))
controle <- rbind(
  lang_oever[, .(monsters = 'alle', n = sum(complete.cases(sial, klei)),
                 rho_sial_klei = cor(sial, klei, method = 'spearman', use = 'complete.obs'),
                 rho_sial_toc = cor(sial, toc, method = 'spearman', use = 'complete.obs')), by = laag],
  lang_oever[toc < grens_toc, .(monsters = 'TOC < 300 g/kg', n = sum(complete.cases(sial, klei)),
                 rho_sial_klei = cor(sial, klei, method = 'spearman', use = 'complete.obs'),
                 rho_sial_toc = cor(sial, toc, method = 'spearman', use = 'complete.obs')), by = laag])
typen <- lang_oever[!is.na(type), .(n = .N, toc = median(toc), sial = median(sial), klei = median(klei, na.rm = TRUE)), keyby = .(laag, type)]
fwrite(controle, 'output/draagkracht_mineraal_controle_sial.csv', sep = ';', dec = ',')
fwrite(typen, 'output/draagkracht_mineraal_typen.csv', sep = ';', dec = ',')

## 3) ongecorrigeerd: Kruskal-Wallis per klasse ------------------------------------------
klassen <- c(type_top = 'Mineraaltype oever 0–25 cm', meng_top = 'Mengtype oever 0–25 cm', type_sub = 'Mineraaltype oever 25–50 cm',
             vd_klasse = 'Veendikteklasse')
kw <- rbindlist(lapply(names(klassen), function(k)
  d[!is.na(get(k)), .(p = kruskal.test(weerstand, get(k))$p.value), by = .(sectie, diepte)][, term := k]))
kw[, p_holm := p.adjust(p, 'holm'), by = .(sectie, term)]
prof <- rbindlist(lapply(names(klassen), function(k)
  d[!is.na(get(k)), .(n = .N, mediaan = median(weerstand), p25 = quantile(weerstand, .25), p75 = quantile(weerstand, .75)),
    by = .(sectie, diepte, klasse = as.character(get(k)))][, term := k]))
fwrite(prof, 'output/draagkracht_mineraal_profielen.csv', sep = ';', dec = ',')

## 4) continu: TOC en Si/Al per oeverlaag --------------------------------------------------
cont_x <- c('toc', 'log_sial', 'drglg', 'dag')

#' Gemengd model log(weerstand) met TOC en Si/Al van één oeverlaag
#'
#' @param dd Subset (één sectie en dieptebak) met kolommen weerstand,
#'   Gebiedsnaam en `cont_x`.
#' @return data.table met gestandaardiseerde effecten, 95%-BI, p en n.
pas_cont <- function(dd) {
  dd <- dd[complete.cases(dd[, c('weerstand', cont_x), with = FALSE])]
  dd[, (paste0('z_', cont_x)) := lapply(.SD, function(x) as.numeric(scale(x))), .SDcols = cont_x]
  m <- lmerTest::lmer(log(weerstand) ~ z_toc + z_log_sial + z_drglg + z_dag + (1 | Gebiedsnaam), data = dd)
  cf <- as.data.table(summary(m)$coefficients, keep.rownames = 'term')[term %in% c('z_toc', 'z_log_sial')]
  setnames(cf, c('term', 'schatting', 'se', 'df', 't', 'p'))
  ci <- confint(m, method = 'Wald')[cf$term, , drop = FALSE]
  cf[, `:=`(bi_laag = ci[, 1], bi_hoog = ci[, 2], n = nrow(dd), sd_x = sd(dd[[sub('^z_', '', term[1])]]))]
  cf[term == 'z_log_sial', sd_x := sd(dd$log_sial)]
  cf[]
}
cont <- rbindlist(lapply(c('top', 'sub'), function(l) {
  dl <- copy(d_log)[, `:=`(toc = get(paste0('toc_', l)), log_sial = log(get(paste0('sial_', l))))]
  rbind(dl[, pas_cont(.SD), by = .(sectie, diepte), .SDcols = c('weerstand', 'Gebiedsnaam', cont_x)][, monsters := 'alle monsters'],
        dl[toc < grens_toc, pas_cont(.SD), by = .(sectie, diepte), .SDcols = c('weerstand', 'Gebiedsnaam', cont_x)][, monsters := 'alleen TOC < 300 g/kg'])[, laag := l]
}))
cont[, p_holm := p.adjust(p, 'holm'), by = .(laag, monsters, sectie, term)]
cont[, procent_per_sd := 100 * (exp(schatting) - 1)]
fwrite(cont, 'output/draagkracht_mineraal_continu.csv', sep = ';', dec = ',')

## 5) klassen samen, met en zonder gebied --------------------------------------------------
#' Klassenmodel per sectie en dieptebak, met gebied (random) en met regio (vast)
#'
#' @param bijm Term voor de bijmenging van de oeverlaag 0-25 cm: 'z_toc_top'
#'   (TOC, continu) of 'meng_top' (mengtype; vervangt TOC omdat het mengtype
#'   deels op TOC is gebaseerd).
#' @return data.table met p-waarden per term (F-toets, type III) en Holm-correctie.
pas_samen <- function(bijm = 'z_toc_top') {
  termen <- c('type_sub', 'vd_klasse', bijm)
  res <- rbindlist(lapply(levels(d_log$sectie), function(s) rbindlist(lapply(bak_lab, function(b) {
    dd <- d_log[sectie == s & diepte == b][complete.cases(type_sub, vd_klasse, toc_top, drglg, dag)]
    if (bijm == 'meng_top') dd <- dd[!is.na(meng_top)]
    dd[, `:=`(z_drglg = as.numeric(scale(drglg)), z_dag = as.numeric(scale(dag)), z_toc_top = as.numeric(scale(toc_top)))]
    dd[, c('type_sub', 'vd_klasse', 'meng_top') := lapply(.SD, droplevels), .SDcols = c('type_sub', 'vd_klasse', 'meng_top')]
    f <- reformulate(c('type_sub', 'vd_klasse', bijm, 'z_drglg', 'z_dag'), response = 'log(weerstand)')
    ctr <- list(type_sub = 'contr.sum', vd_klasse = 'contr.sum', meng_top = 'contr.sum')[c('type_sub', 'vd_klasse', if (bijm == 'meng_top') 'meng_top')]
    a_mm <- anova(lmerTest::lmer(update(f, . ~ . + (1 | Gebiedsnaam)), data = dd, contrasts = ctr), type = 3)
    a_lm <- car::Anova(lm(update(f, . ~ . + regio), data = dd, contrasts = ctr), type = 3)
    v <- as.data.frame(lme4::VarCorr(lme4::lmer(log(weerstand) ~ 1 + (1 | Gebiedsnaam), data = dd)))$vcov
    data.table(sectie = s, diepte = b, n = nrow(dd), icc_gebied = v[1] / sum(v), term = termen,
               p_gebied = a_mm[termen, 'Pr(>F)'], p_regio = a_lm[termen, 'Pr(>F)'])
  }))))
  res[, `:=`(p_holm_gebied = p.adjust(p_gebied, 'holm'), p_holm_regio = p.adjust(p_regio, 'holm')), by = .(sectie, term)]
  res[]
}
# Zonder C/N-klasse: de bijmenging wordt los van de veraarding getoetst (3 dec 2026).
samen <- pas_samen()
fwrite(samen, 'output/draagkracht_mineraal_klassen_model.csv', sep = ';', dec = ',')
# variant: mengtype in plaats van TOC
samen_meng <- pas_samen(bijm = 'meng_top')
fwrite(samen_meng, 'output/draagkracht_mineraal_klassen_model_mengtype.csv', sep = ';', dec = ',')
controleer_aantallen(unique(d_log[sectie == 'Perceel' & complete.cases(type_sub, vd_klasse, toc_top, drglg, dag), .(SlootID, Gebiedsnaam)]),
                     script_naam, 'Draagkracht en minerale bijmenging (klassenmodel perceel)',
                     subset_reden = 'alleen sloten met mineraaltype, veendikte, drooglegging, meetdatum en penetrometer')

## 6) figuren ----------------------------------------------------------------------------
kleuren_type <- c(veen = palette_nmi()[['nmi_brown']], kleiig = palette_nmi()[['nmi_turkois']], zandig = palette_nmi()[['nmi_lgreen']])
ster <- function(p) fcase(is.na(p), '', p < 0.001, '***', p < 0.01, '**', p < 0.05, '*', default = '')
# Figuren a) draagkracht_diepte_mineraaltype.png en b) draagkracht_toc_sial_effect.png
# vervallen (niet in het eindrapport; 3 dec 2026).


# c) p-waarden: ongecorrigeerd naast gecorrigeerd
# zelfde klassen als de figuren per diepte (d hieronder)
term_lab <- c(type_top = 'Mineraaltype 0–25 cm', meng_top = 'Mengtype 0–25 cm', z_toc_top = 'TOC 0–25 cm (continu)',
              type_sub = 'Mineraaltype 25–50 cm',
              vd_klasse = 'Veendikteklasse')
# ongecorrigeerd voor TOC (continu): rangcorrelatie (Spearman)
sp <- d[!is.na(toc_top), .(p = cor.test(weerstand, toc_top, method = 'spearman', exact = FALSE)$p.value,
                           rho = cor(weerstand, toc_top, method = 'spearman')), by = .(sectie, diepte)][, term := 'z_toc_top']
sp[, p_holm := p.adjust(p, 'holm'), by = sectie]
fwrite(sp, 'output/draagkracht_mineraal_spearman_toc.csv', sep = ';', dec = ',')
pc <- rbind(
  kw[, .(term, sectie, diepte, p_holm, analyse = 'Ongecorrigeerd (Kruskal-Wallis)')],
  sp[, .(term, sectie, diepte, p_holm, analyse = 'Ongecorrigeerd (Kruskal-Wallis)')],
  samen[, .(term, sectie, diepte, p_holm = p_holm_regio, analyse = 'Model met regio')],
  samen[, .(term, sectie, diepte, p_holm = p_holm_gebied, analyse = 'Model met gebied')],
  samen_meng[term == 'meng_top', .(term, sectie, diepte, p_holm = p_holm_regio, analyse = 'Model met regio')],
  samen_meng[term == 'meng_top', .(term, sectie, diepte, p_holm = p_holm_gebied, analyse = 'Model met gebied')])
pc[, `:=`(term_lab = factor(term_lab[term], rev(term_lab)), diepte = factor(diepte, bak_lab),
          sectie = factor(sectie, secties),
          analyse = factor(analyse, c('Ongecorrigeerd (Kruskal-Wallis)', 'Model met regio', 'Model met gebied')),
          klasse = cut(p_holm, c(0, 0.001, 0.01, 0.05, 0.1, 1.01), c('< 0,001', '< 0,01', '< 0,05', '< 0,1', 'n.s.'), right = FALSE))]
p_c <- ggplot(pc, aes(x = diepte, y = term_lab, fill = klasse)) +
  geom_tile(colour = 'white') +
  geom_text(aes(label = fcase(p_holm < 0.001, '<0,001', p_holm < 0.01, formatC(p_holm, format = 'f', digits = 3, decimal.mark = ','),
                              default = formatC(p_holm, format = 'f', digits = 2, decimal.mark = ',')),
                colour = klasse %in% c('< 0,001', '< 0,01')), size = 1.9, show.legend = FALSE) +
  facet_grid(analyse ~ sectie, scales = 'free_y', space = 'free_y', labeller = labeller(analyse = label_wrap_gen(16))) +
  scale_fill_manual(values = c('< 0,001' = palette_nmi()[['nmi_dgreen']], '< 0,01' = '#5E9A3A', '< 0,05' = palette_nmi()[['nmi_lgreen']],
                               '< 0,1' = '#CFE7B9', 'n.s.' = 'grey95'), name = 'p (Holm)', drop = FALSE) +
  scale_colour_manual(values = c('TRUE' = 'white', 'FALSE' = 'black')) +
  labs(x = 'Diepte (cm)', y = NULL,
       caption = paste0('Ongecorrigeerd: Kruskal-Wallis per klasse, Spearman voor TOC. Modellen: log(weerstand) ~ mineraaltype (25–50 cm)\n',
                        '+ veendikteklasse + TOC (0–25 cm) + drooglegging + meetdag, met regio als vaste term\n',
                        'of gebied als random effect; F-toets per term. Mengtype: zelfde model met mengtype in plaats van TOC\n',
                        '(het mengtype is deels op TOC gebaseerd). C/N-klasse en uitwisselbaar Ca zijn bewust niet opgenomen.\n',
                        'Holm-correctie over de zes dieptebakken. Klassen als in de figuren met draagkracht over diepte.')) +
  theme_NMI(base_size = 9) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1), plot.caption = element_text(hjust = 0, size = 6.5),
        legend.text = element_text(size = 7), legend.title = element_text(size = 7))
bewaar_figuur(p_c, paste0(out_dir, 'draagkracht_mineraal_toetsen.png'), width = 16, height = 17)

# d) draagkracht over diepte per regio en mineraaltype (opbouw als
# draagkracht_diepte_oost_west.png in fig_veentypering.R): panelen = regio x
# sectie, lijnen = gemiddelde per mineraaltype (n >= 5 sloten). Toets 1 (sterren
# rechts): Kruskal-Wallis tussen de mineraaltypen binnen de regio, Holm over de
# dieptebakken. Toets 2 (bolletjes): paarsgewijze Wilcoxon tussen de mineraaltypen.
# Eén figuur per oeverlaag.
drglg_band <- d0[!is.na(drglg), .(p10 = quantile(drglg, 0.1) * 100, p90 = quantile(drglg, 0.9) * 100), by = regio]
x_lim <- d[, .(x_lim = quantile(weerstand, 0.97)), by = sectie]
ow_res <- list()

#' Figuur draagkracht over diepte per regio en klasse
#'
#' Panelen = regio x sectie; lijnen = gemiddelde per klasse (n >= 5 sloten).
#' Sterren rechts: Kruskal-Wallis tussen de klassen binnen regio, sectie en
#' diepte (Holm over de dieptebakken). Bolletjes (standaard): oost tegen west
#' binnen de klasse (Wilcoxon, Holm over de dieptebakken); gevuld = significant.
#' Zo meten sterren en bolletjes iets anders.
#'
#' @param kol Kolom in `d` met de klasse.
#' @param niveaus Volgorde van de klassen.
#' @param kleuren Named vector met een kleur per klasse.
#' @param titel_leg Titel van de kleurlegenda.
#' @param uitleg Uitleg van de klassen voor het bijschrift (eindigt zonder punt).
#' @param bestand Bestandsnaam van de figuur (zonder map).
#' @param sleutel Naam voor de uitvoertabellen.
#' @param continu Optioneel: kolom in `d` met de doorlopende variabele achter
#'   de klassen. Dan komen de sterren uit een Spearman-correlatie met die
#'   variabele (sterker dan Kruskal-Wallis tussen klassen bij een gradiënt).
#' @param secties_tonen Secties (panelen) die in de figuur komen.
#' @param bolletjes Standaard 'oost_west'. 'paren' = gevuld als de klasse van minstens één andere klasse
#'   verschilt (paarsgewijze Wilcoxon binnen de regio; overlapt met de sterren);
#'   'oost_west' = gevuld als oost en west binnen die klasse verschillen
#'   (Wilcoxon, beide regio's n >= 5, Holm over de dieptebakken per sectie en klasse).
#' @return Tabel met gemiddelden (onzichtbaar); schrijft de figuur.
fig_oost_west <- function(kol, niveaus, kleuren, titel_leg, uitleg, bestand, sleutel, continu = NULL,
                          bolletjes = c('oost_west', 'paren'), secties_tonen = levels(d$sectie)) {
  bolletjes <- match.arg(bolletjes)
  dk <- d[!is.na(get(kol)) & sectie %in% secties_tonen][, type := factor(as.character(get(kol)), niveaus)][, y := bak_mid[match(diepte, bak_lab)]]
  gem <- dk[, .(gem = mean(weerstand), n = .N), by = .(regio, type, sectie, diepte, y)][n >= 5]
  kw_r <- if (is.null(continu)) {
    dk[, .(p = { tt <- table(droplevels(type)); ok <- names(tt)[tt >= 5]
                 if (length(ok) >= 2L) kruskal.test(weerstand[type %in% ok], droplevels(type[type %in% ok]))$p.value else NA_real_ }),
       by = .(regio, sectie, diepte, y)]
  } else {
    dk[!is.na(get(continu)), { ct <- suppressWarnings(cor.test(get(continu), weerstand, method = 'spearman'))
                               .(rho = unname(ct$estimate), p = ct$p.value) }, by = .(regio, sectie, diepte, y)]
  }
  ster_tekst <- if (is.null(continu)) {
    'Sterren rechts: verschil tussen de klassen binnen de regio\n(Kruskal-Wallis, Holm over de dieptebakken; '
  } else {
    paste0('Sterren rechts: Spearman-correlatie met ', continu_lab[[continu]], ' binnen de regio\n(Holm over de dieptebakken; ')
  }
  kw_r[, p_holm := p.adjust(p, 'holm'), by = .(regio, sectie)]
  kw_r <- merge(kw_r, x_lim, by = 'sectie')[, lab := fifelse(ster(p_holm) != '', ster(p_holm), fifelse(!is.na(p) & p < 0.05, '(*)', ''))]
  paar <- dk[, {
    tt <- table(droplevels(type)); ok <- names(tt)[tt >= 5]
    if (length(ok) < 2L) NULL else {
      cmb <- combn(ok, 2)
      .(type_a = cmb[1, ], type_b = cmb[2, ],
        p = apply(cmb, 2, function(pr) wilcox.test(weerstand[type == pr[1]], weerstand[type == pr[2]], exact = FALSE)$p.value))
    }
  }, by = .(regio, sectie, diepte)]
  paar[, p_holm := p.adjust(p, 'holm'), by = .(regio, sectie)]
  # oost tegen west binnen elke klasse (zelfde uitkomst in beide regiopanelen)
  ow <- dk[, .(n_w = sum(regio == 'West'), n_no = sum(regio == 'Noordoost'),
               p = if (min(sum(regio == 'West'), sum(regio == 'Noordoost')) >= 5)
                 wilcox.test(weerstand ~ droplevels(regio), exact = FALSE)$p.value else NA_real_),
           by = .(type, sectie, diepte)]
  ow[, p_holm := p.adjust(p, 'holm'), by = .(sectie, type)]
  per_type <- if (bolletjes == 'paren') {
    rbind(paar[, .(regio, sectie, diepte, type = type_a, p_holm, p)], paar[, .(regio, sectie, diepte, type = type_b, p_holm, p)])[
      , .(p_min = min(p_holm), p_ruw = min(p)), by = .(regio, sectie, diepte, type)]
  } else {
    rbindlist(lapply(regio_niveaus, function(r) ow[, .(regio = factor(r, regio_niveaus), sectie, diepte, type, p_min = p_holm, p_ruw = p)]))
  }
  gem <- merge(gem, per_type[, type := factor(type, niveaus)], by = c('regio', 'sectie', 'diepte', 'type'), all.x = TRUE)
  bol_titel <- if (bolletjes == 'paren') 'Verschil met andere klasse' else 'Oost tegen west binnen de klasse'
  bol_tekst <- if (bolletjes == 'paren') {
    paste0('Gevuld bolletje met zwarte rand: deze klasse verschilt op die diepte ',
           'van minstens één andere klasse (paarsgewijze Wilcoxon, Holm over paren en dieptebakken).\n',
           'Ingekleurd bolletje zonder zwarte rand: alleen p < 0,05 zonder correctie.\n')
  } else {
    paste0('Gevuld bolletje met zwarte rand: oost en west verschillen ',
           'binnen deze klasse op die diepte (Wilcoxon, Holm over de dieptebakken).\n',
           'Ingekleurd bolletje zonder zwarte rand: alleen p < 0,05 zonder correctie.\n')
  }
  sig_niveaus <- c('significant', 'zonder correctie', 'niet significant')
  gem[, sig_type := factor(fcase(!is.na(p_min) & p_min < 0.05, 'significant',
                                 !is.na(p_ruw) & p_ruw < 0.05, 'zonder correctie',
                                 default = 'niet significant'), sig_niveaus)]
  gem[, `:=`(rand_pt = fifelse(sig_type == 'significant', 'zwart', as.character(type)),
             vul_pt = fifelse(sig_type == 'niet significant', 'open', as.character(type)))]
  n_rt <- unique(dk[, .(SlootID, regio, type)])[, .N, keyby = .(regio, type)]
  n_tekst <- n_rt[, .(t = paste0(regio[1], ': ', paste(sprintf('%s %d', type, N), collapse = ', '))), by = regio][, paste(t, collapse = if (length(niveaus) > 3) ';\n' else '; ')]
  lab_r <- unique(dk[, .(SlootID, regio)])[, .N, keyby = regio][, .(regio, lab = sprintf('%s (n = %d)', regio, N))]
  lab_r <- setNames(lab_r$lab, as.character(lab_r$regio))
  pts <- merge(dk, x_lim, by = 'sectie')[weerstand <= x_lim]
  p <- ggplot() +
    geom_rect(data = drglg_band, aes(xmin = -Inf, xmax = Inf, ymin = p10, ymax = p90), fill = 'lightblue', alpha = 0.3) +
    geom_point(data = pts, aes(x = weerstand, y = y), colour = 'grey75', alpha = 0.5, size = 0.6,
               position = position_jitter(width = 0, height = 2, seed = 1)) +
    geom_vline(xintercept = 0.5, colour = 'red', linetype = 'dotted', linewidth = 0.7) +
    geom_path(data = gem, aes(x = gem, y = y, colour = type, group = type), linewidth = 0.9) +
    geom_point(data = gem, aes(x = gem, y = y, colour = rand_pt, fill = vul_pt, size = sig_type), shape = 21, stroke = 1,
               show.legend = TRUE) +  # ook een sleutel voor 'significant' als die niet voorkomt
    geom_text(data = kw_r, aes(x = x_lim, y = y, label = lab), hjust = 1, size = 3, colour = 'grey30') +
    geom_blank(data = x_lim[sectie %in% secties_tonen], aes(x = x_lim)) +
    facet_grid(regio ~ sectie, scales = 'free_x', labeller = labeller(regio = as_labeller(lab_r))) +
    scale_y_reverse(name = 'Diepte (cm)', breaks = seq(0, 80, 20), limits = c(82, -2)) +
    scale_x_continuous(name = 'Indringingsweerstand (MPa)', labels = nl_num, limits = c(0, NA), expand = expansion(mult = c(0, 0.04))) +
    scale_colour_manual(values = c(kleuren, zwart = 'black'), breaks = names(kleuren), name = titel_leg) +
    scale_fill_manual(values = c(kleuren, open = 'white'), guide = 'none') +
    scale_size_manual(values = c(significant = 3.6, 'zonder correctie' = 2, 'niet significant' = 2), name = bol_titel,
                      labels = c(significant = 'p < 0,05 (Holm)', 'zonder correctie' = 'p < 0,05 (ongecorrigeerd)',
                                 'niet significant' = 'niet significant'), drop = FALSE) +
    guides(colour = guide_legend(order = 1, nrow = if (length(niveaus) > 3) 2 else 1, override.aes = list(linewidth = 1.2, size = 2)),
           size = guide_legend(order = 2, override.aes = list(colour = c('black', 'grey40', 'grey40'), fill = c('grey40', 'grey40', 'white')))) +
    labs(caption = paste0('Lijnen: gemiddelde per klasse (n ≥ 5 sloten); grijze punten: sloten (boven P97 per sectie niet getoond); lichtblauw: drooglegging P10–P90;\n',
                          'rode stippellijn: kritische draagkracht voor beweiding (0,5 MPa). ', ster_tekst,
                          '*** p < 0,001, ** p < 0,01, * p < 0,05; (*) p < 0,05 alleen zonder correctie).\n', bol_tekst, uitleg, '.\n',
                          'Laatste dieptebak 50–80 cm. Aantal sloten per klasse: ', n_tekst, '.')) +
    theme_NMI(base_size = 10) +
    theme(legend.position = 'bottom', legend.box = 'vertical', legend.spacing.y = unit(0, 'cm'),
          panel.grid.major = element_line(colour = 'grey88', linewidth = 0.3),
          plot.caption = element_text(hjust = 0, size = 6.5))
  controleer_aantallen(unique(dk[, .(SlootID, Gebiedsnaam)]), script_naam, bestand,
                       subset_reden = paste('sloten met penetrometer en', kol))
  bewaar_figuur(p, paste0(out_dir, bestand), width = 17, height = 14)
  ow_res[[sleutel]] <<- list(gem = gem[, figuur := sleutel], kw = kw_r[, figuur := sleutel], paar = paar[, figuur := sleutel],
                             ow = ow[, figuur := sleutel])
  invisible(gem)
}
# Figuren per mineraaltype (draagkracht_diepte_oost_west_mineraal_*.png) vervallen (niet in het eindrapport).
# Figuur draagkracht_diepte_cn_oost_west.png (C/N-klasse) vervallen: niet in het eindrapport van 3 dec 2026.
# TOC-klassen van de oeverlaag 0–25 cm: het TOC-effect is een gradiënt die vooral
# onder de veengrens van 300 g/kg speelt; de mineraaltypen splitsen daar op Si/Al
# (geen effect), waardoor het TOC-effect in die figuur niet zichtbaar wordt.
continu_lab <- c(toc_top = 'TOC 0–25 cm')
d[, toc_kl := factor(fcase(toc_top < 150, '< 150', toc_top < 300, '150–300', toc_top >= 300, '≥ 300'), c('< 150', '150–300', '≥ 300'))]
kleuren_toc <- c('< 150' = palette_nmi()[['nmi_lgreen']], '150–300' = palette_nmi()[['nmi_orange']], '≥ 300' = palette_nmi()[['nmi_brown']])
fig_oost_west('toc_kl', names(kleuren_toc), kleuren_toc, 'TOC oever 0–25 cm (g/kg)',
              'TOC < 150 g/kg: veel minerale bijmenging (OS < circa 30%); 150–300 g/kg: matig; ≥ 300 g/kg: veen met weinig bijmenging',
              'draagkracht_diepte_oost_west_toc_0_25.png', 'toc_top', continu = 'toc_top')
# Mengtypen: TOC-klasse gecombineerd met Si/Al (klei- of zandbijmenging), oeverlaag 0–25 cm.
# Kleur = aard van de bijmenging (blauw klei, groen zand), donker = meer bijmenging.
kleuren_meng <- setNames(c(palette_nmi()[['nmi_brown']], palette_nmi()[['nmi_turkois']], palette_nmi()[['nmi_blue']],
                           palette_nmi()[['nmi_lgreen']], palette_nmi()[['nmi_dgreen']]), meng_niveaus)
fig_oost_west('meng_top', meng_niveaus, kleuren_meng, 'Bijmenging oever 0–25 cm',
              'Veen: TOC ≥ 300 g/kg; klei: Si/Al < 4; zand: Si/Al ≥ 4; TOC < 150 g/kg: veel minerale bijmenging, 150–300 g/kg: matig (TOC in g/kg)',
              'draagkracht_diepte_oost_west_mengtype_0_25.png', 'meng_top')
fwrite(rbindlist(lapply(ow_res, `[[`, 'gem')), 'output/draagkracht_oost_west_gemiddelden.csv', sep = ';', dec = ',')
fwrite(rbindlist(lapply(ow_res, `[[`, 'kw'), fill = TRUE), 'output/draagkracht_oost_west_kw.csv', sep = ';', dec = ',')
fwrite(rbindlist(lapply(ow_res, `[[`, 'paar')), 'output/draagkracht_oost_west_paren.csv', sep = ';', dec = ',')
fwrite(rbindlist(lapply(ow_res, `[[`, 'ow')), 'output/draagkracht_oost_west_regio_binnen_klasse.csv', sep = ';', dec = ',')


## 7) samenvatting in de console ---------------------------------------------------------
message('sloten met penetrometer: ', uniqueN(d$SlootID), ' (', paste(d[, uniqueN(SlootID), by = regio][, paste(regio, V1)], collapse = ', '), ')')
print(controle); print(typen)
print(dcast(kw[, .(term, sectie, diepte, p = signif(p_holm, 2))], term + sectie ~ diepte, value.var = 'p'))
print(dcast(cont[, .(laag, monsters, term, sectie, diepte, txt = sprintf('%+.0f%% (%s)', procent_per_sd, signif(p_holm, 2)))],
            laag + monsters + term + sectie ~ diepte, value.var = 'txt'))
print(cont[, .(sd_x = round(mean(sd_x), 1)), by = .(laag, monsters, term)])
print(dcast(samen[, .(term, sectie, diepte, txt = sprintf('%s | %s', signif(p_holm_regio, 2), signif(p_holm_gebied, 2)))],
            term + sectie ~ diepte, value.var = 'txt'))
print(unique(samen[, .(sectie, diepte, n, icc = round(icc_gebied, 2))]))
for (k in names(klassen)) print(dcast(prof[term == k, .(sectie, diepte, klasse, m = round(mediaan, 2))], sectie + diepte ~ klasse, value.var = 'm'))
print(unique(d0[!is.na(trofie_cn), .(SlootID, trofie_cn, vd_klasse)])[, .N, keyby = .(trofie_cn, vd_klasse)] |> dcast(trofie_cn ~ vd_klasse, value.var = 'N'))
