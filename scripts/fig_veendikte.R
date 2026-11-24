# Veendikte op de slootlocaties en de relatie met draagkracht op diepte.
#
# Bron veendikte: landelijke veendiktekaart van Rijkswaterstaat/NOBV
# (100 m-raster, dikte van het veenpakket in m, afgeleid van de BRO-bodemkaart,
# NL3D en GeoTOP; bronversies december 2024), gedownload van
# https://downloads.rijkswaterstaatdata.nl/water_en_bodem_ro_raster/veendikte_kaart.tif
# en opgeslagen als GIS/veendikte_kaart_RWS_NOBV_2024.tif. De BRO zelf biedt
# via PDOK geen veendiktelaag.
#
# Berekening per sloot: mediaan van de rastercellen binnen 100 m rond het
# startpunt van het traject (dat zijn de percelen naast de sloot), omgerekend
# naar cm. Draagkracht: per sloot gemiddeld over jaren (10-cm-bakken uit
# abio_proj). Regio-indeling als in fig_veentypering.R.
# Standalone: leest abio_proj.rds en veentypering_sloot.rds, hoeft niet na
# main_veest.R. Output: veendikte_sloot.rds (rapportmap) en
# veendikte_draagkracht.png (veentypering-map).

library(data.table)
library(ggplot2)
library(sf)
library(terra)
library(patchwork)
library(NMI.Themes)
source('scripts/functions/functions_veest.R', encoding = 'UTF-8')  # bepaal_regio, kleuren_regio, controleer_aantallen
script_naam <- 'scripts/fig_veendikte.R'

workspace <- paste0(Sys.getenv('NMI-SITE'), '/O 1900 - O 2000/1922.N.23 VeeST vwsloot vd toekomst/05. Data/')
rds_dir <- paste0(workspace, 'output/rapport/')
out_dir <- paste0(workspace, 'output/AlleGebieden/veentypering/')
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
tif <- paste0(workspace, 'GIS/veendikte_kaart_RWS_NOBV_2024.tif')

abio <- as.data.table(readRDS(paste0(rds_dir, 'abio_proj.rds')))
abio <- abio[WP %in% c('WP1', 'WP2') & !is.na(SlootID) & !is.na(Gebiedsnaam)]
sel_ids <- abio[MeenemenDataAnalyse_totaal == 'ja', unique(SlootID)]  # WP1-analyseselectie (193)
nl_num <- scales::label_number(decimal.mark = ',', big.mark = '.')
num <- function(x) suppressWarnings(as.numeric(x))
buffer_m <- 100
# Penetrometerbakken: een ontbrekende bak is NA (fill = NA in
# data_import_ppr.R, 20-11-2026); 0 MPa is een echte meting (zeer slappe
# grond) en telt mee. Bak (50,85] is feitelijk 50-80 cm.
num_dk <- num

## 1) per sloot: coördinaten, draagkracht, veendikte --------------------------------
# Let op: Start_traject_long bevat de breedtegraad en Start_traject_lat de lengtegraad
# Sloten in de analyseselectie: alleen de selectierij; overige WP1/WP2-sloten
# (alleen voor de rds) gemiddeld over de jaren.
abio <- rbind(abio[MeenemenDataAnalyse_totaal == 'ja'], abio[!SlootID %in% sel_ids])
sl <- abio[, .(lat = mean(num(Start_traject_long), na.rm = TRUE),
               lon = mean(num(Start_traject_lat), na.rm = TRUE),
               dk_perceel_diep = mean(num_dk(`perceel_(50,85]`), na.rm = TRUE),
               dk_perceel_top = mean(num_dk(`perceel_[0,10]`), na.rm = TRUE),
               dk_oever_diep = mean(num_dk(`oever_(50,85]`), na.rm = TRUE)),
           by = .(SlootID, Gebiedsnaam)][is.finite(lat) & is.finite(lon)]
for (cc in grep('^dk_', names(sl), value = TRUE)) sl[!is.finite(get(cc)), (cc) := NA_real_]
sl[, regio := bepaal_regio(Gebiedsnaam)]
sl[, selectie := SlootID %in% sel_ids]

r <- rast(tif)
pt <- st_transform(st_as_sf(sl, coords = c('lon', 'lat'), crs = 4326), crs(r))
sl[, veendikte_cm := 100 * terra::extract(r, vect(st_buffer(pt, buffer_m)), fun = median, na.rm = TRUE)[, 2]]
sl[, veendikte_punt_cm := 100 * terra::extract(r, vect(pt))[, 2]]
vt <- as.data.table(readRDS(paste0(rds_dir, 'veentypering_sloot.rds')))[, .(SlootID, trofie, mineraal, type)]
sl <- merge(sl, vt, by = 'SlootID', all.x = TRUE)
saveRDS(sl, paste0(rds_dir, 'veendikte_sloot.rds'))  # alle WP1/WP2-sloten (ook voor R/publicaties)

# Kengetallen, figuren en model alleen voor de WP1-analyseselectie
sl <- sl[selectie == TRUE]
controleer_aantallen(sl, script_naam, 'veendikte per sloot (selectie met coördinaten)')

## 2) kengetallen ---------------------------------------------------------------------
message('veendikte (cm) per regio:')
print(sl[, .(n = .N, p10 = round(quantile(veendikte_cm, .1)), mediaan = round(median(veendikte_cm)), p90 = round(quantile(veendikte_cm, .9)),
             aandeel_lt_120 = round(100 * mean(veendikte_cm < 120))), by = regio])
message('Wilcoxon oost-west: p = ', signif(wilcox.test(veendikte_cm ~ regio, sl)$p.value, 2))
rho <- sl[!is.na(dk_perceel_diep), .(rho = cor(veendikte_cm, dk_perceel_diep, method = 'spearman'),
                                     p = cor.test(veendikte_cm, dk_perceel_diep, method = 'spearman', exact = FALSE)$p.value, n = .N), by = regio]
rho_tot <- sl[!is.na(dk_perceel_diep), cor(veendikte_cm, dk_perceel_diep, method = 'spearman')]
message('Spearman veendikte vs draagkracht perceel 50-80 cm:'); print(rho); message('totaal rho = ', round(rho_tot, 2))

## 3) figuur: veendikte per gebied (links) en tegen draagkracht op diepte (rechts) ----
geb <- sl[, .(n = .N, med = median(veendikte_cm), p25 = quantile(veendikte_cm, .25), p75 = quantile(veendikte_cm, .75)), by = .(regio, Gebiedsnaam)][n >= 3]
geb[, lab := sprintf('%s (%d)', Gebiedsnaam, n)]
geb <- geb[order(regio, med)]
geb[, lab := factor(lab, levels = lab)]
strip_regio <- with(sl[Gebiedsnaam %in% geb$Gebiedsnaam], label_regio_n(regio, SlootID, regel_eind = '\n'))

p_geb <- ggplot(geb, aes(y = lab, x = med, colour = regio)) +
  geom_vline(xintercept = 120, colour = 'grey50', linetype = 'dashed') +
  geom_errorbar(aes(xmin = p25, xmax = p75), orientation = 'y', width = 0.3, linewidth = 0.6) +
  geom_point(size = 2.4) +
  facet_grid(regio ~ ., scales = 'free_y', space = 'free_y', labeller = labeller(regio = strip_regio)) +
  scale_colour_manual(values = kleuren_regio, guide = 'none') +
  scale_x_continuous(labels = nl_num, breaks = seq(0, 600, 100), expand = expansion(mult = c(0.02, 0.05))) +
  labs(x = 'Veendikte (cm)', y = NULL, title = 'Veendikte per gebied',
       subtitle = 'Mediaan en P25–P75 van de sloten; (n) = aantal sloten\nstippellijn = 120 cm (grens bodemkaart: ondergrond binnen boorbereik)') +
  theme_NMI(base_size = 10) +
  theme(panel.grid.minor = element_blank(), strip.text = element_text(face = 'bold'),
        panel.border = element_rect(colour = 'grey60', fill = NA), axis.text.y = element_text(size = 7.5),
        strip.text.y = element_text(angle = -90, size = 8),
        plot.subtitle = element_text(size = 8))

d2 <- sl[!is.na(dk_perceel_diep)]
d2[, vd_plot := pmax(veendikte_cm, 10)]  # 0 cm veen (ondergrond aan maaiveld) weergegeven als 10 cm op de log-as
lab_rho <- rho[, .(regio, lab = sprintf('%s: ρ = %s (p = %s, n = %d)', regio, format(round(rho, 2), decimal.mark = ','),
                                        format(signif(p, 2), decimal.mark = ',', drop0trailing = TRUE, scientific = FALSE), n))]
p_rel <- ggplot(d2, aes(x = vd_plot, y = dk_perceel_diep, colour = regio)) +
  geom_hline(yintercept = 0.5, colour = 'red', linetype = 'dotted') +
  geom_point(alpha = 0.6, size = 1.8) +
  geom_smooth(method = 'lm', formula = y ~ x, se = TRUE, linewidth = 0.9, alpha = 0.15) +
  annotate('text', x = 12, y = Inf, vjust = 1.3, hjust = 0, size = 2.8, colour = 'grey20',
           label = paste(c(lab_rho$lab, sprintf('alle sloten: ρ = %s', format(round(rho_tot, 2), decimal.mark = ','))), collapse = '\n')) +
  scale_x_log10(labels = nl_num, breaks = c(10, 30, 100, 300, 1000)) +
  scale_y_log10(labels = nl_num) +
  scale_colour_manual(values = kleuren_regio, name = NULL, labels = label_regio_n(d2$regio, d2$SlootID, eenheid = 'sloten')) +
  labs(x = 'Veendikte (cm, log-as)', y = 'Draagkracht perceel 50–80 cm (MPa, log-as)',
       title = 'Veendikte en draagkracht op diepte',
       subtitle = paste0('Per sloot; lijnen = lineaire fit op log-log-schaal per regio;\n',
                         'rho = Spearman-rangcorrelatie; rode stippellijn = 0,5 MPa;\n',
                         'veendikte < 10 cm weergegeven als 10')) +
  theme_NMI(base_size = 10) +
  theme(legend.position = 'bottom', panel.grid.minor = element_blank(),
        panel.border = element_rect(colour = 'grey60', fill = NA), plot.subtitle = element_text(size = 8))

p <- p_geb + p_rel + plot_layout(widths = c(1, 1.1)) +
  plot_annotation(caption = sprintf(paste0('Veendikte: landelijke veendiktekaart Rijkswaterstaat/NOBV (100 m-raster, o.b.v. BRO-bodemkaart, NL3D en GeoTOP, bronnen dec. 2024); ',
                                           'mediaan binnen %d m rond het slootstartpunt.\nLinks: %d sloten (gebieden met minstens 3 sloten); ',
                                           'rechts: %d sloten met een penetrometermeting op het perceel op 50–80 cm (%s).'),
                                    buffer_m, sl[Gebiedsnaam %in% geb$Gebiedsnaam, .N], nrow(d2),
                                    paste(sprintf('%s %d', d2[, .N, keyby = regio]$regio, d2[, .N, keyby = regio]$N), collapse = ', ')),
                  theme = theme(plot.caption = element_text(size = 7.5, hjust = 0)))
controleer_aantallen(d2, script_naam, 'veendikte_draagkracht.png (rechts)', subset_reden = 'sloten met penetrometermeting perceel 50-80 cm')
bewaar_figuur(p, paste0(out_dir, 'veendikte_draagkracht.png'), width = 24, height = 15)

## 4) regressiemodel: verklaart veendikte het regioverschil op diepte? ----------------
# Lineair model van log(draagkracht perceel 50-80 cm) per sloot, stapsgewijs
# uitgebreid met voedselrijkdom (arm/midden/rijk, uit veentypering_sloot.rds) en
# log(veendikte). De log maakt de scheve draagkrachtverdeling symmetrischer en
# de coëfficiënten leesbaar als procentuele verschillen (exp(b) - 1); log(veendikte)
# omdat 0,5 tegenover 1 m vermoedelijk meer uitmaakt dan 4 tegenover 4,5 m.
# Gewone lm(), geen gemengd model: sloten uit hetzelfde gebied zijn niet als groep
# meegenomen, dus de p-waarden zijn aan de optimistische kant. Het gaat om de
# verschuiving van het regio-effect, niet om een voorspellend model.
dm <- sl[is.finite(dk_perceel_diep) & dk_perceel_diep > 0 & !is.na(trofie)]
dm[, regio := factor(regio, levels = regio_niveaus)]                   # West = referentie
dm[, trofie := factor(trofie, levels = c('arm', 'midden', 'rijk'))]
dm[, log_veendikte := log(pmax(veendikte_cm, 10))]                      # 0 cm veen afgetopt op 10 cm

modellen <- list(
  'regio'                            = log(dk_perceel_diep) ~ regio,
  'regio + voedselrijkdom'           = log(dk_perceel_diep) ~ regio + trofie,
  'regio + log(veendikte)'           = log(dk_perceel_diep) ~ regio + log_veendikte,
  'regio + voedselrijkdom + log(veendikte)' = log(dk_perceel_diep) ~ regio + trofie + log_veendikte,
  'regio x log(veendikte) + voedselrijkdom'  = log(dk_perceel_diep) ~ regio * log_veendikte + trofie
)

#' Coëfficiënten van een lm als tabel
#'
#' @param m lm-object
#' @param naam modelnaam
#' @return data.table met term, coëfficiënt, procentueel effect (exp(b) - 1), p, R2 en n
coef_tabel <- function(m, naam) {
  cf <- summary(m)$coefficients
  data.table(model = naam, term = rownames(cf), b = cf[, 1], effect_pct = 100 * (exp(cf[, 1]) - 1),
             p = cf[, 4], r2 = summary(m)$r.squared, n = nobs(m))[term != '(Intercept)']
}
fits <- lapply(modellen, function(f) lm(f, data = dm))
veendikte_model <- rbindlist(Map(coef_tabel, fits, names(fits)))
veendikte_model[, term := fcase(
  term == 'regioNoordoost', 'regio: noordoost t.o.v. west',
  term == 'trofiemidden', 'voedselrijkdom: midden t.o.v. arm',
  term == 'trofierijk', 'voedselrijkdom: rijk t.o.v. arm',
  term == 'log_veendikte', 'log(veendikte)',
  term == 'regioNoordoost:log_veendikte', 'regio x log(veendikte)',
  default = term)]
veendikte_model[, c('b', 'effect_pct', 'p', 'r2') := .(round(b, 3), round(effect_pct, 1), signif(p, 2), round(r2, 3))]
message('regressiemodel log(draagkracht perceel 50-80 cm), n = ', nobs(fits[[1]]), ' sloten:')
print(veendikte_model)
# effect per verdubbeling van de veendikte in het volledige model
b_vd <- coef(fits[['regio + voedselrijkdom + log(veendikte)']])[['log_veendikte']]
message('per verdubbeling veendikte: ', round(100 * (2^b_vd - 1), 1), ' % draagkracht')
saveRDS(list(tabel = veendikte_model, fits = fits, data = dm[, .(SlootID, Gebiedsnaam, regio, trofie, veendikte_cm, dk_perceel_diep)]),
        paste0(rds_dir, 'veendikte_model.rds'))

## 5) draagkracht over diepte per veendikteklasse, lijnen per voedselrijkdom -------
# Zelfde opzet als draagkracht_diepte_oost_west.png (fig_veentypering.R), maar
# met veendikteklassen als panelen in plaats van regio: veendikte verklaart het
# regioverschil in draagkracht op diepte (zie het model hierboven: het
# regio-effect valt weg met log(veendikte)). Klassen: < 120 cm (grens
# bodemkaart: ondergrond binnen boorbereik), 120-300 cm en >= 300 cm.
# Let op: veendikte en regio overlappen sterk (in noordoost geen sloot >= 300
# cm, in west geen < 40 cm). Per sloot de selectierij (analyseselectie).
# Toets 1 (sterren rechts): Kruskal-Wallis arm/midden/rijk binnen de klasse.
# Toets 2 (bolletjes): Kruskal-Wallis tussen de drie veendikteklassen binnen
# één voedselrijkdomklasse.
bakken <- c('[0,10]', '(10,20]', '(20,30]', '(30,40]', '(40,50]', '(50,85]')
bak_mid <- c(5, 15, 25, 35, 45, 65)
kol_dk <- c(paste0('oever_', bakken), paste0('perceel_', bakken))
vd_niveaus <- c('< 120 cm', '120–300 cm', '≥ 300 cm')
kleuren_trofie <- c(arm = palette_nmi()[['nmi_orange']], midden = palette_nmi()[['nmi_dgrey']], rijk = palette_nmi()[['nmi_dgreen']])
ster <- function(p) fifelse(is.na(p), '', fifelse(p < 0.001, '***', fifelse(p < 0.01, '**', fifelse(p < 0.05, '*', 'n.s.'))))

dsel <- abio[MeenemenDataAnalyse_totaal == 'ja', c('SlootID', 'drglg', kol_dk), with = FALSE]
for (cc in c('drglg', kol_dk)) set(dsel, j = cc, value = num(dsel[[cc]]))
dsel <- merge(dsel, sl[, .(SlootID, Gebiedsnaam, regio, trofie, veendikte_cm)], by = 'SlootID')
dsel[, vd_klasse := factor(fcase(veendikte_cm < 120, vd_niveaus[1], veendikte_cm < 300, vd_niveaus[2],
                                 default = vd_niveaus[3]), levels = vd_niveaus)]
message('veendikteklasse x regio (selectie):'); print(dsel[, .N, keyby = .(vd_klasse, regio)])
dkv <- melt(dsel[!is.na(trofie)], id.vars = c('SlootID', 'Gebiedsnaam', 'regio', 'trofie', 'veendikte_cm', 'vd_klasse', 'drglg'),
            measure.vars = kol_dk, variable.name = 'kolom', value.name = 'weerstand')[!is.na(weerstand)]
dkv[, sectie := factor(sub('_.*', '', kolom), c('oever', 'perceel'), c('Oever', 'Perceel'))]
dkv[, diepte := bak_mid[match(sub('^[a-z]+_', '', kolom), bakken)]]

gem_vt <- dkv[, .(gem = mean(weerstand), n = .N), by = .(vd_klasse, trofie, sectie, diepte)][n >= 5]
kw_vt <- dkv[, .(p = if (uniqueN(trofie) >= 2L && min(table(trofie)) >= 5) kruskal.test(weerstand, trofie)$p.value else NA_real_),
             by = .(vd_klasse, sectie, diepte)][, lab := ster(p)]
kw_vd <- dkv[, .(p_vd = if (uniqueN(vd_klasse) >= 2L) kruskal.test(weerstand, vd_klasse)$p.value else NA_real_),
             by = .(trofie, sectie, diepte)]
gem_vt <- merge(gem_vt, kw_vd, by = c('trofie', 'sectie', 'diepte'), all.x = TRUE)
gem_vt[, toets2 := factor(fifelse(!is.na(p_vd) & p_vd < 0.05, 'significant', 'niet significant'), levels = c('significant', 'niet significant'))]
gem_vt[, rand_pt := fifelse(toets2 == 'significant', 'zwart', as.character(trofie))]
gem_vt[, vul_pt := fifelse(toets2 == 'significant', as.character(trofie), 'open')]
message('toets 2, verschil tussen veendikteklassen per voedselrijkdom en diepte:')
print(unique(gem_vt[, .(sectie, diepte, trofie, p_vd = signif(p_vd, 2))])[order(sectie, trofie, diepte)])
message('zonder onderscheid in voedselrijkdom (gemiddelde per klasse < 120 / 120-300 / >= 300 cm):')
print(dkv[, .(p = signif(kruskal.test(weerstand, vd_klasse)$p.value, 2),
              gem = paste(round(tapply(weerstand, vd_klasse, mean), 2), collapse = ' / ')), by = .(sectie, diepte)][order(sectie, diepte)])

n_klasse <- unique(dkv[, .(SlootID, vd_klasse)])[, .N, keyby = vd_klasse]
lab_vd <- setNames(sprintf('Veendikte %s (n = %d sloten)', n_klasse$vd_klasse, n_klasse$N), as.character(n_klasse$vd_klasse))
drglg_band_vd <- dsel[!is.na(trofie) & !is.na(drglg), .(p10 = quantile(drglg, 0.1) * 100, p90 = quantile(drglg, 0.9) * 100), by = vd_klasse]
x_max_vd <- as.numeric(quantile(dkv$weerstand, 0.98))
n_vd <- dkv[, uniqueN(SlootID)]
regio_per_klasse <- unique(dkv[, .(SlootID, vd_klasse, regio)])[, .N, keyby = .(vd_klasse, regio)][
  , .(tekst = paste(paste(regio, N), collapse = ', ')), keyby = vd_klasse]
bijschrift_vd <- paste0(
  sprintf('Per sloot de meting uit de analyseselectie, 10-cm-dieptebakken (laatste bak 50–80 cm); %d sloten met een gemeten veentype.\n', n_vd),
  sprintf('Veendikte: veendiktekaart RWS/NOBV, mediaan binnen %d m rond het slootstartpunt.\nKlassen overlappen met de regio: ', buffer_m),
  paste(sprintf('%s: %s', regio_per_klasse$vd_klasse, regio_per_klasse$tekst), collapse = '; '), '.')

p_dk_vd <- ggplot() +
  geom_rect(data = drglg_band_vd, aes(xmin = -Inf, xmax = Inf, ymin = p10, ymax = p90), fill = 'lightblue', alpha = 0.3) +
  geom_point(data = dkv, aes(x = weerstand, y = diepte), colour = 'grey75', alpha = 0.5, size = 0.8,
             position = position_jitter(width = 0, height = 2, seed = 1)) +
  geom_path(data = gem_vt, aes(x = gem, y = diepte, colour = trofie), linewidth = 1) +
  geom_point(data = gem_vt, aes(x = gem, y = diepte, colour = rand_pt, fill = vul_pt, shape = toets2, size = toets2), stroke = 1.2) +
  geom_vline(xintercept = 0.5, colour = 'red', linetype = 'dotted', linewidth = 0.8) +
  geom_text(data = kw_vt, aes(x = x_max_vd, y = diepte, label = lab), hjust = 1, size = 3, colour = 'grey30') +
  facet_grid(sectie ~ vd_klasse, labeller = labeller(vd_klasse = lab_vd)) +
  scale_y_reverse(name = 'Diepte (cm)', breaks = seq(0, 80, 20), limits = c(80, 0)) +
  scale_x_continuous(name = 'Indringingsweerstand (MPa)', labels = nl_num) +
  coord_cartesian(xlim = c(0, x_max_vd)) +
  scale_colour_manual(values = c(kleuren_trofie, zwart = 'black'), breaks = names(kleuren_trofie),
                      name = 'Voedselrijkdom veen (25–50 cm)') +
  scale_fill_manual(values = c(kleuren_trofie, open = 'white'), guide = 'none') +
  scale_size_manual(values = c(significant = 4.5, 'niet significant' = 2.6), guide = 'none') +
  scale_shape_manual(values = c(significant = 21, 'niet significant' = 21), drop = FALSE,
                     name = 'Toets 2 (verschil tussen veendikteklassen binnen de voedselrijkdomklasse)',
                     labels = c(significant = 'gevuld, zwarte rand: significant (p < 0,05)', 'niet significant' = 'open: niet significant')) +
  guides(colour = guide_legend(order = 1, override.aes = list(shape = NA, linewidth = 1.2)),
         shape = guide_legend(order = 2, nrow = 2, override.aes = list(colour = c('black', 'grey40'), fill = c('grey40', 'white'), size = c(4.5, 2.6), stroke = 1.2))) +
  labs(title = 'Draagkracht over diepte per veendikte en voedselrijkdom van het veen',
       subtitle = paste0('Lijnen = gemiddelde per voedselrijkdomklasse (n ≥ 5 sloten); lichtblauw = drooglegging P10–P90 per veendikteklasse;\n',
                         'rode stippellijn = kritische draagkracht (0,5 MPa). Twee verschillende toetsen per diepte:\n',
                         'Toets 1 (sterren rechts in het paneel): verschil tussen arm, midden en rijk BINNEN de veendikteklasse\n',
                         '   (Kruskal-Wallis; *** p < 0,001, ** p < 0,01, * p < 0,05, n.s. niet significant)\n',
                         'Toets 2 (bolletjes op de lijn): verschil tussen de drie veendikteklassen BINNEN één voedselrijkdomklasse\n',
                         '   (Kruskal-Wallis; gevuld bolletje met zwarte rand = p < 0,05, open bolletje = niet significant; zelfde uitkomst in alle panelen)'),
       caption = bijschrift_vd) +
  theme_NMI(base_size = 11) + hulplijnen_nmi() +
  theme(legend.position = 'bottom', legend.box = 'vertical', legend.spacing.y = unit(0, 'cm'),
        legend.title = element_text(size = 9.5), legend.text = element_text(size = 9.5),
        plot.subtitle = element_text(size = 8.5, lineheight = 1.1),
        plot.caption = element_text(hjust = 0, size = 8), plot.caption.position = 'plot',
        panel.grid.major.x = element_line(colour = 'grey85', linewidth = 0.3),
        strip.text = element_text(face = 'bold'), panel.border = element_rect(colour = 'grey60', fill = NA))
controleer_aantallen(unique(dkv[, .(SlootID, Gebiedsnaam)]), script_naam, 'draagkracht_diepte_veendikte.png',
                     subset_reden = 'sloten met typering en minstens één penetrometermeting (oever of perceel)')
bewaar_figuur(p_dk_vd, paste0(out_dir, 'draagkracht_diepte_veendikte.png'), width = 24, height = 19)
# Versie voor de samenvatting zonder de losse metingen
p_dk_vd_sv <- p_dk_vd
p_dk_vd_sv$layers <- p_dk_vd_sv$layers[!vapply(p_dk_vd_sv$layers, function(l) inherits(l$geom, 'GeomPoint') && identical(l$aes_params$colour, 'grey75'), logical(1))]
p_dk_vd_sv <- p_dk_vd_sv + labs(caption = paste0(bijschrift_vd, ' Losse metingen niet getoond.'))
bewaar_figuur(p_dk_vd_sv, paste0(out_dir, 'draagkracht_diepte_veendikte_samenvatting.png'), width = 24, height = 19)

## 6) redox per veendikteklasse en voedselrijkdom -----------------------------------
# Redox omgerekend naar pH 7 (slib_redox_pH7, water_redox_pH7 in abio_proj), per
# sloot de selectierij. Boxplots per veendikteklasse, kleur = voedselrijkdom.
# Toetsen: Kruskal-Wallis tussen veendikteklassen en tussen voedselrijkdom-
# klassen (in de paneelkop) en arm/midden/rijk binnen elke veendikteklasse
# (sterren boven de groep). Daarnaast een lineair model redox ~ log(veendikte)
# + voedselrijkdom + regio om de overlap van veendikte met regio te controleren
# (gewone lm, gebieden niet als groep: p-waarden aan de optimistische kant).
redox_vars <- c(slib_redox_pH7 = 'Redox slib bij pH 7 (mV)', water_redox_pH7 = 'Redox oppervlaktewater bij pH 7 (mV)')
rx <- abio[MeenemenDataAnalyse_totaal == 'ja', c('SlootID', names(redox_vars)), with = FALSE]
for (cc in names(redox_vars)) set(rx, j = cc, value = num(rx[[cc]]))
rx <- merge(rx, dsel[, .(SlootID, Gebiedsnaam, regio, trofie, veendikte_cm, vd_klasse)], by = 'SlootID')[!is.na(trofie)]
rxl <- melt(rx, measure.vars = names(redox_vars), variable.name = 'var', value.name = 'redox')[!is.na(redox)]
rxl[, var := factor(var, names(redox_vars))]

rx_kop <- rxl[, .(p_vd = kruskal.test(redox, vd_klasse)$p.value, p_tr = kruskal.test(redox, trofie)$p.value,
                  rho = cor(redox, veendikte_cm, method = 'spearman'), n = uniqueN(SlootID)), by = var]
rx_kop[, kop := sprintf('%s\nveendikte: %s; voedselrijkdom: %s; ρ veendikte = %s (n = %d)', redox_vars[as.character(var)],
                        sub('^$', 'n.s.', ster(p_vd)), sub('^$', 'n.s.', ster(p_tr)), trimws(format(round(rho, 2), decimal.mark = ',')), n)]
rx_kop <- rx_kop[order(var)][, kop := factor(kop, levels = kop)]  # slib boven, water onder
rx_binnen <- rxl[, .(p = if (min(table(droplevels(trofie))) >= 5 && uniqueN(trofie) >= 2) kruskal.test(redox, trofie)$p.value else NA_real_,
                     y = max(redox)), by = .(var, vd_klasse)][, lab := ster(p)]
rxl <- merge(rxl, rx_kop[, .(var, kop)], by = 'var'); rx_binnen <- merge(rx_binnen, rx_kop[, .(var, kop)], by = 'var')
rx_binnen[, y := y + 0.06 * diff(range(rxl$redox[rxl$var == var])), by = var]
rx_mod <- rbindlist(lapply(names(redox_vars), function(v) {
  d <- rx[!is.na(get(v))][, lvd := log(pmax(veendikte_cm, 10))]
  m <- lm(as.formula(paste(v, '~ lvd + trofie + regio')), d)
  cf <- summary(m)$coefficients[-1, , drop = FALSE]
  data.table(var = v, term = rownames(cf), b = round(cf[, 1], 1), p = signif(cf[, 4], 2), r2 = round(summary(m)$r.squared, 2), n = nobs(m))
}))
message('redox: Kruskal-Wallis en Spearman:'); print(rx_kop[, .(var, p_vd = signif(p_vd, 2), p_tr = signif(p_tr, 2), rho = round(rho, 2), n)])
message('redox: mediaan per veendikteklasse x voedselrijkdom:')
print(dcast(rxl[, .(med = round(median(redox))), by = .(var, vd_klasse, trofie)], var + vd_klasse ~ trofie, value.var = 'med'))
message('redox: lm met log(veendikte) + voedselrijkdom + regio (b in mV; lvd per eenheid ln):'); print(rx_mod)
fwrite(rx_mod, 'output/redox_veendikte_model.csv', sep = ';', dec = ',', bom = TRUE)

n_rx <- unique(rxl[, .(SlootID, vd_klasse)])[, .N, keyby = vd_klasse]
p_rx <- ggplot(rxl, aes(x = vd_klasse, y = redox, fill = trofie)) +
  geom_hline(yintercept = 0, colour = 'grey50', linewidth = 0.3) +
  geom_boxplot(position = position_dodge2(preserve = 'single', padding = 0.15), outlier.size = 0.7, outlier.alpha = 0.5, width = 0.75) +
  geom_text(data = rx_binnen, aes(x = vd_klasse, y = y, label = lab), inherit.aes = FALSE, size = 3) +
  facet_wrap(~ kop, ncol = 1, scales = 'free_y') +
  scale_fill_manual(values = kleuren_trofie, name = 'Voedselrijkdom veen (25–50 cm)') +
  scale_x_discrete(labels = setNames(sprintf('Veendikte %s\n(n = %d)', n_rx$vd_klasse, n_rx$N), as.character(n_rx$vd_klasse))) +
  scale_y_continuous(labels = nl_num) +
  labs(x = NULL, y = 'Redoxpotentiaal bij pH 7 (mV)',
       caption = paste0('Per sloot de meting uit de analyseselectie; sloten met een gemeten veentype. Paneelkop: Kruskal-Wallis tussen de drie\n',
                        'veendikteklassen en tussen de drie voedselrijkdomklassen; ρ = Spearman met veendikte (cm). Sterren boven een groep:\n',
                        'verschil arm/midden/rijk binnen de veendikteklasse (*** p < 0,001, ** p < 0,01, * p < 0,05, n.s. niet significant).\n',
                        'Veendikteklassen overlappen met de regio (≥ 300 cm alleen west; < 120 cm grotendeels noordoost).')) +
  theme_NMI(base_size = 10) + hulplijnen_nmi() +
  theme(legend.position = 'top', strip.text = element_text(face = 'bold', size = 9),
        plot.caption = element_text(hjust = 0, size = 8), plot.caption.position = 'plot')
controleer_aantallen(unique(rxl[, .(SlootID, Gebiedsnaam)]), script_naam, 'redox_veendikte_trofie.png',
                     subset_reden = 'sloten met typering en redoxmeting')
bewaar_figuur(p_rx, paste0(out_dir, 'redox_veendikte_trofie.png'), width = 16, height = 18)

## 7) redox per voedselrijkdom (zonder veendikte) -----------------------------------
# Zelfde sloten en metingen als sectie 6, maar alleen arm/midden/rijk. Paneelkop:
# Kruskal-Wallis tussen de drie klassen; sterren boven midden en rijk: paarsgewijze
# Wilcoxon t.o.v. arm (Holm binnen het paneel). Daarnaast lm redox ~ trofie + regio.
rx_tr_kop <- rxl[, .(p_tr = kruskal.test(redox, trofie)$p.value, n = uniqueN(SlootID)), by = var]
rx_tr_kop[, kop2 := sprintf('%s\nverschil voedselrijkdom: %s (n = %d)', redox_vars[as.character(var)],
                            sub('^$', 'n.s.', ster(p_tr)), n)]
rx_tr_kop <- rx_tr_kop[order(var)][, kop2 := factor(kop2, levels = kop2)]
rx_tr_paar <- rxl[, {
  ps <- sapply(c('midden', 'rijk'), function(k) wilcox.test(redox[trofie == k], redox[trofie == 'arm'], exact = FALSE)$p.value)
  .(trofie = c('midden', 'rijk'), p = p.adjust(ps, 'holm'))
}, by = var]
rx_tr_paar <- merge(rx_tr_paar, rxl[, .(y = max(redox)), by = .(var, trofie)], by = c('var', 'trofie'))
rx_tr_paar[, `:=`(lab = sub('^$', 'n.s.', ster(p)), trofie = factor(trofie, levels(rxl$trofie)))]
rx_tr_paar[, y := y + 0.06 * diff(range(rxl$redox[rxl$var == var])), by = var]
rxl2 <- merge(rxl, rx_tr_kop[, .(var, kop2)], by = 'var'); rx_tr_paar <- merge(rx_tr_paar, rx_tr_kop[, .(var, kop2)], by = 'var')
rx_tr_mod <- rbindlist(lapply(names(redox_vars), function(v) {
  m <- lm(as.formula(paste(v, '~ trofie + regio')), rx[!is.na(get(v))])
  cf <- summary(m)$coefficients[-1, , drop = FALSE]
  data.table(var = v, term = rownames(cf), b = round(cf[, 1], 1), p = signif(cf[, 4], 2), r2 = round(summary(m)$r.squared, 2), n = nobs(m))
}))
message('redox per voedselrijkdom: mediaan (alle sloten) en per regio:')
print(dcast(rxl[, .(med = round(median(redox)), n = .N), by = .(var, trofie)], var ~ trofie, value.var = c('med', 'n')))
print(dcast(rxl[, .(med = round(median(redox))), by = .(var, regio, trofie)], var + regio ~ trofie, value.var = 'med'))
print(rx_tr_kop[, .(var, p_tr = signif(p_tr, 2), n)]); print(rx_tr_paar[, .(var, trofie, p = signif(p, 2))])
message('redox: lm voedselrijkdom + regio:'); print(rx_tr_mod)
fwrite(rx_tr_mod, 'output/redox_trofie_model.csv', sep = ';', dec = ',', bom = TRUE)

n_tr <- unique(rxl[, .(SlootID, trofie)])[, .N, keyby = trofie]
p_rx_tr <- ggplot(rxl2, aes(x = trofie, y = redox, fill = trofie)) +
  geom_hline(yintercept = 0, colour = 'grey50', linewidth = 0.3) +
  geom_boxplot(outlier.size = 0.7, outlier.alpha = 0.5, width = 0.6) +
  geom_text(data = rx_tr_paar, aes(x = trofie, y = y, label = lab), inherit.aes = FALSE, size = 3) +
  facet_wrap(~ kop2, ncol = 1, scales = 'free_y') +
  scale_fill_manual(values = kleuren_trofie, guide = 'none') +
  scale_x_discrete(labels = setNames(sprintf('%s\n(n = %d)', n_tr$trofie, n_tr$N), as.character(n_tr$trofie))) +
  scale_y_continuous(labels = nl_num) +
  labs(x = 'Voedselrijkdom veen (25–50 cm)', y = 'Redoxpotentiaal bij pH 7 (mV)',
       caption = paste0('Per sloot de meting uit de analyseselectie; sloten met een gemeten veentype\n',
                        '(n op de as: sloten met slib- of watermeting). Paneelkop: Kruskal-Wallis tussen\n',
                        'arm, midden en rijk. Sterren boven midden en rijk: Wilcoxon t.o.v. arm, Holm-\n',
                        'gecorrigeerd (*** p < 0,001, ** p < 0,01, * p < 0,05, n.s. niet significant).')) +
  theme_NMI(base_size = 10) + hulplijnen_nmi() +
  theme(strip.text = element_text(face = 'bold', size = 9),
        plot.caption = element_text(hjust = 0, size = 8), plot.caption.position = 'plot')
controleer_aantallen(unique(rxl[, .(SlootID, Gebiedsnaam)]), script_naam, 'redox_trofie.png',
                     subset_reden = 'sloten met typering en redoxmeting')
bewaar_figuur(p_rx_tr, paste0(out_dir, 'redox_trofie.png'), width = 14, height = 16)
