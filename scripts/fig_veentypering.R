# Gemeten veentypering (C/N, uitwisselbaar Ca, pH-CaCl2 van de oeverlaag
# 25-50 cm) en drie figuren:
#   1. per gebied, gesplitst in oost en west: overeenkomst slib met de laag
#      25-50 cm en verdeling van het gemeten veentype
#   2. kaart van het gemeten veentype per sloot
#   3. draagkracht (indringingsweerstand) over diepte per gemeten veentype,
#      oever en perceel, met lijnen voor oost en west
# Schrijft ook veentypering_sloot.rds (typering per sloot) naar output/rapport.
#
# Typering op twee assen (laag 25-50 cm):
#  - voedselrijkdom: C/N (omgekeerd) en uitwisselbaar Ca, elk in tertielen
#    gescoord 1-3; som 2-3 = arm, 4 = midden, 5-6 = rijk. pH is bewust
#    weggelaten: die hangt nauwelijks samen met C/N en Ca (eigen PCA-as).
#  - minerale bijmenging: TOC < toc_grens g/kg = 'mineraalrijk' (kleiig of
#    zandig veen), anders 'veen'. TOC is de eenvoudigste maat voor de
#    hoofdas van de PCA (TOC/zand tegenover klei/Si/Al/Fe/Mg).
# Standalone: leest abio_proj.rds, hoeft niet na main_veest.R.

library(data.table)
library(ggplot2)
library(sf)
library(patchwork)
library(NMI.Themes)
source('scripts/functions/functions_veest.R', encoding = 'UTF-8')  # regio_lookup, bepaal_regio, controleer_aantallen
script_naam <- 'scripts/fig_veentypering.R'

workspace <- paste0(Sys.getenv('NMI-SITE'), '/O 1900 - O 2000/1922.N.23 VeeST vwsloot vd toekomst/05. Data/')
rds_dir <- paste0(workspace, 'output/rapport/')
out_dir <- paste0(workspace, 'output/AlleGebieden/veentypering/')
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

abio <- as.data.table(readRDS(paste0(rds_dir, 'abio_proj.rds')))
abio <- abio[WP %in% c('WP1', 'WP2') & !is.na(SlootID) & !is.na(Gebiedsnaam)]

# Kleuren uit het NMI-palet; regio's: kleuren_regio uit functions_veest.R
nmi <- palette_nmi()
kleuren_trofie <- c(arm = nmi[['nmi_orange']], midden = nmi[['nmi_dgrey']], rijk = nmi[['nmi_dgreen']])
kleuren_mineraal <- c(veen = nmi[['nmi_brown']], mineraalrijk = nmi[['nmi_turkois']])
# Zes gecombineerde typen (warm = arm, groen = rijk; donker = veen, licht =
# mineraalrijk); elke sloot valt in precies één type
kleuren_type <- c('arm veen' = nmi[['nmi_orange']], 'arm mineraalrijk' = '#FFB380',
                  'midden veen' = nmi[['nmi_dgrey']], 'midden mineraalrijk' = '#ADADAD',
                  'rijk veen' = nmi[['nmi_dgreen']], 'rijk mineraalrijk' = nmi[['nmi_lgreen']])
toc_grens <- 300  # g C/kg; eronder = mineraalrijk (kleiig/zandig veen)
nl_num <- scales::label_number(decimal.mark = ',', big.mark = '.')
num <- function(x) suppressWarnings(as.numeric(x))

## 1) per sloot: typering, slibovereenkomst, coördinaten, draagkrachtbakken ----
# Kolomnamen uit data_import_ppr.R; de laatste bak heet (50,85] maar de
# penetrologger meet tot 80 cm, dus feitelijk 50-80 cm (midden 65 cm).
bakken <- c('[0,10]', '(10,20]', '(20,30]', '(30,40]', '(40,50]', '(50,85]')
bak_mid <- c(5, 15, 25, 35, 45, 65)
kol_dk <- c(paste0('oever_', bakken), paste0('perceel_', bakken))
kol_xrf <- unlist(lapply(c('SiO2_xrf_g/kg', 'Al2O3_xrf_g/kg', 'TiO2_xrf_g/kg', 'Ga_xrf_mg/kg'),
                         function(s) paste0(s, '_', c('SB', 'OR_25', 'OR_50'))))
kol <- c('A_CN_OF_OR_50', 'CA_CO_mmol+/kg_OR_50', 'pH_CC_OR_50', 'TOC [g/kg]_OR_50', 'drglg',
         'Start_traject_long', 'Start_traject_lat', kol_dk, kol_xrf)
kol <- kol[kol %in% names(abio)]
# Analyseselectie WP1 (193 unieke locaties, één rij per sloot). De
# tertielgrenzen en alle figuren gebruiken alleen deze sloten, en per sloot
# precies de selectierij (MeenemenDataAnalyse_totaal == 'ja'): zo telt een
# WP2-sloot met metingen in 2024-2026 niet met een gemiddelde over jaren (en
# dus niet met metingen buiten de selectie) mee. De overige WP1/WP2-sloten
# krijgen wel een typering (gemiddelde over de jaren, dezelfde grenzen) voor
# veentypering_sloot.rds, die ook de publicaties (R/publicaties) gebruiken.
sel_ids <- abio[MeenemenDataAnalyse_totaal == 'ja', unique(SlootID)]
gem_per_sloot <- function(d) d[, lapply(.SD, function(z) mean(num(z), na.rm = TRUE)), by = .(SlootID, Gebiedsnaam), .SDcols = kol]
sl <- rbind(gem_per_sloot(abio[MeenemenDataAnalyse_totaal == 'ja']),
            gem_per_sloot(abio[!SlootID %in% sel_ids]))
stopifnot(!anyDuplicated(sl$SlootID))
for (cc in kol) sl[is.nan(get(cc)), (cc) := NA_real_]
sl[, regio := bepaal_regio(Gebiedsnaam)]
sl[, selectie := SlootID %in% sel_ids]

# Typering
tert <- function(x) quantile(x, c(1 / 3, 2 / 3), na.rm = TRUE)
grenzen <- list(CN = tert(sl[selectie == TRUE, A_CN_OF_OR_50]), Ca = tert(sl[selectie == TRUE, `CA_CO_mmol+/kg_OR_50`]))
score3 <- function(x, b, omgekeerd = FALSE) {
  k <- 1 + (x > b[1]) + (x > b[2])
  if (omgekeerd) 4 - k else k
}
sl[, score := score3(A_CN_OF_OR_50, grenzen$CN, omgekeerd = TRUE) + score3(`CA_CO_mmol+/kg_OR_50`, grenzen$Ca)]
sl[, trofie := cut(score, c(1, 3, 4, 6), labels = c('arm', 'midden', 'rijk'))]
sl[, mineraal := factor(fifelse(`TOC [g/kg]_OR_50` < toc_grens, 'mineraalrijk', 'veen'), levels = c('veen', 'mineraalrijk'))]
sl[!is.na(trofie) & !is.na(mineraal), type := factor(paste(trofie, mineraal), levels = names(kleuren_type))]
message('tertielgrenzen (selectie): C/N ', paste(round(grenzen$CN, 1), collapse = ' / '),
        ' | Ca ', paste(round(grenzen$Ca), collapse = ' / '), ' | TOC-grens ', toc_grens, ' g/kg')
tel <- function(x) paste(names(table(x)), table(x), collapse = ', ')
message('selectie: ', sum(sl$selectie), ' sloten, waarvan ', sl[selectie == TRUE, sum(!is.na(type))], ' met typering')
message('trofie (selectie): ', tel(sl[selectie == TRUE, trofie]))
message('mineraal (selectie, met trofie): ', tel(sl[selectie == TRUE & !is.na(trofie), mineraal]))
message('type (selectie): ', tel(sl[selectie == TRUE, type]))
message('regio (selectie, met typering): ', tel(sl[selectie == TRUE & !is.na(type), regio]))

# Slibovereenkomst: afstand (log-ratio's, clr) slib tot 0-25 en tot 25-50 cm
xrf_mat <- function(laag) {
  m <- sapply(c('SiO2_xrf_g/kg', 'Al2O3_xrf_g/kg', 'TiO2_xrf_g/kg', 'Ga_xrf_mg/kg'),
              function(s) log(sl[[paste0(s, '_', laag)]]))
  m[!is.finite(m)] <- NA
  m - rowMeans(m)
}
afst <- function(a, b) sqrt(rowSums((a - b)^2))
sb <- xrf_mat('SB')
sl[, delta_clr := afst(sb, xrf_mat('OR_25')) - afst(sb, xrf_mat('OR_50'))]  # > 0: slib lijkt meer op 25-50

saveRDS(sl[, .(SlootID, Gebiedsnaam, regio, selectie, A_CN_OF_OR_50, `CA_CO_mmol+/kg_OR_50`, pH_CC_OR_50, `TOC [g/kg]_OR_50`,
               score, trofie, mineraal, type, delta_clr)],
        paste0(rds_dir, 'veentypering_sloot.rds'))

# Vanaf hier (figuren) alleen de analyseselectie
sl_alle <- sl
sl <- sl[selectie == TRUE]
controleer_aantallen(sl, script_naam, 'selectie veentypering (alle 193)')
controleer_aantallen(sl[!is.na(type)], script_naam, 'veentypering: sloten met typering',
                     subset_reden = 'sloten zonder C/N of uitwisselbaar Ca in de laag 25-50 cm hebben geen typering')
controleer_aantallen(sl[is.finite(delta_clr)], script_naam, 'herkomst slib (Si/Al/Ti/Ga)',
                     subset_reden = 'sloten zonder XRF van slib of een van beide oeverlagen vallen af')

## 2) figuur per gebied, oost en west gesplitst ----------------------------------
geb <- sl[!is.na(type), .(n = .N, pct_25_50 = 100 * mean(delta_clr > 0, na.rm = TRUE)), by = .(Gebiedsnaam, regio)][n >= 4]
controleer_aantallen(sl[!is.na(type) & Gebiedsnaam %in% geb$Gebiedsnaam], script_naam, 'veentypering_per_gebied_oost_west.png',
                     subset_reden = 'sloten met typering, alleen gebieden met minstens 4 getypeerde sloten')
geb[, lab := sprintf('%s (n = %d)', Gebiedsnaam, n)]
geb <- geb[order(regio, pct_25_50)]
geb[, lab := factor(lab, levels = lab)]
geb_type <- sl[!is.na(type) & Gebiedsnaam %in% geb$Gebiedsnaam, .(n_type = .N), by = .(Gebiedsnaam, regio, type)]
geb_type[, aandeel := n_type / sum(n_type), by = Gebiedsnaam]
geb_type <- merge(geb_type, geb[, .(Gebiedsnaam, lab)], by = 'Gebiedsnaam')

thema <- theme_NMI(base_size = 10) +
  theme(panel.grid.minor = element_blank(), strip.text = element_text(face = 'bold'),
        axis.text.y = element_text(size = 8), legend.position = 'bottom')
# aantallen sloten per regio in deze figuur (unieke sloten, niet gebieden)
strip_regio <- as_labeller(with(sl[!is.na(type) & Gebiedsnaam %in% geb$Gebiedsnaam],
                                label_regio_n(regio, SlootID, regel_eind = '\n')))

p_geb_a <- ggplot(geb, aes(x = pct_25_50, y = lab, fill = regio)) +
  geom_col(width = 0.75, show.legend = FALSE) +
  geom_vline(xintercept = 50, colour = 'grey40', linetype = 'dashed') +
  facet_grid(regio ~ ., scales = 'free_y', space = 'free_y', labeller = strip_regio) +
  scale_fill_manual(values = kleuren_regio) +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 25), labels = function(x) paste0(x, '%'),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(x = 'Aandeel sloten waar slib het meest\nop de laag 25–50 cm lijkt', y = NULL,
       title = 'Overeenkomst slib met laag 25–50 cm') + thema

p_geb_b <- ggplot(geb_type, aes(x = aandeel, y = lab, fill = type)) +
  geom_col(width = 0.75, position = position_stack(reverse = TRUE)) +
  facet_grid(regio ~ ., scales = 'free_y', space = 'free_y', labeller = strip_regio) +
  scale_fill_manual(values = kleuren_type, name = 'Gemeten veentype', drop = FALSE) +
  scale_x_continuous(labels = scales::label_percent(decimal.mark = ','), expand = expansion(mult = c(0, 0.02))) +
  labs(x = 'Aandeel sloten per gemeten veentype', y = NULL, title = 'Gemeten veentype') +
  guides(fill = guide_legend(ncol = 3, byrow = TRUE)) +
  thema + theme(axis.text.y = element_blank())

p_geb <- (p_geb_a + p_geb_b + plot_layout(widths = c(1.3, 1), guides = 'collect')) &
  theme(legend.position = 'bottom')
bewaar_figuur(p_geb, paste0(out_dir, 'veentypering_per_gebied_oost_west.png'), width = 22, height = 17)

## 3) kaart gemeten veentype -----------------------------------------------------
# Let op: in abio_proj staat de breedtegraad in Start_traject_long en de
# lengtegraad in Start_traject_lat (kolommen verwisseld). Hier gecorrigeerd.
pt <- sl[!is.na(type) & !is.na(Start_traject_long) & !is.na(Start_traject_lat)]
lon <- if (median(pt$Start_traject_long) > 20) pt$Start_traject_lat else pt$Start_traject_long
lat <- if (median(pt$Start_traject_long) > 20) pt$Start_traject_long else pt$Start_traject_lat
pt_sf <- st_as_sf(data.frame(pt[, .(SlootID, Gebiedsnaam, regio, trofie, mineraal, type)], lon = lon, lat = lat),
                  coords = c('lon', 'lat'), crs = 4326) |> st_transform(28992)
bb <- st_bbox(pt_sf); pad <- 15000
xlim <- c(bb['xmin'] - pad, bb['xmax'] + pad); ylim <- c(bb['ymin'] - pad, bb['ymax'] + pad)
pt_alle <- pt_sf; pt_alle$trofie <- NULL; pt_alle$mineraal <- NULL; pt_alle$type <- NULL  # grijs in elk paneel
n_tr <- table(pt_sf$trofie); n_mi <- table(pt_sf$mineraal)
lab_tr <- setNames(sprintf('%s (n = %d)', names(n_tr), n_tr), names(n_tr))
lab_mi <- setNames(sprintf('%s (n = %d)', names(n_mi), n_mi), names(n_mi))

# Tegellaag per facet: ggspatial wil daarvoor data met de facetvariabelen en
# een mapping van de tegelbron (aesthetic 'type') -- zonder dat komt de kaart
# in een apart NA-paneel terecht.
pdok_url <- 'https://service.pdok.nl/brt/achtergrondkaart/wmts/v2_0/grijs/EPSG:3857/${z}/${x}/${y}.png'
tegels <- CJ(trofie = factor(levels(pt_sf$trofie), levels = levels(pt_sf$trofie)),
             mineraal = factor(levels(pt_sf$mineraal), levels = levels(pt_sf$mineraal)))
tegels[, bron := pdok_url]
# Bepalende kenmerken per paneel (linksboven): tertielgrenzen uit de typering
f1 <- function(x, d = 1) format(round(x, d), decimal.mark = ',', nsmall = d)
# Korte labels (de klassenamen staan al in de paneelkoppen); de precieze
# regels staan in het bijschrift
lab_trofie <- c(arm = 'hoge C/N, weinig Ca',
                midden = 'C/N en Ca gemiddeld',
                rijk = 'lage C/N, veel Ca')
lab_mineraal <- c(veen = 'weinig klei of zand',
                  mineraalrijk = 'klei of zand bijgemengd')
bijschrift <- sprintf(paste0(
  'Voedselrijkdom: C/N en uitwisselbaar Ca van de laag 25–50 cm elk in drie gelijke klassen\n',
  '(C/N-grenzen %s en %s; Ca-grenzen %s en %s mmol+/kg), gescoord 1–3 (C/N omgekeerd)\n',
  'en opgeteld: 2–3 = arm, 4 = midden, 5–6 = rijk.\n',
  'Minerale bijmenging: TOC < %d g/kg = mineraalrijk. Grijze stippen = alle getypeerde sloten.\n',
  '%d van de %d sloten getypeerd; %d sloten zonder C/N, uitwisselbaar Ca of TOC in 25–50 cm.'),
  f1(grenzen$CN[1]), f1(grenzen$CN[2]), f1(grenzen$Ca[1], 0), f1(grenzen$Ca[2], 0), toc_grens,
  nrow(pt), nrow(sl), nrow(sl) - sl[, sum(!is.na(type))])
hoek <- CJ(trofie = factor(levels(pt_sf$trofie), levels = levels(pt_sf$trofie)),
           mineraal = factor(levels(pt_sf$mineraal), levels = levels(pt_sf$mineraal)))
hoek[, lab := paste0(lab_trofie[as.character(trofie)], '\n', lab_mineraal[as.character(mineraal)])]
hoek[, `:=`(x = xlim[1] + 0.02 * diff(xlim), y = ylim[2] - 0.02 * diff(ylim))]

p_kaart <- ggplot() +
  ggspatial::annotation_map_tile(
    data = as.data.frame(tegels), mapping = aes(type = bron),
    cachedir = '/osm_cache', zoomin = 0, progress = 'none', quiet = TRUE) +
  geom_sf(data = pt_alle, colour = 'grey55', size = 1.6, alpha = 0.6) +
  geom_sf(data = pt_sf, aes(fill = type), shape = 21, size = 4, colour = 'black', stroke = 0.4, alpha = 0.95) +
  geom_label(data = as.data.frame(hoek), aes(x = x, y = y, label = lab), hjust = 0, vjust = 1, size = 5.5,
             fill = 'white', alpha = 0.85, linewidth = 0, lineheight = 0.9) +
  facet_grid(mineraal ~ trofie, labeller = labeller(trofie = lab_tr, mineraal = lab_mi)) +
  coord_sf(crs = st_crs(28992), xlim = xlim, ylim = ylim, expand = FALSE) +
  scale_fill_manual(values = kleuren_type, guide = 'none') +
  labs(x = NULL, y = NULL, title = 'Gemeten veentype van de oeverlaag 25–50 cm',
       subtitle = 'Kolommen: voedselrijkdom; rijen: minerale bijmenging',
       caption = bijschrift) +
  theme_NMI(base_size = 20) +
  theme(axis.text = element_blank(), axis.ticks = element_blank(), panel.grid = element_blank(),
        strip.text = element_text(size = 22, face = 'bold'),
        plot.title = element_text(size = 30), plot.subtitle = element_text(size = 22),
        plot.caption = element_text(hjust = 0, size = 17, lineheight = 1.1), plot.caption.position = 'plot')
controleer_aantallen(pt, script_naam, 'veentypering_kaart.png',
                     subset_reden = 'sloten met typering en coördinaten')
bewaar_figuur(p_kaart, paste0(out_dir, 'veentypering_kaart.png'), width = 30, height = 25)

## 4) draagkracht over diepte per gemeten veentype --------------------------------
dk <- melt(sl[!is.na(type), c('SlootID', 'regio', 'trofie', 'mineraal', 'type', 'drglg', kol_dk), with = FALSE],
           id.vars = c('SlootID', 'regio', 'trofie', 'mineraal', 'type', 'drglg'), variable.name = 'kolom', value.name = 'weerstand')
# Ontbrekende bak = NA (fill = NA in data_import_ppr.R); 0 MPa is een echte meting
dk <- dk[!is.na(weerstand)]
dk[, sectie := sub('_.*', '', kolom)]
dk[, bak := sub('^[a-z]+_', '', kolom)]
dk[, diepte := bak_mid[match(bak, bakken)]]
dk[, sectie := factor(sectie, c('oever', 'perceel'), c('Oever', 'Perceel'))]

# Panelen = voedselrijkdom; lijnen = veen / mineraalrijk; stippellijn = alle sloten van die trofieklasse
gem_trofie <- dk[, .(gem = mean(weerstand), n = .N), by = .(trofie, sectie, diepte)]
gem_min <- dk[, .(gem = mean(weerstand), n = .N), by = .(trofie, mineraal, sectie, diepte)][n >= 5]
drglg_band <- sl[!is.na(trofie) & !is.na(drglg), .(p10 = quantile(drglg, 0.1) * 100, p90 = quantile(drglg, 0.9) * 100), by = trofie]
kritieke_draagkracht <- 0.5
n_sloten <- dk[, uniqueN(SlootID)]
x_max <- as.numeric(quantile(dk$weerstand, 0.98))

# Toetsen per sectie en diepte (Kruskal-Wallis): links verschil tussen de drie
# trofieklassen (zelfde label in elk paneel), rechts verschil veen tegen
# mineraalrijk binnen de trofieklasse van het paneel.
kw_tr <- dk[, .(p = kruskal.test(weerstand, trofie)$p.value), by = .(sectie, diepte)]
kw_tr <- kw_tr[, .(trofie = factor(levels(dk$trofie), levels = levels(dk$trofie))), by = .(sectie, diepte, p)]
kw_mi <- dk[, .(p = if (uniqueN(mineraal) == 2L && min(table(mineraal)) >= 5) kruskal.test(weerstand, mineraal)$p.value else NA_real_),
            by = .(sectie, diepte, trofie)]
ster <- function(p) fifelse(is.na(p), '', fifelse(p < 0.001, '***', fifelse(p < 0.01, '**', fifelse(p < 0.05, '*', 'n.s.'))))
kw_tr[, lab := paste0('T: ', ster(p))]; kw_mi[, lab := paste0('M: ', ster(p))]

p_dk <- ggplot() +
  geom_rect(data = drglg_band, aes(xmin = -Inf, xmax = Inf, ymin = p10, ymax = p90), fill = 'lightblue', alpha = 0.3) +
  geom_point(data = dk, aes(x = weerstand, y = diepte), colour = 'grey75', alpha = 0.5, size = 0.8,
             position = position_jitter(width = 0, height = 2, seed = 1)) +
  geom_path(data = gem_min, aes(x = gem, y = diepte, colour = mineraal), linewidth = 0.9) +
  geom_point(data = gem_min, aes(x = gem, y = diepte, colour = mineraal), size = 1.8) +
  geom_path(data = gem_trofie, aes(x = gem, y = diepte), colour = 'black', linetype = 'dashed', linewidth = 1) +
  geom_vline(xintercept = kritieke_draagkracht, colour = 'red', linetype = 'dotted', linewidth = 0.8) +
  geom_text(data = kw_tr, aes(x = x_max * 0.78, y = diepte, label = lab), hjust = 1, size = 2.6, colour = 'grey30') +
  geom_text(data = kw_mi, aes(x = x_max, y = diepte, label = lab), hjust = 1, size = 2.6, colour = 'grey30') +
  facet_grid(sectie ~ trofie, labeller = labeller(trofie = function(x) paste0('Voedselrijkdom: ', x))) +
  scale_y_reverse(name = 'Diepte (cm)', breaks = seq(0, 80, 20), limits = c(80, 0)) +
  scale_x_continuous(name = 'Indringingsweerstand (MPa)', labels = nl_num) +
  coord_cartesian(xlim = c(0, x_max)) +
  scale_colour_manual(values = kleuren_mineraal, name = NULL, labels = c(veen = 'veen (TOC ≥ 300 g/kg)', mineraalrijk = 'mineraalrijk veen (TOC < 300 g/kg)')) +
  labs(title = 'Draagkracht over diepte per gemeten veentype',
       subtitle = paste0('Zwarte stippellijn = gemiddelde per voedselrijkdomklasse; gekleurde lijnen = veen en mineraalrijk veen (n ≥ 5)\n',
                         'Lichtblauw = drooglegging P10–P90; rode stippellijn = kritische draagkracht voor beweiding (0,5 MPa)\n',
                         'T = verschil tussen de drie voedselrijkdomklassen; M = verschil veen/mineraalrijk binnen het paneel\n',
                         '(Kruskal-Wallis; *** p < 0,001, ** p < 0,01, * p < 0,05)'),
       caption = sprintf('Per sloot de meting uit de analyseselectie, 10-cm-dieptebakken (laatste bak 50–80 cm), %d sloten met een gemeten veentype', n_sloten)) +
  theme_NMI(base_size = 11) +
  theme(legend.position = 'bottom', panel.grid.minor = element_blank(),
        strip.text = element_text(face = 'bold'), panel.border = element_rect(colour = 'grey60', fill = NA))
controleer_aantallen(merge(dk[, .(SlootID = unique(SlootID))], sl[, .(SlootID, Gebiedsnaam)], by = 'SlootID'),
                     script_naam, 'draagkracht_diepte_gemeten_veentype.png',
                     subset_reden = 'sloten met typering en minstens één penetrometermeting (oever of perceel)')
bewaar_figuur(p_dk, paste0(out_dir, 'draagkracht_diepte_gemeten_veentype.png'), width = 22, height = 16)

## 4b) draagkracht over diepte per regio, lijnen per voedselrijkdom -----------------
# Panelen = regio (oost/west) x sectie; lijnen = arm/midden/rijk; per diepte de
# Kruskal-Wallis-toets op verschil tussen de drie voedselrijkdomklassen binnen
# die regio.
gem_rt <- dk[, .(gem = mean(weerstand), n = .N), by = .(regio, trofie, sectie, diepte)][n >= 5]
kw_rt <- dk[, .(p = if (uniqueN(trofie) >= 2L && min(table(trofie)) >= 5) kruskal.test(weerstand, trofie)$p.value else NA_real_),
            by = .(regio, sectie, diepte)]
kw_rt[, lab := ster(p)]
# Toets 2: per voedselrijkdomklasse en diepte het verschil oost tegen west
# (Wilcoxon, beide regio's n >= 5). Weergegeven op de lijnpunten: dicht
# bolletje = significant (p < 0,05), open bolletje = niet significant.
wx_ow <- dk[, .(p_ow = if (uniqueN(regio) == 2L && min(table(regio)) >= 5) wilcox.test(weerstand ~ regio)$p.value else NA_real_),
            by = .(trofie, sectie, diepte)]
gem_rt <- merge(gem_rt, wx_ow, by = c('trofie', 'sectie', 'diepte'), all.x = TRUE)
gem_rt[, oost_west := factor(fifelse(!is.na(p_ow) & p_ow < 0.05, 'significant', 'niet significant'),
                             levels = c('significant', 'niet significant'))]
# Opmaak van de bolletjes: significant = groot, gevuld in de trofiekleur met zwarte
# rand; niet significant = klein, open (wit) met rand in de trofiekleur.
gem_rt[, rand_pt := fifelse(oost_west == 'significant', 'zwart', as.character(trofie))]
gem_rt[, vul_pt := fifelse(oost_west == 'significant', as.character(trofie), 'open')]
message('toets 2, oost tegen west per klasse en diepte (p < 0,05):')
print(gem_rt[regio == regio[1] & !is.na(p_ow), .(sectie, diepte, trofie, p_ow = signif(p_ow, 2))][order(sectie, trofie, diepte)])
lab_regio <- label_regio_n(dk$regio, dk$SlootID, eenheid = 'sloten')
drglg_band_regio <- sl[!is.na(trofie) & !is.na(drglg), .(p10 = quantile(drglg, 0.1) * 100, p90 = quantile(drglg, 0.9) * 100), by = regio]

p_dk_rw <- ggplot() +
  geom_rect(data = drglg_band_regio, aes(xmin = -Inf, xmax = Inf, ymin = p10, ymax = p90), fill = 'lightblue', alpha = 0.3) +
  geom_point(data = dk, aes(x = weerstand, y = diepte), colour = 'grey75', alpha = 0.5, size = 0.8,
             position = position_jitter(width = 0, height = 2, seed = 1)) +
  geom_path(data = gem_rt, aes(x = gem, y = diepte, colour = trofie), linewidth = 1) +
  geom_point(data = gem_rt, aes(x = gem, y = diepte, colour = rand_pt, fill = vul_pt, shape = oost_west, size = oost_west), stroke = 1.2) +
  geom_vline(xintercept = kritieke_draagkracht, colour = 'red', linetype = 'dotted', linewidth = 0.8) +
  geom_text(data = kw_rt, aes(x = x_max, y = diepte, label = lab), hjust = 1, size = 3, colour = 'grey30') +
  facet_grid(sectie ~ regio, labeller = labeller(regio = lab_regio)) +
  scale_y_reverse(name = 'Diepte (cm)', breaks = seq(0, 80, 20), limits = c(80, 0)) +
  scale_x_continuous(name = 'Indringingsweerstand (MPa)', labels = nl_num) +
  coord_cartesian(xlim = c(0, x_max)) +
  scale_colour_manual(values = c(kleuren_trofie, zwart = 'black'), breaks = names(kleuren_trofie),
                      name = 'Voedselrijkdom veen (25–50 cm)') +
  scale_fill_manual(values = c(kleuren_trofie, open = 'white'), guide = 'none') +
  scale_size_manual(values = c(significant = 4.5, 'niet significant' = 2.6), guide = 'none') +
  scale_shape_manual(values = c(significant = 21, 'niet significant' = 21), drop = FALSE,
                     name = 'Toets 2 (oost tegen west binnen de klasse)',
                     labels = c(significant = 'gevuld, zwarte rand: significant (p < 0,05)', 'niet significant' = 'open: niet significant')) +
  guides(colour = guide_legend(order = 1, override.aes = list(shape = NA, linewidth = 1.2)),
         shape = guide_legend(order = 2, nrow = 2, override.aes = list(colour = c('black', 'grey40'), fill = c('grey40', 'white'), size = c(4.5, 2.6), stroke = 1.2))) +
  labs(title = 'Draagkracht over diepte per regio en voedselrijkdom van het veen',
       subtitle = paste0('Lijnen = gemiddelde per voedselrijkdomklasse (n ≥ 5 sloten per regio); lichtblauw = drooglegging P10–P90 per regio;\n',
                         'rode stippellijn = kritische draagkracht (0,5 MPa). Twee verschillende toetsen per diepte:\n',
                         'Toets 1 (sterren rechts in het paneel): verschil tussen arm, midden en rijk BINNEN de regio\n',
                         '   (Kruskal-Wallis; *** p < 0,001, ** p < 0,01, * p < 0,05, n.s. niet significant)\n',
                         'Toets 2 (bolletjes op de lijn): verschil oost tegen west BINNEN één voedselrijkdomklasse\n',
                         '   (Wilcoxon; gevuld bolletje met zwarte rand = p < 0,05, open bolletje = niet significant; zelfde uitkomst in beide panelen)'),
       caption = sprintf('Per sloot de meting uit de analyseselectie, 10-cm-dieptebakken (laatste bak 50–80 cm), %d sloten met een gemeten veentype', n_sloten)) +
  theme_NMI(base_size = 11) +
  theme(legend.position = 'bottom', legend.box = 'vertical', legend.spacing.y = unit(0, 'cm'), legend.title = element_text(size = 9.5), legend.text = element_text(size = 9.5),
        plot.subtitle = element_text(size = 8.5, lineheight = 1.1),
        panel.grid.minor = element_blank(),
        strip.text = element_text(face = 'bold'), panel.border = element_rect(colour = 'grey60', fill = NA))
controleer_aantallen(merge(dk[, .(SlootID = unique(SlootID))], sl[, .(SlootID, Gebiedsnaam)], by = 'SlootID'),
                     script_naam, 'draagkracht_diepte_oost_west.png',
                     subset_reden = 'sloten met typering en minstens één penetrometermeting (oever of perceel)')
bewaar_figuur(p_dk_rw, paste0(out_dir, 'draagkracht_diepte_oost_west.png'), width = 18, height = 19)
# Versie voor de samenvatting: zelfde figuur zonder de grijze achtergrondmetingen
# (laag 2 = geom_point met de losse metingen).
p_dk_rw_sv <- p_dk_rw
is_achtergrond <- vapply(p_dk_rw_sv$layers, function(l) inherits(l$geom, 'GeomPoint') && identical(l$aes_params$colour, 'grey75'), logical(1))
p_dk_rw_sv$layers <- p_dk_rw_sv$layers[!is_achtergrond]
p_dk_rw_sv <- p_dk_rw_sv + labs(caption = sprintf('Per sloot de meting uit de analyseselectie, 10-cm-dieptebakken (laatste bak 50–80 cm), %d sloten met een gemeten veentype; losse metingen niet getoond', n_sloten))
bewaar_figuur(p_dk_rw_sv, paste0(out_dir, 'draagkracht_diepte_oost_west_samenvatting.png'), width = 18, height = 19)

## 5) bodemklasse (klei% en OS%) per gebied, oost en west, beide oeverlagen ---------
# Zelfde indeling als p_bodemfractie_gebied in gebiedseigenschappen_sloten.R
# (klei% van de minerale delen en OS% per sloot), hier voor 0-25 en 25-50 cm en
# gegroepeerd naar regio. Let op: OS in abio_proj is TOC x 1,72 (het
# onderschrift van de bestaande figuur noemt 1,5).
bodemklasse <- function(klei, os) {
  fcase(
    klei <  17 & os >= 16, 'Veen',
    klei >= 17 & os >= 16, 'Klei-in-veen',
    klei >= 35 & os <  16, 'Klei',
    klei >= 17 & os <  16, 'Moerig',
    klei <  17 & os >= 10, 'Moerig',
    klei <  17 & os <  10, 'Zand',
    default = 'Overig'
  )
}
kleuren_bodemklasse <- c('Klei' = '#4682B4', 'Klei-in-veen' = '#9ACD32', 'Veen' = '#8B4513',
                         'Zand' = '#D3D3D3', 'Moerig' = '#6495ED', 'Overig' = 'grey70')
kol_bk <- c('Z_CLAY_SA_OR_25', 'OS_perc_OR_25', 'Z_CLAY_SA_OR_50', 'OS_perc_OR_50')
bk <- abio[MeenemenDataAnalyse_totaal == 'ja', lapply(.SD, function(z) mean(num(z), na.rm = TRUE)), by = .(SlootID, Gebiedsnaam), .SDcols = kol_bk]
for (cc in kol_bk) bk[is.nan(get(cc)), (cc) := NA_real_]
bk[, regio := bepaal_regio(Gebiedsnaam)]
bk_long <- rbindlist(list(
  bk[, .(SlootID, Gebiedsnaam, regio, laag = 'Oever 0–25 cm', klasse = bodemklasse(Z_CLAY_SA_OR_25, OS_perc_OR_25))],
  bk[, .(SlootID, Gebiedsnaam, regio, laag = 'Oever 25–50 cm', klasse = bodemklasse(Z_CLAY_SA_OR_50, OS_perc_OR_50))]
))[!is.na(klasse) & klasse != 'Overig']
bk_long[, klasse := factor(klasse, levels = names(kleuren_bodemklasse))]
bk_geb <- bk_long[, .(n = .N), by = .(regio, laag, Gebiedsnaam, klasse)]
bk_geb[, fractie := n / sum(n), by = .(regio, laag, Gebiedsnaam)]
bk_geb[, n_geb := sum(n), by = .(regio, laag, Gebiedsnaam)]
bk_geb <- bk_geb[n_geb >= 4]
# Gebieden sorteren op aandeel veen in de toplaag
veen_orde <- bk_geb[laag == 'Oever 0–25 cm' & klasse == 'Veen'][order(regio, fractie), Gebiedsnaam]
bk_geb[, Gebiedsnaam := factor(Gebiedsnaam, levels = unique(c(veen_orde, unique(Gebiedsnaam))))]
bk_regio <- bk_long[, .(n = .N), by = .(regio, laag, klasse)][, fractie := n / sum(n), by = .(regio, laag)]
message('bodemklasse per regio (0-25 cm):'); print(dcast(bk_regio[laag == 'Oever 0–25 cm'], regio ~ klasse, value.var = 'fractie', fill = 0)[, lapply(.SD, function(x) if (is.numeric(x)) round(100 * x) else x)])

bk_fig <- bk[Gebiedsnaam %in% bk_geb$Gebiedsnaam & SlootID %in% bk_long$SlootID]
controleer_aantallen(bk_fig, script_naam, 'bodemklasse_per_gebied_oost_west.png',
                     subset_reden = 'sloten met klei% en OS%, alleen gebieden met minstens 4 sloten')
strip_regio_bk <- with(bk_fig, label_regio_n(regio, SlootID, regel_eind = '\n'))
p_bk <- ggplot(bk_geb, aes(y = Gebiedsnaam, x = fractie, fill = klasse)) +
  geom_col(width = 0.8) +
  facet_grid(regio ~ laag, scales = 'free_y', space = 'free_y', labeller = labeller(regio = strip_regio_bk)) +
  scale_x_continuous(labels = scales::label_percent(decimal.mark = ','), expand = c(0, 0)) +
  scale_fill_manual(values = kleuren_bodemklasse, name = 'Bodemklasse') +
  labs(y = NULL, x = 'Aandeel sloten per gebied',
       title = 'Bodemklasse van de oever per gebied, oost en west',
       caption = 'Klasse per sloot op basis van klei% (van minerale delen) en OS% (= 1,72 x TOC), gemiddeld over jaren; gebieden met minstens 4 sloten.') +
  thema + theme(plot.caption = element_text(hjust = 0), plot.caption.position = 'plot')
bewaar_figuur(p_bk, paste0(out_dir, 'bodemklasse_per_gebied_oost_west.png'), width = 22, height = 17)
