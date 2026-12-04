# Presentatiefiguur: dwarsprofiel van de 'meest gemiddelde' sloot, met de
# kengetallen van die sloot naast de mediaan en het gemiddelde van alle sloten.
#
# Meest gemiddelde sloot: van de WP1-analyseselectie (abio_proj.rds,
# MeenemenDataAnalyse_totaal == 'ja') de sloot met de kleinste gestandaardiseerde
# afstand tot de mediaan van waterbreedte (watbte), maximale waterdiepte
# (max_wtd), maximale slibdikte (max_slib), doorzicht (doorzicht2_mid_m) en
# onderholling van de oever (holleoever, cm; gemiddelde van de veldmetingen):
#   afstand = sqrt(som over de maten van ((x - mediaan) / IQR)^2)
# Ter controle wordt dezelfde rangorde ook met de taludhoeken boven en onder
# water (tldk_oevrwtr_perc, tldk_wtrwtr_perc) berekend. Alleen sloten met een
# GPS-dwarsprofiel in hetzelfde meetjaar (Processed_data_workspace.RData,
# object `profiel`, zie data_import_ppr.R) komen in aanmerking.
#
# Correctie van waterpunten zonder slibpeiling: in data_import_ppr.R krijgen
# waterpunten zonder peiling (meestal de punten vlak langs de oever) slibdikte 0,
# waardoor de sliblaag in het profiel abrupt wegvalt bij de kant. Hier wordt de
# slibdikte op die punten lineair geinterpoleerd over de afstand tussen de
# omliggende gepeilde punten, waarbij de waterlijnpunten als slibdikte 0 meetellen.
# Waterpunten waar de GPS-stok vermoedelijk op de vaste bodem stond
# (stok_op_vaste_bodem, zie markeer_stok_op_vaste_bodem()) krijgen de gemeten
# hoogte als vaste bodem en een bovenkant slib geinterpoleerd uit de buurpunten.
#
# Kengetallen van de sloot: waterbreedte, waterdiepte (maximaal, in het midden en
# op een armlengte van 0,8 m uit de kant per oever), slibdikte (maximaal, midden,
# 0,8 m uit de kant), diepte tot de vaste bodem op 0,8 m, doorzicht, taludhoek
# boven en onder water (% en graden) en drooglegging. De waarden op 0,8 m en in het
# midden zijn lineair geinterpoleerd tussen de profielpunten (na de correctie).
#
# Extra sloten: Rscript scripts/fig_dwarsprofiel_gemiddelde_sloot.R GZ_2a_R_Z ...
#   tekent ook het profiel van de opgegeven SlootID's (zoals in de profieldata),
#   per meetjaar een figuur (dwarsprofiel_<SlootID>_<jaar>.png). Zulke sloten
#   hoeven niet in de WP1-selectie te zitten; kengetallen uit abio_proj alleen
#   als die er zijn, anders 'n.b.'.
#
# Uitvoer:
#  - <out_dir>/dwarsprofiel_gemiddelde_sloot_presentatie.png (+ output/figuren_v2)
#  - output/dwarsprofiel_gemiddelde_sloot.csv: kengetallen sloot vs. mediaan en
#    gemiddelde van de selectie
#  - output/dwarsprofiel_gemiddelde_sloot_rangorde.csv: de tien meest gemiddelde
#    sloten (afstand met 5 en met 7 maten)

library(data.table)
library(ggplot2)
library(NMI.Themes)
source('scripts/functions/functions_veest.R', encoding = 'UTF-8')  # bepaal_regio, bewaar_figuur, controleer_aantallen

script_naam <- 'fig_dwarsprofiel_gemiddelde_sloot.R'
workspace <- paste0(Sys.getenv('NMI-SITE'), '/O 1900 - O 2000/1922.N.23 VeeST vwsloot vd toekomst/05. Data/')
rds_dir <- paste0(workspace, 'output/rapport/')
out_dir <- paste0(workspace, 'output/AlleGebieden/veentypering/presentatie/')
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

nmi <- NMI.Themes::palette_nmi()
nl <- function(x, d = 2) ifelse(is.na(x), 'n.b.', formatC(x, format = 'f', digits = d, decimal.mark = ','))
num <- function(x) suppressWarnings(as.numeric(x))
armlengte <- 0.8  # m uit de kant (waterlijn)
uitloop <- 3.0    # m voorbij de waterlijn waarover het profiel getekend wordt (oever en begin perceel)
hoogte_onderholling <- 0.30  # m; de hoogte van de holte is niet gemeten, alleen de diepte (holleoever, cm); getekend als halve ellips
# Oever waarop de onderholling getekend wordt als die niet bij de oever van de SlootID
# hoort (1 = rechteroever in de figuur, -1 = linkeroever); veldwaarneming.
zijde_onderholling <- c(GZ_2_R_Z = -1)

## 1) data -------------------------------------------------------------------
e <- new.env()
load(paste0(workspace, 'Processed_data_workspace.RData'), envir = e)
profiel <- as.data.table(e$profiel); rm(e); invisible(gc())
abio <- as.data.table(readRDS(paste0(rds_dir, 'abio_proj.rds')))

maten_kern <- c('watbte', 'max_wtd', 'max_slib', 'doorzicht2_mid_m', 'holleoever')
maten_talud <- c('tldk_oevrwtr_perc', 'tldk_wtrwtr_perc')
sel <- abio[MeenemenDataAnalyse_totaal == 'ja' & !is.na(SlootID) & !is.na(Gebiedsnaam),
            c('SlootID', 'Gebiedsnaam', 'jaar', maten_kern, maten_talud, 'tldk_oevrwtr_graden', 'tldk_wtrwtr_graden', 'drglg'), with = FALSE]
stopifnot(!anyDuplicated(sel$SlootID))
sel[, regio := bepaal_regio(Gebiedsnaam)]
controleer_aantallen(sel, script_naam, 'meest gemiddelde sloot (selectie)')

# profiel-ID per sloot en meetjaar (de SlootID staat op de punten van de eigen oever)
prof_id <- unique(profiel[!is.na(SlootID), .(SlootID, jaar = as.integer(jaar), ID)])
prof_id <- prof_id[, .(ID = ID[1], n_profiel = .N), by = .(SlootID, jaar)]
sel <- merge(sel, prof_id, by = c('SlootID', 'jaar'), all.x = TRUE)

## 2) meest gemiddelde sloot ------------------------------------------------
#' Gestandaardiseerde afstand tot de mediaan over een set maten
#'
#' @param d data.table met de maten als kolommen.
#' @param maten Kolomnamen.
#' @return Numerieke vector: sqrt(som(((x - mediaan) / IQR)^2)); NA als een maat ontbreekt.
afstand_tot_mediaan <- function(d, maten) {
  z <- sapply(maten, function(m) {
    x <- d[[m]]; s <- IQR(x, na.rm = TRUE); if (!is.finite(s) || s == 0) s <- sd(x, na.rm = TRUE)
    (x - median(x, na.rm = TRUE)) / s
  })
  sqrt(rowSums(z^2))
}
sel[, afstand_5 := afstand_tot_mediaan(sel, maten_kern)]
sel[, afstand_7 := afstand_tot_mediaan(sel, c(maten_kern, maten_talud))]
kand <- sel[!is.na(ID) & is.finite(afstand_5)]
setorder(kand, afstand_5)
kand[, rang_5 := seq_len(.N)]
kand[, rang_7 := frank(afstand_7, na.last = TRUE)]
rangorde <- kand[rang_5 <= 10 | rang_7 <= 10, c('SlootID', 'Gebiedsnaam', 'regio', 'jaar', 'rang_5', 'afstand_5', 'rang_7', 'afstand_7', maten_kern, maten_talud), with = FALSE][order(rang_5)]
print(rangorde, digits = 3)
fwrite(rangorde, 'output/dwarsprofiel_gemiddelde_sloot_rangorde.csv', sep = ';', dec = ',')

sloot <- kand[1]
message(sprintf('Meest gemiddelde sloot (5 maten): %s (%s, %s, %d); rang met taludhoeken erbij: %d (nummer 1 met 7 maten: %s)',
                sloot$SlootID, sloot$Gebiedsnaam, sloot$regio, sloot$jaar, sloot$rang_7, kand[rang_7 == 1, SlootID]))

## 3) profiel, kengetallen en figuur van één sloot ---------------------------
#' Dwarsprofiel en kengetallen van één sloot
#'
#' @param sloot Eén rij (data.table) met SlootID, Gebiedsnaam, jaar, ID (profiel-ID)
#'   en, waar beschikbaar, doorzicht2_mid_m, holleoever, tldk_oevrwtr_perc,
#'   tldk_oevrwtr_graden, tldk_wtrwtr_perc, tldk_wtrwtr_graden en drglg (anders NA).
#' @param titel Plottitel.
#' @param bestand Bestandsnaam van het png (in out_dir); de kengetallen gaan naar
#'   output/<bestand zonder .png>.csv.
#' @param bijschrift_selectie Eerste regel van het bijschrift.
#' @return De kengetallen (data.table, onzichtbaar); schrijft png en csv.
profiel_sloot <- function(sloot, titel, bestand, bijschrift_selectie) {
p <- profiel[ID == sloot$ID & sectie %in% c('perceel', 'oever', 'water')][order(dist)]
p[, gepeild := sectie == 'water' & !is.na(suppressWarnings(as.numeric(Opmerking)))]
p[, waterlijn := grepl('waterlijn', Opmerking)]
p[is.na(stok_op_vaste_bodem), stok_op_vaste_bodem := FALSE]
d_wl <- p[(waterlijn), range(dist)]
stopifnot(length(d_wl) == 2, diff(d_wl) > 0)
p <- p[dist >= d_wl[1] - uitloop & dist <= d_wl[2] + uitloop]  # tot 'uitloop' m voorbij de waterlijn
# bovenkant slib: de gemeten hoogte, behalve waar de stok op de vaste bodem stond
p[, z_top := z]
if (any(p$stok_op_vaste_bodem)) {
  ok <- p$sectie == 'water' & !p$stok_op_vaste_bodem
  p[stok_op_vaste_bodem == TRUE, z_top := approx(p$dist[ok], p$z[ok], dist, rule = 2)$y]
}
# slibdikte: gepeild = peiling - waterdiepte (uit data_import_ppr.R); waterlijn = 0;
# overige waterpunten lineair geinterpoleerd; stok op vaste bodem = bovenkant slib - gemeten hoogte
bekend <- p$sectie == 'water' & (p$gepeild | p$waterlijn)
p[, slib_corr := fifelse(sectie == 'water', approx(p$dist[bekend], fifelse(p$waterlijn, 0, p$slib)[bekend], dist, rule = 2)$y, 0)]
p[bekend, slib_corr := fifelse(waterlijn, 0, slib)]
p[stok_op_vaste_bodem == TRUE, slib_corr := pmax(z_top - z, 0)]
p[, z_vast := z_top - slib_corr]
p[sectie == 'water', wtd_corr := pmax(wl - z_top, 0)]
p[, x := dist - d_wl[1]]  # afstand tot de linker waterlijn (negatief = oever)
watbte <- diff(d_wl)
# onderholling per oever: holleoever (cm, veldformulier) van de SlootID op die oever
# (de SlootID staat op de punten van de eigen oever); eerst het meetjaar, anders een ander jaar
jaar_sloot <- sloot$jaar  # abio heeft zelf een kolom 'sloot', dus niet binnen abio[] naar sloot$ verwijzen
holleoever_van <- function(ids) {
  h <- NA_real_
  if (length(ids)) {
    h <- num(abio[SlootID %in% ids & jaar == jaar_sloot, holleoever])[1]
    if (is.na(h)) h <- num(abio[SlootID %in% ids & !is.na(holleoever), holleoever])[1]
  }
  h
}
oh <- rbindlist(lapply(c(-1, 1), function(zijde) {
  ids <- unique(p[sectie == 'oever' & sign(x - watbte / 2) == zijde & !is.na(SlootID), SlootID])
  data.table(zijde = zijde, h = holleoever_van(ids))
}))
if (sloot$SlootID %in% names(zijde_onderholling)) {  # onderholling van deze sloot op de opgegeven oever
  oh[, h := NA_real_]
  oh[zijde == zijde_onderholling[[sloot$SlootID]], h := holleoever_van(sloot$SlootID)]
}
oh <- oh[!is.na(h) & h > 0]
# x_kant = waterlijn van die oever; x0-x1 = de holte (diepte h) in de oever
oh[, `:=`(x_kant = fifelse(zijde < 0, 0, watbte), x0 = fifelse(zijde < 0, -h / 100, watbte), x1 = fifelse(zijde < 0, 0, watbte + h / 100))]
n_gecorrigeerd <- p[sectie == 'water' & !bekend & !stok_op_vaste_bodem, .N]
message(sprintf('Waterpunten: %d, gepeild %d, zonder peiling (geinterpoleerd) %d, stok op vaste bodem %d',
                p[sectie == 'water', .N], sum(p$gepeild), n_gecorrigeerd, sum(p$stok_op_vaste_bodem)))

## 4) kengetallen -----------------------------------------------------------
w <- p[sectie == 'water']
wl_z <- w$wl[1]
#' Lineair geinterpoleerde waarde op afstand x0 (m) van de linker waterlijn
op <- function(kolom, x0) approx(w$x, w[[kolom]], x0, rule = 2)$y
x_arm <- c(links = armlengte, rechts = watbte - armlengte)
x_mid <- watbte / 2
# insteek en drooglegging op de oever van de sloot zelf (de SlootID staat op de punten van
# de eigen oever; anders links): het punt met opmerking 'insteek', anders het buitenste oeverpunt
zz <- unique(sign(p[sectie == 'oever' & !is.na(SlootID) & SlootID == sloot$SlootID, x] - watbte / 2))
z_ins <- if (length(zz) == 1) zz else -1
oever_ins <- if (z_ins < 0) 'linkeroever' else 'rechteroever'
kant <- p[sectie == 'oever' & sign(x - watbte / 2) == z_ins]
ins <- if (any(grepl('insteek', kant$Opmerking))) kant[grepl('insteek', Opmerking)][1] else kant[if (z_ins < 0) which.min(x) else which.max(x)]
afst_insteek <- abs(ins$x - if (z_ins < 0) 0 else watbte)  # m vanaf de waterlijn van die oever
drglg_profiel <- ins$z - wl_z    # m boven het waterpeil (drooglegging uit het profiel)
kengetallen <- data.table(
  maat = c('waterbreedte (m)', 'waterdiepte maximaal (m)', 'waterdiepte midden (m)',
           sprintf('waterdiepte op %s m uit de kant, oever 1 (m)', nl(armlengte, 1)),
           sprintf('waterdiepte op %s m uit de kant, oever 2 (m)', nl(armlengte, 1)),
           sprintf('waterdiepte op %s m uit de kant, gemiddeld (m)', nl(armlengte, 1)),
           'slibdikte maximaal (m)', 'slibdikte midden (m)',
           sprintf('slibdikte op %s m uit de kant, gemiddeld (m)', nl(armlengte, 1)),
           sprintf('diepte tot vaste bodem op %s m uit de kant, gemiddeld (m)', nl(armlengte, 1)),
           'doorzicht (m)', 'onderholling (cm)', 'taludhoek boven water (%)', 'taludhoek boven water (graden)',
           'taludhoek onder water (%)', 'taludhoek onder water (graden)', 'drooglegging (m)',
           sprintf('afstand waterlijn tot insteek, %s (m)', oever_ins), sprintf('drooglegging bij de insteek, %s, uit profiel (m)', oever_ins)),
  sloot = c(watbte, max(w$wtd_corr, na.rm = TRUE), op('wtd_corr', x_mid),
            op('wtd_corr', x_arm[['links']]), op('wtd_corr', x_arm[['rechts']]), mean(op('wtd_corr', x_arm)),
            max(w$slib_corr, na.rm = TRUE), op('slib_corr', x_mid), mean(op('slib_corr', x_arm)),
            mean(op('wtd_corr', x_arm) + op('slib_corr', x_arm)),
            sloot$doorzicht2_mid_m, sloot$holleoever, sloot$tldk_oevrwtr_perc, sloot$tldk_oevrwtr_graden,
            sloot$tldk_wtrwtr_perc, sloot$tldk_wtrwtr_graden, sloot$drglg, afst_insteek, drglg_profiel)
)
# referentie: mediaan en gemiddelde van de selectie voor de maten die daar per sloot in staan
ref <- rbind(
  sel[, .(maat = 'waterbreedte (m)', mediaan = median(watbte, na.rm = TRUE), gemiddelde = mean(watbte, na.rm = TRUE))],
  sel[, .(maat = 'waterdiepte maximaal (m)', mediaan = median(max_wtd, na.rm = TRUE), gemiddelde = mean(max_wtd, na.rm = TRUE))],
  sel[, .(maat = 'slibdikte maximaal (m)', mediaan = median(max_slib, na.rm = TRUE), gemiddelde = mean(max_slib, na.rm = TRUE))],
  sel[, .(maat = 'doorzicht (m)', mediaan = median(doorzicht2_mid_m, na.rm = TRUE), gemiddelde = mean(doorzicht2_mid_m, na.rm = TRUE))],
  sel[, .(maat = 'onderholling (cm)', mediaan = median(holleoever, na.rm = TRUE), gemiddelde = mean(holleoever, na.rm = TRUE))],
  sel[, .(maat = 'taludhoek boven water (%)', mediaan = median(tldk_oevrwtr_perc, na.rm = TRUE), gemiddelde = mean(tldk_oevrwtr_perc, na.rm = TRUE))],
  sel[, .(maat = 'taludhoek boven water (graden)', mediaan = median(tldk_oevrwtr_graden, na.rm = TRUE), gemiddelde = mean(tldk_oevrwtr_graden, na.rm = TRUE))],
  sel[, .(maat = 'taludhoek onder water (%)', mediaan = median(tldk_wtrwtr_perc, na.rm = TRUE), gemiddelde = mean(tldk_wtrwtr_perc, na.rm = TRUE))],
  sel[, .(maat = 'taludhoek onder water (graden)', mediaan = median(tldk_wtrwtr_graden, na.rm = TRUE), gemiddelde = mean(tldk_wtrwtr_graden, na.rm = TRUE))],
  sel[, .(maat = 'drooglegging (m)', mediaan = median(drglg, na.rm = TRUE), gemiddelde = mean(drglg, na.rm = TRUE))]
)
kengetallen <- merge(kengetallen, ref, by = 'maat', all.x = TRUE, sort = FALSE)
kengetallen <- cbind(SlootID = sloot$SlootID, gebied = sloot$Gebiedsnaam, jaar = sloot$jaar, kengetallen)
print(kengetallen[, .(maat, sloot = round(sloot, 2), mediaan = round(mediaan, 2), gemiddelde = round(gemiddelde, 2))])
fwrite(kengetallen, paste0('output/', sub('\\.png$', '', bestand), '.csv'), sep = ';', dec = ',')

## 5) figuur ----------------------------------------------------------------
kleuren_profiel <- c(water = nmi[['nmi_turkois']], slib = nmi[['nmi_brown']], `vaste bodem` = nmi[['nmi_lgreen']])
# hoogte ten opzichte van het waterpeil, zodat de as als diepte leest
p[, `:=`(y_top = z_top - wl_z, y_vast = z_vast - wl_z)]
# bij een onderholling loopt de sliblaag aan de kant door tot de onderkant van de holte:
# extra punt net naast de waterlijn met de onderkant van het slib op -hoogte_onderholling
for (zj in oh$zijde) {
  iw <- which(p$waterlijn); iw <- if (zj < 0) iw[which.min(p$x[iw])] else iw[which.max(p$x[iw])]
  extra <- copy(p[iw])[, `:=`(x = x - zj * 1e-4, y_vast = -hoogte_onderholling, gepeild = FALSE)]
  p <- rbind(p, extra)[order(x)]
}
y_min <- min(p$y_vast, na.rm = TRUE) - 0.1
# waterpunten tussen de twee waterlijnen (een enkel waterpunt ligt net buiten de waterlijn)
wtr <- p[sectie == 'water' & x >= 0 & x <= watbte]
wtr[, y_top := pmin(y_top, 0)]
# labels met waterdiepte en slibdikte: op een armlengte uit beide kanten en in het midden
arm <- data.table(x = c(unname(x_arm), x_mid), plek = c(names(x_arm), 'midden'))
arm[, `:=`(y_top = approx(wtr$x, wtr$y_top, x, rule = 2)$y, y_vast = approx(wtr$x, wtr$y_vast, x, rule = 2)$y)]
arm[, label := sprintf('water %s m\nslib %s m', nl(-y_top, 2), nl(y_top - y_vast, 2))]
# bij een smalle sloot staan de labels te dicht op elkaar: het middenlabel dan hoger en
# de labels links en rechts naar buiten uitgelijnd op hun stippellijn
arm[, `:=`(y_lab = 0.06, x_lab = x, hjust = 0.5)]
if (x_mid - armlengte < 1.1) {
  arm[plek == 'midden', y_lab := 0.34]
  arm[plek == 'links', `:=`(x_lab = x - 0.05, hjust = 1)]
  arm[plek == 'rechts', `:=`(x_lab = x + 0.05, hjust = 0)]
}
# x-as van de figuur: 0 in het midden van de sloot (negatief = linkeroever)
for (dt in list(p, wtr, arm)) dt[, x := x - x_mid]
arm[, x_lab := x_lab - x_mid]
oh[, `:=`(x_kant = x_kant - x_mid, x0 = x0 - x_mid, x1 = x1 - x_mid)]
# halfronde holte: halve ellips, diepte h (horizontaal) en hoogte hoogte_onderholling, net onder de waterlijn
oh_vorm <- oh[, {
  t <- seq(-pi / 2, pi / 2, length.out = 40)
  .(x = x_kant - zijde * 0.02 + zijde * (h / 100 + 0.02) * cos(t), y = -hoogte_onderholling / 2 + hoogte_onderholling / 2 * sin(t))
}, by = zijde]
# maatlijnen op de oever van de sloot (z_ins): afstand waterlijn-insteek (horizontaal) en drooglegging (verticaal)
x_wl <- z_ins * x_mid  # waterlijn van die oever
x_ins <- ins$x - x_mid
y_maat <- max(drglg_profiel, 0) + 0.12
x_maat <- x_ins + z_ins * 0.35
maat <- data.table(
  x = c(x_wl, x_maat), xend = c(x_ins, x_maat), y = c(y_maat, 0), yend = c(y_maat, drglg_profiel),
  lx = c((x_wl + x_ins) / 2, x_maat + z_ins * 0.08), ly = c(y_maat + 0.03, drglg_profiel / 2),
  hjust = c(0.5, if (z_ins < 0) 1 else 0), vjust = c(0, 0.5),
  label = c(sprintf('insteek %s m', nl(afst_insteek, 2)), sprintf('drooglegging\n%s m', nl(drglg_profiel, 2))))
hulp <- data.table(x = c(x_wl, x_ins, x_wl, x_ins), xend = c(x_wl, x_ins, x_maat + z_ins * 0.05, x_maat + z_ins * 0.05),
                   y = c(0, drglg_profiel, 0, drglg_profiel), yend = c(y_maat, y_maat, 0, drglg_profiel))
base_size <- 18

fig <- ggplot(p, aes(x = x)) +
  geom_ribbon(aes(ymin = y_min, ymax = y_vast, fill = 'vaste bodem'), alpha = 0.6) +
  geom_ribbon(aes(ymin = y_vast, ymax = y_top, fill = 'slib'), alpha = 0.6) +
  geom_ribbon(data = wtr, aes(ymin = y_top, ymax = 0, fill = 'water'), alpha = 0.6) +
  geom_line(aes(y = y_top), colour = 'grey20', linewidth = 0.6) +
  geom_line(aes(y = y_vast), colour = nmi[['nmi_brown']], linewidth = 0.6) +
  # onderholling: halfronde holte in de oever net onder de waterlijn (diepte uit de veldmeting),
  # gevuld met slib en met de bodemlijn als rand, zodat hij aansluit op de sliblaag
  geom_polygon(data = oh_vorm, aes(x = x, y = y, group = zijde), fill = 'white', inherit.aes = FALSE) +  # witte ondergrond: zelfde tint als de sliblaag
  geom_polygon(data = oh_vorm, aes(x = x, y = y, group = zijde, fill = 'slib'), alpha = 0.6, colour = NA, inherit.aes = FALSE) +
  geom_path(data = oh_vorm, aes(x = x, y = y, group = zijde), colour = nmi[['nmi_brown']], linewidth = 0.6, inherit.aes = FALSE) +
  geom_text(data = oh, aes(x = ifelse(zijde < 0, x0 - 0.06, x1 + 0.06), y = -hoogte_onderholling / 2, hjust = ifelse(zijde < 0, 1, 0),
                           label = sprintf('onderholling\n%s cm', nl(h, 0))), size = base_size / 5, lineheight = 0.85, colour = nmi[['nmi_dgrey']], inherit.aes = FALSE) +
  # ruimte voor het onderhollinglabel en de maatlijnen binnen het paneel
  geom_blank(data = oh, aes(x = ifelse(zijde < 0, x0 - 0.9, x1 + 0.9)), inherit.aes = FALSE) +
  geom_blank(data = data.table(x = x_maat + z_ins * 1.3, y = y_maat + 0.1), aes(x = x, y = y), inherit.aes = FALSE) +
  # maatlijnen: afstand waterlijn-insteek en drooglegging op de oever van de sloot (uit het profiel)
  geom_segment(data = hulp, aes(x = x, xend = xend, y = y, yend = yend), colour = 'grey40', linetype = 'dotted', linewidth = 0.5, inherit.aes = FALSE) +
  geom_segment(data = maat, aes(x = x, xend = xend, y = y, yend = yend), colour = 'grey20', linewidth = 0.6,
               arrow = arrow(ends = 'both', length = unit(0.18, 'cm'), type = 'closed'), inherit.aes = FALSE) +
  geom_text(data = maat, aes(x = lx, y = ly, label = label, hjust = hjust, vjust = vjust), size = base_size / 5, lineheight = 0.85, colour = 'grey20', inherit.aes = FALSE) +
  geom_segment(data = data.table(x = min(c(-x_mid, oh$x0)), xend = max(c(x_mid, oh$x1))), aes(x = x, xend = xend, y = 0, yend = 0), colour = nmi[['nmi_blue']], linewidth = 0.8) +
  geom_point(data = p[gepeild == TRUE], aes(y = y_vast), colour = nmi[['nmi_brown']], size = 1.6) +
  geom_segment(data = arm, aes(x = x, xend = x, y = y_lab - 0.02, yend = y_vast), colour = nmi[['nmi_dgrey']], linetype = 'dashed', linewidth = 0.8) +
  # waterdiepte en slibdikte op een armlengte uit de kant en in het midden, boven het wateroppervlak
  geom_text(data = arm, aes(x = x_lab, y = y_lab, label = label, hjust = hjust), size = base_size / 4, vjust = 0, lineheight = 0.9, colour = nmi[['nmi_dgrey']]) +
  scale_fill_manual(values = kleuren_profiel, breaks = names(kleuren_profiel), name = NULL) +
  scale_x_continuous(name = 'Afstand tot het midden van de sloot (m)', breaks = scales::breaks_width(1), labels = scales::label_number(decimal.mark = ',')) +
  scale_y_continuous(name = 'Hoogte t.o.v. het waterpeil (m)', labels = scales::label_number(decimal.mark = ',', accuracy = 0.1)) +
  coord_fixed(ratio = 2, expand = TRUE) +
  labs(title = titel,
       subtitle = sprintf('%s (%s, %d)\nwaterbreedte %s m, waterdiepte max. %s m, slibdikte max. %s m,
doorzicht %s m, onderholling %s cm',
                          sloot$SlootID, sloot$Gebiedsnaam, sloot$jaar,
                          nl(watbte, 1), nl(max(w$wtd_corr, na.rm = TRUE), 2), nl(max(w$slib_corr, na.rm = TRUE), 2), nl(sloot$doorzicht2_mid_m, 2),
                          nl(sloot$holleoever, 0)),
       caption = paste0(bijschrift_selectie, '\n',
                        'Stippellijnen: een armlengte (', nl(armlengte, 1), ' m) uit de kant en het midden. Bruine punten: slibpeilingen; de slibdikte van waterpunten zonder\n',
                        'peiling (langs de oever) is geïnterpoleerd tussen de peilingen en de waterlijn. Onderholling: diepte uit het veldformulier,\n',
                        'hoogte niet gemeten (getekend als ', nl(hoogte_onderholling, 2), ' m, gevuld met slib). Insteek en drooglegging: ', oever_ins, ', uit het profiel\n',
                        '(drooglegging veldformulier: ', nl(sloot$drglg, 2), ' m). Verticaal 2x overdreven.')) +
  theme_NMI(base_size = base_size) +
  theme(legend.position = 'top', plot.caption = element_text(size = base_size * 0.5, hjust = 0, lineheight = 1.05),
        plot.subtitle = element_text(size = base_size * 0.85))

bewaar_figuur(fig, paste0(out_dir, bestand), width = 28, height = 16)
invisible(kengetallen)
}

## 6) uitvoer: meest gemiddelde sloot en eventueel opgegeven sloten ----------
profiel_sloot(sloot, 'Dwarsprofiel van een gemiddelde sloot', 'dwarsprofiel_gemiddelde_sloot_presentatie.png',
              paste0('Van ', nrow(sel), ' sloten ligt deze het dichtst bij de mediaan van waterbreedte, waterdiepte, slibdikte, doorzicht en onderholling.'))

# Opgegeven sloten (commandArgs: SlootID's zoals in de profieldata), per meetjaar
# een figuur. Kengetallen uit abio_proj als die sloot en dat jaar daar staan.
kol_abio <- c('doorzicht2_mid_m', 'holleoever', 'tldk_oevrwtr_perc', 'tldk_oevrwtr_graden', 'tldk_wtrwtr_perc', 'tldk_wtrwtr_graden', 'drglg')
for (id in commandArgs(trailingOnly = TRUE)) {
  pj <- unique(profiel[SlootID == id & !is.na(ID), .(jaar = as.integer(jaar), ID)])[order(jaar)]
  if (nrow(pj) == 0L) { message('geen profiel voor ', id); next }
  gebied_naam <- abio[sub('_.*', '', SlootID) == sub('_.*', '', id), Gebiedsnaam][1]
  for (j in seq_len(nrow(pj))) {
    rij <- abio[SlootID == id & jaar == pj$jaar[j]]
    s <- data.table(SlootID = id, Gebiedsnaam = gebied_naam, jaar = pj$jaar[j], ID = pj$ID[j])
    for (k in kol_abio) s[, (k) := if (nrow(rij)) num(rij[[k]][1]) else NA_real_]
    message(sprintf('Profiel %s %d (ID %s)', id, pj$jaar[j], pj$ID[j]))
    rang <- kand[SlootID == id, rang_5]
    bijschrift <- if (length(rang)) {
      sprintf('Sloot uit de WP1-selectie (%d sloten): nummer %d in de rangorde van meest gemiddelde sloot
(waterbreedte, waterdiepte, slibdikte, doorzicht, onderholling).', nrow(sel), rang)
    } else if (id %in% sel$SlootID) {
      sprintf('Sloot uit de WP1-selectie (%d sloten), zonder rang in de vergelijking (een van de vijf maten ontbreekt).', nrow(sel))
    } else {
      sprintf('Sloot buiten de WP1-selectie van %d sloten (mediaan en gemiddelde in de csv zijn van die selectie).', nrow(sel))
    }
    profiel_sloot(s, paste0('Dwarsprofiel ', id), sprintf('dwarsprofiel_%s_%d.png', id, pj$jaar[j]), bijschrift)
  }
}
