# Openbare dataexport VeeST (WP1 en WP2)
#
# Maakt uit de database-export (db_veest<datum>.csv, geschreven door
# scripts/main_veest.R, één rij per SlootID x jaar) een set bestanden die
# openbaar gedeeld kan worden, met per parameter de eenheid, de methode en de
# groep uit de parameterlijst (analysePlan.xlsx, tabblad 'Variabelen irt analyse').
#
# Selectieregels (3 dec 2026):
# 1. Alleen variabelen uit de parameterlijst (koppeling op kolomnaam, hoofdletter-
#    ongevoelig zoals in main_veest.R) met minstens één gemeten waarde.
# 2. LiaB-schattingen (methode 'liab', AgroCares-spectroscopie) eruit, behalve de
#    kolommen die in de analyses gebruikt zijn: totaal-N (A_N_RT, voor C/N),
#    klei (A_CLAY_MI, Z_CLAY_SA) en organische stof (A_SOM_LOI).
# 3. Waterbreedte uit de vegetatieopname (Waterzone_1_breedte_cm) eruit; de
#    waterbreedte uit het dwarsprofiel (watbte) blijft.
# 4. Dubbele variabelen: dezelfde parameter in hetzelfde compartiment, dezelfde
#    laag en zone en met dezelfde methode, maar in een andere eenheid (bv. TOC in
#    % en g/kg, slib in mmol/kg DW en mmol/l FW, P-AL in mg P2O5/100 g en mg/kg).
#    Daarvan blijft één kolom: de eenheid die in de rapportage gebruikt is
#    (voorkeursvolgorde in `eenheid_voorkeur`). Alleen eenheden die dezelfde
#    grootheid uitdrukken (`eenheid_paren`) gelden als dubbel; kolommen met
#    dezelfde sleutel maar een andere grootheid (bv. breedte in m naast
#    bedekking in %, of de zes onderhollingsmetingen) blijven allebei staan en
#    worden in het logbestand gemeld, met de rangcorrelatie als controle.
# 5. Coördinaten: niet exact. Het begin van het traject wordt afgerond op
#    `coord_afronding` graden (0,01 graad is ongeveer 1,1 km noord-zuid en
#    0,7 km oost-west), zodat een sloot niet tot een perceel of bedrijf
#    herleidbaar is (AVG). Zet `coord_afronding` op NA om ze weg te laten.
# 6. Identificatie en context blijven: SlootID, SlootID_kort, jaar, WP,
#    gebied, Gebiedsnaam, regio, Behandeling, beheer, MeenemenDataAnalyse_totaal.
#    Vrije tekstvelden uit de beheerenquête (namen, opmerkingen) en foto's zitten
#    niet in de parameterlijst en vallen daarmee af.
#    Het perceelsnummer (AAN_id) valt af omdat het tot een bedrijf herleidbaar is.
#    LET OP (AVG): de enquêtevariabelen (beheer, bemesting, vee) zijn bedrijfs-
#    gegevens; samen met de afgeronde ligging kan een sloot in dunbevolkt gebied
#    nog tot een bedrijf te herleiden zijn. Beslissing projectteam nodig voordat
#    de export openbaar gaat.
#
# Dubbele rijen: de database heeft geen dubbele SlootID x jaar. Wel komen enkele
# sloten onder twee SlootID's voor (twee oevers of twee proefvakken van dezelfde
# sloot, bv. RH_4_M-AF_N en RH_4_M-AF_Z); dat zijn verschillende meetlocaties en
# die blijven apart. Het script meldt ze. In het lange formaat wordt daarnaast
# gecontroleerd dat elke SlootID x jaar x variabele maar één keer voorkomt.
#
# Uitvoer (lokaal, output/open_data/; pas na controle naar buiten brengen):
# - veest_open_data_breed.csv   één rij per SlootID x jaar, geselecteerde kolommen
# - veest_open_data_lang.csv    één rij per SlootID x jaar x variabele (numeriek)
# - veest_open_data_codeboek.csv  variabele, parameter, compartiment, laag, zone,
#                                 eenheid, methode, groep, omschrijving, aantallen
# - veest_open_data_verwijderd.csv  kolommen die niet zijn opgenomen, met reden
# - veest_open_data_log.txt     samenvatting en meldingen

suppressPackageStartupMessages({
  library(data.table)
  library(readxl)
})
source('scripts/functions/functions_veest.R', encoding = 'UTF-8')  # bepaal_regio

site <- paste0(Sys.getenv('NMI-SITE'), '/O 1900 - O 2000/1922.N.23 VeeST vwsloot vd toekomst/05. Data/')
ws2 <- 'c:/Users/LauraMoria/Stichting Veenweiden Innovatiecentrum/VIPNL Themas - VIPNL Veenweidensloot/D. Data en analyse/'
uit_dir <- 'output/open_data'
dir.create(uit_dir, showWarnings = FALSE, recursive = TRUE)

coord_afronding <- 0.01   # graden; NA = geen coördinaten in de export
liab_behouden <- '^(A_N_RT|A_CLAY_MI|A_SOM_LOI|Z_CLAY_SA)(_OR_(25|50))?$'
# Voorkeursvolgorde van eenheden bij dubbele kolommen (eerste = behouden)
eenheid_voorkeur <- c('mg P2O5', 'g/kg', 'mg/kg', 'µg/kg', 'mmol/kg DW', 'mmol+/kg', 'mmol +/ kg', 'mmol-/kg',
                      'µmol/l', 'mg/l', 'm', 'cm', '%', 'mmol/l FW')
# Paren van eenheden die dezelfde grootheid uitdrukken (omrekenbaar)
# (vergeleken na verwijderen van spaties en hoofdletters, exacte gelijkheid)
eenheid_paren <- list(c('%', 'g/kg'), c('mg/l', 'µmol/l'), c('cm', 'm'), c('mmol/kgdw', 'mmol/lfw'), c('mgp2o5/100g', 'mg/kg'))
norm_eenheid <- function(e) gsub('[[:space:]]', '', tolower(e))
omrekenbaar_paar <- function(e1, e2) {
  if (is.na(e1) || is.na(e2)) return(FALSE)
  e1 <- norm_eenheid(e1); e2 <- norm_eenheid(e2)
  e1 != e2 && any(sapply(eenheid_paren, function(p) setequal(c(e1, e2), p)))
}

log_regels <- character()
meld <- function(...) { r <- sprintf(...); message(r); log_regels <<- c(log_regels, r) }

# 1. Inlezen --------------------------------------------------------------------
db_bestanden <- list.files(paste0(site, 'output/Database'), pattern = '^db_veest[0-9]+\\.csv$', full.names = TRUE)
db_bestand <- db_bestanden[which.max(file.mtime(db_bestanden))]
db <- fread(db_bestand, encoding = 'UTF-8')
meld('Database: %s (%d rijen, %d kolommen)', basename(db_bestand), nrow(db), ncol(db))
pars <- setDT(read_xlsx(paste0(ws2, 'analysePlan/analysePlan.xlsx'), sheet = 'Variabelen irt analyse'))
# Kolomnamen in de lijst bevatten soms onzichtbare tekens (zero-width space) of spaties
pars[, variable := trimws(gsub('[​ ]', '', variable))]
pars <- pars[!is.na(variable) & variable != '', .(variable, variable_lower = tolower(variable), parameter, compartiment, monsterdiepte, zone,
                                                  eenheid, methode, vargroup, varnames)]
pars <- pars[!duplicated(variable_lower)]
meld('Parameterlijst: %d variabelen', nrow(pars))

stopifnot(nrow(db[, .N, by = .(SlootID, jaar)][N > 1]) == 0)   # één rij per SlootID x jaar
dubbel_sloot <- db[, .N, by = .(SlootID_kort, jaar)][N > 1]
if (nrow(dubbel_sloot)) {
  meld('Sloten met meer dan één SlootID in hetzelfde jaar (aparte oevers/vakken, blijven apart): %s',
       paste(unique(dubbel_sloot$SlootID_kort), collapse = ', '))
}

# 2. Identificatie- en contextkolommen ------------------------------------------
id_kol <- intersect(c('SlootID', 'SlootID_kort', 'jaar', 'WP', 'gebied', 'Gebiedsnaam', 'Behandeling', 'beheer',
                      'MeenemenDataAnalyse_totaal'), names(db))
breed <- db[, ..id_kol]
breed[, regio := bepaal_regio(Gebiedsnaam)]
if (!is.na(coord_afronding)) {
  # In abio_proj staan Start_traject_long en Start_traject_lat omgewisseld;
  # hier op grootte toegekend (breedtegraad in Nederland 50-54, lengtegraad 3-8).
  a <- suppressWarnings(as.numeric(db$Start_traject_long)); b <- suppressWarnings(as.numeric(db$Start_traject_lat))
  lat <- fifelse(a > 45, a, b); lon <- fifelse(a > 45, b, a)
  breed[, `:=`(breedtegraad_afgerond = round(lat / coord_afronding) * coord_afronding,
               lengtegraad_afgerond = round(lon / coord_afronding) * coord_afronding)]
  meld('Coördinaten afgerond op %s graad (%d sloten met coördinaat)', format(coord_afronding), sum(!is.na(lat)))
}

# 3. Meetkolommen koppelen aan de parameterlijst --------------------------------
kol <- data.table(kolom = setdiff(names(db), id_kol))
kol[, kolom_lower := tolower(kolom)]
kol <- merge(kol, pars, by.x = 'kolom_lower', by.y = 'variable_lower', all.x = TRUE, sort = FALSE)
kol[, n_waarden := sapply(kolom, function(k) { x <- db[[k]]; sum(!is.na(x) & x != '') })]
kol[, numeriek := sapply(kolom, function(k) { x <- db[[k]]; x <- x[!is.na(x) & x != '']
  length(x) > 0 && mean(!is.na(suppressWarnings(as.numeric(x)))) > 0.9 })]
kol[, reden := NA_character_]
kol[is.na(parameter) & is.na(vargroup) & is.na(variable), reden := 'niet in parameterlijst']
kol[is.na(reden) & n_waarden == 0, reden := 'geen waarden']
kol[is.na(reden) & methode %in% 'liab' & !grepl(liab_behouden, kolom), reden := 'liab-schatting, niet in analyses gebruikt']
kol[is.na(reden) & kolom_lower == 'waterzone_1_breedte_cm', reden := 'waterbreedte uit vegetatieopname (dwarsprofiel watbte blijft)']
kol[is.na(reden) & grepl('^(start|end)_traject', kolom_lower), reden := 'exacte coördinaat (afgerond opgenomen)']
kol[is.na(reden) & kolom_lower == 'aan_id', reden := 'perceelsidentificatie (AAN), herleidbaar tot een bedrijf']

# 4. Dubbele variabelen (zelfde parameter, andere eenheid) ----------------------
rang_eenheid <- function(e) {
  r <- sapply(e, function(x) { if (is.na(x)) return(length(eenheid_voorkeur) + 1L)
    h <- which(sapply(eenheid_voorkeur, function(v) grepl(v, x, fixed = TRUE))); if (length(h)) min(h) else length(eenheid_voorkeur) + 1L })
  as.integer(r)
}
kand <- kol[is.na(reden) & !is.na(parameter) & numeriek == TRUE]
kand[, sleutel := paste(parameter, compartiment, monsterdiepte, zone, methode, sep = '|')]
groepen <- kand[, .N, by = sleutel][N > 1]$sleutel
dubbel_log <- list()
for (g in groepen) {
  k <- kand[sleutel == g][order(rang_eenheid(eenheid), nchar(kolom), kolom)]
  behouden <- k$kolom[1]
  for (kk in k$kolom[-1]) {
    x <- suppressWarnings(as.numeric(db[[behouden]])); y <- suppressWarnings(as.numeric(db[[kk]]))
    ok <- is.finite(x) & is.finite(y)
    rho <- if (sum(ok) >= 5 && sd(x[ok]) > 0 && sd(y[ok]) > 0) suppressWarnings(cor(x[ok], y[ok], method = 'spearman')) else NA_real_
    e1 <- k[kolom == behouden, eenheid]; e2 <- k[kolom == kk, eenheid]
    zelfde_naam <- tolower(behouden) == tolower(kk)   # bv. slib_temp_C en slib_temp_c
    omrekenbaar <- zelfde_naam || omrekenbaar_paar(e1, e2) || (!is.na(rho) && abs(rho) > 0.99)
    dubbel_log[[length(dubbel_log) + 1]] <- data.table(sleutel = g, behouden = behouden, kolom = kk, n_gedeeld = sum(ok),
                                                       rho = round(rho, 3), verwijderd = omrekenbaar)
    if (zelfde_naam && kol[kolom == kk, n_waarden] > kol[kolom == behouden, n_waarden]) { behouden_oud <- behouden; behouden <- kk; kk <- behouden_oud }
    if (omrekenbaar) kol[kolom == kk, reden := sprintf('%s (%s blijft, rho = %s)', if (zelfde_naam) 'dubbele kolom (zelfde naam)' else 'zelfde parameter in andere eenheid', behouden, format(round(rho, 3)))]
  }
}
dubbel_log <- rbindlist(dubbel_log)
if (nrow(dubbel_log)) {
  meld('Dubbele kolommen: %d verwijderd als omrekenbare eenheidsvariant, %d paren blijven allebei (niet omrekenbaar):',
       sum(dubbel_log$verwijderd), sum(!dubbel_log$verwijderd))
  for (i in which(!dubbel_log$verwijderd)) meld('  blijft: %s en %s (%s, rho = %s, n = %d)', dubbel_log$behouden[i], dubbel_log$kolom[i],
                                                 dubbel_log$sleutel[i], format(dubbel_log$rho[i]), dubbel_log$n_gedeeld[i])
}

# 5. Selectie en uitvoer --------------------------------------------------------
sel <- kol[is.na(reden)]
setorder(sel, vargroup, compartiment, monsterdiepte, parameter, na.last = TRUE)
meld('Geselecteerd: %d meetkolommen (%d numeriek), %d kolommen niet opgenomen', nrow(sel), sum(sel$numeriek), nrow(kol) - nrow(sel))
print(kol[!is.na(reden), .N, by = .(reden = sub(' (.*', '', reden, fixed = TRUE))][order(-N)])
niet_in_lijst <- kol[reden == 'niet in parameterlijst' & n_waarden >= 50 & numeriek == TRUE][order(-n_waarden)]
meld('Numerieke kolommen met >= 50 waarden die niet in de parameterlijst staan (niet geëxporteerd): %d', nrow(niet_in_lijst))
meld('  %s', paste(niet_in_lijst$kolom, collapse = ', '))
print(sel[, .N, by = vargroup][order(-N)])

breed <- cbind(breed, db[, sel$kolom, with = FALSE])
setorder(breed, WP, Gebiedsnaam, SlootID, jaar)

num_kol <- sel[numeriek == TRUE, kolom]
db_num <- db[, lapply(.SD, function(x) suppressWarnings(as.numeric(x))), .SDcols = num_kol]
lang <- melt(cbind(db[, .(SlootID, jaar)], db_num), id.vars = c('SlootID', 'jaar'), variable.name = 'variabele',
             value.name = 'waarde', variable.factor = FALSE)[!is.na(waarde)]
stopifnot(!anyDuplicated(lang, by = c('SlootID', 'jaar', 'variabele')))
lang <- merge(lang, sel[, .(variabele = kolom, parameter, compartiment, laag = monsterdiepte, zone, eenheid, methode, groep = vargroup)],
              by = 'variabele', sort = FALSE)
lang <- merge(lang, breed[, .(SlootID, jaar, WP, Gebiedsnaam, regio)], by = c('SlootID', 'jaar'), sort = FALSE)
setcolorder(lang, c('SlootID', 'jaar', 'WP', 'Gebiedsnaam', 'regio', 'variabele', 'waarde', 'eenheid', 'parameter',
                    'compartiment', 'laag', 'zone', 'methode', 'groep'))
setorder(lang, WP, Gebiedsnaam, SlootID, jaar, groep, variabele)

n_sloten <- lang[, .(n_waarden = .N, n_sloten = uniqueN(SlootID), jaren = paste(sort(unique(jaar)), collapse = ', ')), by = variabele]
codeboek <- merge(sel[, .(variabele = kolom, parameter, compartiment, laag = monsterdiepte, zone, eenheid, methode, groep = vargroup,
                          omschrijving = varnames, numeriek)], n_sloten, by = 'variabele', all.x = TRUE, sort = FALSE)
context <- data.table(variabele = setdiff(names(breed), sel$kolom), groep = 'identificatie',
                      omschrijving = c(SlootID = 'code van de meetlocatie (sloot, oever/vak)', SlootID_kort = 'code van de sloot',
                                       jaar = 'meetjaar', WP = 'werkpakket (WP1 inventarisatie, WP2 beheerproef, Oukoop)',
                                       gebied = 'gebiedscode', Gebiedsnaam = 'gebied', Behandeling = 'behandeling (WP2)',
                                       beheer = 'beheer (WP2)', MeenemenDataAnalyse_totaal = 'in de WP1-analyseselectie',
                                       regio = 'West of Noordoost', breedtegraad_afgerond = sprintf('begin traject, afgerond op %s graad', format(coord_afronding)),
                                       lengtegraad_afgerond = sprintf('begin traject, afgerond op %s graad', format(coord_afronding)))[setdiff(names(breed), sel$kolom)])
codeboek <- rbind(context, codeboek, fill = TRUE)

verwijderd <- kol[!is.na(reden), .(kolom, reden, n_waarden, parameter, eenheid, methode, groep = vargroup)]

fwrite(breed, file.path(uit_dir, 'veest_open_data_breed.csv'), sep = ';', dec = ',', na = '', bom = TRUE)
fwrite(lang, file.path(uit_dir, 'veest_open_data_lang.csv'), sep = ';', dec = ',', na = '', bom = TRUE)
fwrite(codeboek, file.path(uit_dir, 'veest_open_data_codeboek.csv'), sep = ';', dec = ',', na = '', bom = TRUE)
fwrite(verwijderd, file.path(uit_dir, 'veest_open_data_verwijderd.csv'), sep = ';', dec = ',', na = '', bom = TRUE)
if (nrow(dubbel_log)) fwrite(dubbel_log, file.path(uit_dir, 'veest_open_data_dubbelen.csv'), sep = ';', dec = ',', na = '', bom = TRUE)
meld('Breed: %d rijen x %d kolommen; lang: %d rijen; codeboek: %d variabelen', nrow(breed), ncol(breed), nrow(lang), nrow(codeboek))
writeLines(c(sprintf('Openbare dataexport VeeST, %s', format(Sys.time(), '%Y-%m-%d %H:%M')), log_regels), file.path(uit_dir, 'veest_open_data_log.txt'))
