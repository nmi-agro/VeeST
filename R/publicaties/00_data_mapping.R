# 00_data_mapping.R ---------------------------------------------------------
# Koppelt de VeeST-database (abio_proj.rds, opgebouwd in scripts/main_veest.R)
# aan de variabelen voor de twee publicaties. Dit script wijzigt de bestaande
# rapportscripts niet en schrijft geen data buiten de projectmap op SharePoint.
#
# Bron per tabel (alle kolommen komen uit abio_proj.rds tenzij anders vermeld):
#   dt_site  locatie, gebied, regio, campagne, selectievlaggen
#   dt_sed   slib (vaste fase): XRF (AgroCares, gecorrigeerd naar 60 gr. C),
#            zuurdestructie (B-Ware), P-AL, P-CaCl2, organische stof (LOI)
#   dt_bank  oever 0-25 en 25-50 cm (AgroCares): XRF, P-AL, P-CaCl2, TOC,
#            uitwisselbaar Ca (cobalt-hexamine), Fe/Al Mehlich-3 (alleen 2024)
#   dt_pw    poriewater slib (B-Ware)
#   dt_phys  veldmetingen: redox, temperatuur, waterdiepte, slibdikte, talud,
#            onderholling, drooglegging, dikte veraarde laag
#   dt_pen   indringingsweerstand per dieptebin (oever, insteek, perceel) uit
#            abio_proj; per cm uit Processed_data_workspace.RData (penmerge)
#   dt_peat  veentypering (scripts/fig_veentypering.R) en veendikte uit de
#            RWS/NOBV-veendiktekaart (scripts/fig_veendikte.R)
#
# Let op:
#   * abio_proj$lat bevat de lengtegraad en abio_proj$lon de breedtegraad
#     (verwisseld, net als Start_traject_long/lat); hier rechtgezet.
#   * Kolommen A_*_RT / A_*_OF / Z_* van de oever staan in de labbestanden op
#     het tabblad LiaB. Hier worden de natchemische kolommen gebruikt (XRF,
#     TOC, P-AL, CaCl2, cobalt-hexamine, Mehlich-3) plus C/N (= TOC / A_N_RT), de
#     enige C/N-kolom in de database.
#   * Voor slib is geen TOC of C/N gemeten, alleen organische stof (LOI);
#     C_est = OS / 1,72. Poriewater heeft DOC (alleen 2024) en TIC/CO2/HCO3.
#   * XRF bevat geen Zr (zirkonium, een inert spoorelement); Nb (niobium)
#     wordt als tweede inert spoorelement naast Ti, Al en Ga gebruikt.
#   * XRF-kolomnamen zijn oxiden, de waarden zijn elementgehalten (zie onder).

library(data.table)

# Molaire massa's (g/mol) ------------------------------------------------------
mm <- c(Si = 28.085, Ti = 47.867, Al = 26.982, Fe = 55.845, Mn = 54.938,
        Mg = 24.305, Ca = 40.078, Na = 22.990, K = 39.098, P = 30.974,
        S = 32.065, Ga = 69.723, Nb = 92.906, C = 12.011, N = 14.007,
        Cl = 35.453)
# De XRF-kolommen heten naar het oxide (SiO2, P2O5, ...), maar het lab heeft de
# gehalten als element gerapporteerd (g/kg of mg/kg element). Controle tegen de
# B-Ware-destructie van het slib (mediaan XRF/destructie): P 1,18, Mg 0,97,
# Mn 1,10 als element; als oxide gelezen zou P op 0,52 uitkomen. Zwavel wijkt
# af (0,58) en Fe ligt in de XRF hoger (1,5), passend bij onvolledige
# ontsluiting in de destructie.
oxide_el <- c(SiO2 = 'Si', TiO2 = 'Ti', Al2O3 = 'Al', Fe2O3 = 'Fe', MnO = 'Mn',
              MgO = 'Mg', CaO = 'Ca', Na2O = 'Na', K2O = 'K', P2O5 = 'P', SO3 = 'S')
# Koolstof in slib: niet gemeten; geschat uit organische stof (gloeiverlies)
# met dezelfde factor als in het project (OS = 1,72 x TOC).
c_per_os <- 1 / 1.72

#' Pad naar de VeeST-datamap op SharePoint
#'
#' @return Character, pad met afsluitende slash.
veest_workspace <- function() {
  paste0(Sys.getenv('NMI-SITE'),
         '/O 1900 - O 2000/1922.N.23 VeeST vwsloot vd toekomst/05. Data/')
}

#' Laad de samengevoegde VeeST-database
#'
#' @param pad Pad naar abio_proj.rds (standaard output/rapport op SharePoint).
#' @return data.table met een rij per sloot x jaar (WP1 en WP2).
laad_abio <- function(pad = paste0(veest_workspace(), 'output/rapport/abio_proj.rds')) {
  abio <- as.data.table(readRDS(pad))
  abio[WP %in% c('WP1', 'WP2') & !is.na(SlootID) & !is.na(Gebiedsnaam)]
}

#' Haal een kolom numeriek op, ook als de naam niet-ASCII tekens bevat
#'
#' Kolomnamen met een micro-teken zijn in abio_proj niet betrouwbaar via naam
#' te selecteren (encoding). Deze helper zoekt op een reguliere expressie en
#' geeft NA als de kolom ontbreekt.
#'
#' @param dt data.table.
#' @param patroon Reguliere expressie die precies een kolom matcht.
#' @return Numerieke vector (NA als de kolom niet bestaat).
kol <- function(dt, patroon) {
  i <- grep(patroon, names(dt))
  if (length(i) != 1L) {
    if (length(i) > 1L) {
      warning('meerdere kolommen voor ', patroon, ': ', paste(names(dt)[i], collapse = ', '))
    }
    return(rep(NA_real_, nrow(dt)))
  }
  suppressWarnings(as.numeric(dt[[i]]))
}

#' XRF-gehalten (element, g/kg of mg/kg) omrekenen naar mol/kg
#'
#' @param dt data.table (abio_proj).
#' @param suffix Laagsuffix: 'SB', 'OR_25' of 'OR_50'.
#' @return data.table met kolommen xrf_Si ... xrf_S (mol/kg droge stof,
#'   60 gr. C) en xrf_Ga, xrf_Nb (mmol/kg).
xrf_mol <- function(dt, suffix) {
  out <- data.table(.rij = seq_len(nrow(dt)))
  for (ox in names(oxide_el)) {
    eenheid <- if (ox == 'MnO') 'mg/kg' else 'g/kg'
    x <- kol(dt, paste0('^', ox, '_xrf_', eenheid, '_', suffix, '$'))
    if (eenheid == 'mg/kg') x <- x / 1000
    out[, (oxide_el[[ox]]) := x / mm[[oxide_el[[ox]]]]]
  }
  out[, Ga := kol(dt, paste0('^Ga_xrf_mg/kg_', suffix, '$')) / mm[['Ga']]]   # mmol/kg
  out[, Nb := kol(dt, paste0('^Nb_xrf_mg/kg_', suffix, '$')) / mm[['Nb']]]   # mmol/kg
  out[, .rij := NULL]
  setnames(out, paste0('xrf_', names(out)))
  out
}

#' Sleutelkolommen per rij van abio_proj
#'
#' @param dt data.table (abio_proj).
#' @return data.table met site_id, year en wp.
sleutel <- function(dt) dt[, .(site_id = SlootID, year = jaar, wp = WP)]

#' Tabel per sloot: locatie, gebied, regio en selectievlaggen
#'
#' Eén rij per SlootID. `campaign_year` is het eerste jaar met slibchemie
#' (WP1: meetjaar; WP2: nulmeting 2024). Regio `region`: east = Fryslân,
#' Overijssel (WDOD) en Eemland (WVV), zoals afgesproken voor de publicaties;
#' `region_noeem` zet Eemland bij west (indeling van de rapporten, zie
#' functions_veest.R::bepaal_regio) voor een gevoeligheidsanalyse.
#'
#' @param abio Uitvoer van [laad_abio()].
#' @return data.table.
maak_dt_site <- function(abio) {
  oost_gebieden <- c('Staphorsterveld', 'Olde Maten', 'Mastenbroek', 'Poppenhuizen',
                     'Hegewarren', 'Idzega', 'Blesdijke (Nijkspolder)')
  ab <- copy(abio)
  ab[, heeft_slibchemie := !is.na(kol(ab, '^P-AL mg/kg_SB$'))]
  ab[, heeft_xrf_3 := !is.na(kol(ab, '^TiO2_xrf_g/kg_SB$')) &
                      !is.na(kol(ab, '^TiO2_xrf_g/kg_OR_25$')) &
                      !is.na(kol(ab, '^TiO2_xrf_g/kg_OR_50$'))]
  ab[, lat_fix := suppressWarnings(as.numeric(lon))]   # verwisseld in bron
  ab[, lon_fix := suppressWarnings(as.numeric(lat))]
  setorder(ab, SlootID, jaar)
  site <- ab[, .(
    site_short    = SlootID_kort[1],
    area_code     = gebied[1],
    area          = Gebiedsnaam[1],
    waterboard    = waterschap[1],
    treatment     = Behandeling[1],
    wp            = WP[1],
    lat           = mean(lat_fix, na.rm = TRUE),
    lon           = mean(lon_fix, na.rm = TRUE),
    years         = paste(sort(unique(jaar)), collapse = '/'),
    campaign_year = if (any(heeft_slibchemie)) min(jaar[heeft_slibchemie]) else NA_integer_,
    flag_analysis = any(MeenemenDataAnalyse_totaal == 'ja', na.rm = TRUE),
    flag_clay     = any(grepl('klei', MeenemenDataAnalyse_totaal), na.rm = TRUE),
    flag_xrf_complete = any(heeft_xrf_3)
  ), by = .(site_id = SlootID)]
  site[, region := factor(fifelse(waterboard %in% c('Fryslân', 'WDOD', 'WVV') | area %in% oost_gebieden,
                                  'east', 'west'), levels = c('west', 'east'))]
  site[, region_noeem := factor(fifelse(waterboard %in% c('Fryslân', 'WDOD'), 'east', 'west'),
                                levels = c('west', 'east'))]
  site[!is.finite(lat), lat := NA_real_][!is.finite(lon), lon := NA_real_]
  site[]
}

#' Slibchemie (vaste fase) per sloot x jaar
#'
#' Eenheden: mol/kg DS voor XRF-hoofdelementen en destructie (B-Ware, mmol/kg
#' omgerekend), mmol/kg voor P_AL, P_CaCl2, Ga en Nb; organische stof in %
#' (gloeiverlies, geen TOC beschikbaar voor slib).
#'
#' @param abio Uitvoer van [laad_abio()].
#' @return data.table.
maak_dt_sed <- function(abio) {
  out <- cbind(sleutel(abio), xrf_mol(abio, 'SB'))
  out[, `:=`(
    dest_P    = kol(abio, '^P_mmol/kg DW_SB$') / 1000,
    dest_Fe   = kol(abio, '^Fe_mmol/kg DW_SB$') / 1000,
    dest_S    = kol(abio, '^S_mmol/kg DW_SB$') / 1000,
    dest_Ca   = kol(abio, '^Ca_mmol/kg DW_SB$') / 1000,
    dest_Mg   = kol(abio, '^Mg_mmol/kg DW_SB$') / 1000,
    dest_Mn   = kol(abio, '^Mn_mmol/kg DW_SB$') / 1000,
    dest_Al   = kol(abio, '^Al_mmol/kg DW_SB$') / 1000,
    dest_Si   = kol(abio, '^Si_mmol/kg DW_SB$') / 1000,
    dest_Cl   = kol(abio, '^Cl _mmol/kg DW_SB$') / 1000,
    P_AL      = kol(abio, '^P-AL mg/kg_SB$') / mm[['P']],      # mmol/kg
    P_CaCl2   = kol(abio, '^P_CC_mg/kg_SB$') / mm[['P']],      # mmol/kg
    PO4_CaCl2 = kol(abio, '^P-PO4_CC_mg/kg_SB$') / mm[['P']],
    NH4_CaCl2 = kol(abio, '^N-NH4_CC_mg/kg_SB$') / mm[['N']],
    Fe_CaCl2  = kol(abio, '^Fe_CC_mg/kg_SB$') / mm[['Fe']],
    S_CaCl2   = kol(abio, '^S_CC_mg/kg_SB$') / mm[['S']],
    pH_CaCl2  = kol(abio, '^pH_CC_SB$'),
    OM_pct    = kol(abio, '^OS gehalte_%_SB$'),                # LOI, B-Ware
    bulk_density = kol(abio, '^bulk density_kg DW/L FW_SB$'),
    moisture_pct = kol(abio, '^vochtgeh_%_SB$'),
    xrf_corr_factor = kol(abio, '^correction_factor_SB$')
  )]
  out[, C_est := OM_pct * 10 * c_per_os / mm[['C']]]   # mol C/kg, geschat uit OS
  out[]
}

#' Oeverchemie 0-25 en 25-50 cm, lang formaat (kolom `layer`)
#'
#' @param abio Uitvoer van [laad_abio()].
#' @return data.table met `layer` = 'top' (0-25 cm) of 'sub' (25-50 cm).
maak_dt_bank <- function(abio) {
  een_laag <- function(sfx, laag) {
    out <- cbind(sleutel(abio), data.table(layer = laag), xrf_mol(abio, sfx))
    out[, `:=`(
      P_AL      = kol(abio, paste0('^P-AL mg/kg_', sfx, '$')) / mm[['P']],
      P_CaCl2   = kol(abio, paste0('^P_CC_mg/kg_', sfx, '$')) / mm[['P']],
      PO4_CaCl2 = kol(abio, paste0('^P-PO4_CC_mg/kg_', sfx, '$')) / mm[['P']],
      NH4_CaCl2 = kol(abio, paste0('^N-NH4_CC_mg/kg_', sfx, '$')) / mm[['N']],
      Fe_CaCl2  = kol(abio, paste0('^Fe_CC_mg/kg_', sfx, '$')) / mm[['Fe']],
      S_CaCl2   = kol(abio, paste0('^S_CC_mg/kg_', sfx, '$')) / mm[['S']],
      pH_CaCl2  = kol(abio, paste0('^pH_CC_', sfx, '$')),
      TOC       = kol(abio, paste0('^TOC \\[g/kg\\]_', sfx, '$')) / mm[['C']], # mol C/kg
      CN_reported = kol(abio, paste0('^A_CN_OF_', sfx, '$')),                 # liab-C / liab-N (niet gebruikt)
      N_tot     = kol(abio, paste0('^A_N_RT_', sfx, '$')),                    # g N/kg, liab-schatting
      Ca_exch   = kol(abio, paste0('^CA_CO_mmol\\+/kg_', sfx, '$')),           # mmol+/kg
      Mg_exch   = kol(abio, paste0('^MG_CO_mmol\\+/kg_', sfx, '$')),
      CEC       = kol(abio, paste0('^CEC_CO_mmol\\+/kg_', sfx, '$')),
      Fe_M3     = kol(abio, paste0('^Fe_M3_mg/kg_', sfx, '$')) / mm[['Fe']],  # mmol/kg, 2024
      Al_M3     = kol(abio, paste0('^Al_M3_mg/kg_', sfx, '$')) / mm[['Al']],
      P_M3      = kol(abio, paste0('^P ?_M3_mg/kg_', sfx, '$')) / mm[['P']],
      clay_pct  = kol(abio, paste0('^Z_CLAY_SA_', sfx, '$')),                 # gemodelleerd
      density_est = kol(abio, paste0('^A_DENSITY_SA_', sfx, '$'))            # liab-schatting
    )]
    # C/N = gemeten TOC (droge verbranding) / totaal-N (A_N_RT, liab-schatting),
    # beide g/kg. Advies AgroCares (1 dec 2026): zelf berekende C/N is
    # betrouwbaarder dan de gerapporteerde A_CN_OF, die liab-C gebruikt en boven
    # ~300 g C/kg afvlakt. Sinds 3 dec 2026 overal in de analyses (CN);
    # CN_reported blijft alleen ter vergelijking.
    out[, CN := TOC * mm[['C']] / N_tot]
    out
  }
  rbindlist(list(een_laag('OR_25', 'top'), een_laag('OR_50', 'sub')))[]
}

#' Poriewater van het slib (B-Ware), umol/l
#'
#' @param abio Uitvoer van [laad_abio()].
#' @return data.table.
maak_dt_pw <- function(abio) {
  out <- sleutel(abio)
  el <- c('P', 'Fe', 'S', 'NH4', 'NO3', 'Cl', 'Ca', 'Mg', 'Na', 'K', 'Al', 'Mn', 'Si', 'DOC', 'HCO3')
  for (e in el) out[, (paste0('pw_', e)) := kol(abio, paste0('^', e, '_.mol/l_PW$'))]
  out[, pw_TIC := kol(abio, '^TIC conc _.mol/l_PW$')]
  out[, pw_CO2 := kol(abio, '^CO2_.mol/l_PW$')]
  out[, `:=`(pw_pH = kol(abio, '^pH_PW$'),
             pw_alk = kol(abio, '^alk_meq/l_PW$'),
             pw_EC = kol(abio, '^EGV_.s/cm_PW$'),
             pw_date = abio$datum_PW)]
  out[]
}

#' Veldmetingen in en langs de sloot
#'
#' @param abio Uitvoer van [laad_abio()].
#' @return data.table.
maak_dt_phys <- function(abio) {
  out <- sleutel(abio)
  out[, `:=`(
    date             = abio$datum,
    redox_ph7        = kol(abio, '^slib_redox_pH7$'),        # mV, slib 0-10 cm
    redox_water_ph7  = kol(abio, '^water_redox_pH7$'),
    water_temp       = kol(abio, '^watertemp_C$'),           # gr. C
    water_depth      = kol(abio, '^max_wtd$'),               # m
    sludge_thickness = kol(abio, '^max_slib$'),              # m
    slope_above      = kol(abio, '^tldk_oevrwtr_graden$'),   # graden, oever-waterlijn
    slope_under      = kol(abio, '^tldk_wtrwtr_graden$'),    # graden, onder water
    undercut_cm      = kol(abio, '^holleoever$'),            # cm, gemiddelde van 5
    drainage_depth   = kol(abio, '^drglg$'),                 # m, veldprofiel
    drainage_depth_nobv = kol(abio, '^Zomerdrooglegging_m_NOBV$'),
    decomposed_layer_cm = kol(abio, '^dkvalg$'),             # dikte veraarde laag
    water_EC         = kol(abio, '^water_conductiviteit_uS_cm$'),
    water_pH         = kol(abio, '^water_pH$'),
    soil_map_code    = abio$BODEMCODE,
    peat_type_map    = as.character(abio$veentype),
    clay_map_pct     = kol(abio, '^A_CLAY_MI$'),
    som_map          = kol(abio, '^A_SOM_LOI$')
  )]
  out[]
}

#' Indringingsweerstand per dieptebin (MPa), lang formaat
#'
#' Uit abio_proj: bins oever_[0,10] ... perceel_(50,85] plus de samenvattende
#' draagkracht_* kolommen (berekend in scripts/data_import_ppr.R).
#'
#' @param abio Uitvoer van [laad_abio()].
#' @return list(bins = data.table lang, summary = data.table breed).
maak_dt_pen <- function(abio) {
  bakken <- c('[0,10]', '(10,20]', '(20,30]', '(30,40]', '(40,50]', '(50,85]')
  bak_mid <- c(5, 15, 25, 35, 45, 67.5)
  rijen <- list()
  for (sectie in c('oever', 'insteek', 'perceel')) {
    for (i in seq_along(bakken)) {
      k <- paste0(sectie, '_', bakken[i])
      if (!k %in% names(abio)) next
      rijen[[k]] <- cbind(
        sleutel(abio),
        data.table(section = sectie, depth_bin = bakken[i], depth_mid = bak_mid[i],
                   resistance = suppressWarnings(as.numeric(abio[[k]])))
      )
    }
  }
  bins <- rbindlist(rijen)[!is.na(resistance)]
  bins[, section := factor(section, levels = c('oever', 'insteek', 'perceel'),
                           labels = c('bank', 'edge', 'field'))]
  summary <- sleutel(abio)[, `:=`(
    bc_bank       = kol(abio, '^draagkracht_oever$'),
    bc_edge       = kol(abio, '^draagkracht_insteek$'),
    bc_field      = kol(abio, '^draagkracht_perceel$'),
    bc_field_deep = kol(abio, '^draagkracht_perceel_diep$')
  )]
  list(bins = bins[], summary = summary[])
}

#' Ruwe penetrometerprofielen per cm (traag: laadt de RData-workspace)
#'
#' Slaat een compacte kopie op in output/rapport/pen_long.rds zodat de
#' workspace maar één keer geladen hoeft te worden.
#'
#' @param cache Pad naar het cachebestand.
#' @param vernieuw Opnieuw uit de RData-workspace lezen.
#' @return data.table met site_id, year, section, plot, depth_cm, resistance,
#'   date en cone.
laad_pen_long <- function(cache = paste0(veest_workspace(), 'output/rapport/pen_long.rds'),
                          vernieuw = FALSE) {
  if (file.exists(cache) && !vernieuw) return(as.data.table(readRDS(cache)))
  e <- new.env()
  load(paste0(veest_workspace(), 'Processed_data_workspace.RData'), envir = e)
  pm <- as.data.table(get('penmerge', envir = e))
  out <- pm[!is.na(SlootID), .(
    site_id = SlootID, year = as.integer(jaar),
    section = factor(sectie, levels = c('oever', 'insteek', 'perceel'),
                     labels = c('bank', 'edge', 'field')),
    plot = plot, depth_cm = as.numeric(Diept),
    resistance = suppressWarnings(as.numeric(indringingsweerstand)),
    date = as.Date(Plotdatum, format = '%d-%m-%y'),
    cone = `Cone type`
  )]
  saveRDS(out, cache)
  out[]
}

#' Veentypering en veendikte per sloot
#'
#' Veentypering uit scripts/fig_veentypering.R (score op C/N en uitwisselbaar
#' Ca van de laag 25-50 cm; mineraalrijk bij TOC < 300 g/kg) en veendikte uit
#' scripts/fig_veendikte.R (RWS/NOBV-kaart, mediaan binnen 100 m).
#'
#' @return data.table met één rij per sloot.
maak_dt_peat <- function() {
  w <- paste0(veest_workspace(), 'output/rapport/')
  vt <- as.data.table(readRDS(paste0(w, 'veentypering_sloot.rds')))
  vd <- as.data.table(readRDS(paste0(w, 'veendikte_sloot.rds')))
  out <- merge(
    vt[, .(site_id = SlootID, trophic = trofie, mineral = mineraal, peat_class = type,
           typing_score = score, delta_clr = delta_clr)],
    vd[, .(site_id = SlootID, peat_thickness_cm = veendikte_cm,
           peat_thickness_point_cm = veendikte_punt_cm)],
    by = 'site_id', all = TRUE
  )
  out[, trophic := factor(trophic, levels = c('arm', 'midden', 'rijk'),
                          labels = c('poor', 'intermediate', 'rich'))]
  out[, mineral := factor(mineral, levels = c('veen', 'mineraalrijk'),
                          labels = c('peat', 'mineral-rich'))]
  out[]
}

#' Bouw alle tabellen in één keer
#'
#' @param abio Uitvoer van [laad_abio()]; standaard wordt die geladen.
#' @return Named list met dt_site, dt_sed, dt_bank, dt_pw, dt_phys, dt_pen en
#'   dt_peat.
maak_veest_tabellen <- function(abio = laad_abio()) {
  list(
    dt_site = maak_dt_site(abio),
    dt_sed  = maak_dt_sed(abio),
    dt_bank = maak_dt_bank(abio),
    dt_pw   = maak_dt_pw(abio),
    dt_phys = maak_dt_phys(abio),
    dt_pen  = maak_dt_pen(abio),
    dt_peat = maak_dt_peat()
  )
}
