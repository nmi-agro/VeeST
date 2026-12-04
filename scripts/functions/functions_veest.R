# Import funs ------------------------------------
## load rtkgps data dxf format -----------------------------------------------------
importGPS <- function(inputdir = paste0(workspace,"./GPS")){
  # load all results from aquo kit from input dir
  gps <- list.files(path= paste0(inputdir), pattern=".dxf", full.names =  T)
  # basename() i.p.v. gsub() op het pad: een pad met backslashes (bv. uit
  # NMI-SITE) werkt als regex niet en liet dan het hele pad in de naam staan
  names <- sub("\\.dxf$", "", basename(gps))
  dt.names <- data.table(ID = 1:length(names), name = names)
  gps <- lapply(gps, st_read, as_tibble = FALSE, stringsAsFactors = TRUE)
  gps <- rbindlist(gps, fill =T, use.names = T, idcol = "ID")
  gps <- merge(dt.names, gps , by = "ID")
  gps <- st_as_sf(gps, crs = 28992)
  gps <- st_zm(gps, crs = 28992)
  return(gps)
}
## load gps in csv format ----------------------------------------------------------
importGPS2 <- function(inputdir = paste0(workspace,"./GPS"), gpsid = 36){
  # load all results from aquo kit from input dir
  gps2 <- list.files(path= paste0(inputdir), pattern=".csv", full.names =  T)
  names <- sub("\\.csv$", "", basename(gps2))  # basename(): zie importGPS()
  dt.names <- data.table(ID = 1:length(names), name = names)
  gps2 <- lapply(gps2, fread, stringsAsFactors = FALSE)
  gps2 <- rbindlist(gps2, fill =T, use.names = T, idcol = "ID")
  gps2 <- merge(dt.names, gps2 , by = "ID")
  gps2[,ID := ID+gpsid]
  gps2 <- st_as_sf(gps2, coords = c('x','y','z'), crs = 28992)
  return(gps2)
}
## load gps profielen     ----------------------------------------------------------
importGPSprof <- function(inputdir = paste0(workspace,"./GPS slootprofielen"), gpsid = 36){
  # load all results from aquo kit from input dir
  prof <- list.files(path= paste0(inputdir), pattern=".csv", full.names =  T)
  # basename() i.p.v. gsub() op het pad: een pad met backslashes (bv. uit
  # NMI-SITE) werkt als regex niet en liet dan het hele pad in de naam staan
  names <- tools::file_path_sans_ext(basename(prof))
  dt.names <- data.table(ID = 1:length(names), name = names)
  prof <- lapply( prof, fread, stringsAsFactors = FALSE)
  prof <- rbindlist( prof, fill =T, use.names = T, idcol = "ID")
  prof <- merge(dt.names,  prof , by = "ID")
  prof <- st_as_sf(prof, coords = c('x','y','z'), crs = 28992, remove = FALSE)
  return(prof)
}
## Import penetrometerdata in txt format -------------------------------------------
importPen <- function(inputdir = paste0(workspace,"./Penetrometer")){
  
  pen <- list.files(path= paste0(inputdir), pattern=".TXT", full.names =  T)
  
  # include filesname
  names <- sub("\\.TXT$", "", basename(pen))  # basename(): zie importGPS()
  dt.names <- data.table(ID = 1:length(names), name = names)
  # include metadata
  penheader <- lapply(pen, fread, sep=';', nrows = 13)
  penheader <- rbindlist(penheader, fill =F, use.names = F, idcol = "ID")
  penheader <- penheader[,metadata:= sapply(strsplit(`INSTRUMENT EIJKELKAMP PENETROLOGGER SN       0`,':'), `[`,2)]
  penheader <- penheader[,header:= sapply(strsplit(`INSTRUMENT EIJKELKAMP PENETROLOGGER SN       0`,':'), `[`,1)]
  penheader <- penheader[!is.na(metadata),]
  # trim spaces
  penheader <- penheader[,metadata := gsub(' $','',metadata)]
  penheader <- penheader[,header := gsub(' $','',header)]
  # trim character columns from starting and ending space
  cols <- colnames(penheader)[sapply(penheader, is.character)] # which colnames are character
  penheader <- penheader[,(cols) := lapply(.SD, function(x) gsub("^\\s+|\\s+$", "", x)),.SDcols = cols]
  penheader <- data.table(ID = penheader$ID, header = rep(penheader$header[penheader$ID == 1], uniqueN(penheader$ID)), metadata = penheader$metadata)
  penheader <- dcast(penheader, ID ~ header, value.var = 'metadata')
  penheader <- merge(penheader, dt.names, by = 'ID')
  # import data
  pen <- lapply(pen, fread, sep=';', skip = 14)
  pen <- rbindlist(pen, fill =F, use.names = F, idcol = "ID")
  pen <- pen[, c("Diept", "Pen01" ,"Pen02" ,"Pen03" ,"Pen04", "Pen05", "Pen06", "Pen07", "Pen08", "Pen09" ,"Pen10") := tstrsplit(`Diept	Pen01	Pen02	Pen03	Pen04	Pen05	Pen06	Pen07	Pen08	Pen09	Pen10`, " ", fixed=TRUE)]
  
  # merge with metadata
  pen <- merge(pen, penheader, by = 'ID')
  pen <- pen[,-c('Diept	Pen01	Pen02	Pen03	Pen04	Pen05	Pen06	Pen07	Pen08	Pen09	Pen10')]
  
  # convert character 2 number
  changeCols <- colnames(pen[,2:12])
  pen <- pen[,(changeCols):= lapply(.SD, as.numeric), .SDcols = changeCols]
  
  # change format
  pen <- melt.data.table(pen, id.vars = c('ID','Plotnaam','name','Diept','Conustype','Plotdatum','Penetratie snelheid'), 
                          measure.vars = c( "Pen01" ,"Pen02" ,"Pen03" ,"Pen04", "Pen05", "Pen06", "Pen07", "Pen08", "Pen09" ,"Pen10"),
                          variable.name = 'Pen', value.name = 'indringingsweerstand')
  
  return(pen)
}

importPen2 <- function(inputdir = paste0(workspace,"./Penetrometer")){
  
  pen <- list.files(path= paste0(inputdir), pattern=".txt", full.names =  T)
  
  # include filesname
  names <- sub("\\.txt$", "", basename(pen))  # basename(): zie importGPS()
  dt.names <- data.table(ID = 1:length(names), name = names)
  # include metadata
  penheader <- lapply(pen, fread, sep=';', nrows = 13)
  penheader <- rbindlist(penheader, fill =F, use.names = F, idcol = "ID")
  penheader <- penheader[,metadata:= sapply(strsplit(`Eijkelkamp Penetro Viewer Vs. 6.08`,':'), `[`,2)]
  penheader <- penheader[,header:= sapply(strsplit(`Eijkelkamp Penetro Viewer Vs. 6.08`,':'), `[`,1)]
  penheader <- penheader[!is.na(metadata),]
  # trim spaces
  penheader <- penheader[,metadata := gsub(' $','',metadata)]
  penheader <- penheader[,header := gsub(' $','',header)]
  # Trim character columns from starting and ending space
  cols <- colnames(penheader)[sapply(penheader, is.character)]
  penheader <- penheader[, (cols) := lapply(.SD, function(x) gsub("^\\s+|\\s+$", "", x)), .SDcols = cols]
  penheader <- data.table(ID = penheader$ID, header = rep(penheader$header[penheader$ID == 1], uniqueN(penheader$ID)), metadata = penheader$metadata)
  penheader <- dcast(penheader, ID ~ header, value.var = 'metadata')
  penheader <- merge(penheader, dt.names, by = 'ID')
  # import data
  pen <- list.files(path= paste0(inputdir), pattern=".txt", full.names =  T)
  pen <- lapply(pen, fread, skip = 13, na.strings = c("", "NA", -1, "NaN"))
  pen <- rbindlist(pen, fill =F, use.names = F, idcol = "ID")
  rename_pen_columns <- function(pen_data) {
    # Kolommen hernoemen
    # Eerste 4 kolommen: ID, penplot, coords, start = 0
    # Rest: 00, 01, 02, ..., 80
    
    n_depth_cols <- ncol(pen_data) - 4
    new_names <- c("ID", "penplot", "coords", "start", 
                   sprintf("%02d", 0:(n_depth_cols - 1)))
    
    setnames(pen_data, new_names)
    pen_data
  }
  pen <- rename_pen_columns(pen)
  pen <-pen[,-  c('coords','start')]
  # Melt: zet alle dieptekolommen in 1 kolom zoals eerder format
  pen_long <- melt(pen, 
                   id.vars = c("ID", "penplot"),
                   measure.vars = sprintf("%02d", 0:80),
                   variable.name = "Diept",
                   value.name = "waarde")

  # merge with metadata
  pen <- merge(pen_long, penheader, by = 'ID')
  
  # change format
  pen <- pen[, c("Plotnaam", "Pen") := tstrsplit(penplot, "\\.", type.convert = TRUE)]
  pen <- pen[, indringingsweerstand:= as.numeric(waarde)]
  
  return(pen)
}

# Proces funs-----------------------
# get wind direction
get_cardinal_direction <- function(profiel_nr) {
  #copy the transect of the oever
  dt1 <- setDT(profiel_nr)
  
  #select first and last point
  first_point <- dt1[Puntnummer == min(Puntnummer)] |> st_as_sf() |> st_transform(4326) 
  last_point <- dt1[Puntnummer == max(Puntnummer)] |> st_as_sf() |> st_transform(4326)
  
  #calculate the azimuth in degrees
  azimuth <- st_azimuth(first_point, last_point)
  
  if (azimuth < 0) {
    azimuth <- azimuth + 360  # Ensure azimuth is positive
  }
  
  #recalculate to a direction
  if (azimuth >= 0 && azimuth < 22.5){
    transect_direction <- "Noord"
  }
  if (azimuth >= 22.5 && azimuth < 67.5){
    transect_direction <- "Noordoost"
  }
  if (azimuth >= 67.5 && azimuth < 112.5){
    transect_direction <- "Oost"
  }
  if (azimuth >= 112.5 && azimuth < 157.5){
    transect_direction <- "Zuidoost"
  }
  if (azimuth >= 157.5 && azimuth < 202.5){
    transect_direction <- "Zuid"
  }
  if (azimuth >= 202.5 && azimuth < 247.5){
    transect_direction <- "Zuidwest"
  }
  if (azimuth >= 247.5 && azimuth < 292.5){
    transect_direction <- "West"
  }
  if (azimuth >= 292.5 && azimuth < 337.5){
    transect_direction <- "Noordwest"
  }
  if (azimuth >= 337.5 && azimuth < 361){
    transect_direction <- "Noord"
  }
  
  #return
  return(transect_direction)
}

# calculate different slopes
calc_taludhoek <- function(profiel_nr){
  #copy the trasnect of the oever
  dt1 <- setDT(profiel_nr)
  # Waterpunten als referentie voor de waterlijn: punten die pas na correctie
  # water zijn (oever onder het waterpeil, zie corrigeer_oever_onder_waterlijn)
  # tellen hier niet mee, zodat het eerste/laatste waterpunt de waterlijn blijft.
  wtr <- if ("oever_naar_water" %in% names(dt1)) dt1[sectie == 'water' & !oever_naar_water] else dt1[sectie == 'water']

  # Bepaal de insteek (grens oever-perceel) per oeverzijde, zodat de
  # taludhoekbepaling nooit verder gaat dan de insteek. Als er voor een
  # zijde geen insteek gerapporteerd is, wordt de grens niet beperkt (-Inf/Inf).
  insteek_dt <- dt1[grepl('insteek', Opmerking)]
  dist_insteek_1 <- if(nrow(insteek_dt[sectie_2 == 1]) > 0) min(insteek_dt[sectie_2 == 1, dist]) else -Inf
  dist_insteek_2 <- if(nrow(insteek_dt[sectie_2 == 2]) > 0) max(insteek_dt[sectie_2 == 2, dist]) else Inf

  #select first and last point first shore (3 meters from shoreline, maar niet verder dan de insteek)
  min_dist <- min(dt1[Opmerking == "waterlijn",'dist']) - 3
  first_point <- dt1[sectie == 'oever' & dist > min_dist & dist >= dist_insteek_1] 
  first_point <- first_point[Puntnummer == min(Puntnummer)]
  last_point <- wtr
  last_point <- last_point[Puntnummer == min(Puntnummer)]
  # calc angle
  tldk_bvwtr_perc_1 <-  100*(first_point$z-last_point$z) / (last_point$dist-first_point$dist)
  tldk_bvwtr_graden_1 <-  atan((first_point$z-last_point$z) / (last_point$dist-first_point$dist))*(180/pi)
  
  #select first and last point second shore (maar niet verder dan de insteek)
  max_dist <- max(dt1[Opmerking == "waterlijn",'dist']) + 3
  first_point <- dt1[sectie == 'oever' & dist < max_dist & dist <= dist_insteek_2]
  first_point <- first_point[Puntnummer == max(Puntnummer)]  
  last_point <- wtr
  last_point <- last_point[Puntnummer == max(Puntnummer)] 
  # calc angle
  tldk_bvwtr_perc_2 <-  100*(first_point$z-last_point$z) / (first_point$dist-last_point$dist)
  tldk_bvwtr_graden_2 <-  atan((first_point$z-last_point$z) / (first_point$dist-last_point$dist))*(180/pi)
  
  #select first and last point first shoreline
  first_point <- wtr
  first_point <- first_point[Puntnummer == min(Puntnummer)] 
  last_point <- dt1[sectie == 'water' & dist - first_point$dist < 1]
  # selecteer een locatie minder dan 1 meter verder dan de waterlijn
  last_point <- last_point[Puntnummer == max(Puntnummer)] 
  # calc angle bovenkant slib
  tldk_ondwtr_perc_1 <-  100*(first_point$z-last_point$z) / (last_point$dist-first_point$dist)
  tldk_ondwtr_graden_1 <-  atan((first_point$z-last_point$z) / (last_point$dist-first_point$dist))*(180/pi) 
  # calc angle onderkant slib
  tldk_vastbodem_perc_1 <-  100*((first_point$z-first_point$slib) -(last_point$z-last_point$slib)) / (last_point$dist - first_point$dist)
  tldk_vastbodem_graden_1 <-  atan(((first_point$z-first_point$slib) -(last_point$z-last_point$slib)) / (last_point$dist-first_point$dist))*(180/pi) 
  
  #select first and last point second shoreline
  first_point <- wtr
  first_point <- first_point[Puntnummer == max(Puntnummer)]  
  last_point <- dt1[sectie == 'water' & first_point$dist - dist < 1]
  # selecteer een locatie minder dan 50 cm verder dan de waterlijn
  last_point <- last_point[Puntnummer == min(Puntnummer)] 
  # calc angle
  tldk_ondwtr_perc_2 <-  100*(first_point$z-last_point$z) / (first_point$dist-last_point$dist)
  tldk_ondwtr_graden_2 <-  atan((first_point$z-last_point$z) / (first_point$dist-last_point$dist))*(180/pi) 
  # calc angle onderkant slib
  tldk_vastbodem_perc_2 <-  100*((first_point$z-first_point$slib) -(last_point$z-last_point$slib)) / (first_point$dist-last_point$dis)
  tldk_vastbodem_graden_2 <-  atan(((first_point$z-first_point$slib) -(last_point$z-last_point$slib)) / (first_point$dist-last_point$dis))*(180/pi) 
  
  #select first and last point watersurface
  waterlijn <- wtr
  waterlijn <- waterlijn[Puntnummer == min(Puntnummer)] # waterlijn sectie 1
  last_point <- dt1[z > waterlijn$z - 0.35 & sectie == 'water' & sectie_2 == 1]
  last_point <- last_point[Puntnummer == max(Puntnummer)]
  first_point <- dt1[z < waterlijn$z +0.35 & sectie == 'oever' & sectie_2 == 1 ]
  first_point <- first_point[Puntnummer == min(Puntnummer)]
  # calc angle
  tldk_wtrwtr_perc_1 <-  100*(waterlijn$z-last_point$z) / (last_point$dist-waterlijn$dist) # hoek rond waterlijn, het water in 
  tldk_oevrwtr_perc_1 <-  100*(first_point$z-waterlijn$z) / (waterlijn$dist-first_point$dist) # hoek rond waterlijn, oever op
  
  #select first and last point watersurface
  waterlijn <- wtr
  waterlijn <- waterlijn[Puntnummer == max(Puntnummer)] # waterlijn sectie 1
  last_point <- dt1[z > waterlijn$z -0.35 & sectie == 'water' & sectie_2 == 2]
  last_point <- last_point[Puntnummer == min(Puntnummer)]
  first_point <- dt1[z < waterlijn$z +0.35 & sectie == 'oever' & sectie_2 == 2 ]
  first_point <- first_point[Puntnummer == max(Puntnummer)]
  # calc angle
  tldk_wtrwtr_perc_2 <-  100*(waterlijn$z-last_point$z) / (waterlijn$dist-last_point$dist) # hoek rond waterlijn, het water in 
  tldk_oevrwtr_perc_2 <-  100*(first_point$z-waterlijn$z) / (first_point$dist-waterlijn$dist) # hoek rond waterlijn, oever op
  
    # Check if any variables are zero-length and replace with NA_real_
  if(length(tldk_bvwtr_perc_1) == 0) tldk_bvwtr_perc_1 <- NA_real_
  if(length(tldk_bvwtr_perc_2) == 0) tldk_bvwtr_perc_2 <- NA_real_
  if(length(tldk_ondwtr_perc_1) == 0) tldk_ondwtr_perc_1 <- NA_real_
  if(length(tldk_ondwtr_perc_2) == 0) tldk_ondwtr_perc_2 <- NA_real_
  if(length(tldk_wtrwtr_perc_1) == 0) tldk_wtrwtr_perc_1 <- NA_real_
  if(length(tldk_wtrwtr_perc_2) == 0) tldk_wtrwtr_perc_2 <- NA_real_
  if(length(tldk_oevrwtr_perc_1) == 0) tldk_oevrwtr_perc_1 <- NA_real_
  if(length(tldk_oevrwtr_perc_2) == 0) tldk_oevrwtr_perc_2 <- NA_real_
  if(length(tldk_vastbodem_perc_1) == 0) tldk_vastbodem_perc_1 <- NA_real_
  if(length(tldk_vastbodem_perc_2) == 0) tldk_vastbodem_perc_2 <- NA_real_
  
  talud <- data.table(tldk_bvwtr_perc_1,tldk_bvwtr_perc_2,
             tldk_ondwtr_perc_1,tldk_ondwtr_perc_2,
             tldk_wtrwtr_perc_1, tldk_wtrwtr_perc_2,
             tldk_oevrwtr_perc_1,  tldk_oevrwtr_perc_2,
             tldk_vastbodem_perc_1,tldk_vastbodem_perc_2,
             keep.rownames=T)
  print(unique(dt1$name))
  return(talud)

}

# Utility: compute R-squared between two variables in a data.frame / data.table
# returns NA_real_ if columns are missing or insufficient observations
get_r_squared <- function(dt, x_col, y_col) {
  # accept data.frame or data.table
  if (!is.data.frame(dt)) return(NA_real_)
  if (!(x_col %in% names(dt) && y_col %in% names(dt))) return(NA_real_)
  x <- dt[[x_col]]
  y <- dt[[y_col]]
  ok <- !is.na(x) & !is.na(y)
  if (sum(ok) < 3) return(NA_real_)
  # fit simple linear model on the vectors
  fit <- try(stats::lm(y ~ x), silent = TRUE)
  if (inherits(fit, "try-error")) return(NA_real_)
  s <- summary(fit)$r.squared
  return(as.numeric(s))
}

# Correcties profielpunten ---------------------------------------------------------

#' Deel oeverpunten onder het waterpeil in als water
#'
#' Oeverpunten die meer dan `tol` onder het waterpeil van het profiel liggen en
#' direct aansluiten op een waterlijnpunt (zonder tussenliggend punt boven
#' water), liggen in werkelijkheid in het water, bijvoorbeeld onder een
#' overhangende oever of omdat de waterlijn pas na deze punten is ingemeten.
#' Deze punten krijgen sectie 'water' en het waterpeil van het profiel. Lage
#' punten verderop op de oever (bv. een greppel) blijven oever.
#'
#' @param profiel data.table met ID, Puntnummer, sectie, z, wl, numwl_min en
#'   numwl_max; wl is alleen ingevuld tussen de waterlijnen.
#' @param tol Tolerantie in m (orde van de GPS-nauwkeurigheid).
#' @return Het aangepaste profiel (by reference), onzichtbaar. Kolom
#'   `oever_naar_water` geeft aan welke punten zijn aangepast.
corrigeer_oever_onder_waterlijn <- function(profiel, tol = 0.02) {
  markeer <- function(onder, pn, wl_min, wl_max) {
    o <- order(pn)
    onder <- onder[o]; pn <- pn[o]
    r <- logical(length(pn))
    i <- match(wl_min, pn) - 1
    while (!is.na(i) && i >= 1 && isTRUE(onder[i])) { r[i] <- TRUE; i <- i - 1 }
    j <- match(wl_max, pn) + 1
    while (!is.na(j) && j <= length(pn) && isTRUE(onder[j])) { r[j] <- TRUE; j <- j + 1 }
    r[order(o)]
  }
  profiel[, wl_profiel := mean(wl, na.rm = TRUE), by = ID]
  profiel[, onder_wl := sectie == "oever" & !is.na(wl_profiel) & z < wl_profiel - tol]
  profiel[, oever_naar_water := markeer(onder_wl, Puntnummer, numwl_min[1], numwl_max[1]), by = ID]
  profiel[oever_naar_water == TRUE, `:=`(sectie = "water", wl = wl_profiel)]
  profiel[, c("wl_profiel", "onder_wl") := NULL]
  invisible(profiel)
}

#' Markeer waterpunten waar de GPS-stok vermoedelijk op de vaste bodem stond
#'
#' Waterpunten zonder slibpeiling (geen getal in Opmerking, geen waterlijn) die
#' meer dan `drempel` lager liggen dan de mediane hoogte van de gepeilde
#' waterpunten in hetzelfde profiel. Op zulke punten is de stok door het slib
#' gezakt; de berekende waterdiepte is dan in werkelijkheid de diepte tot (bijna)
#' de vaste bodem. Voor deze punten wordt de waterdiepte (wtd) NA.
#'
#' @param profiel data.table met ID, sectie, z, wl, Opmerking en wtd.
#' @param drempel Hoogteverschil in m.
#' @return Het aangepaste profiel (by reference), onzichtbaar. Kolom
#'   `stok_op_vaste_bodem` geeft aan welke punten zijn gemarkeerd.
markeer_stok_op_vaste_bodem <- function(profiel, drempel = 0.15) {
  profiel[, gepeild := sectie == "water" & !is.na(suppressWarnings(as.numeric(Opmerking)))]
  profiel[, z_gepeild := if (any(gepeild)) median(z[gepeild]) else NA_real_, by = ID]
  profiel[, stok_op_vaste_bodem := sectie == "water" & !is.na(wl) & !gepeild &
            !grepl("waterlijn", Opmerking) & !is.na(z_gepeild) & z < z_gepeild - drempel]
  profiel[stok_op_vaste_bodem == TRUE, wtd := NA_real_]
  profiel[, c("gepeild", "z_gepeild") := NULL]
  invisible(profiel)
}

# Visualise profielen-------------------------------------------------------------
visualise_profiel<- function(proftest){
  # i <- unique(profiel$ID)[181]
  # proftest <- profiel[ID == i,]  # <-- verwijderd: overschreef het argument
  # proftest <- proftest[!is.na(SlootID),]
  setDT(proftest)
  proftest <- proftest[sectie %in% c('oever','water')]
  zmin <- min(proftest$z-proftest$slib, na.rm = TRUE)

  ggplot() +
    geom_line(data = proftest, aes(x = midpoint_dist, y = z)) +
    geom_ribbon(data=proftest, aes(x= midpoint_dist,ymin=zmin, ymax=z-slib), fill = 'lightgreen', alpha =0.5)+
    geom_line(data = proftest, aes(x = midpoint_dist, y = z-slib)) +
    geom_ribbon(data=proftest, aes(x= midpoint_dist,ymin=z-slib, ymax=z), fill = 'brown', alpha =0.5)+
    geom_line(data = proftest[!is.na(wl),], aes(x = midpoint_dist, y = wl)) + 
    geom_ribbon(data=proftest[!is.na(wl),], aes(x= midpoint_dist, ymin=z, ymax=wl), fill = 'lightblue', alpha =0.5)+
    coord_fixed(ratio = 1, expand = TRUE)+
    # annotate('text', x = -4, y = -0.3,label = proftest$azimuth) +
    theme_minimal()+
    theme(
      strip.background = element_blank(),
      strip.text.x = element_text(size=15), 
      strip.text.y = element_text(size = 15), 
      axis.text.x = element_text(size = 15),
      axis.text.y = element_text(size= 15),
      axis.ticks =  element_line(colour = "black"),
      plot.title = element_text(size =15, face="bold", hjust = 0.5),
      panel.background = element_blank(),
      plot.background = element_blank(),
    )+
    labs(title = paste0("Dwarsprofiel oever en sloot op locatie ",unique(proftest$name)),
      subtitle = paste0("SlootID: ",unique(proftest$SlootID[!is.na(proftest$gebied)])," | jaar: ",unique(proftest$jaar[!is.na(proftest$gebied)])),
      x= "afstand in meters",y="diepte in mNAP")
  
  ggsave(file=paste0(workspace,'output/',unique(proftest$gebied[!is.na(proftest$gebied)]),'/profielen/profiel_',unique(proftest$SlootID[!is.na(proftest$gebied)]),"_",unique(proftest$ID[!is.na(proftest$gebied)]),'.png'),width = 25,height = 10,units='cm',dpi=800)
  
}

# Function to calculate RMSE as percentage of mean
calculate_rmse_percentage <- function(data, target_var, predictors) {
  # Select variables for model
  model_vars <- c("SlootID", target_var, predictors)
  model_data <- data[complete.cases(data[, ..model_vars]), ..model_vars]
  
  # Convert factors to numeric
  factor_cols <- names(model_data)[sapply(model_data, is.character)]
  factor_cols_2 <- names(model_data)[sapply(model_data, is.factor)]
  factor_cols <- c(factor_cols, factor_cols_2)
  if(length(factor_cols) > 0) {
    model_data[, (factor_cols) := lapply(.SD, as.factor), .SDcols = factor_cols]
    model_data[, (factor_cols) := lapply(.SD, as.numeric), .SDcols = factor_cols]
  }
  
  # Get model
  model <- xgb_models[[target_var]]
  
  # Prepare X data
  predictors_clean <- predictors[predictors %in% colnames(model_data)]
  X_data <- as.matrix(model_data[, ..predictors_clean])
  y_actual <- model_data[, get(target_var)]
  
  # Get predictions and calculate RMSE
  y_pred <- predict(model, X_data)
  rmse <- sqrt(mean((y_actual - y_pred)^2, na.rm = TRUE))
  
  # Calculate as percentage of mean
  mean_val <- mean(y_actual, na.rm = TRUE)
  rmse_pct <- (rmse / mean_val) * 100
  
  rmse_pct
}

# Function to get correlation direction between predictor and target
get_correlation_direction <- function(target_var, predictor_var, data) {
  corr <- cor(data[[target_var]], data[[predictor_var]], use = "complete.obs")
  ifelse(corr > 0, "+", "-")
}

## Methaanrisico-index -------------------------------------------------------------
#' Schaal een waarde lineair tussen twee vaste ankerpunten naar 0-1
#'
#' @param x Numerieke vector.
#' @param x_risico Waarde waarbij de component 1 is (maximaal risico).
#' @param x_geen Waarde waarbij de component 0 is (geen risico).
#' @return Numerieke vector tussen 0 en 1; NA blijft NA. Werkt in beide
#'   richtingen (`x_risico` mag groter of kleiner zijn dan `x_geen`).
schaal_anker <- function(x, x_risico, x_geen) {
  pmin(pmax((x - x_geen) / (x_risico - x_geen), 0), 1)
}

#' Bereken de methaanrisico-index van een sloot
#'
#' Absolute index (vaste ankerpunten, niet geschaald op de dataset) voor het
#' risico op methaanemissie uit de sloot. Productie vereist methanogene
#' omstandigheden in het slib; ondiep water en het ontbreken van ondergedoken
#' waterplanten verhogen de kans dat geproduceerd methaan de atmosfeer bereikt.
#' Index = redox-component x gemiddelde(waterdiepte-component, planten-component).
#' Zonder methanogene omstandigheden (redox-component 0) is het risico dus 0.
#'
#' @param redox_slib Redoxpotentiaal slib, gecorrigeerd naar pH 7 (mV).
#' @param waterdiepte Maximale waterdiepte (m).
#' @param subm_perc Bedekking ondergedoken waterplanten in waterzone 1 (%).
#' @param redox_anker Redox (mV) waarbij de component 1 resp. 0 is.
#'   Standaard -250 mV (methanogenese) en -100 mV (bovengrens sulfaatreductie).
#' @param diepte_anker Waterdiepte (m) waarbij de component 1 resp. 0 is.
#' @param subm_anker Bedekking (%) waarbij de component 1 resp. 0 is.
#' @return data.table met de drie componenten en `methaanrisico_index` (0-1).
#'   Ontbreekt de redox, dan is de index NA; ontbreekt waterdiepte of
#'   plantenbedekking, dan telt alleen de beschikbare component mee.
bereken_methaanrisico <- function(redox_slib, waterdiepte, subm_perc,
                                  redox_anker = c(-250, -100),
                                  diepte_anker = c(0.2, 0.8),
                                  subm_anker = c(0, 50)) {
  comp_redox  <- schaal_anker(redox_slib, redox_anker[1], redox_anker[2])
  comp_diepte <- schaal_anker(waterdiepte, diepte_anker[1], diepte_anker[2])
  comp_planten <- schaal_anker(subm_perc, subm_anker[1], subm_anker[2])
  m <- cbind(comp_diepte, comp_planten)
  transport <- ifelse(rowSums(!is.na(m)) == 0, NA_real_, rowMeans(m, na.rm = TRUE))
  data.table(
    methaan_redox_norm   = comp_redox,
    methaan_diepte_norm  = comp_diepte,
    methaan_planten_norm = comp_planten,
    methaanrisico_index  = comp_redox * transport
  )
}

## Regio-indeling ----------------------------------------------------------------
# Eén centrale indeling gebied -> regio voor ALLE rapportscripts (vastgesteld
# 20-11-2026). WP1: 193 sloten in 35 gebieden; west = 28 gebieden / 150 sloten
# (inclusief Eemland), noordoost = 7 gebieden / 43 sloten. Spaarnwoude telt als
# twee gebieden, GWV_DR (Polder Demmerik, Groot Wilnis-Vinkv. midden en zuid)
# als drie. De publicaties (R/publicaties) hebben een eigen indeling (Eemland
# oost) en gebruiken deze lookup niet.

#' Niveaus van de regio-factor
regio_niveaus <- c("West", "Noordoost")

#' Lookup gebied -> regio
#'
#' data.table met één rij per `Gebiedsnaam` (zoals in `abio_proj`) en de regio.
#' Alle 35 gebiedsnamen staan erin, ook de gebieden die alleen in WP2 zitten
#' (Bloemerdalergouw, Spaarnwoude - NZK boezem).
regio_lookup <- data.table::data.table(
  Gebiedsnaam = c(
    # noordoost (Wetterskip Fryslân en WDOD)
    "Blesdijke (Nijkspolder)", "Hegewarren", "Idzega", "Mastenbroek",
    "Olde Maten", "Poppenhuizen", "Staphorsterveld",
    # west (inclusief Eemland)
    "Aarlanderveen", "Akkerdijkse polder", "Assendelft", "Bloemerdalergouw",
    "de Tol", "Eemland", "Eilandspolder", "Groot Wilnis-Vinkv. (midden)",
    "Groot Wilnis-Vinkv. (zuid)", "Krimpenerwaard", "Krimpenerwaard -Nesse",
    "Landgoed Guntherstein", "Lange Weide", "Mijnden", "Polder Demmerik",
    "Polder Holland sticht west", "Polder Westzaan", "Reservaat Demmerik",
    "Ronde Hoep", "Spaarnwoude - NZK boezem", "Spaarnwoude - VB",
    "Stein Noord", "Stein Zuid", "Uithoornse polder", "Wormer- en Jisperveld",
    "Zeevang", "Zegveld", "Zuiderveen"
  ),
  regio = factor(c(rep("Noordoost", 7), rep("West", 28)), levels = regio_niveaus)
)

#' Deel gebieden in naar regio (west of noordoost)
#'
#' Gebruikt `regio_lookup`. Stopt bij een onbekende gebiedsnaam, zodat een
#' nieuwe of anders gespelde naam niet ongemerkt in een regio terechtkomt.
#'
#' @param gebied Character- of factorvector met gebiedsnamen zoals in
#'   `abio_proj$Gebiedsnaam`.
#' @return Factor met niveaus "West" en "Noordoost"; NA als `gebied` NA is.
#' @examples
#' bepaal_regio(c("Eemland", "Idzega", NA))
bepaal_regio <- function(gebied) {
  gebied <- as.character(gebied)
  onbekend <- setdiff(unique(gebied[!is.na(gebied)]), regio_lookup$Gebiedsnaam)
  if (length(onbekend) > 0) {
    stop("bepaal_regio(): gebied(en) niet in regio_lookup: ", paste(onbekend, collapse = ", "),
         ". Geef een Gebiedsnaam mee (geen waterschap) of vul regio_lookup aan.")
  }
  regio_lookup$regio[match(gebied, regio_lookup$Gebiedsnaam)]
}

#' Vaste kleuren voor de regio's (NMI-palet: nmi_dgreen en nmi_orange; donkergroen
#' en oranje verschillen ook in helderheid en blijven zo voor kleurenblinden uit
#' elkaar; het felle nmi_blue is op 4 dec 2026 vervangen)
kleuren_regio <- c("West" = "#3B6B20", "Noordoost" = "#FF6600")
# Boxplots met deze vulling: mediaanlijn zwart en iets dikker
# (geom_boxplot(median.colour = 'black', median.linewidth = 0.8)); wit was
# geprobeerd (4 dec 2026) maar oogde niet mooi.

#' Labels met aantallen per regio, bijvoorbeeld "West (n = 150)"
#'
#' @param regio Regio-vector (factor of character), één element per rij.
#' @param id Vector met de eenheid die geteld wordt (meestal `SlootID`), even
#'   lang als `regio`. Er worden unieke waarden geteld.
#' @param eenheid Tekst achter het aantal, bijvoorbeeld "sloten" of
#'   "monsters"; leeg (standaard) geeft alleen "n = ...".
#' @param regel_eind Scheidingsteken tussen naam en aantal (" " of "\n").
#' @return Named character vector met namen `regio_niveaus`, bruikbaar als
#'   `labels =` in een schaal of als labeller.
label_regio_n <- function(regio, id, eenheid = "", regel_eind = " ") {
  regio <- as.character(regio)
  n <- vapply(regio_niveaus, function(r) data.table::uniqueN(id[regio %in% r & !is.na(id)]), integer(1))
  tekst <- if (nzchar(eenheid)) paste0("(n = ", n, " ", eenheid, ")") else paste0("(n = ", n, ")")
  stats::setNames(paste0(regio_niveaus, regel_eind, tekst), regio_niveaus)
}

#' Bewaar een figuur op de vaste plek én als v2-kopie in output/figuren_v2
#'
#' Slaat op met `NMI.Themes::ggsave_nmi()` (juiste tekstgrootte met showtext)
#' en schrijft dezelfde figuur als `<naam>_v2.<ext>` naar `v2_dir`.
#'
#' @param plot ggplot-object.
#' @param bestand Volledig pad van de vaste uitvoer.
#' @param width,height,units,dpi Afmetingen, zoals bij `ggsave()`.
#' @param v2_dir Map voor de v2-kopie (relatief aan de projectmap).
#' @details De vaste uitvoer kan worden omgeleid met
#'   `options(veest.uitvoerpad = function(pad) ...)`, bijvoorbeeld om de hele
#'   keten lokaal te draaien zonder de projectmap op SharePoint te
#'   overschrijven. Zonder die optie verandert het pad niet.
#' @return Onzichtbaar het pad van de v2-kopie.
bewaar_figuur <- function(plot, bestand, width, height, units = "cm", dpi = 300,
                          v2_dir = "output/figuren_v2") {
  bestand <- getOption("veest.uitvoerpad", identity)(bestand)
  dir.create(dirname(bestand), recursive = TRUE, showWarnings = FALSE)
  dir.create(v2_dir, recursive = TRUE, showWarnings = FALSE)
  v2 <- file.path(v2_dir, sub("(\\.[A-Za-z]+)$", "_v2\\1", basename(bestand)))
  for (f in c(bestand, v2)) {
    NMI.Themes::ggsave_nmi(f, plot = plot, width = width, height = height, units = units, dpi = dpi, bg = "white")
  }
  message("geschreven: ", basename(bestand), " (+ ", basename(v2), ")")
  invisible(v2)
}

## Controle van aantallen ------------------------------------------------------
#' Vaste aantallen WP1-analyseselectie (MeenemenDataAnalyse_totaal == "ja")
n_wp1 <- list(sloten = 193L, gebieden = 35L, west = 150L, noordoost = 43L,
              gebieden_west = 28L, gebieden_noordoost = 7L)

#' Controleer en registreer de aantallen achter een analyse of figuur
#'
#' Telt unieke sloten en gebieden (totaal en per regio) en schrijft één regel
#' naar `bestand` (een bestaande regel met dezelfde `script` en `analyse` wordt
#' vervangen). Stopt als er meer dan 193 sloten in zitten, of als de aantallen
#' per regio afwijken van de WP1-selectie (150 west, 43 noordoost), tenzij
#' `subset_reden` aangeeft waarom bewust een deel van de sloten is gebruikt.
#'
#' @param dt data.table met de data zoals die de analyse of figuur in gaat.
#' @param script Naam van het script.
#' @param analyse Korte naam van de analyse of figuur (bijv. bestandsnaam).
#' @param id_kol Kolom met de sloot-ID.
#' @param gebied_kol Kolom met de gebiedsnaam.
#' @param subset_reden NA (standaard) als alle 193 sloten erin horen te zitten,
#'   anders de reden voor de subset (bijv. "alleen sloten met XRF").
#' @param max_sloten Bovengrens voor het aantal sloten; 193 voor WP1. Zet
#'   hoger (met een `subset_reden`) voor analyses die bewust WP2-sloten buiten
#'   de selectie meenemen.
#' @param bestand Pad van de controletabel.
#' @return Onzichtbaar de geregistreerde regel (data.table).
controleer_aantallen <- function(dt, script, analyse, id_kol = "SlootID", gebied_kol = "Gebiedsnaam",
                                 subset_reden = NA_character_, max_sloten = n_wp1$sloten,
                                 bestand = "output/controle_aantallen.csv") {
  d <- data.table::as.data.table(dt)[!is.na(get(id_kol))]
  regio <- bepaal_regio(d[[gebied_kol]])
  ids <- d[[id_kol]]
  rij <- data.table::data.table(
    script = script, analyse = analyse,
    n_sloten = data.table::uniqueN(ids),
    n_gebieden = data.table::uniqueN(d[[gebied_kol]]),
    n_west = data.table::uniqueN(ids[regio %in% "West"]),
    n_noordoost = data.table::uniqueN(ids[regio %in% "Noordoost"]),
    n_rijen = nrow(d),
    meerdere_rijen_per_sloot = nrow(d) > data.table::uniqueN(ids),
    subset_reden = subset_reden,
    datum = format(Sys.time(), "%Y-%m-%d %H:%M")
  )
  if (rij$n_sloten > max_sloten) {
    stop(sprintf("%s / %s: %d sloten, meer dan de toegestane %d.", script, analyse, rij$n_sloten, max_sloten))
  }
  if (is.na(subset_reden) && (rij$n_west != n_wp1$west || rij$n_noordoost != n_wp1$noordoost)) {
    stop(sprintf("%s / %s: %d west en %d noordoost, verwacht %d en %d. Geef subset_reden op als dit bewust is.",
                 script, analyse, rij$n_west, rij$n_noordoost, n_wp1$west, n_wp1$noordoost))
  }
  dir.create(dirname(bestand), recursive = TRUE, showWarnings = FALSE)
  oud <- if (file.exists(bestand)) data.table::fread(bestand, sep = ";", encoding = "UTF-8") else NULL
  if (!is.null(oud)) {
    oud <- oud[!(script == rij$script & analyse == rij$analyse)]
    oud[, datum := as.character(datum)]
  }
  data.table::fwrite(rbind(oud, rij, fill = TRUE), bestand, sep = ";", bom = TRUE)
  invisible(rij)
}

#' Slibdikte in het midden van de sloot schatten uit een peiling op 50 cm
#'
#' Schat de slibdikte op de halve waterbreedte uit de slibdikte op 0,5 m van
#' de waterlijn en de waterbreedte, voor de slootwijzer/beslisboom. Gefit op
#' de VeeST-dwarsprofielen 2024-2026 (291 profielen, 181 sloten, 35 gebieden;
#' zie `scripts/slibdikte_midden.R`, dat ook controleert dat de coefficienten
#' hieronder nog bij de data passen):
#' `slib_midden = 0,054 + 0,914 * slib50 + 0,311 * ln(waterbreedte) - 0,136 * [Noordoost]`.
#'
#' @param slib50 Slibdikte (m) op 0,5 m van de waterlijn; bij voorkeur het
#'   gemiddelde van beide oevers.
#' @param waterbreedte Waterbreedte (m), van waterlijn tot waterlijn.
#' @param regio `"West"` of `"Noordoost"` (zie [bepaal_regio()]). `NA` geeft
#'   het gewogen gemiddelde van beide regio's (aandeel Noordoost 19%).
#' @param waarschuw Waarschuwen bij invoer buiten het gemeten bereik.
#' @return Geschatte slibdikte in het midden (m), nooit kleiner dan 0.
#' @details Onzeker: de residuele standaardafwijking is circa 0,25 m en in
#'   gebieden die niet in de fit zaten is de gemiddelde afwijking circa 0,2 m.
#'   Gebruik de uitkomst als indicatie, niet als vervanging van een peiling in
#'   het midden. Het regio-effect is vooral een verschil tussen gebieden.
#'   Gemeten bereik: slib50 0-1,5 m, waterbreedte circa 1-20 m (90% tussen
#'   1,8 en 7 m).
voorspel_slib_midden <- function(slib50, waterbreedte, regio = NA, waarschuw = TRUE) {
  b <- c(b0 = 0.054, slib50 = 0.914, ln_breedte = 0.311, noordoost = -0.136)
  regio <- as.character(regio)
  if (length(regio) == 1L) regio <- rep(regio, length(slib50))
  if (!all(regio %in% c("West", "Noordoost", NA))) stop("voorspel_slib_midden(): regio moet 'West', 'Noordoost' of NA zijn.")
  if (waarschuw && any(waterbreedte < 1 | waterbreedte > 20 | slib50 < 0 | slib50 > 1.5, na.rm = TRUE)) {
    warning("voorspel_slib_midden(): invoer buiten het gemeten bereik (waterbreedte 1-20 m, slib50 0-1,5 m).")
  }
  no <- ifelse(is.na(regio), 0.19, as.numeric(regio == "Noordoost"))
  pmax(b[["b0"]] + b[["slib50"]] * slib50 + b[["ln_breedte"]] * log(waterbreedte) + b[["noordoost"]] * no, 0)
}

## Hulplijnen bij theme_NMI() ---------------------------------------------------
#' Hulplijnen bovenop theme_NMI()
#'
#' `theme_NMI()` heeft geen rasterlijnen. Voor VeeST-figuren waarin waarden
#' afgelezen moeten worden (boxplots, grenswaarden) zetten we lichte
#' hulplijnen aan vanaf de waarde-as. Dit wijkt bewust af van de NMI-huisstijl.
#'
#' @param log_as TRUE voor een log-as: dan ook lichte tussenlijnen.
#' @param as Waarde-as waarvan de lijnen uitgaan: "y" (staande figuur, lijnen
#'   horizontaal), "x" (liggende figuur, bijv. gebieden op de y-as, lijnen
#'   verticaal) of "xy" (spreidingsdiagram, beide richtingen).
#' @return Een `ggplot2::theme()`-object om met `+` toe te voegen na
#'   `theme_NMI()`.
#' @examples
#' # ggplot(d, aes(x, y)) + geom_boxplot() + theme_NMI() + hulplijnen_nmi()
#' # ggplot(d, aes(waarde, gebied)) + geom_boxplot() + theme_NMI() + hulplijnen_nmi(as = "x")
hulplijnen_nmi <- function(log_as = FALSE, as = c("y", "x", "xy")) {
  as <- match.arg(as)
  hoofd <- ggplot2::element_line(colour = "grey85", linewidth = 0.3)
  tussen <- if (log_as) ggplot2::element_line(colour = "grey93", linewidth = 0.2) else ggplot2::element_blank()
  leeg <- ggplot2::element_blank()
  ggplot2::theme(
    panel.grid.major.y = if (grepl("y", as)) hoofd else leeg,
    panel.grid.minor.y = if (grepl("y", as)) tussen else leeg,
    panel.grid.major.x = if (grepl("x", as)) hoofd else leeg,
    panel.grid.minor.x = if (grepl("x", as)) tussen else leeg
  )
}
