
## helpers ---------------------------------------------------------------------
norm_name <- function(x) {
  x <- gsub("[µμ]", "u", x, perl = TRUE)
  tolower(gsub("[^a-z0-9]", "", x, perl = TRUE))
}

clean_micro <- function(x) gsub("[µμ]", "u", x, perl = TRUE)

safe_median_num <- function(x) {
  x <- as.numeric(x)
  if (all(is.na(x))) NA_real_ else median(x, na.rm = TRUE)
}

is_constant_within_year <- function(dt, col) {
  if (is.list(dt[[col]])) return(FALSE)
  yrs <- dt[!is.na(jaar), unique(jaar)]
  if (length(yrs) == 0L) return(FALSE)
  all(vapply(yrs, function(y) {
    v <- dt[jaar == y, get(col)]
    uniqueN(v[!is.na(v)]) <= 1L
  }, logical(1)))
}


# 0. filter correct data 4 analysis ----------------------------------------------------
abio_proj <- abio_proj[WP %in% c('WP1','WP2'),]
abio_proj <- abio_proj[!is.na(SlootID) & !is.na(jaar) & !is.na(instanceID_veg) & !is.na(instanceID_abio) , ]

# 1 cluster analyse vergelijking met kaart clusters uit verkenningsfase--------------------------------------------------------
setDT(abio_proj)
# abio variabelen volgens jouw mapping:
# drglg -> drlg, watbte -> breedtewl, OS_perc_OR_25 -> SOM_LOI, Z_CLAY_SA_OR_25 -> A_CLAY_MI
## Cluster vergelijking: variabele-gebaseerd vs ruimtelijk per SlootID ----------------
vars_clust  <- c("drglg", "watbte", "OS_perc_OR_25", "Z_CLAY_SA_OR_25") # in abio_proj
scale_means <- sapply(vars_clust, function(v) mean(abio_proj[[v]], na.rm = TRUE))
scale_sds   <- sapply(vars_clust, function(v) sd(abio_proj[[v]],   na.rm = TRUE))

# Gestandaardiseerde clustermediane (uit data import/ waar varaibelen al zijn gemapped) per cluster
med_s <- data.table(
  clusters = cluster.med$clusters,
  drglg_z  = (cluster.med$drglg           - scale_means["drglg"])           / scale_sds["drglg"],
  watbte_z = (cluster.med$watbte          - scale_means["watbte"])          / scale_sds["watbte"],
  OS_z     = (cluster.med$OS_perc_OR_25   - scale_means["OS_perc_OR_25"])   / scale_sds["OS_perc_OR_25"],
  klei_z   = (cluster.med$Z_CLAY_SA_OR_25 - scale_means["Z_CLAY_SA_OR_25"]) / scale_sds["Z_CLAY_SA_OR_25"]
)

# Gestandaardiseerde waarden per SlootID
locs <- abio_proj[
  !is.na(drglg) & !is.na(watbte) & !is.na(OS_perc_OR_25) & !is.na(Z_CLAY_SA_OR_25),
  .(SlootID,
    cluster_ruimtelijk = clusters,
    drglg_z  = (drglg           - scale_means["drglg"])           / scale_sds["drglg"],
    watbte_z = (watbte          - scale_means["watbte"])          / scale_sds["watbte"],
    OS_z     = (OS_perc_OR_25   - scale_means["OS_perc_OR_25"])   / scale_sds["OS_perc_OR_25"],
    klei_z   = (Z_CLAY_SA_OR_25 - scale_means["Z_CLAY_SA_OR_25"]) / scale_sds["Z_CLAY_SA_OR_25"]
  )
] |> unique(by = "SlootID")

# Cross join: elke locatie x elk cluster, dan dichtstbijzijnde via Euclidische afstand
locs[, row_id := .I]
cross <- CJ(row_id = locs$row_id, cl_idx = seq_len(nrow(med_s)))
cross[, `:=`(
  drglg_z_loc  = locs$drglg_z [row_id],
  watbte_z_loc = locs$watbte_z[row_id],
  OS_z_loc     = locs$OS_z    [row_id],
  klei_z_loc   = locs$klei_z  [row_id],
  drglg_z_med  = med_s$drglg_z [cl_idx],
  watbte_z_med = med_s$watbte_z[cl_idx],
  OS_z_med     = med_s$OS_z    [cl_idx],
  klei_z_med   = med_s$klei_z  [cl_idx],
  clusters     = med_s$clusters[cl_idx]
)]
cross[, afstand := sqrt(
  (drglg_z_loc  - drglg_z_med)^2 +
  (watbte_z_loc - watbte_z_med)^2 +
  (OS_z_loc     - OS_z_med)^2    +
  (klei_z_loc   - klei_z_med)^2
)]

best <- cross[, .SD[which.min(afstand)], by = row_id][, .(row_id, cluster_var = clusters, afstand_min = afstand)]

vergelijking <- locs[best, on = "row_id"][,
  .(SlootID, cluster_ruimtelijk, cluster_var, afstand_min,
    match = cluster_ruimtelijk == cluster_var)]

cat("Overeenkomst ruimtelijk vs. variabelen:", round(mean(vergelijking$match, na.rm = TRUE) * 100, 1), "%\n")

# Verwarringsmatrix
conf <- vergelijking[, .N, by = .(cluster_ruimtelijk, cluster_var)]
ggplot(conf, aes(x = factor(cluster_var), y = factor(cluster_ruimtelijk))) +
  geom_tile(aes(fill = N), color = "white") +
  geom_text(aes(label = N), size = 4) +
  scale_fill_gradient(low = "white", high = "#2166ac") +
  labs(
    x     = "Cluster o.b.v. variabelen (Veest data)",
    y     = "Cluster ruimtelijk (GIS data)",
    title = "Vergelijking ruimtelijk vs. variabele-gebaseerde cluster",
    fill  = "Aantal locaties"
  ) +
  theme_minimal(base_size = 13)

# visualisatie
# locaties -> sf
if (inherits(locaties, "sf")) {
  loc_sf <- locaties
} else if ("geom" %in% names(locaties)) {
  loc_sf <- st_as_sf(locaties, sf_column_name = "geom")
} else if ("geometry" %in% names(locaties)) {
  loc_sf <- st_as_sf(locaties, sf_column_name = "geometry")
}

# Koppel clusters
cluster_map <- unique(vergelijking[, .(SlootID, cluster_ruimtelijk, cluster_var)])
loc_cl <- loc_sf |>
  left_join(as.data.frame(cluster_map), by = "SlootID") |>
  filter(!is.na(cluster_var)) |>
  group_by(SlootID, cluster_var) |>
  summarise(do_union = TRUE, .groups = "drop")

# CRS afdwingen naar RD
if (is.na(st_crs(loc_cl))) {
  st_crs(loc_cl) <- 28992
} else {
  loc_cl <- st_transform(loc_cl, 28992)
}

# Zoom op data-extent (meters, RD)
bb <- st_bbox(loc_cl)
pad <- 15000  # 15 km marge
xlim <- c(bb["xmin"] - pad, bb["xmax"] + pad)
ylim <- c(bb["ymin"] - pad, bb["ymax"] + pad)

# Maak van (multi)lijnen één representatief punt per feature
loc_mid <- loc_cl |>
  st_cast("MULTILINESTRING", warn = FALSE) |>
  st_line_merge() |>
  st_cast("LINESTRING", do_split = FALSE, warn = FALSE) |>
  st_point_on_surface()

p_clusters_nl <- ggplot() +
  ggspatial::annotation_map_tile(
    type = "https://service.pdok.nl/brt/achtergrondkaart/wmts/v2_0/grijs/EPSG:3857/${z}/${x}/${y}.png",
    cachedir = "/osm_cache",
    zoomin = 1,
    progress = "none",
    quiet = TRUE
  ) +
  geom_sf(data = loc_cl, color = "grey60", linewidth = 0.6, alpha = 0.4) +
  geom_sf(
    data = loc_mid,
    aes(fill = factor(cluster_var)),
    shape = 21,
    size = 6,
    color = "black",
    stroke = 0.4,
    alpha = 0.95
  ) +
  coord_sf(crs = st_crs(28992), xlim = xlim, ylim = ylim, expand = FALSE) +
  scale_fill_manual(
    values = c("#7b2d8b", "#2166ac", "#1a7d3a", "#74c476", "#fdae61", "#d73027", "#5f5e5e", "#535252"),
    guide = guide_legend(title = "Clusters verkenningsfase")
  ) +
  labs(title = "Clusters uit de verkenningsfase (bepaald op basis van Veest data)") +
  theme_minimal(base_size = 14)

print(p_clusters_nl)
ggsave(
  "output/AlleGebieden/Tussenrapportage/Clusters_Veestdata.png",
  plot = p_clusters_nl,
  width = 30, height = 25, units = "cm", dpi = 300
)

# Bereik in cluster (GIS-laag) vs abio_proj per variabele
# Drooglegging: drie bronnen in één facet (GIS drlg, NOBV zomerdrooglegging, VeeST drglg)
# Overige variabelen: twee bronnen (GIS vs veld)

# Drooglegging apart: drie bronnen
drglg_rows <- rbindlist(list(
  data.table(
    variabele = "Drooglegging (m)",
    bron      = "GIS-laag (clusteranalyse)",
    p10       = quantile(cluster[["drlg"]],                      0.10, na.rm = TRUE),
    mediaan   = median(cluster[["drlg"]],                      na.rm = TRUE),

    p90       = quantile(cluster[["drlg"]],                    0.90, na.rm = TRUE)
  ),
  data.table(
    variabele = "Drooglegging (m)",
    bron      = "GIS-laag (NOBV)",
    p10       = quantile(cluster[["Zomerdrooglegging_m_NOBV"]], 0.10, na.rm = TRUE),
    mediaan   = median(cluster[["Zomerdrooglegging_m_NOBV"]],  na.rm = TRUE),
    p90       = quantile(cluster[["Zomerdrooglegging_m_NOBV"]], 0.90, na.rm = TRUE)
  ),
  data.table(
    variabele = "Drooglegging (m)",
    bron      = "Velddata VeeST",
    p10       = quantile(abio_proj[["drglg"]],                 0.10, na.rm = TRUE),
    mediaan   = median(abio_proj[["drglg"]],                   na.rm = TRUE),
    p90       = quantile(abio_proj[["drglg"]],                 0.90, na.rm = TRUE)
  )
))

# Overige variabelen: twee bronnen
vars_info_overig <- list(
  list(label = "Waterbreedte (m)",   cluster_col = "breedtewl",               abio_col = "watbte"),
  list(label = "OS (%)",             cluster_col = "A_SOM_LOI",               abio_col = "OS_perc_OR_25"),
  list(label = "Klei (%)",           cluster_col = "A_CLAY_MI",               abio_col = "Z_CLAY_SA_OR_25"),
  list(label = "Zomerpeil (m NAP)",  cluster_col = "Zomerpeil_m_NAP",         abio_col = "wl"),
  list(label = "Maaiveld (m NAP)",   cluster_col = "Maaiveld_niveau_m_NAP",   abio_col = "max_hgt_or")
)

overig_rows <- rbindlist(lapply(vars_info_overig, function(v) {
  cl <- cluster[[v$cluster_col]]
  ab <- abio_proj[[v$abio_col]]
  data.table(
    variabele = v$label,
    bron      = c("GIS-laag (clusteranalyse)", "Velddata VeeST"),
    p10       = c(quantile(cl, 0.10, na.rm = TRUE), quantile(ab, 0.10, na.rm = TRUE)),
    mediaan   = c(median(cl, na.rm = TRUE),          median(ab, na.rm = TRUE)),
    p90       = c(quantile(cl, 0.90, na.rm = TRUE),  quantile(ab, 0.90, na.rm = TRUE))
  )
}))
overig_rows[variabele %in% c("Zomerpeil (m NAP)", "Maaiveld (m NAP)") & bron == "GIS-laag (clusteranalyse)", bron := "GIS-laag (NOBV)"]

rows <- rbind(drglg_rows, overig_rows, fill = TRUE)
rows[, bereik_p10_p90 := p90 - p10]

# Ratio van bereiken (alleen voor variabelen met twee bronnen)
ratio <- overig_rows[, bereik_p10_p90 := p90 - p10][
  , .(ratio = bereik_p10_p90[bron %in% c("GIS-laag (NOBV)","GIS-laag (clusteranalyse)","GIS-laag NOBV (Zomerdrooglegging)")] /
              bereik_p10_p90[bron == "Velddata VeeST"]), by = variabele]
print(ratio)

# Kleurpalet: drie bronnen voor drooglegging, twee voor de rest
bron_kleuren <- c(
  "GIS-laag (clusteranalyse)" = "#D55E00",
  "GIS-laag NOBV (Zomerdrooglegging)" = "#E69F00",
  "GIS-laag (NOBV)" = "#E69F00",
  "Velddata VeeST"         = "#0072B2"
)

# Visualisatie: P10-mediaan-P90 per bron per variabele
ggplot(rows, aes(x = bron, y = mediaan, color = bron)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = p10, ymax = p90), width = 0.2, linewidth = 0.8) +
  facet_wrap(~variabele, scales = "free_y") +
  scale_color_manual(values = bron_kleuren, name = NULL) +
  labs(
    title    = "Schaalbereik GIS-laag vs. velddata (P10–P90)",
    subtitle = "Drooglegging: GIS (drlg), Zomerdrooglegging NOBV en VeeST veldmeting in één facet",
    x = NULL, y = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position  = "bottom",
    axis.text.x      = element_blank(),
    strip.text       = element_text(face = "bold"),
    strip.background = element_rect(fill = "grey95", colour = "grey70", linewidth = 0.5)
  )

# Voeg gebiedsnaam toe aan vergelijking via SlootID (eerste deel voor underscore)
locs_analysis <- copy(locs)
# Voeg ruimtelijke clusterinfo toe
locs_analysis <- locs_analysis[vergelijking[, .(SlootID, cluster_ruimtelijk, cluster_var, match)], on = "SlootID"]

# Variatie binnen ruimtelijke cluster per variabele: IQR en SD
# Gebruik abio_proj met gebied
abio_var <- abio_proj[
  !is.na(drglg) & !is.na(watbte) & !is.na(OS_perc_OR_25) & !is.na(Z_CLAY_SA_OR_25),
  .(SlootID, gebied, clusters,
    drglg             = drglg,
    drlg              = drlg,
    zomerdrglg        = Zomerdrooglegging_m_NOBV,
    watbte            = watbte,
    OS_perc           = OS_perc_OR_25,
    klei              = Z_CLAY_SA_OR_25,
    zomerpeil         = wl,
    maaiveld          = max_hgt_or)
] |> unique(by = "SlootID")

# Spreiding per cluster: SD per variabele
spreiding <- abio_var[, .(
  n              = .N,
  drglg_sd       = sd(drglg,      na.rm=TRUE),
  drlg_sd        = sd(drlg,      na.rm=TRUE),
  zomerdrglg_sd  = sd(zomerdrglg, na.rm=TRUE),
  watbte_sd      = sd(watbte,     na.rm=TRUE),
  OS_sd          = sd(OS_perc,    na.rm=TRUE),
  klei_sd        = sd(klei,       na.rm=TRUE),
  zomerpeil_sd   = sd(zomerpeil,  na.rm=TRUE),
  maaiveld_sd    = sd(maaiveld,   na.rm=TRUE)
), by = clusters][order(clusters)]
spreiding
# Afwijking per locatie per variabele tov GIS-clustermediane (ongestandaardiseerd)
# Voeg clustermediane toe op basis van ruimtelijke cluster
med_orig <- cluster.med[, .(clusters,
  drglg_med      = drglg,
  zomerdrglg_med = Zomerdrooglegging_m_NOBV,
  watbte_med     = watbte,
  OS_med         = OS_perc_OR_25,
  klei_med       = Z_CLAY_SA_OR_25,
  zomerpeil_med  = Zomerpeil_m_NAP,
  maaiveld_med   = Maaiveld_niveau_m_NAP)]

afwijking <- abio_var[med_orig, on = c(clusters = "clusters"), nomatch = 0]
afwijking[, `:=`(
  drglg_afw      = drglg      - drglg_med,
  zomerdrglg_afw = zomerdrglg - zomerdrglg_med,
  watbte_afw     = watbte     - watbte_med,
  OS_afw         = OS_perc    - OS_med,
  klei_afw       = klei       - klei_med,
  zomerpeil_afw  = zomerpeil  - zomerpeil_med,
  maaiveld_afw   = maaiveld   - maaiveld_med
)]

# Gemiddelde absolute afwijking per gebied
afw_gebied <- afwijking[, .(
  drglg_mae      = mean(abs(drglg_afw),      na.rm=TRUE),
  zomerdrglg_mae = mean(abs(zomerdrglg_afw), na.rm=TRUE),
  watbte_mae     = mean(abs(watbte_afw),     na.rm=TRUE),
  OS_mae         = mean(abs(OS_afw),         na.rm=TRUE),
  klei_mae       = mean(abs(klei_afw),       na.rm=TRUE),
  zomerpeil_mae  = mean(abs(zomerpeil_afw),  na.rm=TRUE),
  maaiveld_mae   = mean(abs(maaiveld_afw),   na.rm=TRUE),
  drglg_bias     = mean(drglg_afw,           na.rm=TRUE),
  OS_bias        = mean(OS_afw,              na.rm=TRUE)
), by = gebied][order(-drglg_mae)]

afw_gebied # Long format voor plot: afwijking per variabele per gebied
afw_long <- melt(afw_gebied, 
  id.vars = "gebied",
  measure.vars = c("drglg_mae", "zomerdrglg_mae", "watbte_mae", "OS_mae", "klei_mae", "zomerpeil_mae", "maaiveld_mae"),
  variable.name = "variabele", value.name = "mae"
)
afw_long[, variabele := factor(variabele,
  levels = c("drglg_mae", "zomerdrglg_mae", "watbte_mae", "OS_mae", "klei_mae", "zomerpeil_mae", "maaiveld_mae"),
  labels = c("Drooglegging GIS (m)", "Zomerdrooglegging NOBV (m)", "Waterbreedte (m)", "OS (%)", "Klei (%)", "Zomerpeil (m NAP)", "Maaiveld (m NAP)")
)]
# Schaal per variabele zodat vergelijking visueel zinvol is
afw_long[, mae_scaled := mae / max(mae), by = variabele]

ggplot(afw_long, aes(x = mae_scaled, y = reorder(gebied, mae_scaled))) +
  geom_col() +
  facet_wrap(~variabele, scales = "free_x", nrow = 1) +
  labs(
    title = "Gemiddelde absolute afwijking veldmeting t.o.v. GIS-clustermediane per gebied",
    subtitle = "Waarden geschaald per variabele (1 = grootste afwijking)",
    x = "Relatieve afwijking (geschaald)", y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(strip.text = element_text(face = "bold"))# Bias drooglegging: negatief = veldmeting lager dan GIS (zoals Hegewarren verwacht)
# Toon ook OS bias: negatief = veldmeting lager dan GIS
afw_gebied[, .(gebied, drglg_bias = round(drglg_bias, 3), OS_bias = round(OS_bias, 1))][order(drglg_bias)]

# Spreiding binnen ruimtelijke cluster: boxplot per cluster per variabele
afwijking_long <- melt(afwijking,
  id.vars = c("SlootID", "gebied", "clusters"),
  measure.vars = c("drglg_afw", "zomerdrglg_afw", "watbte_afw", "OS_afw", "klei_afw", "zomerpeil_afw", "maaiveld_afw"),
  variable.name = "variabele", value.name = "afwijking"
)
afwijking_long[, variabele := factor(variabele,
  levels = c("drglg_afw", "zomerdrglg_afw", "watbte_afw", "OS_afw", "klei_afw", "zomerpeil_afw", "maaiveld_afw"),
  labels = c("Drooglegging GIS (m)", "Zomerdrooglegging NOBV (m)", "Waterbreedte (m)", "OS (%)", "Klei (%)", "Zomerpeil (m NAP)", "Maaiveld (m NAP)")
)]
ggplot(afwijking_long, aes(x = factor(clusters), y = afwijking)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(aes(color = gebied), width = 0.2, size = 1.5, alpha = 0.7) +
  facet_wrap(~variabele, scales = "free_y", nrow = 2, ncol = 4) +
  labs(
    title = "Afwijking veldmeting t.o.v. GIS-clustermediane per cluster",
    subtitle = "Elke punt = één locatie (SlootID), gekleurd per gebied",
    x = "Ruimtelijke cluster", y = "Afwijking (veld − GIS mediaan)", color = "Gebied"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "right", legend.text = element_text(size = 7),
        legend.key.size = unit(0.4, "cm"))

# Spreiding werkelijke waarden per cluster: drooglegging GIS + NOBV + VeeST in één facet
drglg_long <- rbindlist(list(
  abio_var[!is.na(drlg),     .(clusters, gebied, waarde = drlg,      bron = "GIS-laag (clusteranalyse)")],
  abio_var[!is.na(zomerdrglg),.(clusters, gebied, waarde = zomerdrglg, bron = "Zomerdrooglegging NOBV")],
  abio_var[!is.na(drglg),     .(clusters, gebied, waarde = drglg,      bron = "VeeST veldmeting (drglg)")]
))

# Gebruik clustermediane als referentielijn per bron
drglg_med_lines <- data.table(
  bron    = c("GIS-laag NOBV", "Zomerdrooglegging NOBV", "VeeST veldmeting (drglg)"),
  med_ref = c(
    median(cluster[["drlg"]],                    na.rm = TRUE),
    median(cluster[["Zomerdrooglegging_m_NOBV"]], na.rm = TRUE),
    median(abio_proj[["drglg"]],                 na.rm = TRUE)
  )
)

drglg_kleuren <- c(
  "GIS-laag (clusteranalyse)"            = "#D55E00",
  "Zomerdrooglegging NOBV"   = "#E69F00",
  "VeeST veldmeting (drglg)" = "#0072B2"
)

p_drglg_spread <- ggplot(drglg_long, aes(x = factor(clusters), y = waarde, fill = bron)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.7, position = position_dodge(0.8)) +
  geom_jitter(aes(color = bron), position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.8),
              size = 1.2, alpha = 0.4) +
  scale_fill_manual(values  = drglg_kleuren, name = "Bron") +
  scale_color_manual(values = drglg_kleuren, guide = "none") +
  labs(
    title    = "Drooglegging per cluster: GIS, NOBV en VeeST veldmeting",
    subtitle = "Werkelijke waarden per locatie, drie bronnen naast elkaar",
    x = "Ruimtelijke cluster", y = "Drooglegging (m)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position  = "bottom",
    strip.text       = element_text(face = "bold"),
    panel.border     = element_rect(colour = "grey80", fill = NA, linewidth = 0.4)
  )

print(p_drglg_spread)
ggsave(
  "output/AlleGebieden/Tussenrapportage/Drooglegging_spreiding_per_cluster.png",
  plot = p_drglg_spread, width = 30, height = 18, units = "cm", dpi = 300
)

# Sla objecten op voor rapport
rds_dir_rapport <- paste0(workspace, "output/rapport/")
if (!dir.exists(rds_dir_rapport)) dir.create(rds_dir_rapport, recursive = TRUE)
saveRDS(rows,           paste0(rds_dir_rapport, "cluster_vergelijk.rds"))
saveRDS(afw_long,       paste0(rds_dir_rapport, "cluster_afw_long.rds"))
saveRDS(afwijking_long, paste0(rds_dir_rapport, "cluster_afwijking_long.rds"))
saveRDS(conf,           paste0(rds_dir_rapport, "cluster_conf.rds"))
saveRDS(drglg_long,     paste0(rds_dir_rapport, "drglg_long.rds"))

# Koppeling wl vs Zomerpeil_m_NAP met Gebiedsnaam
peil_koppel <- abio_proj[
  !is.na(wl) & !is.na(Zomerpeil_m_NAP),
  .(SlootID, jaar, wl, Zomerpeil_m_NAP,
    verschil    = wl - Zomerpeil_m_NAP,
    Gebiedsnaam = Gebiedsnaam)
]
saveRDS(peil_koppel,    paste0(rds_dir_rapport, "peil_koppel.rds"))

# 2. clusteranalyse van alle veestvariabelen in abio_proj waar op minstens 3/4 van waarnemingen data van beschikbaar is-------------------------------------------------------------------------
setDT(abio_proj)
setDT(pars)
## 1) basisfilter ----------
abio_base <- copy(abio_proj)[
  WP %in% c("WP1", "WP2") &
    !is.na(SlootID) & !is.na(jaar) &
    !is.na(instanceID_veg) & !is.na(instanceID_abio) & MeenemenDataAnalyse_totaal == 'ja'
]

# Kolomnamen met µ/μ geven encoding-problemen op bij data.table's .SD/lapply
# optimalisatie (symbool wordt niet correct herkend); vervang door 'u'.
setnames(abio_base, old = names(abio_base), new = clean_micro(names(abio_base)))

## 2) drop: admin + geen variatie + LIAB/M3 via pars ----------
keep_cols <- c("SlootID", "jaar", "WP", "clusters")

admin_pattern <- paste(
  c(
    "instanceid", "^id$", "_id$", "^id_", "uuid", "objectid", "aan_id",
    "^wp$", "datum", "date", "complete", "accur", "^start_", "^end_",
    "shape_", "^geom$", "^geometry$", "creator", "device", "submission", "versie", "sync"
  ),
  collapse = "|"
)

admin_cols <- setdiff(
  names(abio_base)[grepl(admin_pattern, tolower(names(abio_base)), perl = TRUE)],
  keep_cols
)

candidate_cols_nv <- setdiff(names(abio_base), c(keep_cols, admin_cols))
no_variation_cols <- candidate_cols_nv[
  vapply(candidate_cols_nv, function(cl) is_constant_within_year(abio_base, cl), logical(1))
]

## --- LIAB/M3 DROP via pars$methode (behalve klei/clay) ---
abio_map <- data.table(
  abio_name = names(abio_base),
  var_norm = norm_name(names(abio_base))
)

pars_map <- copy(pars)[
  ,
  .(
    variable,
    parameter,
    methode,
    var_norm = norm_name(variable),
    meth_norm = tolower(trimws(methode)),
    keep_klei = grepl("clay|klei", tolower(parameter))
  )
]

drop_norm <- unique(
  pars_map[meth_norm %chin% c("liab", "m3") & !keep_klei, var_norm]
)

liab_m3_drop <- unique(
  abio_map[var_norm %chin% drop_norm, abio_name]
)

## --- OW (oppervlaktewater) DROP ---
## Oppervlaktewatermetingen zijn eenmalige metingen die sterk kunnen
## varieren in de tijd (afhankelijk van weer, seizoen, moment van
## bemonstering); ze hebben daardoor beperkte zeggingskracht t.o.v.
## slib/bodem/poriewater. Alle kolommen met suffix "_OW" worden daarom
## uitgesloten van de clusteranalyse.
ow_drop <- setdiff(names(abio_base)[grepl("_OW$", names(abio_base))], keep_cols)

drop_cols <- unique(c(admin_cols, no_variation_cols, liab_m3_drop, ow_drop))
drop_cols <- intersect(drop_cols, names(abio_base))

abio_proj_clean <- abio_base[, setdiff(names(abio_base), drop_cols), with = FALSE]

## Harde check: via pars mogen geen liab/m3 (excl klei) over zijn
remaining_liab_m3 <- unique(
  abio_map[abio_name %in% names(abio_proj_clean)][
    pars_map,
    on = "var_norm",
    nomatch = 0L
  ][meth_norm %chin% c("liab", "m3") & !keep_klei, abio_name]
)

if (length(remaining_liab_m3) > 0L) {
  stop(
    paste0(
      "Nog LIAB/M3 kolommen aanwezig na cleaning: ",
      paste(remaining_liab_m3, collapse = ", ")
    )
  )
}



## 3) variabelenselectie >= 75% ----------
id_exclude <- c(
  "SlootID", "jaar", "WP", "instanceID_veg", "instanceID_abio",
  "geom", "geometry", "clusters", "cluster_abio", "cluster_loc",
  "MeenemenDataAnalyse_totaal", "vera_zone_1", "vera_zone_2", "vera_zone_3" 
)
  
## Handmatige exclusie: variabelen die inhoudelijk hetzelfde indiceren als
## een andere variabele die al is opgenomen (zelfde parameter, andere eenheid
## of andere extractiemethode met sterke onderlinge correlatie). Dit staat
## als data.table (variable + reden + aangehouden) i.p.v. losse comments,
## zodat het rapport (rapport_modellering_VeeST.qmd) deze redenen automatisch
## kan tonen zonder dat de rapporttekst handmatig moet worden bijgewerkt als
## deze lijst verandert.
## (Alle _OW (oppervlaktewater) variabelen zijn al eerder verwijderd via
## ow_drop, dus PW/OW-duplicaten komen hier niet meer voor.)
manual_exclude_dt <- data.table(
  variable = c(
    "P2O5_xrf_g/kg_OR_50", "P2O5_xrf_g/kg_SB",
    "P-AL mg p2o5/100g_OR_50", "P-AL mg/kg_OR_50", "P-AL mg/kg_OR_25", "P-AL mg/kg_SB",
    "Na_CC_mg/kg_SB",
    "Na_mmol/kg DW_SB", "Na_umol/l_PW", "Na_2_umol/l_PW",
    "Cl_umol/l_PW", "Cl_2_umol/l_PW",
    "water_conductiviteit_uS_cm", "slib_conductiviteit_uS_cm", "EGV_us/cm_PW",
    "Cr_xrf_mg/kg_SB",
    "FE_CO_mmol+/kg_OR_25", "feP_CC_OR_25",
    "CEC_CO_mmol+/kg_OR_25",
    "Al2O3_xrf_g/kg_SB", "Al_mmol/kg DW_SB",
    "lat", "lon",
    "P_CC_org_mg/kg_OR_25", "P_CC_org_mg/kg_OR_50", "P_CC_org_mg/kg_SB",
    "CA_CO_mmol+/kg_OR_25",
    "aantal_waterplanten_totaal",
    "feS_XRF_SB", "Cr_xrf_mg/kg_OR_50", "K2O_xrf_g/kg_OR_25",
    "Al2O3_xrf_g/kg_OR_25", "TiO2_xrf_g/kg_OR_25",
    "Ba_xrf_mg/kg_OR_25", "Ba_xrf_mg/kg_OR_50",
    "MgO_xrf_g/kg_SB", "Ni_xrf_mg/kg_OR_25",
    "shannon_index_zone_1", "SO3_xrf_g/kg_SB", "B_CC_ug/kg_SB",
    "aantal_waterplanten_zone_1",
    "Maaiveld_niveau_m_NAP","wl","Zomerpeil_m_NAP","Zomerdrooglegging_m_NOBV"
  ),
  reden = c(
    rep("P2O5_xrf in oever (50cm) en slib is vergelijkbaar met P-AL -> P-AL aanhouden. P2O5_xrf_g/kg_OR_25 blijft wel aangehouden: zwakke correlatie met P-AL slib (Pearson r ~ 0.40) maar zelfstandig sterk clusteronderscheidend (eta2 ~ 0.80).", 2),
    rep("P-AL op 50cm oever niet gebruiken, enkel op 25cm/slib; P-AL mg/kg is dezelfde meting als P-AL mg p2o5/100g in andere eenheid -> mg p2o5/100g aanhouden.", 4),
    "Na2O_xrf (totaal-Na, XRF) en Na_CC (CaCl2-extraheerbaar Na) in slib zijn sterk gecorreleerd (Pearson r ~ 0.94, Spearman rho ~ 0.74) -> Na2O_xrf_g/kg_SB aanhouden, Na_CC als redundant weglaten.",
    rep("Na en Cl zijn conservatieve ionen (verzilting/kwel) en daardoor sterk gecorreleerd, zowel in poriewater (Pearson r ~ 0.98) als in slib (Pearson r ~ 0.89) -> Cl aanhouden (voorkeur), Na-varianten als redundant weglaten.", 3),
    rep("Cl in umol/l is dezelfde meting als Cl in mg/l -> mg/l aanhouden (umol-varianten na clean_micro() herkenbaar aan 'umol', niet 'µmol').", 2),
    rep("water_conductiviteit, slib_conductiviteit en EGV meten allen (nagenoeg) dezelfde geleidbaarheid en correleren sterk met Cl en Na -> bewust volledig weglaten, aangezien Cl al als aparte variabele in de analyse zit.", 3),
    "Cr_xrf oever (0-25) en Cr_xrf slib zijn sterk gecorreleerd op SlootID-niveau (Pearson r ~ 0.97, Spearman rho ~ 0.85) -> Cr_xrf_mg/kg_OR_25 aanhouden, Cr_xrf_mg/kg_SB als redundant weglaten.",
    rep("Fe_CC, FE_CO en feP_CC (Fe/P-ratio, allen oeverdiepte 0-25) zijn onderling sterk gecorreleerd (Pearson r ~ 0.87-0.95), omdat de Fe/P-ratio wiskundig sterk wordt gedreven door de Fe-concentratie zelf -> FE_CO en feP_CC als redundant weglaten, Fe_CC_mg/kg_OR_25 (losse Fe-maat) aanhouden.", 2),
    "CaO_xrf en CEC_CO (allen oeverdiepte 0-25) zijn sterk gecorreleerd met CA_CO (Pearson r ~ 0.90-0.94), omdat Ca doorgaans het dominante kation in de kationuitwisselingscapaciteit (CEC) is -> CaO_xrf_g/kg_OR_25 aanhouden (losse Ca-maat), CEC_CO als redundant weglaten.",
    rep("Al2O3_xrf_g/kg_SB en Al_mmol/kg DW_SB (beide slib) zijn sterk gecorreleerd met Ga_xrf_mg/kg_SB (Pearson r ~ 0.85-0.90); Ga is geochemisch een proxy voor aluminiumhoudende kleimineralen en fungeert hier feitelijk als indirecte Al-indicator -> beide Al-varianten als redundant weglaten, Ga_xrf_mg/kg_SB aanhouden.", 2),
    rep("Geografische coördinaat, geen inhoudelijke abiotische variabele.", 2),
    rep("P_CC_org is een berekende variabele (P_CC_mg/kg - P-PO4_CC_mg/kg, zie data_import_ppr.R) en dus een lineaire combinatie van twee variabelen die zelf al los in de clusteranalyse zitten (P_CC_mg/kg en P-PO4_CC_mg/kg) -> P_CC_org als redundant weglaten, de twee brontermen aanhouden.", 3),
    "CA_CO_mmol+/kg_OR_25 is sterk gecorreleerd met CaO_xrf_g/kg_OR_25 (Pearson r ~ 0.90-0.94, zie hierboven) -> CA_CO als redundant weglaten, CaO_xrf_g/kg_OR_25 aanhouden.",
    "aantal_waterplanten_totaal is sterk gecorreleerd met aantal_soorten_zone_1 (Pearson r ~ 0.87) -> aantal_waterplanten_totaal als redundant weglaten, aantal_soorten_zone_1 aanhouden.",
    "feS_DW_SB en feS_XRF_SB (beide FeS-verhouding in slib, verschillende methode) zijn sterk gecorreleerd (Pearson r ~ 0.95, Spearman rho ~ 0.92) -> feS_XRF_SB als redundant weglaten, feS_DW_SB aanhouden.",
    "Cr_xrf_mg/kg_OR_25 en Cr_xrf_mg/kg_OR_50 (beide oeverdiepte, verschillende diepte) zijn sterk gecorreleerd op SlootID-niveau (Pearson r ~ 0.89, Spearman rho ~ 0.87) -> Cr_xrf_mg/kg_OR_25 aanhouden (ondiepere, meer biologisch relevante laag), Cr_xrf_mg/kg_OR_50 als redundant weglaten.",
    "K2O_xrf_g/kg_OR_25 en MgO_xrf_g/kg_OR_25 (beide oeverdiepte 0-25) zijn sterk gecorreleerd (Pearson r ~ 0.87, Spearman rho ~ 0.86) -> MgO_xrf_g/kg_OR_25 aanhouden, K2O_xrf_g/kg_OR_25 als redundant weglaten.",
    "Al2O3_xrf_g/kg_OR_25 en MgO_xrf_g/kg_OR_25 (beide oeverdiepte 0-25) zijn sterk gecorreleerd (Pearson r ~ 0.92, Spearman rho ~ 0.92) -> MgO_xrf_g/kg_OR_25 aanhouden (al aangehouden i.v.m. K2O, zie hierboven), Al2O3_xrf_g/kg_OR_25 als redundant weglaten.",
    "TiO2_xrf_g/kg_OR_25 en MgO_xrf_g/kg_OR_25 (beide oeverdiepte 0-25) zijn sterk gecorreleerd (Pearson r ~ 0.88, Spearman rho ~ 0.88), beide gedreven door hetzelfde kleimineraal/textuursignaal (zie toelichting hierboven) -> MgO_xrf_g/kg_OR_25 aanhouden (al aangehouden i.v.m. K2O en Al2O3, zie hierboven), TiO2_xrf_g/kg_OR_25 als redundant weglaten.",
    "Ba_xrf_mg/kg_OR_25, Ba_xrf_mg/kg_OR_50 en Ba_xrf_mg/kg_SB (zelfde element, verschillende diepte/compartiment) zijn onderling sterk gecorreleerd (Pearson r ~ 0.82-0.90, Spearman rho ~ 0.81-0.90) -> Ba_xrf_mg/kg_SB aanhouden, de twee oevervarianten (0-25 en 25-50) als redundant weglaten.",
    "Mg_mmol/kg DW_SB en MgO_xrf_g/kg_SB (beide slib, verschillende extractiemethode) zijn sterk gecorreleerd (Pearson r ~ 0.91, Spearman rho ~ 0.89) -> Mg_mmol/kg DW_SB aanhouden, MgO_xrf_g/kg_SB als redundant weglaten.",
    "Ni_xrf_mg/kg_OR_25 en Ni_xrf_mg/kg_SB (zelfde element, verschillend compartiment) zijn sterk gecorreleerd (Pearson r ~ 0.83, Spearman rho ~ 0.80) -> Ni_xrf_mg/kg_SB aanhouden, Ni_xrf_mg/kg_OR_25 als redundant weglaten.",
    "aantal_soorten_zone_1, shannon_index_zone_1 en aantal_waterplanten_zone_1 (alle vegetatie-indices in zone 1) zijn onderling sterk gecorreleerd (Pearson r ~ 0.86-0.93, Spearman rho ~ 0.90-0.99) -> aantal_soorten_zone_1 aanhouden (eenvoudigste, breedste maat: alle groeivormen), shannon_index_zone_1 en aantal_waterplanten_zone_1 als redundant weglaten.",
    "S_mmol/kg DW_SB en SO3_xrf_g/kg_SB (beide slib, verschillende extractiemethode) zijn sterk gecorreleerd (Pearson r ~ 0.93, Spearman rho ~ 0.93) -> S_mmol/kg DW_SB aanhouden, SO3_xrf_g/kg_SB als redundant weglaten.",
    "B_CC_ug/kg_SB en Mg_CC_mg/kg_SB (beide slib, CaCl2-extractie) zijn sterk gecorreleerd (Pearson r ~ 0.91, Spearman rho ~ 0.90) -> Mg_CC_mg/kg_SB aanhouden, B_CC_ug/kg_SB als redundant weglaten.",
    "aantal_waterplanten_zone_1 is sterk gecorreleerd met aantal_soorten_zone_1 (Pearson r ~ 0.87) -> aantal_waterplanten_zone_1 als redundant weglaten, aantal_soorten_zone_1 aanhouden.",
    "Maaiveld_niveau_m_NAP, wl, Zomerpeil_m_NAP en Zomerdrooglegging_m_NOBV zijn alle veldmetingen van waterpeil/hoogteligging ten opzichte van NAP en sterk gecorreleerd (Pearson r ~ 0.80-0.95) -> Zomerpeil_m_NAP aanhouden (meest representatief), de andere drie als redundant weglaten."
  )
)
manual_exclude <- manual_exclude_dt$variable
manual_exclude <- intersect(manual_exclude, names(abio_proj_clean))
abio_proj_clean <- abio_proj_clean[, setdiff(names(abio_proj_clean), manual_exclude), with = FALSE]

logi_cols <- names(abio_proj_clean)[vapply(abio_proj_clean, is.logical, logical(1))]
if (length(logi_cols) > 0L) {
  abio_proj_clean[, (logi_cols) := lapply(.SD, as.numeric), .SDcols = logi_cols]
}

is_num <- vapply(abio_proj_clean, function(x) is.numeric(x) || is.integer(x), logical(1))
candidate_vars <- setdiff(names(abio_proj_clean)[is_num], id_exclude)
# Methaanrisico-index en componenten (main_veest.R) zijn afgeleid van redox,
# waterdiepte en plantenbedekking en horen niet in de clusteranalyse; uitsluiten
# zodat de clusters gelijk blijven aan de versie zonder deze index.
candidate_vars <- setdiff(candidate_vars, c(
  "methaan_redox_norm", "methaan_diepte_norm", "methaan_planten_norm", "methaanrisico_index"
))

coverage_dt <- data.table(
  variable = candidate_vars,
  non_na_frac = vapply(candidate_vars, function(v) mean(!is.na(abio_proj_clean[[v]])), numeric(1))
)[order(-non_na_frac)]

selected_vars <- coverage_dt[non_na_frac >= 0.75, variable]

if (length(selected_vars) < 3L) {
  stop("Te weinig variabelen met >=75% dekking voor clusteranalyse.")
}

## 4) naar SlootID niveau ----------
abio_sid <- abio_proj_clean[
  ,
  lapply(.SD, safe_median_num),
  by = .(SlootID),
  .SDcols = selected_vars
]

## Gebiedsnaam per SlootID koppelen (voor rapportagetabellen, niet als
## clustervariabele gebruikt): uit abio_proj, dat de gevulde/fallback-Gebiedsnaam
## bevat (zie main_veest.R). Bij meerdere jaren per SlootID wordt de eerste
## niet-NA Gebiedsnaam aangehouden.
gebiedsnaam_sid <- unique(
  abio_proj[!is.na(SlootID) & !is.na(Gebiedsnaam), .(SlootID, Gebiedsnaam)]
)[, .SD[1], by = SlootID]
abio_sid <- merge(abio_sid, gebiedsnaam_sid, by = "SlootID", all.x = TRUE)

abio_sid[, (selected_vars) := lapply(.SD, function(x) {
  x <- as.numeric(x)
  x[!is.finite(x)] <- NA_real_
  x
}), .SDcols = selected_vars]

for (v in selected_vars) {
  med_v <- abio_sid[is.finite(get(v)), median(get(v), na.rm = TRUE)]
  abio_sid[!is.finite(get(v)) | is.na(get(v)), (v) := med_v]
}

var_ok <- vapply(selected_vars, function(v) sd(abio_sid[[v]], na.rm = TRUE) > 0, logical(1))
vars_km <- selected_vars[var_ok]

if (length(vars_km) < 3L) {
  stop("Te weinig variabelen met variatie na opschonen.")
}

## Log10-transformatie van P-, FeS-, MO-, Al- en Cl-variabelen vóór kmeans ----------
## Alle fosforfracties, de Fe/S-verhouding, molybdeen (MO), aluminium (Al,
## exch.) en chloride in het poriewater zijn sterk rechtsscheef (een klein
## aantal hotspot-sloten domineert anders de Euclidische afstand in kmeans,
## zie eerdere boxplot-log10-as en correlatie-analyse). In plaats van een
## handmatige lijst worden P-, FeS-, MO- en Al-gerelateerde variabelen in
## `vars_km` automatisch opgezocht via de parameter-metadata
## (`pars$parameter`), zodat nieuwe/andere fracties (bijv. P_CO, P-PO4_CC)
## automatisch meegenomen worden zonder deze code aan te passen. Fe/P-
## ratio's ("Fe/P") vallen hier bewust buiten, want dat zijn geen
## concentraties maar verhoudingsmaten; Fe/S ("Fe/S"), MO ("MO") en Al ("Al",
## exch.) worden wel meegenomen, want dit betreft de concentraties zelf, niet
## ratio's van twee losse variabelen. Cl_mg_l_PW (chloride poriewater) staat
## niet in pars (buiten de parameter-metadata om aangemaakt) en wordt daarom
## los toegevoegd. Alleen strikt positieve variabelen worden log10-
## getransformeerd; een variabele met negatieve/nul-waarden (bijv. door
## interpolatie/opschoning) wordt overgeslagen en gerapporteerd, zodat dit
## niet stilzwijgend gebeurt.
p_parameter_values <- c(
  "Phosphorus(M3)", "Phosphorustotal", "P", "P-CC", "P-org",
  "P2O5", "P-AL", "PO4-CC", "P (CaCl2)", "P (water)"
)
fes_parameter_values <- c("Fe/S")
mo_parameter_values <- c("MO")
al_parameter_values <- c("Al")
log_parameter_values <- c(p_parameter_values, fes_parameter_values, mo_parameter_values, al_parameter_values)
cl_extra_vars <- c("Cl_mg_l_PW")
p_vars_candidates <- union(
  intersect(pars[parameter %in% log_parameter_values, unique(variable)], vars_km),
  intersect(cl_extra_vars, vars_km)
)

p_vars_positive <- vapply(
  p_vars_candidates,
  function(v) all(abio_sid[[v]] > 0, na.rm = TRUE),
  logical(1)
)
log_transform_vars <- p_vars_candidates[p_vars_positive]
p_vars_skipped <- p_vars_candidates[!p_vars_positive]

if (length(p_vars_skipped) > 0L) {
  message(
    "Let op: P-variabele(n) niet log10-getransformeerd wegens niet-strikt-positieve waarden: ",
    paste(p_vars_skipped, collapse = ", ")
  )
}

if (length(log_transform_vars) > 0L) {
  stopifnot(all(vapply(log_transform_vars, function(v) all(abio_sid[[v]] > 0), logical(1))))
  abio_sid[, (log_transform_vars) := lapply(.SD, log10), .SDcols = log_transform_vars]
}

## 5) kmeans ----------
X <- scale(as.matrix(abio_sid[, ..vars_km]))
keep <- apply(X, 1, function(r) all(is.finite(r)))
X_km <- X[keep, , drop = FALSE]

if (nrow(X_km) < 3L) {
  stop("Te weinig complete rijen voor clustering.")
}

## Aantal clusters staat vast. Voorheen werd k afgeleid van het aantal
## ruimtelijke clusters (verkenningsfase) dat in de data voorkwam; daardoor
## veranderde k ongemerkt van 8 naar 7 toen ruimtelijk cluster 7 uit de
## selectie viel (abio_proj.rds van 3-11-2026). De clusterbeschrijvingen in
## rapport_modellering_VeeST.qmd horen bij k = 7 (seed 123, nstart = 100):
## wijzig k_vast alleen samen met die tekst.
k_vast <- 7L
k_use <- max(2L, min(k_vast, nrow(X_km) - 1L))
if (k_use != k_vast) {
  warning(sprintf(
    "k verlaagd van %d naar %d: te weinig complete rijen (%d) voor clustering.",
    k_vast, k_use, nrow(X_km)
  ))
}

set.seed(123)
km <- kmeans(X_km, centers = k_use, nstart = 100)

abio_sid[, cluster_abio := NA_character_]
abio_sid[which(keep), cluster_abio := as.character(km$cluster)]
abio_sid[, cluster_abio := factor(cluster_abio)]

## 6) variabele-invloed (eta²) ----------
eta2_dt <- rbindlist(lapply(vars_km, function(v) {
  d <- abio_sid[!is.na(cluster_abio), .(y = get(v), g = cluster_abio)]
  y_bar <- mean(d$y, na.rm = TRUE)
  ss_total <- sum((d$y - y_bar)^2, na.rm = TRUE)
  grp <- d[, .(n = .N, m = mean(y, na.rm = TRUE)), by = g]
  ss_between <- sum(grp$n * (grp$m - y_bar)^2, na.rm = TRUE)
  data.table(variable = v, eta2 = ifelse(ss_total > 0, ss_between / ss_total, NA_real_))
}), use.names = TRUE)[order(-eta2)]

top_n <- min(16L, nrow(eta2_dt))
top_vars <- eta2_dt[1:top_n, variable]

## Automatische redundantie-check binnen top_vars ----------
## Bij elke herberekening van top_n/top_vars (bv. na wijzigingen in
## manual_exclude, log-transformaties of top_n zelf) wordt hier gecontroleerd
## of er onderling sterk gecorreleerde variabelen in de top-selectie zitten
## (Pearson en Spearman, op SlootID-niveau/abio_sid). Dit signaleert
## mogelijke resterende redundantie (zoals eerder gevonden bij Cr_xrf,
## Fe_CO/Fe_CC/feP_CC, Na2O_xrf/Na_CC) zodat die desgewenst alsnog aan
## manual_exclude toegevoegd kan worden. Drempel: |r| >= 0.8 (zowel Pearson
## als Spearman) wordt als "sterk" gemarkeerd; 0.6-0.8 als "matig".
cor_check_dt <- abio_sid[!is.na(cluster_abio), ..top_vars]
cor_pearson <- cor(cor_check_dt, use = "pairwise.complete.obs", method = "pearson")
cor_spearman <- cor(cor_check_dt, use = "pairwise.complete.obs", method = "spearman")

cor_pairs_dt <- {
  cp <- as.data.table(as.table(cor_pearson))
  setnames(cp, c("var1", "var2", "pearson"))
  cs <- as.data.table(as.table(cor_spearman))
  setnames(cs, c("var1", "var2", "spearman"))
  merged <- merge(cp, cs, by = c("var1", "var2"))
  merged <- merged[as.character(var1) < as.character(var2)]
  merged[, sterkte := fifelse(
    abs(pearson) >= 0.8 & abs(spearman) >= 0.8, "sterk",
    fifelse(abs(pearson) >= 0.6 | abs(spearman) >= 0.6, "matig", "zwak")
  )]
  merged[order(-abs(pearson))]
}

redundante_paren <- cor_pairs_dt[sterkte == "sterk"]
if (nrow(redundante_paren) > 0L) {
  message(
    "Let op: ", nrow(redundante_paren),
    " sterk gecorreleerd(e) paar/paren (|Pearson r| en |Spearman rho| >= 0.8) binnen top_vars:\n",
    paste(
      sprintf(
        "  %s <-> %s (r=%.2f, rho=%.2f)",
        redundante_paren$var1, redundante_paren$var2,
        redundante_paren$pearson, redundante_paren$spearman
      ),
      collapse = "\n"
    ),
    "\nOverweeg deze aan manual_exclude toe te voegen als het om echte redundantie gaat."
  )
}

## 7) boxplots ----------
box_dt <- melt(
  abio_sid[!is.na(cluster_abio), c("SlootID", "cluster_abio", top_vars), with = FALSE],
  id.vars = c("SlootID", "cluster_abio"),
  variable.name = "variabele",
  value.name = "waarde"
)

## Variabelen die vóór kmeans al log10-getransformeerd zijn (zie
## log_transform_vars hierboven) staan in box_dt nog op log10-schaal.
## Terugtransformeren naar de werkelijke (niet-log) waarden, zodat de
## boxplot straks de echte grootheden toont; de as krijgt hieronder alsnog
## een log10-schaal (net als de overige scheve P/Fe-variabelen) puur voor
## leesbaarheid, maar dan met labels in de werkelijke eenheid.
pretransformed_vars <- intersect(log_transform_vars, top_vars)
if (length(pretransformed_vars) > 0L) {
  box_dt[variabele %in% pretransformed_vars, waarde := 10^waarde]
}

## Leesbare facet-titels o.b.v. pars$varnames (i.p.v. ruwe kolomnaam) ----------
## pars$variable kan nog µ bevatten; top_vars is al door clean_micro() gehaald,
## dus matchen we op een genormaliseerde (clean_micro) kopie van pars$variable.
pars[, variable_clean := clean_micro(variable)]
varname_lookup <- unique(pars[!is.na(varnames), .(variable_clean, varnames)])
varname_lookup <- varname_lookup[!duplicated(variable_clean)]

facet_labels <- varname_lookup[match(levels(box_dt$variabele), variable_clean), varnames]
facet_labels[is.na(facet_labels)] <- levels(box_dt$variabele)[is.na(facet_labels)]
## Vegetatie-indexvariabelen (uit Indices_soortenrijkdom_*.xlsx) staan niet in
## pars en krijgen daarom hierboven hun ruwe kolomnaam als label; enkele
## daarvan zijn dubbelzinnig genoeg om hier expliciet een leesbare naam te
## geven.
manual_facet_labels <- c(
  "aantal_soorten_zone_1" = "Aantal plantensoorten zone 1 (submers, wortelend drijfblad en kroos)"
)
facet_labels[levels(box_dt$variabele) %in% names(manual_facet_labels)] <-
  manual_facet_labels[levels(box_dt$variabele)[levels(box_dt$variabele) %in% names(manual_facet_labels)]]
## Lange namen over meerdere regels afbreken zodat facet-titels leesbaar
## blijven i.p.v. afgekapt te worden.
facet_labels <- stringr::str_wrap(facet_labels, width = 22)
names(facet_labels) <- levels(box_dt$variabele)

box_dt[, variabele_label := factor(
  variabele,
  levels = levels(variabele),
  labels = facet_labels[levels(variabele)]
)]

## Okabe-Ito kleuren, consistent over boxplot en kaart, gekoppeld aan
## de daadwerkelijke clusterniveaus (i.p.v. positie) zodat kleur <-> cluster
## overal hetzelfde blijft.
okabe_ito_base <- c(
  "#E69F00", "#56B4E9", "#009E73", "#F0E442",
  "#0072B2", "#D55E00", "#CC79A7", "#999999", "#000000"
)
cluster_levels <- levels(abio_sid$cluster_abio)
cluster_kleuren <- setNames(
  rep(okabe_ito_base, length.out = length(cluster_levels)),
  cluster_levels
)

## Log10-as voor scheve P- en Fe(/P)-gerelateerde variabelen ----------
## P_mmol/kg DW_SB, P2O5_xrf_g/kg_OR_25 en P-AL mg p2o5/100g_OR_25 zijn vóór
## kmeans op log10-schaal gezet (zie log_transform_vars hierboven), maar zijn
## hierboven teruggetransformeerd naar de werkelijke waarden in box_dt. Deze
## variabelen krijgen daarom, samen met de overige scheve P/Fe-variabelen
## (die niet in de kmeans-input werden getransformeerd), een log10-as met
## labels in de werkelijke eenheid, puur voor leesbaarheid van de boxplot.
log_parameters <- c("P", "P2O5", "P-AL", "PO4-CC", "Fe", "Fe/P")
log_vars <- unique(pars[parameter %chin% log_parameters, variable_clean])
log_vars <- union(intersect(log_vars, top_vars), pretransformed_vars)

## "(log10)" aan de facet-titel toevoegen voor alle variabelen die op een
## log10-as worden getoond, zodat duidelijk is dat de as-schaal (niet de
## getoonde waarden zelf) logaritmisch is.
log_facet_labels <- unique(as.character(box_dt[variabele %in% log_vars, variabele_label]))
if (length(log_facet_labels) > 0L) {
  levels(box_dt$variabele_label)[levels(box_dt$variabele_label) %in% log_facet_labels] <-
    paste0(log_facet_labels, "\n(log10)")
}

## Per-facet y-as begrenzen op whisker-bereik (1.5*IQR) voor lineaire
## variabelen, zodat een enkele hoge cluster met sterke uitschieters niet de
## hele y-as domineert. Belangrijk: de whiskers worden per CLUSTER berekend
## (net als geom_boxplot() zelf doet), en de as-limiet is de omvattende range
## over alle clusters heen -- anders vallen boxplots van clusters met een
## grotere spreiding buiten een op de gepoolde data gebaseerde limiet (zoals
## bijv. Mg poriewater cluster 4). Punten buiten dit bereik blijven zichtbaar
## als outlier-stippen (afgekapt door scale-limits). Kleine marge (5%) om de
## box/whiskers niet tegen de rand te laten aansluiten. Voor log_vars
## gebruiken we in plaats daarvan een log10-schaal (zie scales_y hieronder).
y_limits_dt <- box_dt[
  !is.na(waarde) & !variabele %in% log_vars,
  {
    data_min <- min(waarde, na.rm = TRUE)
    data_max <- max(waarde, na.rm = TRUE)
    per_cluster <- .SD[, {
      qs <- quantile(waarde, c(0.25, 0.75), na.rm = TRUE)
      iqr <- qs[2] - qs[1]
      .(whisker_lo = qs[1] - 1.5 * iqr, whisker_hi = qs[2] + 1.5 * iqr)
    }, by = cluster_abio]
    whisker_lo <- min(per_cluster$whisker_lo, na.rm = TRUE)
    whisker_hi <- max(per_cluster$whisker_hi, na.rm = TRUE)
    # Alleen inzoomen (nooit verder uitzoomen dan de werkelijke data-range)
    lo <- max(whisker_lo, data_min)
    hi <- min(whisker_hi, data_max)
    pad <- 0.05 * (hi - lo)
    .(ymin = lo - pad, ymax = hi + pad)
  },
  by = variabele_label
]

scales_lin <- setNames(
  lapply(seq_len(nrow(y_limits_dt)), function(i) {
    ggplot2::scale_y_continuous(limits = c(y_limits_dt$ymin[i], y_limits_dt$ymax[i]))
  }),
  as.character(y_limits_dt$variabele_label)
)

## Trofie veen (1-4) leesbaar labelen i.p.v. de ruwe numerieke code, met
## dezelfde labels als trofie_label verderop in dit script.
trofie_labels_facet <- c(
  "1" = "oligotroof",
  "2" = "meso-oligotroof",
  "3" = "mesotroof",
  "4" = "eutroof"
)
trofie_facet_label <- unique(as.character(box_dt[variabele == "trofie", variabele_label]))
if (length(trofie_facet_label) == 1L && trofie_facet_label %in% names(scales_lin)) {
  scales_lin[[trofie_facet_label]] <- ggplot2::scale_y_continuous(
    limits = c(0.5, 4.5),
    breaks = 1:4,
    labels = trofie_labels_facet
  )
}

log_labels <- unique(as.character(box_dt[variabele %in% log_vars, variabele_label]))
scales_log <- setNames(
  lapply(log_labels, function(v) {
    rng <- box_dt[variabele_label == v & !is.na(waarde) & waarde > 0, range(waarde)]
    # scales::label_number() i.p.v. de standaard log10-labels, die anders bij
    # een groot bereik (bv. feP poriewater: 0.006-64) omslaan naar
    # wetenschappelijke notatie (1e-02, 1e+00, ...).
    ggplot2::scale_y_log10(
      limits = c(rng[1] / 1.2, rng[2] * 1.2),
      labels = scales::label_number(accuracy = NULL)
    )
  }),
  log_labels
)

## ggh4x::facetted_pos_scales() matcht scales NIET op naam maar puur op
## positie in de lijst (de volgorde van de facet-panelen, i.e.
## levels(box_dt$variabele_label)). Daarom moet scales_y expliciet in die
## volgorde worden gezet, anders krijgt elk paneel de verkeerde schaal.
scales_y <- c(scales_lin, scales_log)[levels(box_dt$variabele_label)]

p_box <- ggplot(box_dt, aes(x = cluster_abio, y = waarde, fill = cluster_abio)) +
  geom_boxplot(outlier.alpha = 0.25) +
  ggh4x::facet_wrap2(~ variabele_label, scales = "free_y", ncol = 4) +
  ggh4x::facetted_pos_scales(y = scales_y) +
  scale_fill_manual(values = cluster_kleuren) +
  labs(
    title = "Spreiding per cluster voor belangrijkste variabelen",
    x = "Cluster abio",
    y = "Waarde"
  ) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none", strip.text = element_text(size = 14))

## 8) kaart ----------
if (inherits(locaties, "sf")) {
  loc_sf <- locaties
} else if ("geom" %in% names(locaties)) {
  loc_sf <- st_as_sf(locaties, sf_column_name = "geom")
} else if ("geometry" %in% names(locaties)) {
  loc_sf <- st_as_sf(locaties, sf_column_name = "geometry")
} else {
  stop("Geen geometriekolom gevonden in 'locaties'.")
}

cluster_map <- unique(abio_sid[!is.na(cluster_abio), .(SlootID, cluster_abio)])

loc_cl <- loc_sf |>
  left_join(as.data.frame(cluster_map), by = "SlootID") |>
  filter(!is.na(cluster_abio)) |>
  group_by(SlootID, cluster_abio) |>
  summarise(do_union = TRUE, .groups = "drop")

if (nrow(loc_cl) == 0L) {
  stop("Geen ruimtelijke matches tussen locaties en clusterresultaten.")
}

if (is.na(st_crs(loc_cl))) {
  st_crs(loc_cl) <- 28992
} else {
  loc_cl <- st_transform(loc_cl, 28992)
}

bb <- st_bbox(loc_cl)
pad <- 15000
xlim <- c(bb["xmin"] - pad, bb["xmax"] + pad)
ylim <- c(bb["ymin"] - pad, bb["ymax"] + pad)

loc_mid <- st_point_on_surface(loc_cl)

## Eén paneel per cluster: de clusters overlappen ruimtelijk sterk, dus op
## één kaart zijn ze slecht te onderscheiden. Per paneel staat het cluster in
## kleur en staan alle overige locaties in grijs als referentie. De panelen
## volgen automatisch uit de clusterniveaus, zodat de kaart bij elke k klopt
## (eerder waren de groepen 3/4/6 en 1/2/5/7/8 vast in de code gezet).
n_per_cluster <- abio_sid[!is.na(cluster_abio), .N, by = cluster_abio]
paneel_labels <- setNames(
  sprintf("Cluster %s (n = %d)", n_per_cluster$cluster_abio, n_per_cluster$N),
  as.character(n_per_cluster$cluster_abio)
)
loc_mid_alle <- loc_mid |> dplyr::select(-cluster_abio)

p_kaart_abio <- ggplot() +
  ggspatial::annotation_map_tile(
    type = "https://service.pdok.nl/brt/achtergrondkaart/wmts/v2_0/grijs/EPSG:3857/${z}/${x}/${y}.png",
    cachedir = "/osm_cache",
    zoomin = 0,
    progress = "none",
    quiet = TRUE
  ) +
  geom_sf(data = loc_mid_alle, color = "grey55", size = 1.2, alpha = 0.6) +
  geom_sf(
    data = loc_mid,
    aes(fill = cluster_abio),
    shape = 21,
    size = 3,
    color = "black",
    stroke = 0.3,
    alpha = 0.95
  ) +
  facet_wrap(~cluster_abio, ncol = 4, labeller = as_labeller(paneel_labels)) +
  coord_sf(crs = st_crs(28992), xlim = xlim, ylim = ylim, expand = FALSE) +
  scale_fill_manual(values = cluster_kleuren, guide = "none") +
  labs(title = "Clusters berekend op basis van gemeten abiotische variabelen") +
  theme_minimal(base_size = 14) +
  theme(
    axis.text = element_blank(),
    panel.grid = element_blank(),
    strip.text = element_text(size = 13, face = "bold")
  )

print(p_box)
ggsave(
  "output/AlleGebieden/Tussenrapportage/Clusteranalyse_boxplots.png",
  plot = p_box,
  width = 35, height = 25, units = "cm", dpi = 300
)

print(p_kaart_abio)
ggsave(
  "output/AlleGebieden/Tussenrapportage/Clusteranalyse_kaart_clusters.png",
  plot = p_kaart_abio,
  width = 36, height = 24, units = "cm", dpi = 300
)

## 9) output ----------

## Flexibele parametertabel (bijlage rapport) o.b.v. pars ----------
## Naam, methode en eenheid van elke uiteindelijk in de kmeans-clustering
## gebruikte variabele (vars_km), rechtstreeks uit pars getrokken. Dit wordt
## als data.table meegegeven zodat het rapport deze tabel automatisch
## regenereert -- als vars_km verandert (na nieuwe manual_exclude-keuzes,
## andere top_n, etc.) hoeft de rapporttekst niet te worden aangepast.
parametertabel_bijlage <- pars[
  variable_clean %in% vars_km, .(variable_clean, parameter, methode, eenheid, compartiment, monsterdiepte, varnames)
][!duplicated(variable_clean)][order(parameter)]
setnames(
  parametertabel_bijlage,
  c("variable_clean", "parameter", "methode", "eenheid", "compartiment", "monsterdiepte", "varnames"),
  c("Kolomnaam", "Parameter", "Methode", "Eenheid", "Compartiment", "Monsterdiepte", "Leesbare naam")
)

## P/Fe-correlatiematrix (voor rapport) ----------
## Alle P- en Fe-gerelateerde variabelen binnen vars_km (o.b.v. pars$parameter),
## voor een uitgebreide toelichting op onderlinge samenhang in het rapport.
pfe_vars <- pars[parameter %chin% c(p_parameter_values, "Fe", "Fe/P"), unique(variable_clean)]
pfe_vars <- intersect(pfe_vars, vars_km)
pfe_cor_pearson <- if (length(pfe_vars) >= 2L) {
  cor(abio_sid[!is.na(cluster_abio), ..pfe_vars], use = "pairwise.complete.obs", method = "pearson")
} else {
  NULL
}
pfe_cor_spearman <- if (length(pfe_vars) >= 2L) {
  cor(abio_sid[!is.na(cluster_abio), ..pfe_vars], use = "pairwise.complete.obs", method = "spearman")
} else {
  NULL
}

clusteranalyse_veest <- list(
  checks = list(
    n_liab_m3_drop = length(liab_m3_drop),
    liab_m3_drop = liab_m3_drop,
    remaining_liab_m3 = remaining_liab_m3
  ),
  manual_exclude = manual_exclude_dt,
  log_transform = list(
    variabelen = log_transform_vars,
    toelichting = paste0(
      "De volgende variabelen zijn sterk rechtsscheef verdeeld (een klein ",
      "aantal hotspot-sloten domineert anders de Euclidische afstand in ",
      "kmeans) en zijn daarom met log10() getransformeerd v\u00f3\u00f3r het ",
      "standaardiseren (scale()) en clusteren, niet alleen in de ",
      "boxplot-visualisatie: ", paste(log_transform_vars, collapse = ", "), "."
    )
  ),
  correlatiecheck_top_vars = cor_pairs_dt,
  pfe_correlatie = list(
    variabelen = pfe_vars,
    pearson = pfe_cor_pearson,
    spearman = pfe_cor_spearman
  ),
  parametertabel_bijlage = parametertabel_bijlage,
  gebruikte_variabelen = coverage_dt[variable %in% selected_vars][order(-non_na_frac)],
  gebruikte_variabelen_kmeans = vars_km,
  variabelen_belang_eta2 = eta2_dt,
  top_variabelen = eta2_dt[1:top_n],
  data_met_clusters = abio_sid,
  gebieden_per_cluster = abio_sid[
    !is.na(cluster_abio) & !is.na(Gebiedsnaam),
    .N, by = .(cluster_abio, Gebiedsnaam)
  ][
    order(cluster_abio, -N)
  ][
    , .(
      n_sloten = sum(N),
      top_gebieden = paste0(Gebiedsnaam, " (", N, ")", collapse = ", ")
    ),
    by = cluster_abio
  ][order(cluster_abio)],
  plot_box = p_box,
  plot_kaart_clusters = p_kaart_abio,
  qc = list(
    n_cols_orig = ncol(abio_base),
    n_cols_clean = ncol(abio_proj_clean),
    n_admin_removed = length(admin_cols),
    n_no_variation_removed = length(no_variation_cols),
    n_liab_m3_removed = length(liab_m3_drop),
    n_manual_excluded = length(manual_exclude),
    n_vars_selected_75 = length(selected_vars),
    n_vars_kmeans = length(vars_km),
    n_rows_sid = nrow(abio_sid),
    n_rows_kmeans = nrow(X_km),
    k_used = k_use
  )
)
invisible(clusteranalyse_veest)
saveRDS(clusteranalyse_veest, paste0(rds_dir_rapport, "clusteranalyse_veest.rds"))

# 3. XGBoost model -------------------------------------------------------------------------------------------
## versie met meerdere target variabelen tegelijk ---------------------------------
target_vars <- c("n_soorten_oev_zone2","oeverindex","Soortensamenstelling Helofyten","waterzone_1_subm_tot_perc","n_soorten_sub_zone1","Soortensamenstelling Hydrofyten","draagkracht_oever", 
                 "slib_redox_pH7","P-AL mg p2o5/100g_SB","max_slib")
# redox, draagkracht oever, aantal soorten, slibdikte
# Create Dutch translation mapping for target variables
target_names_dutch <- c(
  "waterzone_1_subm_tot_perc" = "Bedekking ondergedoken planten (%)",
  "n_soorten_oev_zone2" = "Aantal oeversoorten",
  "oeverindex" = "oeverindex",
  "n_soorten_sub_zone1" = "Aantal waterplantensoorten",
  "Soortensamenstelling Helofyten" = "Soortensamenstelling Helofyten",
  "Soortensamenstelling Hydrofyten" = "Soortensamenstelling Hydrofyten",
  "draagkracht_oever" = "Draagkracht oever (MPa)",
  "slib_redox_pH7" = "Redox slib bij pH7 (mV)",
  "P-AL mg p2o5/100g_SB" ="P-AL slib (mg P2O5/100g)",
  "max_slib" = "Slibdikte (m)")

## Boxplot alle targetvariabelen per waterschap ----------------------------------
avail_targets <- target_vars[target_vars %in% colnames(abio_proj)]

box_ws_long <- melt(
  abio_proj[!is.na(waterschap), c("waterschap", avail_targets), with = FALSE],
  id.vars       = "waterschap",
  measure.vars  = avail_targets,
  variable.name = "target_var",
  value.name    = "waarde"
)[!is.na(waarde)]

box_ws_long[, target_dutch := target_names_dutch[as.character(target_var)]]
box_ws_long[, target_dutch := factor(target_dutch, levels = target_names_dutch[avail_targets])]

# Sorteer waterschap op mediaan per target voor leesbaarheid
box_ws_long[, waterschap := factor(waterschap)]

p_box_ws <- ggplot(box_ws_long, aes(x = waterschap, y = waarde)) +
  geom_boxplot(outlier.size = 0.8, outlier.alpha = 0.4) +
  geom_jitter(width = 0.2, size = 0.6, alpha = 0.25) +
  facet_wrap(~target_dutch, scales = "free_y", ncol = 2) +
  labs(
    title    = "Spreiding doelvariabelen per waterschap",
    subtitle = "Elke punt = één meting; boxplot toont mediaan en IQR",
    x        = NULL,
    y        = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.x      = element_text(angle = 35, hjust = 1, size = 9),
    strip.text       = element_text(face = "bold", size = 9),
    strip.background = element_rect(fill = "grey95", colour = "grey70", linewidth = 0.5),
    panel.border     = element_rect(colour = "grey80", fill = NA, linewidth = 0.4),
    plot.title       = element_text(face = "bold", size = 13),
    plot.subtitle    = element_text(size = 9, color = "grey40")
  )

print(p_box_ws)
rds_dir_rapport <- paste0(workspace, "output/rapport/")
if (!dir.exists(rds_dir_rapport)) dir.create(rds_dir_rapport, recursive = TRUE)
saveRDS(p_box_ws, paste0(rds_dir_rapport, "p_box_ws.rds"))
ggsave(
  "output/AlleGebieden/Tussenrapportage/Targetvariabelen_per_waterschap.png",
  plot   = p_box_ws,
  width  = 35, height = 50, units = "cm", dpi = 300
)
# Define predictor variables with readable Dutch names
# toevoegen totaal-P in toplaag oever
cols_corr <- c("drglg", "max_wtd", "zichtdiepte", "max_slib", "watbte","oeverzone_2b_breedte_cm", "oeverzone_2b_kaal_perc", 
               "holleoever", "tldk_wtrwtr_perc", "tldk_oevrwtr_perc", "slib_redox_pH7","slib_pH",
               "oevbte", "veentype_num", "Z_CLAY_SA_OR_25","OS_perc_OR_25","CEC_CO_mmol+/kg_OR_25", "P2O5_xrf_g/kg_OR_25",
               "draagkracht_oever", "dieptebin_min","draagkracht_perceel", "water_pH", "watertemp_C",
               'Cl_µmol/l_PW', "NH4_µmol/l_PW","P-AL mg p2o5/100g_SB","feP_PW",
              "Baggerfrequentie_per_jaar","Baggermoment_maand","Maaifrequentie_oever_per_jaar","Methode_toedienen_dierlijke_mest",
              "koebelasting_drinkende_koeien", "vernat_loc",
              "afscheur_opp","kraggevorming_flag","oeverzone_2b_grillig")
# Create readable Dutch names mapping
nederlandse_namen <- c(
  "drglg" = "Drooglegging (m)",
  "max_wtd" = "Maximale waterdiepte (m)", 
  "zichtdiepte" = "Doorzicht/waterdiepte",
  "max_slib" = "Maximale slibdikte (m)",
  "watbte" = "Waterbreedte (m)",
  "oeverzone_2b_breedte_cm" = "Breedte oevervegetatiezone 2b (cm)",
  "oeverzone_2b_kaal_perc" = "Bedekking kale oever zone 2b (%)",
  "holleoever" = "Onderholling (cm)",
  "tldk_wtrwtr_perc" = "Taludhoek onder waterlijn (%)",
  "tldk_oevrwtr_perc" = "Taludhoek oever (%)",
  "slib_redox_pH7" = "Redox slib bij pH7 (mV)",
  "slib_pH" = "pH slib",
  "oevbte" = "Oeverbreedte (m)",
  "veentype_num" = "Veentype (numeriek)",
  "Z_CLAY_SA_OR_25" = "Kleigehalte 25cm (%)",
  "OS_perc_OR_25" = "Organisch stofgehalte 25cm (%)",
  "CEC_CO_mmol+/kg_OR_25" = "Cation Exchange Capacity (mmol+/kg)",
  "P2O5_xrf_g/kg_OR_25" = "Totaal P in toplaag oever (g/kg)",
  "draagkracht_oever" = "Draagkracht oever (MPa)",
  "dieptebin_min" = "Diepte laagste draagkracht (m)",
  "draagkracht_perceel" = "Draagkracht perceel (MPa)",
  "water_pH" = "Water pH",
  "watertemp_C" = "Watertemperatuur (°C)",
  "Cl_µmol/l_PW" = "Chloride poriewater(µmol/l)",
  "NH4_µmol/l_PW" = "Ammonium poriewater (µmol/l)",
  "P-AL mg p2o5/100g_SB" = "P-AL slib (mg P2O5/100g)",
  "feP_PW" = "FeP (mol/mol)",
  "Baggerfrequentie_per_jaar" = "Baggerfrequentie per jaar",
  "Baggermoment_maand" = "Baggermoment (maand)",
  "Maaifrequentie_oever_per_jaar"= "Maaifrequentie oever per jaar",
  "Methode_toedienen_dierlijke_mest" = "Methode toedienen dierlijke mest",
  "koebelasting_drinkende_koeien" = "Koebelasting drinkende koeien (koeien/100 m oever)",
    "afscheur_opp" = "Afscheurende oever (m2/m oever)",
  "kraggevorming_flag" = "Kraggevorming (ja/nee)",
  "oeverzone_2b_grillig" = "Grilligheid oeverlijn zone 2b"
)

## Preparation-------------------------------------------------------------------
library(xgboost)
# alle parameters naar nummeriek
# Create correlation matrix and p-value matrix with the SAME variables
abio_proj[,trofie := as.numeric(trofie)]
## Leesbaar label voor trofiegraad veen (1-4), voor gebruik in plots/tabellen;
## de numerieke kolom trofie zelf blijft numeriek t.b.v. correlatieberekening.
trofie_labels <- c(
  "1" = "oligotroof",
  "2" = "meso-oligotroof",
  "3" = "mesotroof",
  "4" = "eutroof"
)
abio_proj[, trofie_label := factor(
  trofie_labels[as.character(trofie)],
  levels = trofie_labels
)]
abio_proj[,draagkracht_perceel := as.numeric(draagkracht_perceel)]
# Diepte laagste draagkracht: dieptebin_min is een factor met alfabetische
# niveaus ("(10,20]" ... "(50,85]", "[0,10]"), waardoor as.numeric() de bak
# 0-10 cm de hoogste code gaf (alsof die het diepst ligt). Daarom omgezet naar
# het midden van de bak in meters (laatste bak 50-80 cm: meetdiepte max. 80 cm).
abio_proj[, dieptebin_min := c("[0,10]" = 0.05, "(10,20]" = 0.15, "(20,30]" = 0.25, "(30,40]" = 0.35,
                               "(40,50]" = 0.45, "(50,85]" = 0.65)[as.character(dieptebin_min)]]
# Handle non-numeric columns
abio_proj[,Maaifrequentie_oever_per_jaar := as.numeric(Maaifrequentie_oever_per_jaar)]
abio_proj[,Maaifrequentie_perceel_per_jaar := as.numeric(Maaifrequentie_perceel_per_jaar)]
# Bewaar de originele (character) waarden vóór omzetting naar numeriek,
# zodat de join hieronder de brontekst kan gebruiken.
bagger_orig_dt <- unique(
  abio_proj[, .(instanceID_abio, bagger_orig = as.character(Baggermoment_maand))]
)
abio_proj[, Baggermoment_maand := {
  # Reset naar originele character waarden via join (voorkomt problemen als kolom al numeriek is)
  orig <- bagger_orig_dt
  x <- orig[.SD, on = "instanceID_abio", bagger_orig]
  # n.v.t./onbekend -> NA, anders gemiddelde van komma-gescheiden maanden
  ifelse(
    is.na(x) | trimws(x) %in% c("n.v.t./onbekend", ""),
    NA_real_,
    sapply(strsplit(x, ","), function(m) mean(as.numeric(trimws(m)), na.rm = TRUE))
  )
}]
if (!is.character(abio_proj$Methode_toedienen_dierlijke_mest)) {
  abio_proj[, Methode_toedienen_dierlijke_mest := as.numeric(Methode_toedienen_dierlijke_mest)]
} else {
  abio_proj[,Methode_toedienen_dierlijke_mest := fcase(
    Methode_toedienen_dierlijke_mest == "n.v.t./onbekend",              0,
    Methode_toedienen_dierlijke_mest == "n.v.t",            0,
    Methode_toedienen_dierlijke_mest == "sleepslang",          1,
    Methode_toedienen_dierlijke_mest == "sleepslang en mesttank", 2,
    Methode_toedienen_dierlijke_mest == "mesttank",            3,
    Methode_toedienen_dierlijke_mest == "bovengronds_strooier", 4,
    Methode_toedienen_dierlijke_mest == "injecteren",          5,
    default = NA_real_
  )]
}
abio_proj[,Baggerfrequentie_per_jaar := as.numeric(Baggerfrequentie_per_jaar)]
abio_proj[,Aantal_koeien_vee_perceel_dag := as.numeric(Aantal_koeien_vee_perceel_dag)]
abio_proj[,Aantal_Koedagen_per_jaar := as.numeric(Aantal_Koedagen_per_jaar)]
abio_proj[,koebelasting_drinkende_koeien := as.numeric(koebelasting_drinkende_koeien)]
abio_proj[vernat_loc %in% c("ja", "tijdelijk","beperkt"), vernat_loc := 1]
abio_proj[vernat_loc %in% c("nee"," ")|is.na(vernat_loc), vernat_loc := 0]
abio_proj[,vernat_loc := as.numeric(vernat_loc)]
abio_proj[zichtdiepte>1,zichtdiepte := 1]

# Aantal waterplantensoorten (n_soorten_sub_zone1) mist bij veel sloten omdat
# een ontbrekend soortenaantal niet hetzelfde is als "geen planten": alleen
# als zone 1 daadwerkelijk is opgenomen (veg_opname_vera_zone1 == "ja") EN er
# geen submerse plantensoort aanwezig was, is een ontbrekend soortenaantal
# feitelijk een 0. Dat is het geval bij 0% totale bedekking, maar ook wanneer
# de geregistreerde bedekking uitsluitend uit kroos, emergente planten en/of
# flab (draadalg) bestaat (waterzone_1_natans_perc == 0): kroos/emers/flab
# worden kennelijk niet als submerse soort meegeteld, ook al tellen ze wel mee
# in waterzone_1_subm_tot_perc. Sloten zonder opname (veg_opname_vera_zone1
# == "nee"/NA) blijven NA (en vallen dus terecht af via de bestaande
# complete.cases()-filtering in create_xgb_model()/rf_prepare_data()); dit
# voorkomt dat WP2-sloten zonder zone-1-opname alsnog met een (onterechte) 0
# worden meegenomen.
abio_proj[
  is.na(n_soorten_sub_zone1) &
    veg_opname_vera_zone1 == "ja" &
    (waterzone_1_subm_tot_perc == 0 | waterzone_1_natans_perc == 0),
  n_soorten_sub_zone1 := 0
]

# Baggermoment_maand mist bij sloten die niet gebaggerd worden (Baggerfrequentie_per_jaar
# == 0): dat is geen onbekend baggermoment, maar "n.v.t.". Alleen de consistente
# gevallen (frequentie == 0 én maand nog NA) krijgen een sentinelwaarde (0) die
# duidelijk buiten het werkelijke maandbereik (5-11) ligt, zodat het model dit als
# aparte "niet gebaggerd"-categorie kan herkennen i.p.v. als ontbrekende waarde.
# Sloten met tegenstrijdige combinaties (frequentie == 0 mét ingevulde maand, of
# frequentie > 0 zonder maand) blijven ongewijzigd (resp. 18 en 6 sloten) tot
# nader is vastgesteld welke van de twee velden daar leidend is.
abio_proj[
  is.na(Baggermoment_maand) & Baggerfrequentie_per_jaar == 0,
  Baggermoment_maand := 0
]

## Function to create XGBoost model for single target ---------------------------------
create_xgb_model <- function(target_var, predictors, data,
                             train_frac        = 0.6,
                             val_frac          = 0.2,
                             # Boom-complexiteit: verlaag max_depth + verhoog min_child_weight
                             # bij kleine n om overfitting te beperken
                             max_depth         = 4,
                             eta               = 0.05,
                             nrounds           = 500,
                             early_stopping    = 20,
                             subsample         = 0.8,
                             colsample_bytree  = 0.8,
                             min_child_weight  = 5,   # min obs per blad; hoger = minder overfit
                             gamma             = 0.1, # min gain voor split; hoger = conservatiever
                             lambda            = 2,   # L2 regularisatie op gewichten
                             # seed voor de train/validatie/test-splitsing; 123 = de splitsing
                             # waarop de rapportfiguren zijn gebaseerd (zie ook sectie
                             # "Robuustheid over meerdere splitsingen" hieronder)
                             seed              = 123,
                             verbose           = 2
                             ) {
  # Select variables for model
  model_vars <- c("SlootID", target_var, predictors)
  model_data <- copy(data[complete.cases(data[, ..model_vars]), ..model_vars])

  if (nrow(model_data) == 0L) {
    stop(
      "create_xgb_model(", target_var, "): geen volledige observaties over ",
      "na complete.cases() filtering op ", paste(model_vars, collapse = ", "),
      ". Controleer op onverwacht veel NA's (bv. door een dubbele fcase()-omzetting)."
    )
  }

  # Convert factors to numeric for xgboost ------------------------------
  factor_cols <- unique(c(
    names(model_data)[sapply(model_data, is.character)],
    names(model_data)[sapply(model_data, is.factor)]
  ))
  if (length(factor_cols) > 0) {
    model_data[, (factor_cols) := lapply(.SD, as.factor), .SDcols = factor_cols]
    model_data[, (factor_cols) := lapply(.SD, as.numeric), .SDcols = factor_cols]
  }

  # Remove target from predictors if it exists there
  predictors_clean <- predictors[!predictors %in% target_var]

  # Three-way split: train / validatie / test
  set.seed(seed)
  n <- nrow(model_data)
  idx <- sample(n)
  train_end <- floor(train_frac * n)
  val_end   <- floor((train_frac + val_frac) * n)

  train_idx <- idx[1:train_end]
  val_idx   <- idx[(train_end + 1):val_end]
  test_idx  <- idx[(val_end + 1):n]

  make_xgb_matrix <- function(dt, rows, cols) {
    # Bouw de matrix via as.matrix() op een data.frame i.p.v. handmatige
    # unlist()/matrix()-constructie: die laatste kan een ALTREP/gedeelde
    # buffer opleveren die xgboost's pointer-alignment check laat falen
    # (array_interface.h:422) op Windows.
    m <- as.matrix(as.data.frame(lapply(as.data.frame(dt[rows, ..cols]), as.double)))
    storage.mode(m) <- "double"
    colnames(m) <- cols
    m
  }

  X_train <- make_xgb_matrix(model_data, train_idx, predictors_clean)
  y_train <- as.double(model_data[train_idx, get(target_var)]) + 0

  X_val   <- make_xgb_matrix(model_data, val_idx,   predictors_clean)
  y_val   <- as.double(model_data[val_idx,   get(target_var)]) + 0

  X_test  <- make_xgb_matrix(model_data, test_idx,  predictors_clean)
  y_test  <- as.double(model_data[test_idx,  get(target_var)]) + 0

  # Create DMatrix
  dtrain <- xgb.DMatrix(data = X_train, label = y_train)
  dval   <- xgb.DMatrix(data = X_val,   label = y_val)
  dtest  <- xgb.DMatrix(data = X_test,  label = y_test)

  # Parameters
  params <- list(
    objective        = "reg:squarederror",
    eval_metric      = "rmse",
    max_depth        = max_depth,
    eta              = eta,
    subsample        = subsample,
    colsample_bytree = colsample_bytree,
    min_child_weight = min_child_weight,
    gamma            = gamma,
    lambda           = lambda
  )

  # Train: early stopping op validatieset (niet op test)
  xgb_model <- xgb.train(
    params                = params,
    data                  = dtrain,
    nrounds               = nrounds,
    watchlist             = list(train = dtrain, val = dval),
    early_stopping_rounds = early_stopping,
    verbose               = verbose
  )

  # Feature importance
  importance <- xgb.importance(feature_names = colnames(X_train), model = xgb_model)
  importance[, Nederlandse_naam := nederlandse_namen[Feature]]

  # Predictions
  pred_train <- predict(xgb_model, X_train)
  pred_val   <- predict(xgb_model, X_val)
  pred_test  <- predict(xgb_model, X_test)

  # Performance per set
  rmse_fn <- function(y, yhat) sqrt(mean((y - yhat)^2))
  r2_fn   <- function(y, yhat) cor(y, yhat)^2

  return(list(
    model      = xgb_model,
    importance = importance,
    performance = data.table(
      target     = target_var,
      rmse_train = rmse_fn(y_train, pred_train),
      rmse_val   = rmse_fn(y_val,   pred_val),
      rmse_test  = rmse_fn(y_test,  pred_test),
      r2_train   = r2_fn(y_train,   pred_train),
      r2_val     = r2_fn(y_val,     pred_val),
      r2_test    = r2_fn(y_test,    pred_test),
      n_train    = length(y_train),
      n_val      = length(y_val),
      n_test     = length(y_test)
    ),
    # Per rij (sloot x jaar) de predictorwaarden + gemeten/voorspeld + set,
    # t.b.v. residudiagnostiek en betrouwbaarheid rond ALE-kantelpunten
    predictions = model_data[c(train_idx, val_idx, test_idx)][, `:=`(
      actual    = c(y_train, y_val, y_test),
      predicted = c(pred_train, pred_val, pred_test),
      set       = c(rep("train", length(y_train)),
                    rep("val",   length(y_val)),
                    rep("test",  length(y_test)))
    )][]
  ))
}

# Train models for all target variables
xgb_models <- list()
model_performance <- list()
feature_importance_all <- list()
xgb_predictions <- list()  # voorspellingen per sloot met set (train/val/test), t.b.v. diagnostiek

for(target in target_vars) {
  if(target %in% colnames(abio_proj)) {
    cat("Training model for:", target, "\n")
    
    # Get predictors (exclude current target from predictors)
    predictors <- cols_corr[!cols_corr %in% target & cols_corr %in% colnames(abio_proj)]
    
    # Train model
    model_result <- create_xgb_model(target, predictors, abio_proj[MeenemenDataAnalyse_totaal == 'ja', ])
    
    # Store results
    xgb_models[[target]] <- model_result$model
    model_performance[[target]] <- model_result$performance
    xgb_predictions[[target]] <- model_result$predictions
    feature_importance_all[[target]] <- model_result$importance[, .(Feature, Nederlandse_naam, Gain)][order(-Gain)][1:10]
    feature_importance_all[[target]][, target_var := target]
  }
}

# Combine performance results
performance_summary <- rbindlist(model_performance)
print("Model Performance Summary:")
print(performance_summary)

## Permutation importance (model-agnostisch, op validatieset) -----------------
# Per predictor: permuteer kolom, meet RMSE-stijging en R²-daling op val-set.
# Hogere delta = predictor is belangrijker voor voorspellend vermogen.

calculate_permutation_importance <- function(model, X_val, y_val, n_rep = 5) {
  baseline_pred <- predict(model, X_val)
  baseline_rmse <- sqrt(mean((y_val - baseline_pred)^2))
  baseline_r2   <- cor(y_val, baseline_pred)^2

  results <- rbindlist(lapply(seq_len(ncol(X_val)), function(j) {
    feat <- colnames(X_val)[j]

    # Herhaal permutatie n_rep keer en neem gemiddelde (stabielere schatting)
    reps <- vapply(seq_len(n_rep), function(r) {
      X_perm       <- X_val
      X_perm[, j]  <- sample(X_perm[, j])
      pred_perm    <- predict(model, X_perm)
      rmse_perm    <- sqrt(mean((y_val - pred_perm)^2))
      r2_perm      <- tryCatch(cor(y_val, pred_perm)^2, error = function(e) NA_real_)
      c(rmse_perm, r2_perm)
    }, numeric(2))

    data.table(
      Feature      = feat,
      delta_rmse   = mean(reps[1, ], na.rm = TRUE) - baseline_rmse,
      delta_r2     = baseline_r2 - mean(reps[2, ], na.rm = TRUE)
    )
  }))

  results[order(-delta_rmse)]
}

## Permutation importance per groep samenhangende voorspellers ----------------
# Bij gecorreleerde voorspellers onderschat de losse permutation importance het
# belang: schud je er één, dan haalt het model de informatie uit de andere.
# Daarom ook per groep: alle kolommen van een groep worden samen geschud (met
# dezelfde rijvolgorde, zodat de samenhang binnen de groep blijft). Groepen op
# basis van |Spearman rho| >= 0,5 tussen de voorspellers (WP1 + WP2).
predictor_groepen <- list(
  "Bodemsamenstelling oever (organische stof, CEC, klei)" = c("OS_perc_OR_25", "CEC_CO_mmol+/kg_OR_25", "Z_CLAY_SA_OR_25"),
  "Diepte (waterdiepte, taludhoek onder water)"           = c("max_wtd", "tldk_wtrwtr_perc"),
  "Fosfor/ijzer waterbodem (P-AL slib, Fe/P poriewater)"  = c("P-AL mg p2o5/100g_SB", "feP_PW"),
  "Baggeren (frequentie, moment)"                          = c("Baggerfrequentie_per_jaar", "Baggermoment_maand"),
  "Oeverstabiliteit (onderholling, afscheurende oever)"   = c("holleoever", "afscheur_opp"),
  "Oevervorm (taludhoek oever, oeverbreedte)"             = c("tldk_oevrwtr_perc", "oevbte")
)

#' Permutation importance per groep voorspellers
#'
#' @param model Getraind xgboost-model.
#' @param X_val Matrix met de voorspellers van de validatieset.
#' @param y_val Waargenomen waarden van de validatieset.
#' @param groepen Benoemde lijst met per groep de kolomnamen.
#' @param n_rep Aantal herhalingen van de permutatie.
#' @return data.table per groep met de gebruikte kolommen, delta_rmse en delta_r2.
#'   Groepen met minder dan twee kolommen in X_val vallen af. De toestand van
#'   de toevalsgenerator wordt na afloop hersteld, zodat de rest van het script
#'   niet verandert.
calculate_group_permutation_importance <- function(model, X_val, y_val, groepen, n_rep = 5) {
  oude_seed <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(oude_seed)) assign(".Random.seed", oude_seed, envir = globalenv()), add = TRUE)
  set.seed(2026)
  baseline_pred <- predict(model, X_val)
  baseline_rmse <- sqrt(mean((y_val - baseline_pred)^2))
  baseline_r2   <- cor(y_val, baseline_pred)^2
  rbindlist(lapply(names(groepen), function(g) {
    kol <- intersect(groepen[[g]], colnames(X_val))
    if (length(kol) < 2) return(NULL)
    reps <- vapply(seq_len(n_rep), function(r) {
      X_perm <- X_val
      X_perm[, kol] <- X_perm[sample(nrow(X_perm)), kol, drop = FALSE]
      pred_perm <- predict(model, X_perm)
      c(sqrt(mean((y_val - pred_perm)^2)), tryCatch(cor(y_val, pred_perm)^2, error = function(e) NA_real_))
    }, numeric(2))
    data.table(
      groep = g, kolommen = paste(kol, collapse = ", "), n_kolommen = length(kol),
      delta_rmse = mean(reps[1, ], na.rm = TRUE) - baseline_rmse,
      delta_r2   = baseline_r2 - mean(reps[2, ], na.rm = TRUE)
    )
  }))
}

# Loop over alle getrainde modellen
perm_importance_all <- list()
perm_group_importance_all <- list()

for (target in names(xgb_models)) {
  if (!target %in% colnames(abio_proj)) next
  cat("Permutation importance voor:", target, "\n")

  # Bouw validatieset opnieuw op (zelfde seed als in create_xgb_model)
  model_vars <- c("SlootID", target, cols_corr)
  model_vars <- model_vars[model_vars %in% colnames(abio_proj)]
  model_data <- copy(abio_proj[complete.cases(abio_proj[, ..model_vars]), ..model_vars])

  factor_cols <- unique(c(
    names(model_data)[sapply(model_data, is.character)],
    names(model_data)[sapply(model_data, is.factor)]
  ))
  if (length(factor_cols) > 0) {
    model_data[, (factor_cols) := lapply(.SD, as.factor), .SDcols = factor_cols]
    model_data[, (factor_cols) := lapply(.SD, as.numeric), .SDcols = factor_cols]
  }

  predictors_clean <- colnames(model_data)[!colnames(model_data) %in% c("SlootID", target)]

  set.seed(123)
  n         <- nrow(model_data)
  idx       <- sample(n)
  train_end <- floor(0.6 * n)
  val_end   <- floor(0.8 * n)
  val_idx   <- idx[(train_end + 1):val_end]

  X_val <- as.matrix(model_data[val_idx, ..predictors_clean])
  y_val <- model_data[val_idx, get(target)]

  pi_dt <- calculate_permutation_importance(xgb_models[[target]], X_val, y_val)
  pi_dt[, Nederlandse_naam := nederlandse_namen[Feature]]
  pi_dt[is.na(Nederlandse_naam), Nederlandse_naam := Feature]
  pi_dt[, target_var := target]

  perm_importance_all[[target]] <- pi_dt

  # per groep, met ter vergelijking de som van de losse waarden
  gp_dt <- calculate_group_permutation_importance(xgb_models[[target]], X_val, y_val, predictor_groepen)
  if (nrow(gp_dt) > 0) {
    gp_dt[, som_los_delta_r2 := vapply(strsplit(kolommen, ", "), function(k) sum(pi_dt[Feature %in% k, delta_r2]), numeric(1))]
    gp_dt[, target_var := target]
    perm_group_importance_all[[target]] <- gp_dt
  }
}

all_perm_importance <- rbindlist(perm_importance_all)
all_perm_group_importance <- rbindlist(perm_group_importance_all)
print(all_perm_group_importance[, .(target_var, groep, delta_r2, som_los_delta_r2)])
# Combine and visualize feature importance
all_importance <- rbindlist(feature_importance_all)
# Add Dutch target names and performance metrics to importance data
all_importance[, target_dutch := target_names_dutch[target_var]]
# Merge with performance summary to get RMSE and R² values
all_importance <- merge(all_importance, performance_summary[, .(target, rmse_test, r2_test)], 
                       by.x = "target_var", by.y = "target", all.x = TRUE)


# Voeg rmse_unit direct toe zodat deze altijd beschikbaar is na aanmaken all_importance
rmse_units <- c(
  "waterzone_1_subm_tot_perc"       = "%",
  "n_soorten_oev_zone2"             = "soorten",
  "n_soorten_sub_zone1"             = "soorten",
  "draagkracht_oever"               = "MPa",
  "slib_redox_pH7"                  = "mV",
  "max_slib"                        = "m",
  "oeverindex"                      = "-",
  "Soortensamenstelling Helofyten"  = "-",
  "Soortensamenstelling Hydrofyten" = "-"
)
all_importance[, rmse_unit := rmse_units[target_var]]

## VIP plots -------------------------------------------------------
# Bereken RMSE percentage PER TARGET en sla direct op in all_importance
for(target in unique(all_importance$target_var)) {
  if(target %in% colnames(abio_proj)) {
    predictors <- cols_corr[!cols_corr %in% target & cols_corr %in% colnames(abio_proj)]
    
    if(length(predictors) > 0) {
      rmse_pct <- calculate_rmse_percentage(abio_proj, target, predictors)
      
      # Sla DIRECT op in all_importance voor deze specifieke target
      all_importance[target_var == target, rmse_pct_target := rmse_pct]
      
      cat("Target:", target, "- RMSE als % van gemiddelde:", rmse_pct, "%\n")
    }
  }
}
# Check of het werkt
print("RMSE percentages per target in all_importance:")
for(target in unique(all_importance$target_var)) {
  target_data <- all_importance[target_var == target]
  cat(target, ":", unique(target_data$rmse_pct_target), "%\n")
}
# Voeg ontbrekende kolommen toe als ze niet bestaan
target_names_dutch_multiline <- c(
  "Soortensamenstelling Hydrofyten" = "Soortensamenstelling\nHydrofyten",
  "Soortensamenstelling Helofyten" = "Soortensamenstelling\nHelofyten",
  "oeverindex" = "Oeverindex",
  "waterzone_1_subm_tot_perc" = "Bedekking\nondergedoken\nplanten (%)",
  "n_soorten_oev_zone2" = "Aantal\noeversoorten",
  "n_soorten_sub_zone1" = "Aantal\nwaterplantensoorten",
  "draagkracht_oever" = "Draagkracht\noever (MPa)",
  "slib_redox_pH7" = "Redox slib\nbij pH7 (mV)",
  "P-AL mg p2o5/100g_SB" ="P-AL slib (mg P2O5/100g)",
  "max_slib" = "Slibdikte (m)"
)
all_importance[, target_dutch_multiline := target_names_dutch_multiline[target_var]]
if(!"correlation_direction" %in% colnames(all_importance)) {
  all_importance[, correlation_direction := mapply(
    function(target_var, predictor_var) {
      tryCatch({
        if(!target_var %in% colnames(abio_proj) || !predictor_var %in% colnames(abio_proj)) {
          return(NA_character_)
        }
        
        target_col <- abio_proj[[target_var]]
        pred_col <- abio_proj[[predictor_var]]
        
        if(is.numeric(target_col) && is.numeric(pred_col)) {
          corr <- cor(target_col, pred_col, use = "complete.obs")
          ifelse(corr > 0, "+", "-")
        } else {
          NA_character_
        }
      }, error = function(e) NA_character_)
    },
    target_var = target_var, 
    predictor_var = Feature,
    USE.NAMES = FALSE
  )]
}

# Definieer Okabe-Ito kleuren voor elke target
targets_present <- unique(na.omit(all_importance$target_var))
okabe_ito_base <- c(
  "#E69F00", "#56B4E9", "#009E73", "#F0E442",
  "#0072B2", "#D55E00", "#CC79A7", "#999999", "#000000"
)
okabe_ito_colors <- setNames(
  rep(okabe_ito_base, length.out = length(targets_present)),
  targets_present
)

# Maak plot titels met kleinere R² en RMSE tekst
all_importance[, plot_title_clean := paste0(target_dutch_multiline, 
                                            "\nR²: ", round(r2_test * 100, 1), "% | RMSE: ", round(rmse_test, 3), " ", rmse_unit)]

## Gecombineerde XGBoost-VIP (Gain + permutation) analoog aan de RF-versie
## (all_rf_importance/fig-vip-rf hierboven): per doelvariabele top-10 op
## Gain en top-10 op permutation (delta_r2) naast elkaar, met
## correlatierichting, zodat beide rapportfiguren dezelfde opzet hebben.
xgb_gain_top10 <- all_importance[
  , .(target_var, Feature, Nederlandse_naam, Importance = Gain, imp_type = "Gain")
][, .SD[order(-Importance)][1:min(.N, 10)], by = target_var]

all_perm_importance[, correlation_direction := mapply(
  function(target_var, predictor_var) {
    tryCatch({
      if (!target_var %in% colnames(abio_proj) || !predictor_var %in% colnames(abio_proj)) {
        return(NA_character_)
      }
      target_col <- abio_proj[[target_var]]
      pred_col   <- abio_proj[[predictor_var]]
      if (is.numeric(target_col) && is.numeric(pred_col)) {
        corr <- cor(target_col, pred_col, use = "complete.obs")
        ifelse(corr > 0, "+", "-")
      } else {
        NA_character_
      }
    }, error = function(e) NA_character_)
  },
  target_var    = target_var,
  predictor_var = Feature,
  USE.NAMES = FALSE
)]
xgb_perm_top10 <- all_perm_importance[
  , .(target_var, Feature, Nederlandse_naam, Importance = delta_r2, imp_type = "Permutation", correlation_direction)
][, .SD[order(-Importance)][1:min(.N, 10)], by = target_var]

all_xgb_importance <- rbind(
  xgb_gain_top10[, .(target_var, Feature, Nederlandse_naam, Importance, imp_type)],
  xgb_perm_top10[, .(target_var, Feature, Nederlandse_naam, Importance, imp_type)],
  fill = TRUE
)
all_xgb_importance <- merge(
  all_xgb_importance,
  unique(all_importance[, .(target_var, target_dutch = target_dutch_multiline, r2_test, rmse_test, rmse_unit)]),
  by = "target_var", all.x = TRUE
)
all_xgb_importance[, plot_title := paste0(
  target_dutch, "\nR²: ", round(r2_test * 100, 1), "% | RMSE: ", round(rmse_test, 3), " ", rmse_unit
)]
# correlation_direction voor de Gain-rijen (nog niet gezet) alsnog toevoegen
all_xgb_importance[imp_type == "Gain", correlation_direction := mapply(
  function(target_var, predictor_var) {
    tryCatch({
      if (!target_var %in% colnames(abio_proj) || !predictor_var %in% colnames(abio_proj)) {
        return(NA_character_)
      }
      target_col <- abio_proj[[target_var]]
      pred_col   <- abio_proj[[predictor_var]]
      if (is.numeric(target_col) && is.numeric(pred_col)) {
        corr <- cor(target_col, pred_col, use = "complete.obs")
        ifelse(corr > 0, "+", "-")
      } else {
        NA_character_
      }
    }, error = function(e) NA_character_)
  },
  target_var    = target_var,
  predictor_var = Feature,
  USE.NAMES = FALSE
)]

# VIP Plot met correlatierichting als kleur (Okabe-Ito), gesorteerd per facet op Gain
okabe_dir <- c("+" = "#0072B2", "-" = "#D55E00")

plot_data <- all_importance[!is.na(correlation_direction)][
  order(target_var, Gain)
][, facet_label := paste0(target_var, "__", Nederlandse_naam)
][, facet_label := factor(facet_label, levels = unique(facet_label))]

p_vip <- ggplot(plot_data, aes(
    x = facet_label,
    y = Gain,
    fill = correlation_direction
  )) +
  geom_col() +
  geom_text(
    aes(label = correlation_direction),
    hjust = -0.2,
    size = 3.5,
    fontface = "bold",
    color = "grey20"
  ) +
  facet_wrap(~plot_title_clean, scales = "free", ncol = 3) +
  scale_x_discrete(labels = function(x) sub(".*__", "", x)) +
  coord_flip() +
  scale_fill_manual(
    values = okabe_dir,
    labels = c("+" = "Positief verband", "-" = "Negatief verband"),
    name = "Correlatierichting"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(
    title = "Belangrijkste verklarende variabelen wensbeelden (XGBoost)",
    subtitle = "Variable Importance (Gain) met correlatierichting op basis van Pearson correlatie",
    x = NULL,
    y = "Informatiewinst (Gain)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.y = element_text(size = 9),
    axis.text.x = element_text(size = 8),
    axis.title.x = element_text(size = 10, face = "bold", margin = margin(t = 6)),
    strip.text = element_text(size = 8.5, lineheight = 1.1, face = "bold"),
    strip.background = element_rect(fill = "grey95", colour = "grey70", linewidth = 0.6),
    panel.border = element_rect(colour = "grey80", fill = NA, linewidth = 0.5),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 10),
    plot.title = element_text(size = 13, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 9.5, hjust = 0.5, color = "grey40"),
    plot.margin = margin(10, 15, 10, 10)
  )

print(p_vip)
ggsave(file = 'output/AlleGebieden/Tussenrapportage/XGBoost_feature_importance_okabe_clean.png', 
       plot = p_vip,
       width = 35, height = 30, units = 'cm', dpi = 800)

## VIP vergelijkingsplot: Gain vs Permutation importance ---------------------

# Top-10 per methode, daarna union zodat features uit beide lijsten zichtbaar zijn
perm_top10 <- all_perm_importance[
  , .SD[order(-delta_rmse)][1:min(.N, 10)], by = target_var
][, .(target_var, Feature, Nederlandse_naam, delta_rmse)]

gain_top10 <- all_importance[
  , .SD[order(-Gain)][1:min(.N, 10)], by = target_var
][, .(target_var, Feature, Nederlandse_naam, Gain)]

# Volle union van features per target
all_features <- unique(rbind(
  perm_top10[, .(target_var, Feature, Nederlandse_naam)],
  gain_top10[, .(target_var, Feature, Nederlandse_naam)]
))

# Koppel beide scores; ontbrekend = 0 (feature staat niet in die top-10)
all_features <- merge(all_features, perm_top10[, .(target_var, Feature, delta_rmse)],
                      by = c("target_var", "Feature"), all.x = TRUE)
all_features <- merge(all_features, gain_top10[, .(target_var, Feature, Gain)],
                      by = c("target_var", "Feature"), all.x = TRUE)
all_features[is.na(delta_rmse), delta_rmse := 0]
all_features[is.na(Gain),       Gain       := 0]

# Normaliseer binnen target naar 0-1
all_features[, delta_rmse_norm := delta_rmse / max(delta_rmse, na.rm = TRUE), by = target_var]
all_features[, gain_norm       := Gain       / max(Gain,       na.rm = TRUE), by = target_var]

# Plottitels koppelen
all_features[, target_dutch := target_names_dutch[target_var]]
all_features <- merge(
  all_features,
  # Testset-R²/RMSE i.p.v. validatieset: de validatieset is uitsluitend
  # gebruikt voor early stopping (impliciete hyperparameter-tuning van
  # nrounds), niet als onafhankelijke prestatiemaat. De testset-score is
  # de vergelijkbare, in het rapport gangbare generalisatiemaat (zie ook
  # tbl-performance/fig-model-compare).
  performance_summary[, .(target, rmse_test, r2_test)],
  by.x = "target_var", by.y = "target", all.x = TRUE
)
all_features[, rmse_unit := rmse_units[target_var]]
all_features[, plot_title := paste0(
  target_dutch, "\nR²(test): ", round(r2_test * 100, 1),
  "% | RMSE(test): ", round(rmse_test, 3), " ", rmse_unit
)]

# Correlatierichting (Pearson) per target/feature-combinatie, voor het +/-
# label in de vergelijkingsplot hieronder.
all_features[, correlation_direction := mapply(
  function(tgt, feat) {
    tryCatch({
      if (!tgt %in% colnames(abio_proj) || !feat %in% colnames(abio_proj)) return(NA_character_)
      corr <- cor(as.numeric(abio_proj[[tgt]]), as.numeric(abio_proj[[feat]]), use = "complete.obs")
      ifelse(corr > 0, "+", "-")
    }, error = function(e) NA_character_)
  },
  tgt  = target_var,
  feat = Feature,
  USE.NAMES = FALSE
)]

# Sorteer op gemiddeld belang over beide methoden
all_features[, mean_belang := (delta_rmse_norm + gain_norm) / 2]

plot_vip_compare <- melt(
  all_features[, .(Feature, Nederlandse_naam, plot_title, gain_norm, delta_rmse_norm, correlation_direction)],
  id.vars       = c("Feature", "Nederlandse_naam", "plot_title", "correlation_direction"),
  variable.name = "methode",
  value.name    = "belang_norm"
)[, methode := fifelse(methode == "gain_norm", "XGBoost Gain", "Permutation (ΔRMSE)")]

# Sorteer features binnen elk facet op gemiddeld belang
feat_order <- all_features[order(plot_title, mean_belang),
                            paste0(plot_title, "__", Nederlandse_naam)]
plot_vip_compare[, feat_label := factor(
  paste0(plot_title, "__", Nederlandse_naam),
  levels = unique(feat_order)
)]

p_vip_compare <- ggplot(plot_vip_compare, aes(
    x    = feat_label,
    y    = belang_norm,
    fill = methode
  )) +
  geom_col(position = "dodge") +
  geom_text(
    aes(label = correlation_direction),
    position = position_dodge(width = 0.9),
    hjust = -0.2, size = 3, fontface = "bold", color = "grey20"
  ) +
  facet_wrap(~ plot_title, scales = "free_y", ncol = 3) +
  scale_x_discrete(labels = function(x) sub(".*__", "", x)) +
  coord_flip() +
  scale_fill_manual(
    values = c("XGBoost Gain" = "#0072B2", "Permutation (ΔRMSE)" = "#E69F00"),
    name   = "Methode"
  ) +
  scale_y_continuous(labels = scales::label_percent(), expand = expansion(mult = c(0, 0.15))) +
  labs(
    title    = "VIP vergelijking: XGBoost Gain vs. Permutation Importance",
    subtitle = "Genormaliseerd binnen target (1 = hoogste belang). Permutation op validatieset. 0% = niet in top-10 van die methode. + / - geeft de correlatierichting met de doelvariabele weer.",
    x        = NULL,
    y        = "Relatief belang (genormaliseerd)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text         = element_text(size = 8, face = "bold", lineheight = 1.1),
    strip.background   = element_rect(fill = "grey95", colour = "grey70", linewidth = 0.6),
    panel.border       = element_rect(colour = "grey80", fill = NA, linewidth = 0.5),
    panel.grid.major.y = element_blank(),
    axis.text.y        = element_text(size = 8),
    legend.position    = "bottom",
    plot.title         = element_text(size = 13, face = "bold", hjust = 0.5),
    plot.subtitle      = element_text(size = 9.5, hjust = 0.5, color = "grey40")
  )

print(p_vip_compare)
ggsave(
  "output/AlleGebieden/Tussenrapportage/VIP_gain_vs_permutation.png",
  plot = p_vip_compare,
  width = 35, height = 30, units = "cm", dpi = 300
)

## Instelling: ALE-plots (berekenen/printen/opslaan) aan- of uitzetten --------
# ALE-berekeningen (Accumulated Local Effects) zijn rekenintensief (herhaalde
# predict()-aanroepen per feature per target). Zet RUN_ALE_PLOTS op FALSE om
# deze sectie over te slaan (functies blijven wel gedefinieerd, alleen de
# uitvoering/opslag/print van de plots wordt overgeslagen).
RUN_ALE_PLOTS <- TRUE

## Manual ALE calculation function (without ALEPlot package) ------------------
calculate_ale_manual <- function(model, X_data, feature_idx, K = 50) {
  feature_values <- suppressWarnings(as.numeric(X_data[, feature_idx]))
  feature_name <- colnames(X_data)[feature_idx]

  ok <- is.finite(feature_values)
  feature_values_ok <- feature_values[ok]

  if (length(feature_values_ok) < 2L || length(unique(feature_values_ok)) < 2L) {
    return(list(x_values = numeric(0), ale_effects = numeric(0), feature_name = feature_name))
  }

  quantiles <- unique(as.numeric(
    quantile(feature_values_ok, probs = seq(0, 1, length.out = K + 1), na.rm = TRUE, names = FALSE)
  ))

  if (length(quantiles) < 2L) {
    return(list(x_values = numeric(0), ale_effects = numeric(0), feature_name = feature_name))
  }

  ale_values <- rep(NA_real_, length(quantiles) - 1L)
  x_values <- rep(NA_real_, length(quantiles) - 1L)

  for (i in seq_len(length(quantiles) - 1L)) {
    in_interval <- ok & feature_values >= quantiles[i] & feature_values <= quantiles[i + 1]
    n_int <- sum(in_interval, na.rm = TRUE)

    if (n_int > 0L) {
      X_low <- X_data[in_interval, , drop = FALSE]
      X_high <- X_data[in_interval, , drop = FALSE]

      X_low[, feature_idx] <- quantiles[i]
      X_high[, feature_idx] <- quantiles[i + 1]

      pred_low <- predict(model, X_low)
      pred_high <- predict(model, X_high)

      ale_values[i] <- mean(pred_high - pred_low, na.rm = TRUE)
      x_values[i] <- (quantiles[i] + quantiles[i + 1]) / 2
    }
  }

  valid <- is.finite(ale_values) & is.finite(x_values)
  if (!any(valid)) {
    return(list(x_values = numeric(0), ale_effects = numeric(0), feature_name = feature_name))
  }

  ale_cumulative <- cumsum(ale_values[valid])
  ale_centered <- ale_cumulative - mean(ale_cumulative, na.rm = TRUE)

  list(
    x_values = x_values[valid],
    ale_effects = ale_centered,
    feature_name = feature_name
  )
}
# Function to create ALE plots without ALEPlot package
# r
rescale_to <- function(x, to_min, to_max) {
  xr <- range(x, na.rm = TRUE)
  if (!all(is.finite(xr)) || diff(xr) == 0) {
    return(rep((to_min + to_max) / 2, length(x)))
  }
  (x - xr[1]) / diff(xr) * (to_max - to_min) + to_min
}
create_ale_plots_manual <- function(model, X_data, y_data, target_name) {
  ale_plots <- list()
  available_features <- colnames(X_data)

  for (feature in available_features) {
    feature_idx <- which(colnames(X_data) == feature)

    ale_result <- calculate_ale_manual(model, X_data, feature_idx, K = 30)
    if (length(ale_result$x_values) == 0L) next
    ale_df <- data.frame(
      x = ale_result$x_values,
      ale_effect = ale_result$ale_effects
    )

    real_df <- data.frame(
      x = X_data[, feature_idx],
      y = y_data
    )
    real_df <- real_df[is.finite(real_df$x) & is.finite(real_df$y), ]

    # Schaal echte y-waarden naar ALE-range voor achtergrondweergave
    ale_rng <- range(ale_df$ale_effect, na.rm = TRUE)
    y_rng   <- range(real_df$y, na.rm = TRUE)
    real_df$y_bg <- rescale_to(real_df$y, ale_rng[1], ale_rng[2])

    # Inverse transformatie voor tweede y-as: ALE-eenheid -> echte y-eenheid
    # y_real = y_rng[1] + (y_bg - ale_rng[1]) / diff(ale_rng) * diff(y_rng)
    sec_trans <- if (diff(ale_rng) > 0) {
      scale_fac <- diff(y_rng) / diff(ale_rng)
      list(
        trans  = ~ y_rng[1] + (. - ale_rng[1]) * scale_fac,
        inv    = ~ ale_rng[1] + (. - y_rng[1]) / scale_fac
      )
    } else NULL

    feature_name_dutch <- nederlandse_namen[feature]
    if (is.na(feature_name_dutch)) feature_name_dutch <- feature

    target_name_dutch <- target_names_dutch[target_name]
    if (is.na(target_name_dutch)) target_name_dutch <- target_name

    effect_range <- max(ale_df$ale_effect, na.rm = TRUE) - min(ale_df$ale_effect, na.rm = TRUE)

    p <- ggplot() +
      geom_point(
        data = real_df,
        aes(x = x, y = y_bg),
        color = "grey70",
        alpha = 0.35,
        size = 1.2
      ) +
      geom_line(
        data = ale_df,
        aes(x = x, y = ale_effect),
        color = "#1f77b4",
        linewidth = 1
      ) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "red", alpha = 0.7) +
      labs(
        title    = feature_name_dutch,
        subtitle = paste0("Effect range: ", round(effect_range, 3)),
        x        = feature_name_dutch,
        y        = paste("ALE effect op", target_name_dutch)
      ) +
      theme_minimal()

    # Voeg tweede y-as toe met meetwaarden van de target
    if (!is.null(sec_trans)) {
      p <- p + scale_y_continuous(
        sec.axis = sec_axis(
          trans  = sec_trans$trans,
          name   = target_name_dutch,
          labels = scales::label_number(accuracy = 0.1)
        )
      ) +
        theme(
          axis.title.y.right = element_text(color = "grey50", size = 8),
          axis.text.y.right  = element_text(color = "grey50", size = 7)
        )
    }

    ale_plots[[feature]] <- p
  }

  ale_plots
}

if (RUN_ALE_PLOTS) {

# Create ALE plots for all models
all_ale_plots <- list()
# r
for (target in names(xgb_models)) {
  cat("Creating ALE plots for:", target, "\n")
  
  # target MOET in model_data blijven
  model_vars <- c("SlootID", target, cols_corr)
  model_vars <- model_vars[model_vars %in% colnames(abio_proj)]
  model_data <- copy(abio_proj[complete.cases(abio_proj[, ..model_vars]), ..model_vars])
  factor_cols_2 <- names(model_data)[sapply(model_data, is.factor)]
  factor_cols <- unique(c(factor_cols, factor_cols_2))
  model_data[, (factor_cols) := lapply(.SD, as.factor), .SDcols = factor_cols]
  model_data[, (factor_cols) := lapply(.SD, as.numeric), .SDcols = factor_cols]
  
  predictors_clean <- colnames(model_data)[!colnames(model_data) %in% c("SlootID", target)]
  X_data <- as.matrix(model_data[, ..predictors_clean])
  y_data <- model_data[[target]]

  if (length(y_data) == 0L || nrow(X_data) != length(y_data)) next
  
  ale_plots <- create_ale_plots_manual(xgb_models[[target]], X_data, y_data, target)
  all_ale_plots[[target]] <- ale_plots
}
## Kantelpunten detectie in ALE-curves ----------------------------------------
# Vroeg gedefinieerd zodat zowel create_combined_ale_plots() als de
# per-target top-5 loop hieronder deze functie kunnen gebruiken.
detect_tipping_points <- function(x, y, min_effect_range = 0.01, min_jump_pct = 0.15) {
  effect_range <- diff(range(y, na.rm = TRUE))

  # Sla hele curve over als totaal bereik te klein is
  if (effect_range < min_effect_range || length(x) < 4) return(NULL)

  dy <- diff(y)
  dx <- diff(x)

  # 1. Lokale extrema via tekenwissel in dy
  sign_ch <- which(diff(sign(dy)) != 0) + 1

  # Filter: alleen bewaren als de sprong rondom het punt >= min_jump_pct * effect_range
  min_jump_abs <- min_jump_pct * effect_range
  sign_ch_filtered <- sign_ch[vapply(sign_ch, function(i) {
    left  <- if (i > 1)           abs(dy[i - 1]) else 0
    right <- if (i <= length(dy)) abs(dy[i])     else 0
    max(left, right) >= min_jump_abs
  }, logical(1))]

  # 2. Steilste helling
  slopes       <- dy / dx
  steepest_idx <- which.max(abs(slopes)) + 1

  local_extrema <- if (length(sign_ch_filtered)) {
    data.frame(x = x[sign_ch_filtered], y = y[sign_ch_filtered], type = "Lokaal extremum")
  } else NULL

  list(
    local_extrema = local_extrema,
    steepest      = data.frame(x = x[steepest_idx], y = y[steepest_idx], type = "Steilste helling")
  )
}

# Gedeelde accumulator voor kantelpunten (gevuld door create_combined_ale_plots()
# en door de per-target top-5 loop verderop), gebruikt voor het CSV-overzicht.
tipping_records <- list()

## ALE plots combinatie: sturende variabelen op alle targets ------------------
# Functie om gecombineerde plots te maken met echte data + ALE effect + kantelpunten
create_combined_ale_plots <- function() {
  ale_variables <- cols_corr
  combined_plots <- list()

  for (var in ale_variables) {
    if (!var %in% colnames(abio_proj)) next

    plot_data_list <- list()
    ale_data_list <- list()

    for (tgt in names(xgb_models)) {
      if (!tgt %in% colnames(abio_proj)) next

      real_data <- abio_proj[
        !is.na(get(var)) & !is.na(get(tgt)),
        .(x = get(var), y = get(tgt), target = tgt)
      ]

      if (nrow(real_data) <= 10) next
      plot_data_list[[tgt]] <- real_data

      model_vars <- c("SlootID", tgt, cols_corr)
      model_vars <- model_vars[!model_vars %in% tgt & model_vars %in% colnames(abio_proj)]
      model_data <- copy(abio_proj[complete.cases(abio_proj[, ..model_vars]), ..model_vars])
      if (length(factor_cols) > 0) {
        model_data[, (factor_cols) := lapply(.SD, as.factor), .SDcols = factor_cols]
        model_data[, (factor_cols) := lapply(.SD, as.numeric), .SDcols = factor_cols]
      }

      predictors_clean <- colnames(model_data)[!colnames(model_data) %in% c("SlootID", tgt)]
      X_data <- as.matrix(model_data[, ..predictors_clean])
      if (!var %in% colnames(X_data)) next

      feature_idx <- which(colnames(X_data) == var)
      ale_result <- calculate_ale_manual(xgb_models[[tgt]], X_data, feature_idx, K = 30)

      ale_data_list[[tgt]] <- data.table(
        x = ale_result$x_values,
        ale_effect = ale_result$ale_effects,
        target = tgt
      )
    }

    if (length(plot_data_list) == 0 || length(ale_data_list) == 0) next

    all_real_data <- rbindlist(plot_data_list, fill = TRUE)
    all_ale_data  <- rbindlist(ale_data_list, fill = TRUE)

    all_real_data[, target_dutch := target_names_dutch[target]]
    all_ale_data[, target_dutch := target_names_dutch[target]]

    # stats per target voor schaling
    y_stats <- all_real_data[, .(
      y_min = min(y, na.rm = TRUE),
      y_max = max(y, na.rm = TRUE),
      y_median = median(y, na.rm = TRUE)
    ), by = target]

    ale_stats <- all_ale_data[, .(
      ale_min = min(ale_effect, na.rm = TRUE),
      ale_max = max(ale_effect, na.rm = TRUE)
    ), by = target]

    all_ale_data <- merge(all_ale_data, y_stats, by = "target", all.x = TRUE)
    all_ale_data <- merge(all_ale_data, ale_stats, by = "target", all.x = TRUE)

    all_ale_data[, scale_factor := fifelse(
      (ale_max - ale_min) > 0,
      (y_max - y_min) * 0.30 / (ale_max - ale_min),
      1
    )]

    all_ale_data[, ale_scaled := y_median + ale_effect * scale_factor]

    var_name_dutch <- nederlandse_namen[var]
    if (is.na(var_name_dutch)) var_name_dutch <- var

    # Maak per target een aparte plot met tweede y-as (ALE-eenheden)
    # zodat sec_axis de correcte inverse transformatie per facet kan tonen
    targets_in_data <- unique(all_ale_data$target)

    sub_plots <- lapply(targets_in_data, function(tgt) {

      ale_tgt  <- all_ale_data[target == tgt]
      real_tgt <- all_real_data[target == tgt]

      sf       <- ale_tgt$scale_factor[1]
      y_med    <- ale_tgt$y_median[1]
      tgt_nl   <- ale_tgt$target_dutch[1]

      ale_min_val <- min(ale_tgt$ale_effect, na.rm = TRUE)
      ale_max_val <- max(ale_tgt$ale_effect, na.rm = TRUE)

      x_min_pos <- ale_tgt$x[which.min(ale_tgt$ale_effect)]
      x_max_pos <- ale_tgt$x[which.max(ale_tgt$ale_effect)]
      y_min_pos <- ale_tgt$ale_scaled[which.min(ale_tgt$ale_effect)]
      y_max_pos <- ale_tgt$ale_scaled[which.max(ale_tgt$ale_effect)]

      # Kantelpunten detecteren op de ruwe (ongeschaalde) ALE-curve
      tp <- detect_tipping_points(ale_tgt$x, ale_tgt$ale_effect)

      # Sla kantelpunten op voor het overzichts-CSV
      if (!is.null(tp)) {
        tp_all <- rbind(
          if (!is.null(tp$local_extrema)) tp$local_extrema else NULL,
          tp$steepest
        )
        if (!is.null(tp_all) && nrow(tp_all) > 0) {
          tipping_records[[length(tipping_records) + 1]] <<- data.table(
            target     = tgt,
            target_nl  = tgt_nl,
            predictor  = var,
            pred_nl    = var_name_dutch,
            type       = tp_all$type,
            x_waarde   = round(tp_all$x, 4),
            ale_effect = round(tp_all$y, 4)
          )
        }
      }

      p <- ggplot() +
        geom_point(
          data = real_tgt,
          aes(x = x, y = y),
          color = "grey70", alpha = 0.35, size = 1.2
        ) +
        geom_hline(
          yintercept = y_med,
          linetype = "dashed", color = "red", alpha = 0.7, linewidth = 0.5
        ) +
        geom_line(
          data = ale_tgt,
          aes(x = x, y = ale_scaled),
          color = "black", linewidth = 1.1
        ) +
        geom_text(
          x = x_min_pos, y = y_min_pos,
          label = paste("Min:", round(ale_min_val, 3)),
          color = "blue", size = 2.8, fontface = "bold", vjust = -0.4
        ) +
        geom_text(
          x = x_max_pos, y = y_max_pos,
          label = paste("Max:", round(ale_max_val, 3)),
          color = "darkgreen", size = 2.8, fontface = "bold", vjust = 1.3
        ) +
        scale_y_continuous(
          name = tgt_nl,
          sec.axis = sec_axis(
            trans  = ~ (. - y_med) / sf,
            name   = "ALE effect",
            labels = scales::label_number(accuracy = 0.01)
          )
        ) +
        labs(
          title = tgt_nl,
          x     = NULL
        ) +
        theme_minimal(base_size = 10) +
        theme(
          plot.title         = element_text(size = 9, face = "bold", hjust = 0.5),
          axis.title.y.left  = element_text(size = 8, color = "grey30"),
          axis.title.y.right = element_text(size = 8, color = "#1f77b4", face = "italic"),
          axis.text.y.right  = element_text(size = 7, color = "#1f77b4"),
          panel.border       = element_rect(colour = "grey80", fill = NA, linewidth = 0.4),
          plot.margin        = margin(4, 6, 4, 6)
        )

      # Kantelpunten annoteren (steilste helling + lokale extrema), in
      # geschaalde as-eenheden zodat ze op de zwarte ALE-lijn vallen
      if (!is.null(tp)) {
        y_steepest_scaled <- y_med + tp$steepest$y * sf
        p <- p +
          geom_vline(
            xintercept = tp$steepest$x,
            linetype   = "dashed",
            color      = "#CC79A7",
            linewidth  = 0.6,
            alpha      = 0.9
          ) +
          annotate(
            "label",
            x      = tp$steepest$x,
            y      = Inf,
            label  = round(tp$steepest$x, 2),
            vjust  = 1.3,
            size   = 2.2,
            fontface = "bold",
            color  = "#CC79A7",
            fill   = "white",
            label.padding = unit(0.12, "lines")
          )

        if (!is.null(tp$local_extrema) && nrow(tp$local_extrema) > 0) {
          extrema_scaled <- tp$local_extrema
          extrema_scaled$y_scaled <- y_med + extrema_scaled$y * sf
          p <- p +
            geom_point(
              data  = extrema_scaled,
              aes(x = x, y = y_scaled),
              color = "red", size = 2, shape = 16, inherit.aes = FALSE
            ) +
            geom_label(
              data  = extrema_scaled,
              aes(x = x, y = y_scaled, label = round(x, 2)),
              vjust = -0.6, size = 2, color = "red", fill = "white",
              label.padding = unit(0.1, "lines"), inherit.aes = FALSE
            )
        }
      }

      p
    })

    n_tgts  <- length(sub_plots)
    n_cols  <- 3L
    n_rows  <- ceiling(n_tgts / n_cols)

    p <- wrap_plots(sub_plots, ncol = n_cols) +
      plot_annotation(
        title    = paste("Effect van", var_name_dutch, "op alle doelvariabelen"),
        subtitle = paste0(
          "Grijze punten = waarnemingen  |  Zwarte lijn = ALE (geschaald naar linkeras)  |",
          "  Rode lijn = mediaan (ALE=0)  |  Rechteras = ALE effect\n",
          "Roze stippellijn = steilste helling  |  Rode stippen = lokale extrema (kantelpunten)"
        ),
        theme = theme(
          plot.title    = element_text(size = 13, face = "bold", hjust = 0.5),
          plot.subtitle = element_text(size = 9, hjust = 0.5, color = "grey40")
        )
      ) &
      labs(x = var_name_dutch)

    combined_plots[[var]] <- p
  }

  combined_plots
}
cat("Creating combined ALE + data plots...\n")
combined_ale_plots <- create_combined_ale_plots()
# Display en save de plots
for(var in names(combined_ale_plots)) {
  var_name_dutch <- nederlandse_namen[var]
  if(is.na(var_name_dutch)) var_name_dutch <- var
  
  cat("\n=== Combined Plot:", var_name_dutch, "===\n")
  print(combined_ale_plots[[var]])
  
  # Save plot
  ggsave(
    filename = paste0('output/AlleGebieden/Tussenrapportage/Combined_ALE_', gsub("[^A-Za-z0-9]", "_", var), '.png'),
    plot = combined_ale_plots[[var]],
    width = 40, height = 25, units = 'cm', dpi = 300
  )
}
cat("\nAlle gecombineerde ALE plots zijn voltooid en opgeslagen!\n")

## Loop over alle targets: ALE plots met kantelpunten (top-5 per target) -----
# detect_tipping_points() is hierboven al gedefinieerd (voor create_combined_ale_plots());
# tipping_records is ook al hierboven geïnitialiseerd zodat records van beide
# bronnen (combined_ale_plots + deze per-target loop) samen in het CSV-overzicht komen.

for (tgt in names(all_ale_plots)) {

  top_feats <- all_importance[target_var == tgt][order(-Gain)][1:min(.N, 5), Feature]
  top_feats <- top_feats[top_feats %in% names(all_ale_plots[[tgt]])]
  if (length(top_feats) == 0) next

  plots_tgt <- lapply(top_feats, function(feat) {

    # Haal ALE x/y op uit de bestaande ggplot-objecten (layer 2 = geom_line)
    ale_df <- layer_data(all_ale_plots[[tgt]][[feat]], 2)[, c("x", "y")]
    names(ale_df) <- c("x", "ale_effect")

    tp <- detect_tipping_points(ale_df$x, ale_df$ale_effect)

    # Sla op voor overzichtstabel
    if (!is.null(tp)) {
      tp_all <- rbind(
        if (!is.null(tp$local_extrema)) tp$local_extrema else NULL,
        tp$steepest
      )
      if (!is.null(tp_all) && nrow(tp_all) > 0) {
        tipping_records[[length(tipping_records) + 1]] <<- data.table(
          target     = tgt,
          target_nl  = target_names_dutch[tgt],
          predictor  = feat,
          pred_nl    = nederlandse_namen[feat],
          type       = tp_all$type,
          x_waarde   = round(tp_all$x, 4),
          ale_effect = round(tp_all$y, 4)
        )
      }
    }

    dutch_name <- all_importance[target_var == tgt & Feature == feat, Nederlandse_naam][1]
    gain_val   <- all_importance[target_var == tgt & Feature == feat, round(Gain, 3)][1]

    # Basisplot overnemen
    p <- all_ale_plots[[tgt]][[feat]] +
      labs(
        title    = paste0(dutch_name, "\n(Gain: ", gain_val, ")"),
        subtitle = NULL,
        x        = NULL,
        y        = "ALE effect"
      ) +
      theme_minimal(base_size = 9) +
      theme(
        plot.title   = element_text(size = 8, face = "bold", hjust = 0.5),
        axis.text    = element_text(size = 7),
        axis.title.y = element_text(size = 7.5),
        panel.border = element_rect(colour = "grey80", fill = NA, linewidth = 0.4),
        plot.margin  = margin(4, 8, 4, 8)
      )

    # Voeg annotaties toe als detect_tipping_points iets retourneert
    if (!is.null(tp)) {

      # Verticale lijn alleen voor steilste helling
      p <- p +
        geom_vline(
          xintercept = tp$steepest$x,
          linetype   = "dashed",
          color      = "#CC79A7",
          linewidth  = 0.7,
          alpha      = 0.9
        ) +
        annotate(
          "label",
          x      = tp$steepest$x,
          y      = Inf,
          label  = round(tp$steepest$x, 2),
          vjust  = 1.3,
          size   = 2.5,
          fontface = "bold",
          color  = "#CC79A7",
          fill   = "white",
          label.padding = unit(0.15, "lines")
        )

      # Rode stippen op de ALE-lijn voor lokale extrema
      if (!is.null(tp$local_extrema) && nrow(tp$local_extrema) > 0) {
        p <- p +
          geom_point(
            data  = tp$local_extrema,
            aes(x = x, y = y),
            color = "red",
            size  = 2.5,
            shape = 16
          ) +
          geom_label(
            data  = tp$local_extrema,
            aes(x = x, y = y, label = round(x, 2)),
            vjust = -0.6,
            size  = 2.2,
            color = "red",
            fill  = "white",
            label.padding = unit(0.12, "lines")
          )
      }
    }

    p
  })

  title_str <- all_importance[target_var == tgt, target_dutch[1]]
  perf_str  <- all_importance[target_var == tgt,
    paste0("R²: ", round(r2_test[1] * 100, 1), "%  |  RMSE: ",
           round(rmse_test[1], 3), " ", rmse_unit[1])]

  panel <- wrap_plots(plots_tgt, nrow = 1) +
    plot_annotation(
      title    = paste0("ALE + Kantelpunten — ", title_str),
      subtitle = perf_str,
      theme    = theme(
        plot.title    = element_text(size = 11, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 9, color = "grey40", hjust = 0.5)
      )
    )

  outfile <- paste0(workspace, "output/AlleGebieden/Tussenrapportage/ALE_tipping_", tgt, ".png")
  print(panel)
  ggsave(outfile, panel, width = 35, height = 12, units = "cm", dpi = 200)
  cat("Opgeslagen:", outfile, "\n")
}

## Overzichtstabel alle kantelpunten ------------------------------------------
tipping_points_summary <- rbindlist(tipping_records, fill = TRUE)
print(tipping_points_summary)
write.csv(
  tipping_points_summary,
  file = paste0(workspace, "output/AlleGebieden/Tussenrapportage/ALE_tipping_points_summary.csv"),
  row.names = FALSE
)

} # einde if (RUN_ALE_PLOTS)

## Functie voor XGBoost model diagnostiek en validatie ------------------------
# Diagnostiek op de validatie- en testset (out-of-sample): de voorspellingen
# komen uit create_xgb_model() (zelfde splitsing en inclusiefilter als het
# model), trainingsdata telt niet mee. NB: de validatieset is gebruikt voor
# early stopping en is dus niet volledig onafhankelijk.
create_xgb_diagnostics <- function(xgb_predictions, target_vars, target_names_dutch,
                                   sets = c("val", "test")) {

  library(ggplot2)
  library(data.table)
  library(patchwork)

  diagnostic_plots <- list()

  for(target in target_vars) {
    if(target %in% names(xgb_predictions)) {

      cat("Creating diagnostics for:", target, "\n")

      pred_dt <- xgb_predictions[[target]][set %in% sets]
      y_actual <- pred_dt$actual
      y_pred   <- pred_dt$predicted

      # Calculate residuals
      residuals <- y_actual - y_pred

      # Create diagnostics data
      diag_data <- data.table(
        SlootID = pred_dt$SlootID,
        set = pred_dt$set,
        actual = y_actual,
        predicted = y_pred,
        residuals = residuals,
        standardized_residuals = residuals / sd(residuals, na.rm = TRUE)
      )
      
      # Calculate statistics
      rmse <- sqrt(mean(residuals^2, na.rm = TRUE))
      mae <- mean(abs(residuals), na.rm = TRUE)
      r2 <- cor(y_actual, y_pred, use = "complete.obs")^2
      skewness <- (mean(residuals^3, na.rm = TRUE)) / (sd(residuals, na.rm = TRUE)^3)
      
      # Uitschieter-diagnostiek: gemiddeld residu (actual - predicted) van de
      # 3 hoogste resp. 3 laagste gemeten waarden. Positief bij "hoog" betekent
      # dat het model de hoogste gemeten waarden onderschat (voorspelling < gemeten);
      # negatief bij "laag" betekent dat het model de laagste waarden overschat.
      n_extreme <- min(3, nrow(diag_data))
      idx_hoog  <- order(-diag_data$actual)[seq_len(n_extreme)]
      idx_laag  <- order(diag_data$actual)[seq_len(n_extreme)]
      bias_hoog <- mean(diag_data$residuals[idx_hoog], na.rm = TRUE)
      bias_laag <- mean(diag_data$residuals[idx_laag], na.rm = TRUE)
      
      target_dutch <- target_names_dutch[target]
      
      # 1. Scatter plot
      p1 <- ggplot(diag_data, aes(x = actual, y = predicted)) +
        geom_point(alpha = 0.6, size = 2.5, color = "#0072B2") +
        geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "red", linewidth = 1) +
        labs(
          title = paste0("Gemeten vs Voorspeld: ", target_dutch),
          subtitle = paste0("RMSE: ", round(rmse, 2), " | MAE: ", round(mae, 2), " | R²: ", round(r2, 3)),
          x = paste("Gemeten", target_dutch),
          y = paste("Voorspeld", target_dutch)
        ) +
        theme_minimal() +
        theme(
          plot.title = element_text(size = 12, face = "bold"),
          plot.subtitle = element_text(size = 10),
          panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.8)
        )
      
      # 2. Residuals vs Fitted
      p2 <- ggplot(diag_data, aes(x = predicted, y = residuals)) +
        geom_point(alpha = 0.6, size = 2.5, color = "#009E73") +
        geom_hline(yintercept = 0, linetype = "dashed", color = "red", linewidth = 1) +
        geom_hline(yintercept = c(-2*sd(residuals, na.rm = TRUE), 2*sd(residuals, na.rm = TRUE)), 
                   linetype = "dotted", color = "orange", linewidth = 0.8) +
        labs(
          title = "Residuals vs Fitted Values",
          x = "Voorspelde waarden",
          y = "Residuals"
        ) +
        theme_minimal() +
        theme(
          plot.title = element_text(size = 12, face = "bold"),
          panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.8)
        )
      
      # 3. Histogram
      p3 <- ggplot(diag_data, aes(x = residuals)) +
        geom_histogram(aes(y = after_stat(density)), bins = 15, 
                       fill = "#E69F00", alpha = 0.7, color = "black", linewidth = 0.5) +
        stat_function(fun = dnorm, 
                      args = list(mean = mean(diag_data$residuals, na.rm = TRUE), 
                                 sd = sd(diag_data$residuals, na.rm = TRUE)),
                      color = "red", linewidth = 1.2, linetype = "dashed") +
        labs(
          title = "Verdeling van Residuals",
          subtitle = paste0("Skewness: ", round(skewness, 3)),
          x = "Residuals",
          y = "Density"
        ) +
        theme_minimal() +
        theme(
          plot.title = element_text(size = 12, face = "bold"),
          plot.subtitle = element_text(size = 10),
          panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.8)
        )
      
      # 4. Q-Q plot
      p4 <- ggplot(diag_data, aes(sample = standardized_residuals)) +
        stat_qq(color = "#56B4E9", size = 2.5, alpha = 0.7) +
        stat_qq_line(color = "red", linewidth = 1, linetype = "dashed") +
        labs(
          title = "Q-Q Plot (Normaalverdeling Check)",
          x = "Theoretische Quantiles",
          y = "Sample Quantiles"
        ) +
        theme_minimal() +
        theme(
          plot.title = element_text(size = 12, face = "bold"),
          panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.8)
        )
      
      # 5. Density plot
      p5 <- ggplot(diag_data, aes(x = residuals)) +
        geom_density(fill = "#D55E00", alpha = 0.6, color = "black", linewidth = 1) +
        stat_function(fun = dnorm,
                      args = list(mean = mean(diag_data$residuals, na.rm = TRUE),
                                 sd = sd(diag_data$residuals, na.rm = TRUE)),
                      color = "blue", linewidth = 1.2, linetype = "dashed") +
        labs(
          title = "Dichtheidsverdeling Residuals",
          x = "Residuals",
          y = "Density"
        ) +
        theme_minimal() +
        theme(
          plot.title = element_text(size = 12, face = "bold"),
          panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.8)
        )
      
      # Combine plots
      diagnostic_plots[[target]] <- list(
        scatter = p1,
        residuals_fitted = p2,
        histogram = p3,
        qq_plot = p4,
        density = p5,
        residuen = diag_data[, target_var := target],
        statistics = data.table(
          Target = target_dutch,
          target_var = target,
          RMSE = rmse,
          MAE = mae,
          R2 = r2,
          Skewness = skewness,
          `Bias hoogste 3 (gemeten - voorspeld)` = bias_hoog,
          `Bias laagste 3 (gemeten - voorspeld)`  = bias_laag,
          N = nrow(diag_data)
        )
      )
    }
  }
  
  return(diagnostic_plots)
}

# Maak diagnostics voor alle targets
xgb_diagnostics <- create_xgb_diagnostics(xgb_predictions, target_vars, target_names_dutch)

# Display en save de diagnostische plots
for(target in names(xgb_diagnostics)) {
  
  cat("\n=== Diagnostics voor", target_names_dutch[target], "===\n")
  
  # Print statistics
  print(xgb_diagnostics[[target]]$statistics)
  
  # Maak combined plot met patchwork
  combined_diag <- (xgb_diagnostics[[target]]$scatter + xgb_diagnostics[[target]]$residuals_fitted) /
                   (xgb_diagnostics[[target]]$histogram + xgb_diagnostics[[target]]$qq_plot) /
                   (xgb_diagnostics[[target]]$density)
  
  print(combined_diag)
  
  # Save
  ggsave(
    filename = paste0('output/AlleGebieden/Tussenrapportage/XGBoost_diagnostics_', 
                     gsub("[^A-Za-z0-9]", "_", target), '.png'),
    plot = combined_diag,
    width = 40, height = 45, units = 'cm', dpi = 300
  )
}

# Samenvatting statistieken
diagnostics_summary <- rbindlist(lapply(xgb_diagnostics, function(x) x$statistics))
# residuen per sloot (validatie + test) voor alle doelvariabelen, t.b.v. rapporttekst
xgb_diag_residuals <- rbindlist(lapply(xgb_diagnostics, function(x) x$residuen))
print("=== Samenvattende Diagnostische Statistieken ===")
print(diagnostics_summary)

# Combined 4-panel diagnostiekplot (scatter, residuals vs fitted, histogram,
# Q-Q plot) voor het uitgelichte doelmodel in het rapport: P-AL slib, het
# best presterende XGBoost-model op de testset. Dit dient als didactisch
# anker; voor de overige doelvariabelen wordt in het rapport alleen
# diagnostics_summary (tabel) gebruikt om herhaling van 10x 5 plots te voorkomen.
xgb_diag_best_target <- "P-AL mg p2o5/100g_SB"
if (xgb_diag_best_target %in% names(xgb_diagnostics)) {
  best_diag <- xgb_diagnostics[[xgb_diag_best_target]]
  xgb_diag_best_plot <- (best_diag$scatter + best_diag$residuals_fitted) /
                        (best_diag$histogram + best_diag$qq_plot)
} else {
  xgb_diag_best_plot <- NULL
  cat("Let op: doelvariabele voor xgb_diag_best_plot niet gevonden in xgb_diagnostics:",
      xgb_diag_best_target, "\n")
}

## Kantelpunten van de belangrijkste voorspellers voor de meest betrouwbare
## modellen: gecombineerde ALE-figuur + betrouwbaarheidstabel voor het
## rapport (sectie "Belangrijkste kantelpunten", na de VIP-figuur). ----------
# Selectie: de zes doelvariabelen die het meest betrouwbaar worden voorspeld
# (hoogste testset-R², zie tbl-performance), met voor elk de top-2
# voorspellers op basis van gemiddeld genormaliseerd belang (Gain +
# permutation importance). Bijgewerkt op basis van de testset-R²-ranking na
# de profielcorrecties en het ontdubbelen van de Mijnden-rijen (run
# 20-10-2026): n_soorten_sub 56%, P-AL 55%, bedekking ondergedoken planten
# 51%, slib_redox 45%, oeverindex 44%, draagkracht_oever 31%. Aantal
# oeversoorten (35%) is overgeslagen: dat model is sterk overfit en staat
# ook niet in fig-vip-xgb. Soortensamenstelling Hydrofyten (25%) en max_slib
# (15%) vallen buiten de top-6.
kantelpunt_targets <- c(
  "n_soorten_sub_zone1", "P-AL mg p2o5/100g_SB", "waterzone_1_subm_tot_perc",
  "slib_redox_pH7", "oeverindex", "draagkracht_oever"
)
# Top-2 per doelvariabele automatisch afgeleid uit all_features (gemiddeld
# genormaliseerd Gain + permutation-belang, dezelfde rangorde als in de
# VIP-vergelijkingsfiguur fig-vip-xgb). Zo blijven VIP-figuur en
# kantelpuntenfiguur na elke modelrun met elkaar in overeenstemming; een
# handmatige lijst raakte na hertraining verouderd (bv. drooglegging bij
# P-AL slib, dat niet meer in de VIP-top voorkwam).
kantelpunt_n_top <- 2L
kantelpunt_predictors <- lapply(setNames(nm = kantelpunt_targets), function(tgt) {
  kandidaten <- all_features[target_var == tgt][order(-mean_belang), Feature]
  # Alleen voorspellers waarvoor een ALE-curve is berekend
  kandidaten <- kandidaten[kandidaten %in% names(all_ale_plots[[tgt]])]
  head(kandidaten, kantelpunt_n_top)
})

# Optionele extra voorspellers naast de automatische top-2, bewust gekozen
# omdat ze in de rapporttekst inhoudelijk worden geduid. Slibdikte:
# doorzicht/waterdiepte (zichtdiepte) en taludhoek onder waterlijn (steilere
# oever -> minder slib; hoger doorzicht/waterdiepte -> meer slib). In de
# rapporttekst expliciet als "aanvullend" benoemen.
kantelpunt_extra <- list(
  "max_slib" = c("zichtdiepte", "tldk_wtrwtr_perc")
)
# alleen voor doelvariabelen die in kantelpunt_targets zitten
for (tgt in intersect(names(kantelpunt_extra), kantelpunt_targets)) {
  extra <-kantelpunt_extra[[tgt]][kantelpunt_extra[[tgt]] %in% names(all_ale_plots[[tgt]])]
  kantelpunt_predictors[[tgt]] <- union(kantelpunt_predictors[[tgt]], extra)
}

cat("\nGeselecteerde voorspellers voor de kantelpuntenfiguur:\n")
for (tgt in names(kantelpunt_predictors)) {
  cat(" -", target_names_dutch[tgt], ":",
      paste(nederlandse_namen[kantelpunt_predictors[[tgt]]], collapse = ", "), "\n")
}

# Haal per target/predictor-paar de ALE-curve (x, ale_effect) op uit de reeds
# berekende all_ale_plots (layer 2 = de ALE-lijn), en typeer de vorm van het
# kantelpunt: een "sprong" (>= 50% van het totale effectbereik verandert
# binnen één segment dat < 10% van de x-range beslaat) versus een
# "geleidelijke" overgang (effect bouwt over een breder segment op).
#' Typeer het kantelpunt van een ALE-curve
#'
#' @param x Numerieke vector met predictorwaarden (middens van de ALE-intervallen).
#' @param ale Numerieke vector met het (gecentreerde) ALE-effect bij `x`.
#' @param jump_threshold Minimaal aandeel van het totale effectbereik in één
#'   segment om van een "plotselinge omslag" te spreken.
#' @param width_threshold Maximale breedte van dat segment als aandeel van de x-range.
#' @return Lijst met `vorm`, `x_omslag`, `jump_frac` en `richting` ("+" of "-").
classify_ale_xy <- function(x, ale, jump_threshold = 0.5, width_threshold = 0.10) {
  leeg <- list(vorm = NA_character_, x_omslag = NA_real_, jump_frac = NA_real_, richting = NA_character_)
  ok <- is.finite(x) & is.finite(ale)
  if (sum(ok) < 2L) return(leeg)
  ld <- data.frame(x = x[ok], ale = ale[ok])
  ld <- ld[order(ld$x), ]
  dx <- diff(ld$x); dy <- diff(ld$ale)
  x_range   <- diff(range(ld$x, na.rm = TRUE))
  eff_range <- diff(range(ld$ale, na.rm = TRUE))
  if (eff_range <= 0 || x_range <= 0 || length(dy) == 0) return(leeg)
  i_max <- which.max(abs(dy))
  jump_frac   <- abs(dy[i_max]) / eff_range
  xwidth_frac <- dx[i_max] / x_range
  vorm <- if (jump_frac >= jump_threshold && xwidth_frac <= width_threshold) {
    "Plotselinge omslag"
  } else {
    "Geleidelijke verandering"
  }
  list(vorm = vorm, x_omslag = round((ld$x[i_max] + ld$x[i_max + 1]) / 2, 3), jump_frac = round(jump_frac, 2),
       # richting van het effect bij toenemende predictorwaarde rond het omslagpunt
       richting = if (dy[i_max] > 0) "+" else "-")
}
classify_ale_shape <- function(tgt, feat, jump_threshold = 0.5, width_threshold = 0.10) {
  ld <- layer_data(all_ale_plots[[tgt]][[feat]], 2)[, c("x", "y")]
  classify_ale_xy(ld$x, ld$y, jump_threshold, width_threshold)
}

# Betrouwbaarheid rond het kantelpunt, op basis van de modeldata (zelfde
# inclusiefilter en rijen als het model, per sloot x jaar):
# - n_near: aantal rijen met een predictorwaarde dicht bij het omslagpunt
#   (binnen 8% van de x-range), over alle modelrijen (= datadichtheid);
# - ratio_sd: spreiding (SD) van het residu (gemeten - voorspeld) bij de
#   validatie- en testrijen rond het omslagpunt, t.o.v. de residu-SD over alle
#   validatie- en testrijen (out-of-sample). NA als er < 5 val/test-rijen rond
#   het omslagpunt liggen. Een ratio dicht bij (of onder) 1 wijst op een
#   kantelpunt dat niet extra onzeker is t.o.v. de rest van het model.
reliability_near_point <- function(tgt, feat, x_point, window_frac = 0.08, min_n_oos = 5) {
  pr   <- xgb_predictions[[tgt]]
  xv   <- as.numeric(pr[[feat]])
  near <- abs(xv - x_point) <= window_frac * diff(range(xv, na.rm = TRUE))
  oos  <- pr$set %in% c("val", "test")
  res  <- pr$actual - pr$predicted
  n_near_oos <- sum(near & oos, na.rm = TRUE)
  global_sd  <- sd(res[oos], na.rm = TRUE)
  local_sd   <- if (n_near_oos >= min_n_oos) sd(res[near & oos], na.rm = TRUE) else NA_real_

  list(
    n_near     = sum(near, na.rm = TRUE),
    n_totaal   = nrow(pr),
    n_near_oos = n_near_oos,
    global_sd  = round(global_sd, 3),
    local_sd   = round(local_sd, 3),
    ratio_sd   = round(local_sd / global_sd, 2)
  )
}

kantelpunt_records <- list()
for (tgt in kantelpunt_targets) {
  for (feat in kantelpunt_predictors[[tgt]]) {
    if (is.null(all_ale_plots[[tgt]][[feat]])) next
    shape <- classify_ale_shape(tgt, feat)
    if (is.na(shape$vorm)) next
    rel <- reliability_near_point(tgt, feat, shape$x_omslag)

    r2_tgt <- all_importance[target_var == tgt, r2_test[1]]

    # Kwalitatieve betrouwbaarheidsindicatie: combineert modelprestatie (R²)
    # met de lokale spreiding rond het kantelpunt zelf (ratio_sd) en de
    # hoeveelheid data rond dat punt (n_near). Dit is een vuistregel, geen
    # formele toets, en dient als leeshulp bij de kantelpuntentabel.
    # Geen SD-ratio (te weinig val/test-rijen rond het punt) telt als beperkt.
    betrouwbaarheid <- if (r2_tgt >= 0.5 && !is.na(rel$ratio_sd) && rel$ratio_sd <= 1.2 && rel$n_near >= 15) {
      "Redelijk betrouwbaar"
    } else if (r2_tgt < 0.3 || is.na(rel$ratio_sd) || rel$ratio_sd > 1.5 || rel$n_near < 10) {
      "Beperkt betrouwbaar"
    } else {
      "Matig betrouwbaar"
    }

    kantelpunt_records[[length(kantelpunt_records) + 1]] <- data.table(
      target      = tgt,
      target_nl   = target_names_dutch[tgt],
      predictor   = feat,
      pred_nl     = nederlandse_namen[feat],
      r2_test     = round(r2_tgt, 3),
      x_omslag    = shape$x_omslag,
      vorm        = shape$vorm,
      jump_frac   = shape$jump_frac,
      richting    = shape$richting,
      n_sloten_bij_omslag = rel$n_near,
      n_sloten_totaal     = rel$n_totaal,
      n_valtest_bij_omslag = rel$n_near_oos,
      ratio_sd_lokaal_vs_globaal = rel$ratio_sd,
      betrouwbaarheid = betrouwbaarheid
    )
  }
}
kantelpunt_tbl <- rbindlist(kantelpunt_records, fill = TRUE)
print(kantelpunt_tbl)

## Robuustheid over meerdere train/validatie/test-splitsingen -------------------
# Met ~135 sloten hangt de testset-R² sterk af van welke ~27 sloten toevallig
# in de testset vallen, en de ligging van een ALE-kantelpunt van het model dat
# op die ene splitsing is getraind. Daarom wordt elk XGBoost-model opnieuw
# getraind op n_splits verschillende splitsingen (seed 123 = de splitsing
# waarop de rapportfiguren zijn gebaseerd; dat model wordt hergebruikt) en
# wordt per doelvariabele de mediaan en het bereik van de testset-R² bewaard.
# Voor de uitgelichte kantelpunten wordt per splitsing de ALE-curve opnieuw
# berekend (zelfde ALE-data en K als hierboven) en geteld in hoeveel
# splitsingen het omslagpunt terugkomt: binnen 8% van de x-range van het
# omslagpunt uit de rapportsplitsing (zelfde venster als
# reliability_near_point) én met dezelfde richting.
n_splits            <- 10L
split_seeds         <- c(123L, seq_len(n_splits - 1L))
kantel_venster_frac <- 0.08

#' Bouw de ALE-predictormatrix voor een doelvariabele
#'
#' Identiek aan de opbouw van `X_data` in de ALE-sectie hierboven (alle
#' volledige rijen van `abio_proj`, factoren en tekst numeriek gemaakt), zodat
#' de kantelpunten per splitsing vergelijkbaar zijn met `kantelpunt_tbl`.
#'
#' @param tgt Naam van de doelvariabele.
#' @return Numerieke matrix met de voorspellers in de volgorde van `cols_corr`.
build_ale_X <- function(tgt) {
  mv <- c("SlootID", tgt, cols_corr)
  mv <- mv[mv %in% colnames(abio_proj)]
  md <- copy(abio_proj[complete.cases(abio_proj[, ..mv]), ..mv])
  fc <- setdiff(names(md)[vapply(md, function(x) is.character(x) || is.factor(x), logical(1))], "SlootID")
  if (length(fc) > 0) {
    md[, (fc) := lapply(.SD, as.factor), .SDcols = fc]
    md[, (fc) := lapply(.SD, as.numeric), .SDcols = fc]
  }
  preds <- colnames(md)[!colnames(md) %in% c("SlootID", tgt)]
  as.matrix(md[, ..preds])
}

multisplit_records   <- list()
kantel_split_records <- list()
# ALE-curves per splitsing en de predictorwaarden van de modelrijen, voor de
# kantelpuntfiguur in het eindrapport (scripts/fig_ale_kantelpunten.R): de
# patchwork-figuur hieronder bevat alleen ingepakte afbeeldingen, geen data.
ale_curve_records <- list()
ale_xwaarden      <- list()
for (target in names(xgb_models)) {
  predictors_ms <- cols_corr[!cols_corr %in% target & cols_corr %in% colnames(abio_proj)]
  kp_feats <- unique(kantelpunt_tbl$predictor[kantelpunt_tbl$target == target])
  X_ale <- if (length(kp_feats) > 0) build_ale_X(target) else NULL
  for (feat in intersect(kp_feats, colnames(X_ale))) {
    ale_xwaarden[[length(ale_xwaarden) + 1L]] <- data.table(target = target, predictor = feat, x = X_ale[, feat])
  }
  for (sd_i in split_seeds) {
    res_i <- if (sd_i == 123L) {
      list(model = xgb_models[[target]], performance = model_performance[[target]])
    } else {
      create_xgb_model(target, predictors_ms, abio_proj[MeenemenDataAnalyse_totaal == 'ja', ],
                       seed = sd_i, verbose = 0)
    }
    multisplit_records[[length(multisplit_records) + 1L]] <- data.table(
      target    = target,
      seed      = sd_i,
      r2_test   = res_i$performance$r2_test,
      rmse_test = res_i$performance$rmse_test
    )
    for (feat in intersect(kp_feats, colnames(X_ale))) {
      j     <- which(colnames(X_ale) == feat)
      ale_i <- calculate_ale_manual(res_i$model, X_ale, j, K = 30)
      sh_i  <- classify_ale_xy(ale_i$x_values, ale_i$ale_effects)
      if (length(ale_i$x_values) > 0) {
        ale_curve_records[[length(ale_curve_records) + 1L]] <- data.table(
          target = target, predictor = feat, seed = sd_i, x = ale_i$x_values, ale = ale_i$ale_effects
        )
      }
      kantel_split_records[[length(kantel_split_records) + 1L]] <- data.table(
        target    = target,
        predictor = feat,
        seed      = sd_i,
        x_omslag  = sh_i$x_omslag,
        vorm      = sh_i$vorm,
        richting  = sh_i$richting,
        x_range   = diff(range(X_ale[, j], na.rm = TRUE))
      )
    }
  }
  cat("Robuustheid over", n_splits, "splitsingen berekend voor:", target, "\n")
}
xgb_multisplit    <- rbindlist(multisplit_records)
xgb_kantel_splits <- rbindlist(kantel_split_records, fill = TRUE)
xgb_ale_curves    <- rbindlist(ale_curve_records)
xgb_ale_xwaarden  <- rbindlist(ale_xwaarden)

# Spreiding testset-R² per doelvariabele -> performance_summary
perf_spreiding <- xgb_multisplit[, .(
  r2_test_mediaan = median(r2_test, na.rm = TRUE),
  r2_test_min     = min(r2_test, na.rm = TRUE),
  r2_test_max     = max(r2_test, na.rm = TRUE),
  n_splits        = .N
), by = target]
performance_summary <- merge(performance_summary, perf_spreiding, by = "target", all.x = TRUE, sort = FALSE)

# Stabiliteit kantelpunten -> kantelpunt_tbl
kantel_ref  <- kantelpunt_tbl[, .(target, predictor, x_ref = x_omslag, richting_ref = richting)]
kantel_stab <- merge(xgb_kantel_splits, kantel_ref, by = c("target", "predictor"))[, .(
  kantel_stabiel_n = sum(!is.na(x_omslag) & abs(x_omslag - x_ref) <= kantel_venster_frac * x_range &
                           richting == richting_ref, na.rm = TRUE),
  x_omslag_mediaan = median(x_omslag, na.rm = TRUE),
  n_splits         = .N
), by = .(target, predictor)]
kantelpunt_tbl <- merge(kantelpunt_tbl, kantel_stab, by = c("target", "predictor"), all.x = TRUE, sort = FALSE)
kantelpunt_tbl <- merge(kantelpunt_tbl, perf_spreiding[, .(target, r2_test_mediaan, r2_test_min, r2_test_max)],
                        by = "target", all.x = TRUE, sort = FALSE)

# Betrouwbaarheid aanscherpen met de spreiding over splitsingen. De oude
# indicatie (alleen rapportsplitsing) blijft bewaard ter vergelijking.
# - "Redelijk" alleen als de mediane R² >= 0,5 is én het kantelpunt in
#   minstens 80% van de splitsingen terugkomt, anders hooguit "Matig";
# - "Beperkt" als de mediane R² < 0,3 is of het kantelpunt in minder dan de
#   helft van de splitsingen terugkomt (zelfde R²-grens als hierboven).
kantelpunt_tbl[, betrouwbaarheid_enkele_split := betrouwbaarheid]
kantelpunt_tbl[betrouwbaarheid == "Redelijk betrouwbaar" &
                 (r2_test_mediaan < 0.5 | kantel_stabiel_n < 0.8 * n_splits),
               betrouwbaarheid := "Matig betrouwbaar"]
kantelpunt_tbl[r2_test_mediaan < 0.3 | kantel_stabiel_n < 0.5 * n_splits,
               betrouwbaarheid := "Beperkt betrouwbaar"]
print(kantelpunt_tbl[, .(target_nl, pred_nl, r2_test, r2_test_mediaan, x_omslag, x_omslag_mediaan,
                         kantel_stabiel_n, n_splits, betrouwbaarheid_enkele_split, betrouwbaarheid)])

# Gecombineerde ALE-figuur voor de zes uitgelichte modellen/predictoren: enkel
# de ALE-curve (zonder de secundaire as van all_ale_plots, die bij 11 kleine
# panelen naast elkaar te veel ruimte/overlap geeft) met het kantelpunt
# gemarkeerd en het type omslag (plotseling/geleidelijk) in de subtitle.
# Kleur per doelvariabele (vaste kleur per target, zodat dezelfde kleur ook
# terugkomt in de paneelrand/titel-achtergrond hieronder en de zes
# doelvariabelen visueel goed van elkaar te onderscheiden zijn).
kantelpunt_target_kleur <- setNames(
  rep(okabe_ito_base, length.out = length(kantelpunt_targets))[seq_along(kantelpunt_targets)],
  kantelpunt_targets
)

build_kantelpunt_panel <- function(tgt, feat, x_pt, vorm_label, toon_target_in_titel = TRUE) {
  ld <- layer_data(all_ale_plots[[tgt]][[feat]], 2)[, c("x", "y")]
  names(ld) <- c("x", "ale_effect")

  # Zelfde detectie als in de per-target ALE_tipping_<target>.png-figuren
  # (@fig-ale-tipping-*), zodat lokale extrema als rode stippen met label
  # worden getoond naast de roze stippellijn (steilste helling).
  tp <- detect_tipping_points(ld$x, ld$ale_effect)

  kleur_tgt <- kantelpunt_target_kleur[[tgt]]

  p <- ggplot(ld, aes(x = x, y = ale_effect)) +
    geom_line(color = "#1f77b4", linewidth = 1) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey50", linewidth = 0.4) +
    geom_vline(xintercept = x_pt, linetype = "dashed", color = "#CC79A7", linewidth = 0.8) +
    labs(
      title    = if (toon_target_in_titel) {
        paste0(nederlandse_namen[feat], " (", target_names_dutch[tgt], ")")
      } else {
        nederlandse_namen[feat]
      },
      subtitle = paste0(vorm_label, " bij ", round(x_pt, 2)),
      # x-astitel weggelaten: de voorspeller staat al (vet) in de paneeltitel
      x        = NULL,
      y        = "ALE effect"
    ) +
    theme_minimal(base_size = 16) +
    theme(
      plot.title    = element_text(size = 17, face = "bold", lineheight = 1.0),
      plot.subtitle = element_text(size = 15, color = "grey30"),
      axis.title    = element_text(size = 15),
      axis.text     = element_text(size = 14),
      # Paneelrand in de kleur van de doelvariabele: maakt in de gecombineerde
      # figuur direct zichtbaar welke panelen bij welk model horen, ook al
      # staan de panelen van eenzelfde doelvariabele niet meer per se naast elkaar.
      panel.border  = element_rect(colour = kleur_tgt, fill = NA, linewidth = 1.1),
      plot.margin   = margin(5, 8, 5, 8)
    )

  if (!is.null(tp) && !is.null(tp$local_extrema) && nrow(tp$local_extrema) > 0) {
    p <- p +
      geom_point(
        data  = tp$local_extrema,
        aes(x = x, y = y),
        color = "red", size = 2.5, shape = 16, inherit.aes = FALSE
      ) +
      geom_label(
        data  = tp$local_extrema,
        aes(x = x, y = y, label = round(x, 2)),
        vjust = -0.6, size = 4.5, color = "red", fill = "white",
        label.padding = unit(0.12, "lines"), inherit.aes = FALSE
      )
  }

  p
}

# Per doelvariabele een eigen rij panelen (i.p.v. één grid met alle 13
# panelen door elkaar), met een gekleurde groepstitel boven elke rij; zo zijn
# de zes doelvariabelen duidelijk van elkaar te onderscheiden. De rijen worden
# daarna onder elkaar gezet tot één figuur.
kantelpunt_target_groepen <- lapply(kantelpunt_targets, function(tgt) {
  rows_tgt <- kantelpunt_tbl[target == tgt]
  if (nrow(rows_tgt) == 0) return(NULL)

  panelen_tgt <- lapply(seq_len(nrow(rows_tgt)), function(i) {
    build_kantelpunt_panel(
      rows_tgt$target[i], rows_tgt$predictor[i],
      rows_tgt$x_omslag[i], rows_tgt$vorm[i],
      toon_target_in_titel = FALSE
    )
  })

  kleur_tgt <- kantelpunt_target_kleur[[tgt]]
  r2_tgt    <- rows_tgt$r2_test[1]

  # Vaste 2 kolommen, zodat alle panelen even breed zijn (ook bij Slibdikte
  # met 4 voorspellers -> 2 x 2). plot_annotation() werkt in patchwork alleen
  # op het buitenste niveau; daarom wordt elke groep met wrap_elements()
  # ingepakt, anders valt de titel met de doelvariabele weg.
  groep <- wrap_plots(panelen_tgt, ncol = 2) +
    plot_annotation(
      title = paste0(
        "Doelvariabele: ", gsub("\n", " ", target_names_dutch[tgt]),
        "  (testset-R\u00b2 XGBoost = ", round(r2_tgt * 100), "%)"
      ),
      theme = theme(
        plot.title = element_text(
          size = 20, face = "bold", color = kleur_tgt,
          margin = margin(t = 6, b = 6)
        )
      )
    )
  wrap_elements(full = groep)
})
names(kantelpunt_target_groepen) <- kantelpunt_targets
kantelpunt_target_groepen <- kantelpunt_target_groepen[!vapply(kantelpunt_target_groepen, is.null, logical(1))]

# Rijhoogte naar aantal panelrijen per groep (Slibdikte heeft 2 rijen)
kantelpunt_heights <- vapply(names(kantelpunt_target_groepen), function(tgt) {
  ceiling(nrow(kantelpunt_tbl[target == tgt]) / 2) + 0.25
}, numeric(1))
xgb_kantelpunt_plot <- wrap_plots(kantelpunt_target_groepen, ncol = 1, heights = kantelpunt_heights)
print(xgb_kantelpunt_plot)
ggsave(
  paste0(workspace, "output/AlleGebieden/Tussenrapportage/XGBoost_kantelpunten_uitgelicht.png"),
  plot = xgb_kantelpunt_plot, width = 32, height = 75, units = "cm", dpi = 200
)





## 9-fold waterschap cross-validatie ----------------------------------------
# Elke fold laat één waterschap weg als testset.
# Test of het model generaliseert naar een nieuw gebied.

waterschappen <- abio_proj[!is.na(waterschap), unique(waterschap)]

cv_records <- list()

for (target in target_vars) {
  if (!target %in% colnames(abio_proj)) next
  cat("CV voor:", target, "\n")

  predictors <- cols_corr[!cols_corr %in% target & cols_corr %in% colnames(abio_proj)]

  for (ws in waterschappen) {

    test_idx  <- which(abio_proj$waterschap == ws)
    train_idx <- which(abio_proj$waterschap != ws & !is.na(abio_proj$waterschap))

    # Minimale trainset vereist
    if (length(test_idx) < 3 || length(train_idx) < 20) next

    model_vars <- c("SlootID", target, predictors)
    model_vars <- model_vars[model_vars %in% colnames(abio_proj)]

    # complete.cases bepalen op model_vars; waterschap apart ophouden voor fold-toewijzing
    complete_mask <- complete.cases(abio_proj[, ..model_vars])
    model_data    <- copy(abio_proj[complete_mask, ..model_vars])
    ws_complete   <- abio_proj[complete_mask, waterschap]

    test_rows  <- which(ws_complete == ws)
    train_rows <- which(ws_complete != ws & !is.na(ws_complete))

    if (length(test_rows) < 3 || length(train_rows) < 20) next

    factor_cols <- unique(c(
      names(model_data)[sapply(model_data, is.character)],
      names(model_data)[sapply(model_data, is.factor)]
    ))
    if (length(factor_cols) > 0) {
      model_data[, (factor_cols) := lapply(.SD, as.factor), .SDcols = factor_cols]
      model_data[, (factor_cols) := lapply(.SD, as.numeric), .SDcols = factor_cols]
    }

    predictors_clean <- colnames(model_data)[!colnames(model_data) %in% c("SlootID", target)]

    X_train <- matrix(as.numeric(as.matrix(model_data[train_rows, ..predictors_clean])),
                      nrow = length(train_rows))
    colnames(X_train) <- predictors_clean
    y_train <- model_data[train_rows, get(target)]

    X_test <- matrix(as.numeric(as.matrix(model_data[test_rows, ..predictors_clean])),
                     nrow = length(test_rows))
    colnames(X_test) <- predictors_clean
    y_test <- model_data[test_rows, get(target)]

    # Interne val-split binnen trainset voor early stopping (20%)
    set.seed(123)
    val_rows_inner <- sample(seq_along(train_rows), max(3, floor(0.2 * length(train_rows))))
    train_rows_inner <- setdiff(seq_along(train_rows), val_rows_inner)

    dtrain <- xgb.DMatrix(data = X_train[train_rows_inner, ], label = y_train[train_rows_inner])
    dval   <- xgb.DMatrix(data = X_train[val_rows_inner, ],   label = y_train[val_rows_inner])

    params <- list(
      objective        = "reg:squarederror",
      eval_metric      = "rmse",
      max_depth        = 6,
      eta              = 0.1,
      subsample        = 0.8,
      colsample_bytree = 0.8
    )

    cv_model <- tryCatch(
      xgb.train(
        params                = params,
        data                  = dtrain,
        nrounds               = 100,
        watchlist             = list(train = dtrain, val = dval),
        early_stopping_rounds = 10,
        verbose               = 0
      ),
      error = function(e) NULL
    )

    if (is.null(cv_model)) next

    pred_test <- predict(cv_model, X_test)
    residuals <- y_test - pred_test
    rmse_ws   <- sqrt(mean(residuals^2))
    # 1 - SSres/SStot i.p.v. cor(y, yhat)^2: dat laatste kan nooit negatief
    # worden en maskeert daarmee systematische bias/schaalfouten. Zelfde
    # formule als bij de RF-ruimtelijke CV hieronder, zodat r2_xgb_cv en
    # r2_rf_cv eerlijk vergelijkbaar zijn in tbl-cv-compare.
    r2_ws     <- tryCatch({
      ss_res <- sum(residuals^2)
      ss_tot <- sum((y_test - mean(y_test))^2)
      if (ss_tot == 0) NA_real_ else 1 - ss_res / ss_tot
    }, error = function(e) NA_real_)
    mae_ws    <- mean(abs(residuals))

    cv_records[[length(cv_records) + 1]] <- data.table(
      target      = target,
      target_nl   = target_names_dutch[target],
      waterschap  = ws,
      n_test      = length(y_test),
      n_train     = length(train_rows),
      rmse        = rmse_ws,
      r2          = r2_ws,
      mae         = mae_ws,
      mean_actual = mean(y_test, na.rm = TRUE),
      rmse_pct    = 100 * rmse_ws / mean(abs(y_test), na.rm = TRUE)
    )
  }
}

cv_results <- rbindlist(cv_records, fill = TRUE)

### CV resultaten samenvatten per waterschap -----------------------------------

# Gemiddelde RMSE% per waterschap over alle targets
cv_ws_summary <- cv_results[, .(
  mean_rmse_pct = mean(rmse_pct,  na.rm = TRUE),
  mean_r2       = mean(r2,        na.rm = TRUE),
  n_targets     = .N
), by = waterschap][order(-mean_rmse_pct)]

cat("\n=== CV prestatie per waterschap (gemiddeld over targets) ===\n")
print(cv_ws_summary)

### Plot: R² per waterschap per target ----------------------------------------
# Waterschappen met < 10 testlocaties worden weggelaten: te klein voor
# betrouwbare R²-schatting (toevallige uitschieters domineren anders het beeld).
min_n_test_cv <- 10

cv_plot_dt <- cv_results[!is.na(r2) & n_test >= min_n_test_cv]
cv_plot_dt[, target_nl := target_names_dutch[target]]

ws_order <- cv_plot_dt[, .(mean_r2 = mean(r2, na.rm = TRUE)), by = waterschap][
  order(mean_r2), waterschap]
cv_plot_dt[, waterschap := factor(waterschap, levels = ws_order)]

r2_clip_lo_cv <- -2
r2_clip_hi_cv <-  1

cv_plot_clipped <- copy(cv_plot_dt)
cv_plot_clipped[, r2_clipped := pmax(r2_clip_lo_cv, pmin(r2_clip_hi_cv, r2))]
cv_plot_clipped[, is_clipped := r2 < r2_clip_lo_cv | r2 > r2_clip_hi_cv]

p_cv_r2 <- ggplot(cv_plot_clipped, aes(x = waterschap, y = r2_clipped, fill = waterschap)) +
  geom_col() +
  geom_hline(yintercept = 0, color = "black", linewidth = 0.4) +
  geom_hline(
    data = cv_plot_clipped[, .(overall_r2 = mean(r2_clipped, na.rm = TRUE)), by = target_nl],
    aes(yintercept = overall_r2),
    linetype = "dashed", color = "grey40", linewidth = 0.5
  ) +
  geom_text(
    aes(label = n_test, y = r2_clip_lo_cv + 0.05),
    size = 2.3, color = "grey20", fontface = "bold", vjust = 0
  ) +
  geom_text(
    data = cv_plot_clipped[is_clipped == TRUE],
    aes(label = paste0("*", round(r2, 1)), y = r2_clip_lo_cv + 0.05),
    size = 2.4, color = "red", fontface = "bold", vjust = 0, hjust = 0.5
  ) +
  facet_wrap(~ target_nl, scales = "free_y", ncol = 3) +
  scale_y_continuous(
    labels = scales::label_percent(),
    limits = c(r2_clip_lo_cv, r2_clip_hi_cv),
    expand = expansion(mult = c(0, 0.05))
  ) +
  scale_fill_brewer(palette = "Set2", guide = "none") +
  labs(
    title    = "9-fold waterschap CV (XGBoost, gecorrigeerd): R² per waterschap",
    subtitle = paste0(
      "Elk waterschap is één keer weggelaten uit de trainset. ",
      "Waterschappen met < ", min_n_test_cv, " testlocaties weggelaten (te klein voor betrouwbare R²).\n",
      "R² > 0: beter dan gemiddelde  |  R² < 0: slechter dan gemiddelde  |  ",
      "*Getal = werkelijke R² buiten bereik [", r2_clip_lo_cv, ", 1]. Getal in balk = n testlocaties."
    ),
    x = NULL,
    y = "R² (uit trainset weggelaten waterschap als testset)"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    axis.text.x       = element_text(angle = 45, hjust = 1, size = 8),
    strip.text        = element_text(size = 8, face = "bold"),
    strip.background  = element_rect(fill = "grey95", colour = "grey70", linewidth = 0.6),
    panel.border      = element_rect(colour = "grey80", fill = NA, linewidth = 0.5),
    plot.title        = element_text(size = 12, face = "bold", hjust = 0.5),
    plot.subtitle     = element_text(size = 8, hjust = 0.5, color = "grey40")
  )

print(p_cv_r2)
ggsave(
  "output/AlleGebieden/Tussenrapportage/CV_waterschap_r2.png",
  plot = p_cv_r2,
  width = 35, height = 30, units = "cm", dpi = 300
)

### Plot: RMSE% per waterschap (genormaliseerd voor vergelijkbaarheid) ----------

# Clip grens op 200% — alles daarboven is een model dat volledig faalt
clip_pct <- 200
n_outliers <- cv_results[!is.na(rmse_pct) & rmse_pct > clip_pct, .N]
outlier_dt <- cv_results[!is.na(rmse_pct) & rmse_pct > clip_pct,
  .(waterschap, target_nl = target_names_dutch[target], rmse_pct = round(rmse_pct, 0), n_test)
][order(-rmse_pct)]

cat("\n=== Uitgesloten uitschieters (RMSE% >", clip_pct, ") ===\n")
print(outlier_dt)

ws_rmse_order <- cv_ws_summary[order(-mean_rmse_pct), waterschap]
cv_results[, waterschap_f := factor(waterschap, levels = ws_rmse_order)]

p_cv_rmse <- ggplot(cv_results[!is.na(rmse_pct) & rmse_pct <= clip_pct],
       aes(x = waterschap_f, y = rmse_pct, fill = waterschap_f)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "red", alpha = 0.6) +
  annotate(
    "text", x = Inf, y = clip_pct, hjust = 1.1, vjust = -0.4,
    label = paste0(n_outliers, " combinaties boven ", clip_pct, "% weggelaten (model faalt volledig)"),
    size = 3, color = "grey40", fontface = "italic"
  ) +
  scale_fill_brewer(palette = "Set3", guide = "none") +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1),
    limits = c(0, clip_pct)
  ) +
  labs(
    title    = "CV prestatie per waterschap: RMSE als % van gemiddelde targetwaarde",
    subtitle = paste0(
      "Rode lijn = 100% (RMSE = gemiddelde targetwaarde). Lager = beter. ",
      "Y-as geclipped op ", clip_pct, "%."
    ),
    x = NULL,
    y = "RMSE (% van gemiddelde)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.x      = element_text(angle = 45, hjust = 1),
    plot.title       = element_text(size = 13, face = "bold", hjust = 0.5),
    plot.subtitle    = element_text(size = 9, hjust = 0.5, color = "grey40"),
    panel.border     = element_rect(colour = "grey80", fill = NA, linewidth = 0.5)
  )

print(p_cv_rmse)
ggsave(
  "output/AlleGebieden/Tussenrapportage/CV_waterschap_rmse.png",
  plot = p_cv_rmse,
  width = 25, height = 15, units = "cm", dpi = 300
)
## Belangrijkste predictoren over alle targets heen op basis van permutation importance-------------------------------------
top_preds <- all_perm_importance[
  , .SD[order(-delta_rmse)][1:5], by = target_var
][, .(Feature, Nederlandse_naam)
][, .N, by = .(Feature, Nederlandse_naam)][order(-N)][1:8, Feature]

# Waterbreedte (watbte) is relevant genoeg (fysiek kenmerk, geen onderdeel van
# de automatische top-8 op basis van permutation importance) om hier standaard
# in te zetten, zodat @fig-box-ws-pred ook laat zien of waterschappen met een
# lage ruimtelijke CV-score systematisch een afwijkende sloot-/watergangbreedte
# hebben.
top_preds <- union(top_preds, "watbte")

cat("Top predictoren voor vergelijking:\n")

# Groepeer waterschappen: slecht vs goed voorspeld
ws_groep <- data.table(
  waterschap = c("WDOD", "HDL", "AGV", "HHNK", "Rijnland", "HDSR", "HHSK", "Fryslân", "WVV"),
  groep      = c("Slecht voorspeld", "Slecht voorspeld",
                 "Goed voorspeld", "Goed voorspeld", "Goed voorspeld",
                 "Gemiddeld", "Gemiddeld", "Gemiddeld", "Klein (n=4)")
)

# Vergelijkingsdata
compare_dt <- abio_proj[waterschap %in% ws_groep$waterschap]
compare_dt <- merge(compare_dt, ws_groep, by = "waterschap")

# Haal beschikbare top predictoren op
preds_avail <- top_preds[top_preds %in% names(compare_dt)]
cat("\nBeschikbare predictoren:", preds_avail, "\n")
# Zet om naar long formaat voor plotting. Alleen numerieke predictoren: een
# mix van character (bv. oeverzone_2b_grillig) en numerieke/µ-benoemde
# kolommen laat data.table::melt() de hele data-coerceren naar character,
# wat op dit systeem een "input string is invalid in this locale"-fout
# geeft op multibyte (µ) kolomnamen. Character-predictoren worden toch al
# verwijderd door het latere is.finite(waarde)-filter, dus ze vooraf
# uitsluiten verandert de uitkomst niet.
plot_vars <- preds_avail[sapply(compare_dt[, ..preds_avail], is.numeric)]
nl_namen  <- nederlandse_namen[plot_vars]
nl_namen[is.na(nl_namen)] <- plot_vars[is.na(nl_namen)]

long_dt <- melt(
  compare_dt[, c("waterschap", "groep", plot_vars), with = FALSE],
  id.vars       = c("waterschap", "groep"),
  measure.vars  = plot_vars,
  variable.name = "predictor",
  value.name    = "waarde"
)
long_dt[, predictor_nl := nl_namen[as.character(predictor)]]
long_dt <- long_dt[is.finite(waarde)]
# Sorteer groep
long_dt[, groep := factor(groep, levels = c("Goed voorspeld", "Gemiddeld", "Slecht voorspeld", "Klein (n=4)"))]
long_dt[, waterschap := factor(waterschap,
  levels = c("AGV", "HHNK", "Rijnland", "HDSR", "HHSK", "Fryslân", "WDOD", "HDL", "WVV"))]

p_ws_pred <- ggplot(long_dt, aes(x = waterschap, y = waarde, fill = groep)) +
  geom_boxplot(alpha = 0.75, outlier.alpha = 0.3, outlier.size = 0.8) +
  facet_wrap(~ predictor_nl, scales = "free_y", ncol = 2) +
  scale_fill_manual(
    values = c(
      "Goed voorspeld"   = "#0072B2",
      "Gemiddeld"        = "#009E73",
      "Slecht voorspeld" = "#D55E00",
      "Klein (n=4)"      = "#999999"
    ),
    name = "CV prestatie"
  ) +
  labs(
    title    = "Verdeling van belangrijkste predictoren per waterschap",
    subtitle = "Oranje = slecht voorspeld (WDOD, HDL), blauw = goed voorspeld (AGV, HHNK, Rijnland)",
    x        = NULL,
    y        = "Waarde"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    axis.text.x      = element_text(angle = 45, hjust = 1, size = 8),
    strip.text       = element_text(size = 8.5, face = "bold"),
    strip.background = element_rect(fill = "grey95", colour = "grey70", linewidth = 0.5),
    panel.border     = element_rect(colour = "grey80", fill = NA, linewidth = 0.4),
    legend.position  = "bottom",
    plot.title       = element_text(size = 12, face = "bold", hjust = 0.5),
    plot.subtitle    = element_text(size = 9, hjust = 0.5, color = "grey40")
  )

print(p_ws_pred)
ggsave(
  "output/AlleGebieden/Tussenrapportage/Waterschap_predictoren_vergelijking.png",
  plot = p_ws_pred,
  width = 30, height = 20, units = "cm", dpi = 300
)

## Beheervariabelen per waterschap --------------------------------------------

# Maaifrequentie_perceel_per_jaar is in de data volledig leeg; de maaifrequentie
# van de bemestingsvrije zone (ook voorspeller in het GAM hieronder) is wel
# ingevuld en meestal gelijk aan die van het perceel.
beheer_vars <- c(
  "Maaifrequentie_oever_per_jaar",
  "Maaifrequentie_bemestingsvrije_zone_per_jaar",
  "Maaimaanden_oever",
  "Maaimaanden_sloot",
  "Baggerfrequentie_per_jaar",
  "Baggermoment_maand",
  "koebelasting_drinkende_koeien",
  "Methode_toedienen_dierlijke_mest",
  "Breedte_bemestingsvrije_zone_huidig_m"
)

beheer_nl <- c(
  "Maaifrequentie_oever_per_jaar"          = "Maaifrequentie oever (p/jr)",
  "Maaifrequentie_bemestingsvrije_zone_per_jaar" = "Maaifrequentie bemestingsvrije zone (p/jr)",
  "Maaimaanden_oever"                    = "Maaimaand oever (eerste maand)",
  "Maaimaanden_sloot"                      = "Maaimaand sloot (eerste maand)",
  "Baggerfrequentie_per_jaar"              = "Baggerfrequentie (p/jr)",
  "Baggermoment_maand"                     = "Baggermoment (maand gem.)",
  "koebelasting_drinkende_koeien"          = "Koebelasting (koeien/100 m)",
  "Methode_toedienen_dierlijke_mest"       = "Methode mesttoediening (0-5)",
  "Breedte_bemestingsvrije_zone_huidig_m"  = "Bemestingsvrije zone (m)"
)

beheer_avail <- beheer_vars[beheer_vars %in% names(abio_proj)]

beheer_dt <- abio_proj[waterschap %in% ws_groep$waterschap,
  c("waterschap", beheer_avail), with = FALSE]
beheer_dt <- merge(beheer_dt, ws_groep, by = "waterschap")

# Maaimaanden staan als tekst in de beheerenquête (bv. "6,8,9" of "12,1,2"):
# eerste genoemde maand, net als in wp2_analyse.R. "n.v.t./onbekend" en 0
# worden NA.
maai_kol <- intersect(c("Maaimaanden_oever", "Maaimaanden_sloot"), beheer_avail)
beheer_dt[, (maai_kol) := lapply(.SD, function(x) {
  m <- suppressWarnings(as.numeric(sub("^\\D*(\\d+).*$", "\\1", as.character(x))))
  replace(m, m == 0, NA)
}), .SDcols = maai_kol]

long_beheer <- melt(
  beheer_dt,
  id.vars       = c("waterschap", "groep"),
  measure.vars  = beheer_avail,
  variable.name = "variabele",
  value.name    = "waarde"
)
long_beheer[, variabele_nl := beheer_nl[as.character(variabele)]]
long_beheer <- long_beheer[is.finite(waarde)]
long_beheer[, groep := factor(groep,
  levels = c("Goed voorspeld", "Gemiddeld", "Slecht voorspeld", "Klein (n=4)"))]
long_beheer[, waterschap := factor(waterschap,
  levels = c("AGV", "HHNK", "Rijnland", "HDSR", "HHSK", "Fryslân", "WDOD", "HDL", "WVV"))]

p_beheer <- ggplot(long_beheer, aes(x = waterschap, y = waarde, fill = groep)) +
  geom_boxplot(alpha = 0.75, outlier.alpha = 0.3, outlier.size = 0.8) +
  facet_wrap(~ variabele_nl, scales = "free_y", ncol = 2) +
  scale_fill_manual(
    values = c(
      "Goed voorspeld"   = "#0072B2",
      "Gemiddeld"        = "#009E73",
      "Slecht voorspeld" = "#D55E00",
      "Klein (n=4)"      = "#999999"
    ),
    name = "CV prestatie"
  ) +
  labs(
    title    = "Beheervariabelen per waterschap",
    subtitle = "Oranje = slecht voorspeld (WDOD, HDL), blauw = goed voorspeld (AGV, HHNK, Rijnland)",
    x        = NULL,
    y        = "Waarde"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    axis.text.x      = element_text(angle = 45, hjust = 1, size = 8),
    strip.text       = element_text(size = 8.5, face = "bold"),
    strip.background = element_rect(fill = "grey95", colour = "grey70", linewidth = 0.5),
    panel.border     = element_rect(colour = "grey80", fill = NA, linewidth = 0.4),
    legend.position  = "bottom",
    plot.title       = element_text(size = 12, face = "bold", hjust = 0.5),
    plot.subtitle    = element_text(size = 9, hjust = 0.5, color = "grey40")
  )

print(p_beheer)
ggsave(
  "output/AlleGebieden/Tussenrapportage/Waterschap_beheer_vergelijking.png",
  plot = p_beheer,
  width = 28, height = 27, units = "cm", dpi = 300
)


# 4. GAM met ruimtelijke smoothing per target -----------------------------------
# Voor de 5 belangrijkste predictoren per target (op basis van permutation importance)

# + een 2D ruimtelijke smooth (lon/lat) om gebiedseffecten op te vangen.
# Gebruik mgcv::gam met REML voor optimale smooth-selectie.
library(mgcv)
# Voeg coördinaten toe aan abio_proj (middelpunt traject, WGS84)
abio_proj[, lon := (Start_traject_long + End_traject_long) / 2]
abio_proj[, lat := (Start_traject_lat  + End_traject_lat)  / 2]
gam_results  <- list()
gam_plots    <- list()

for (tgt in target_vars) {
  if (!tgt %in% colnames(abio_proj)) next
  cat("GAM voor:", tgt, "\n")

  # Top-5 predictoren op basis van permutation importance
  top5 <- all_perm_importance[
    target_var == tgt
  ][order(-delta_rmse)][1:min(.N, 5), Feature]
  top5 <- top5[top5 %in% colnames(abio_proj)]
  if (length(top5) == 0) next

  # Modeldata: top5 + target + coördinaten
  # Zelfde inclusiefilter als XGBoost/RF (MeenemenDataAnalyse_totaal == 'ja'),
  # zodat GAM-sloten/rijen niet meetellen die ook bij de boom-modellen
  # buiten de analyse vallen (bijv. proefbehandelingen/dubbele metingen).
  gam_vars <- unique(c(tgt, top5, "lon", "lat"))
  gam_data <- as.data.frame(abio_proj[
    MeenemenDataAnalyse_totaal == 'ja' & complete.cases(abio_proj[, ..gam_vars]),
    ..gam_vars
  ])

  if (nrow(gam_data) < 20) next

  orig_names  <- names(gam_data)
  safe_names  <- make.names(orig_names, unique = TRUE)
  names(gam_data) <- safe_names

  # Mapping origineel -> veilig en terug
  name_map    <- setNames(safe_names, orig_names)
  name_map_rv <- setNames(orig_names, safe_names)

  tgt_safe  <- name_map[tgt]
  top5_safe <- name_map[top5]

  # Zorg dat target numeriek is (kan character worden na as.data.frame)
  gam_data[[tgt_safe]] <- as.numeric(gam_data[[tgt_safe]])

  # mgcv::s() vereist numerieke predictoren: character- of factor-predictoren
  # in de automatisch gekozen top-5 (bv. oeverzone_2b_grillig, dieptebin_min)
  # geven anders een onduidelijke fout diep in mgcv ("'names' attribute...").
  # Zet ze om naar een numerieke (ordinale) code, net zoals dat elders in dit
  # script voor de XGBoost-modeldata gebeurt.
  for (p in top5_safe) {
    if (is.character(gam_data[[p]]) || is.factor(gam_data[[p]])) {
      gam_data[[p]] <- as.numeric(factor(gam_data[[p]]))
    }
  }

  k_val <- min(5, floor(nrow(gam_data) / 10))

  # Per-predictor k: nooit hoger dan (aantal unieke waarden - 1), anders faalt
  # mgcv met "fewer unique covariate combinations than specified maximum
  # degrees of freedom" (komt vooral voor bij omgezette categorische
  # predictoren zoals oeverzone_2b_grillig, met maar 3 niveaus).
  k_per_pred <- vapply(top5_safe, function(p) {
    max(2, min(k_val, length(unique(gam_data[[p]])) - 1))
  }, numeric(1))

  smooth_terms <- paste0('s(', top5_safe, ', k=', k_per_pred, ')', collapse = ' + ')
  spatial_term <- paste0('s(lon, lat, bs="sos", k=', min(10, floor(nrow(gam_data) / 8)), ')')
  gam_formula  <- as.formula(paste(tgt_safe, '~', smooth_terms, '+', spatial_term))

  gam_fit <- tryCatch(
    mgcv::gam(gam_formula, data = gam_data, method = "REML",
               select = TRUE),   # select=TRUE: automatisch nullify niet-significante smooths
    error = function(e) { cat("  GAM fout:", conditionMessage(e), "\n"); NULL }
  )
  if (is.null(gam_fit)) next

  # Performance
  pred_gam  <- predict(gam_fit, gam_data)
  r2_gam    <- cor(gam_data[[tgt_safe]], pred_gam)^2
  rmse_gam  <- sqrt(mean((gam_data[[tgt_safe]] - pred_gam)^2))
  dev_exp   <- summary(gam_fit)$dev.expl

  gam_results[[tgt]] <- data.table(
    target   = tgt,
    target_nl = target_names_dutch[tgt],
    r2       = r2_gam,
    rmse     = rmse_gam,
    dev_expl = dev_exp,
    n        = nrow(gam_data),
    top5_preds = paste(top5, collapse = ", ")
  )

  # Smooth plots per predictor -----------------------------------------------
  # Gebruik plot.gam-data via mgcv::plot.gam → capture via gratia indien beschikbaar,
  # anders handmatig via predict over een grid
  plot_list <- lapply(seq_along(top5_safe), function(i) {
    feat_safe <- top5_safe[i]
    feat_orig <- top5[i]
    feat_nl   <- nederlandse_namen[feat_orig]
    if (is.na(feat_nl)) feat_nl <- feat_orig

    x_seq   <- seq(min(gam_data[[feat_safe]], na.rm = TRUE),
                   max(gam_data[[feat_safe]], na.rm = TRUE),
                   length.out = 100)

    # Grid: varieer één predictor, rest op mediaan; gebruik veilige namen
    safe_pred_names <- safe_names[safe_names != tgt_safe]
    grid_df <- as.data.frame(lapply(safe_pred_names, function(v) {
      if (v == feat_safe) x_seq else rep(median(gam_data[[v]], na.rm = TRUE), 100)
    }))
    names(grid_df) <- safe_pred_names

    pred_obj       <- predict(gam_fit, newdata = grid_df, se.fit = TRUE)
    grid_df$fit    <- pred_obj$fit
    grid_df$se     <- pred_obj$se.fit
    grid_df$lo     <- grid_df$fit - 1.96 * grid_df$se
    grid_df$hi     <- grid_df$fit + 1.96 * grid_df$se
    grid_df$x_feat <- x_seq

    # Rug-data: gebruik originele kolomnaam via veilige naam
    rug_df <- data.frame(x = gam_data[[feat_safe]])

    ggplot(grid_df, aes(x = x_feat)) +
      geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#0072B2", alpha = 0.2) +
      geom_line(aes(y = fit), color = "#0072B2", linewidth = 1) +
      geom_rug(data = rug_df, aes(x = x),
               sides = "b", alpha = 0.3, length = unit(0.03, "npc")) +
      labs(
        title = feat_nl,
        x     = feat_nl,
        y     = paste("Effect op", target_names_dutch[tgt])
      ) +
      theme_minimal(base_size = 9) +
      theme(
        plot.title   = element_text(size = 8, face = "bold", hjust = 0.5),
        panel.border = element_rect(colour = "grey80", fill = NA, linewidth = 0.4)
      )
  })

  # Combineer in patchwork panel
  perf_str <- paste0(
    "GAM — ", target_names_dutch[tgt],
    "  |  R²: ", round(r2_gam * 100, 1), "%",
    "  |  Dev. verklaard: ", round(dev_exp * 100, 1), "%",
    "  |  RMSE: ", round(rmse_gam, 3), "  |  n=", nrow(gam_data)
  )

  panel <- wrap_plots(plot_list, nrow = 1) +
    plot_annotation(
      title    = perf_str,
      subtitle = "Smooth effecten met 95% betrouwbaarheidsband. Overige predictoren op mediaan gehouden.",
      theme    = theme(
        plot.title    = element_text(size = 10, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 8, hjust = 0.5, color = "grey40")
      )
    )

  gam_plots[[tgt]] <- panel

  outfile <- paste0("output/AlleGebieden/Tussenrapportage/GAM_smooths_", tgt, ".png")
  print(panel)
  ggsave(outfile, panel, width = 35, height = 10, units = "cm", dpi = 200)
  cat("  Opgeslagen:", outfile, "\n")

  # Residuals per waterschap ------------------------------------------------
  # Voeg waterschap toe aan gam_data (matcht op complete-cases rijen)
  gam_data$resid      <- residuals(gam_fit)
  gam_data$waterschap <- abio_proj[
    MeenemenDataAnalyse_totaal == 'ja' & complete.cases(abio_proj[, ..gam_vars]), waterschap
  ]

  # Sorteer op mediaan residu voor leesbaarheid
  ws_resid_order <- tapply(gam_data$resid, gam_data$waterschap, median, na.rm = TRUE)
  gam_data$waterschap <- factor(
    gam_data$waterschap,
    levels = names(sort(ws_resid_order))
  )

  # Voeg CV R² per waterschap toe als annotatie
  cv_r2_tgt <- cv_results[target == tgt & !is.na(r2),
    .(waterschap, cv_r2 = round(r2, 2), n_test)]

  p_resid <- ggplot(gam_data, aes(x = waterschap, y = resid, fill = waterschap)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey40", linewidth = 0.6) +
    geom_boxplot(alpha = 0.7, outlier.alpha = 0.4, outlier.size = 1) +
    geom_text(
      data = cv_r2_tgt,
      aes(x = waterschap, y = Inf,
          label = paste0("CV R²=", cv_r2, "\n(n=", n_test, ")")),
      vjust = 1.3, size = 2.5, color = "grey30", inherit.aes = FALSE
    ) +
    scale_fill_brewer(palette = "Set3", guide = "none") +
    labs(
      title    = paste0("GAM residuals per waterschap — ", target_names_dutch[tgt]),
      subtitle = "Systematische afwijking van 0 = gebiedsspecifiek effect niet gevangen door model",
      x        = NULL,
      y        = "Residu (werkelijk − voorspeld)"
    ) +
    theme_minimal(base_size = 10) +
    theme(
      axis.text.x      = element_text(angle = 45, hjust = 1),
      plot.title       = element_text(size = 10, face = "bold", hjust = 0.5),
      plot.subtitle    = element_text(size = 8, hjust = 0.5, color = "grey40"),
      panel.border     = element_rect(colour = "grey80", fill = NA, linewidth = 0.4)
    )

  resid_file <- paste0("output/AlleGebieden/Tussenrapportage/GAM_residuals_ws_", tgt, ".png")
  print(p_resid)
  ggsave(resid_file, p_resid, width = 20, height = 12, units = "cm", dpi = 200)
  cat("  Residuals opgeslagen:", resid_file, "\n")

  # By-waterschap smooth: s(top_predictor, by = waterschap) voor top predictor --
  # Alleen als er >= 4 waterschappen met >= 5 obs zijn
  ws_counts <- table(gam_data$waterschap)
  ws_enough <- names(ws_counts)[ws_counts >= 5]

  if (length(ws_enough) >= 4 && length(top5_safe) >= 1) {
    feat1_safe <- top5_safe[1]
    feat1_orig <- top5[1]
    feat1_nl   <- nederlandse_namen[feat1_orig]
    if (is.na(feat1_nl)) feat1_nl <- feat1_orig

    gam_data_by <- gam_data[gam_data$waterschap %in% ws_enough, ]
    gam_data_by$waterschap <- droplevels(gam_data_by$waterschap)

    by_formula <- as.formula(paste0(
      tgt_safe, ' ~ s(', feat1_safe, ', by = waterschap, k=', k_val, ') + ',
      's(lon, lat, bs="sos", k=', min(8, floor(nrow(gam_data_by) / 8)), ') + ',
      'waterschap'
    ))

    gam_by <- tryCatch(
      mgcv::gam(by_formula, data = gam_data_by, method = "REML"),
      error = function(e) { cat("  by-waterschap GAM fout:", conditionMessage(e), "\n"); NULL }
    )

    if (!is.null(gam_by)) {
      # Voorspelgrid per waterschap
      x_seq  <- seq(min(gam_data_by[[feat1_safe]], na.rm = TRUE),
                    max(gam_data_by[[feat1_safe]], na.rm = TRUE),
                    length.out = 80)

      by_grid <- rbindlist(lapply(ws_enough, function(ws) {
        grid_row <- as.data.frame(lapply(
          names(gam_data_by)[!names(gam_data_by) %in% c("resid", tgt_safe)],
          function(v) {
            if (v == feat1_safe)   x_seq
            else if (v == "waterschap") rep(ws, 80)
            else rep(median(gam_data_by[[v]], na.rm = TRUE), 80)
          }
        ))
        names(grid_row) <- names(gam_data_by)[!names(gam_data_by) %in% c("resid", tgt_safe)]
        grid_row$waterschap <- factor(ws, levels = levels(gam_data_by$waterschap))
        grid_row$x_feat <- x_seq
        grid_row
      }))

      pred_by        <- predict(gam_by, newdata = by_grid, se.fit = TRUE)
      by_grid$fit    <- pred_by$fit
      by_grid$lo     <- pred_by$fit - 1.96 * pred_by$se.fit
      by_grid$hi     <- pred_by$fit + 1.96 * pred_by$se.fit

      p_by <- ggplot(by_grid, aes(x = x_feat, color = waterschap, fill = waterschap)) +
        geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.12, color = NA) +
        geom_line(aes(y = fit), linewidth = 0.9) +
        scale_color_brewer(palette = "Set2", name = "Waterschap") +
        scale_fill_brewer(palette = "Set2", guide = "none") +
        labs(
          title    = paste0("Gebiedsspecifieke smooth: ", feat1_nl,
                            " → ", target_names_dutch[tgt]),
          subtitle = "Aparte smooth per waterschap. Divergentie = gebiedsspecifieke relatie.",
          x        = feat1_nl,
          y        = target_names_dutch[tgt]
        ) +
        theme_minimal(base_size = 10) +
        theme(
          plot.title    = element_text(size = 10, face = "bold", hjust = 0.5),
          plot.subtitle = element_text(size = 8, hjust = 0.5, color = "grey40"),
          panel.border  = element_rect(colour = "grey80", fill = NA, linewidth = 0.4),
          legend.position = "bottom"
        )

      by_file <- paste0("output/AlleGebieden/Tussenrapportage/GAM_by_ws_", tgt, ".png")
      print(p_by)
      ggsave(by_file, p_by, width = 18, height = 12, units = "cm", dpi = 200)
      cat("  By-waterschap smooth opgeslagen:", by_file, "\n")
    }
  }
}

# 4a. Overzicht GAM vs XGBoost performance ----------------------------------------
gam_summary <- rbindlist(gam_results)
gam_summary <- merge(
  gam_summary,
  performance_summary[, .(target, r2_test, rmse_test)],
  by = "target", all.x = TRUE
)
gam_summary[, r2_diff := r2 - r2_test]

cat("\n=== GAM vs XGBoost (testset) vergelijking ===\n")
print(gam_summary[, .(target_nl, n,
                       r2_gam   = round(r2 * 100, 1),
                       r2_xgb   = round(r2_test * 100, 1),
                       diff_pct = round(r2_diff * 100, 1),
                       dev_expl = round(dev_exp * 100, 1))])


# 4b. GAM: vegetatie vs. bodem-/waterbodemkwaliteit (handmatige predictorkeuze) --
## In tegenstelling tot sectie 4 (predictoren automatisch gekozen op basis van
## permutation importance) wordt hier gericht gekeken naar de relatie tussen
## vegetatie-doelvariabelen en een vooraf gekozen, inhoudelijk relevante set
## bodem-/waterbodemvariabelen:
##  - Oeverindex          ~ P-AL en N-mineraal in de oever (0-25 cm)
##  - Soortensamenstelling Hydrofyten ~ P-AL, ammonium en N-mineraal in het slib
## Dezelfde GAM-opzet als sectie 4 (mgcv::gam met REML, 2D ruimtelijke smooth
## lon/lat), maar met deze handmatige predictorlijst i.p.v. de automatische
## top-5 permutation-selectie.
veg_bodem_targets <- list(
  "oeverindex" = c(
    "P-AL mg p2o5/100g_OR_25",
    "N_mineraal_OR_25"
  ),
  "Soortensamenstelling Hydrofyten" = c(
    "P-AL mg p2o5/100g_SB",
    "N-NH4_CC_mg/kg_SB",
    "N_mineraal_SB"
  )
)

# Nederlandse namen voor de (deels nieuwe) predictoren in deze sectie; wordt
# toegevoegd aan de bestaande nederlandse_namen-lookup zodat build_kantelpunt_panel-
# achtige plotcode (en de labels hieronder) er ook gebruik van kunnen maken.
nederlandse_namen["P-AL mg p2o5/100g_OR_25"] <- "P-AL oever 0-25cm (mg P2O5/100g)"
nederlandse_namen["N_mineraal_OR_25"]        <- "N-mineraal oever 0-25cm (mg/kg)"
nederlandse_namen["P-AL mg p2o5/100g_SB"]    <- "P-AL slib (mg P2O5/100g)"
nederlandse_namen["N-NH4_CC_mg/kg_SB"]       <- "Ammonium slib (mg/kg)"
nederlandse_namen["N_mineraal_SB"]           <- "N-mineraal slib (mg/kg)"

veg_bodem_results <- list()
veg_bodem_plots   <- list()

for (tgt in names(veg_bodem_targets)) {
  if (!tgt %in% colnames(abio_proj)) next
  cat("GAM (vegetatie-bodemkwaliteit) voor:", tgt, "\n")

  preds <- veg_bodem_targets[[tgt]]
  preds <- preds[preds %in% colnames(abio_proj)]
  if (length(preds) == 0) next

  gam_vars <- unique(c(tgt, preds, "lon", "lat"))
  # Zelfde inclusiefilter als XGBoost/RF (MeenemenDataAnalyse_totaal == 'ja')
  gam_data <- as.data.frame(abio_proj[
    MeenemenDataAnalyse_totaal == 'ja' & complete.cases(abio_proj[, ..gam_vars]),
    ..gam_vars
  ])

  if (nrow(gam_data) < 20) {
    cat("  Te weinig complete waarnemingen (n =", nrow(gam_data), "), overgeslagen.\n")
    next
  }

  orig_names <- names(gam_data)
  safe_names <- make.names(orig_names, unique = TRUE)
  names(gam_data) <- safe_names

  name_map <- setNames(safe_names, orig_names)

  tgt_safe   <- name_map[tgt]
  preds_safe <- name_map[preds]

  gam_data[[tgt_safe]] <- as.numeric(gam_data[[tgt_safe]])

  k_val <- min(5, floor(nrow(gam_data) / 10))

  smooth_terms <- paste0('s(', preds_safe, ', k=', k_val, ')', collapse = ' + ')
  spatial_term <- paste0('s(lon, lat, bs="sos", k=', min(10, floor(nrow(gam_data) / 8)), ')')
  gam_formula  <- as.formula(paste(tgt_safe, '~', smooth_terms, '+', spatial_term))

  gam_fit <- tryCatch(
    mgcv::gam(gam_formula, data = gam_data, method = "REML", select = TRUE),
    error = function(e) { cat("  GAM fout:", conditionMessage(e), "\n"); NULL }
  )
  if (is.null(gam_fit)) next

  pred_gam <- predict(gam_fit, gam_data)
  r2_gam   <- cor(gam_data[[tgt_safe]], pred_gam)^2
  rmse_gam <- sqrt(mean((gam_data[[tgt_safe]] - pred_gam)^2))
  dev_exp  <- summary(gam_fit)$dev.expl

  veg_bodem_results[[tgt]] <- data.table(
    target      = tgt,
    target_nl   = target_names_dutch[tgt],
    r2          = r2_gam,
    rmse        = rmse_gam,
    dev_expl    = dev_exp,
    n           = nrow(gam_data),
    predictoren = paste(preds, collapse = ", ")
  )

  # Smooth-plots per predictor (zelfde opzet als sectie 4: overige predictoren
  # en de ruimtelijke smooth op mediaan/centrum gehouden) -------------------
  plot_list <- lapply(seq_along(preds_safe), function(i) {
    feat_safe <- preds_safe[i]
    feat_orig <- preds[i]
    feat_nl   <- nederlandse_namen[feat_orig]
    if (is.na(feat_nl)) feat_nl <- feat_orig

    x_seq <- seq(min(gam_data[[feat_safe]], na.rm = TRUE),
                 max(gam_data[[feat_safe]], na.rm = TRUE),
                 length.out = 100)

    safe_pred_names <- safe_names[safe_names != tgt_safe]
    grid_df <- as.data.frame(lapply(safe_pred_names, function(v) {
      if (v == feat_safe) x_seq else rep(median(gam_data[[v]], na.rm = TRUE), 100)
    }))
    names(grid_df) <- safe_pred_names

    pred_obj       <- predict(gam_fit, newdata = grid_df, se.fit = TRUE)
    grid_df$fit    <- pred_obj$fit
    grid_df$se     <- pred_obj$se.fit
    grid_df$lo     <- grid_df$fit - 1.96 * grid_df$se
    grid_df$hi     <- grid_df$fit + 1.96 * grid_df$se
    grid_df$x_feat <- x_seq

    rug_df <- data.frame(x = gam_data[[feat_safe]])

    ggplot(grid_df, aes(x = x_feat)) +
      geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#009E73", alpha = 0.2) +
      geom_line(aes(y = fit), color = "#009E73", linewidth = 1) +
      geom_rug(data = rug_df, aes(x = x),
               sides = "b", alpha = 0.3, length = unit(0.03, "npc")) +
      labs(
        title = feat_nl,
        x     = feat_nl,
        y     = paste("Effect op", target_names_dutch[tgt])
      ) +
      theme_minimal(base_size = 9) +
      theme(
        plot.title   = element_text(size = 8, face = "bold", hjust = 0.5),
        panel.border = element_rect(colour = "grey80", fill = NA, linewidth = 0.4)
      )
  })

  perf_str <- paste0(
    "GAM (bodem-/waterbodemkwaliteit) — ", target_names_dutch[tgt],
    "  |  R²: ", round(r2_gam * 100, 1), "%",
    "  |  Dev. verklaard: ", round(dev_exp * 100, 1), "%",
    "  |  RMSE: ", round(rmse_gam, 3), "  |  n=", nrow(gam_data)
  )

  panel <- wrap_plots(plot_list, nrow = 1) +
    plot_annotation(
      title    = perf_str,
      subtitle = "Smooth effecten met 95% betrouwbaarheidsband (+ 2D ruimtelijke smooth lon/lat, niet getoond). Overige predictoren op mediaan gehouden.",
      theme    = theme(
        plot.title    = element_text(size = 10, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 8, hjust = 0.5, color = "grey40")
      )
    )

  veg_bodem_plots[[tgt]] <- panel

  outfile <- paste0("output/AlleGebieden/Tussenrapportage/GAM_vegetatie_bodemkwaliteit_", gsub("[^A-Za-z0-9]", "_", tgt), ".png")
  print(panel)
  ggsave(outfile, panel, width = 30, height = 10, units = "cm", dpi = 200)
  cat("  Opgeslagen:", outfile, "\n")
}

veg_bodem_summary <- rbindlist(veg_bodem_results)
if (nrow(veg_bodem_summary) > 0) {
  veg_bodem_summary <- merge(
    veg_bodem_summary,
    performance_summary[, .(target, r2_test, rmse_test)],
    by = "target", all.x = TRUE
  )
  veg_bodem_summary[, r2_diff := r2 - r2_test]

  cat("\n=== GAM vegetatie-bodemkwaliteit vs XGBoost (testset) vergelijking ===\n")
  print(veg_bodem_summary[, .(target_nl, predictoren, n,
                               r2_gam   = round(r2 * 100, 1),
                               r2_xgb   = round(r2_test * 100, 1),
                               dev_expl = round(dev_expl * 100, 1))])
}


# 4c. GAM: effect van beheervariabelen op erosie- en vernattingsrisico-index ------
## Andere aanpak dan sectie 4/4b: hier geen XGBoost-tegenhanger (erosieindex en
## vernattingsrisico_index zijn geen XGBoost-doelvariabelen, zie target_vars),
## dus is er geen testset-R² om tegen af te zetten; de gerapporteerde R² is
## in-sample, net als bij de andere GAM's in dit script.
## Doelvariabelen: erosieindex en vernattingsrisico_index (beide berekend in
## main_veest.R, zie Methoden). Voorspellers: dezelfde zes beheervariabelen
## als bij "Beheervariabelen per waterschap" hierboven, minus de
## bemestingsvrije zone (niet expliciet gevraagd voor deze analyse).
beheer_gam_targets <- c("erosieindex", "vernattingsrisico_index")
beheer_gam_target_nl <- c(
  "erosieindex"             = "Erosieindex",
  "vernattingsrisico_index" = "Vernattingsrisico-index"
)
beheer_gam_preds <- c(
  "Methode_toedienen_dierlijke_mest",
  "Maaifrequentie_bemestingsvrije_zone_per_jaar",
  "Maaifrequentie_oever_per_jaar",
  "koebelasting_drinkende_koeien",
  "Baggermoment_maand",
  "Baggerfrequentie_per_jaar"
)
beheer_gam_preds_nl <- c(
  "Methode_toedienen_dierlijke_mest" = "Methode mesttoediening (0-5)",
  "Maaifrequentie_bemestingsvrije_zone_per_jaar"  = "Maaifrequentie bemestingsvrije zone (p/jr)",
  "Maaifrequentie_oever_per_jaar"    = "Maaifrequentie oever (p/jr)",
  "koebelasting_drinkende_koeien"    = "Koebelasting (koeien/100 m)",
  "Baggermoment_maand"               = "Baggermoment (maand gem.)",
  "Baggerfrequentie_per_jaar"        = "Baggerfrequentie (p/jr)"
)
# Toevoegen aan de bestaande Nederlandse-namen-lookup zodat de smooth-plots
# hieronder er gebruik van kunnen maken, en zodat de doelvariabelen ook een
# leesbare naam hebben (analoog aan target_names_dutch elders in dit script).
nederlandse_namen[names(beheer_gam_preds_nl)] <- beheer_gam_preds_nl

beheer_gam_preds_avail <- beheer_gam_preds[beheer_gam_preds %in% colnames(abio_proj)]

beheer_gam_results    <- list()
beheer_gam_plots      <- list()
beheer_gam_terms_list <- list()

for (tgt in beheer_gam_targets) {
  if (!tgt %in% colnames(abio_proj)) next
  cat("GAM (beheervariabelen) voor:", tgt, "\n")

  # Zelfde inclusiefilter als XGBoost/RF (MeenemenDataAnalyse_totaal == 'ja')
  gam_vars <- unique(c(tgt, beheer_gam_preds_avail, "lon", "lat"))
  gam_data <- as.data.frame(abio_proj[
    MeenemenDataAnalyse_totaal == 'ja' & complete.cases(abio_proj[, ..gam_vars]),
    ..gam_vars
  ])

  if (nrow(gam_data) < 20) {
    cat("  Te weinig complete waarnemingen (n =", nrow(gam_data), "), overgeslagen.\n")
    next
  }

  orig_names <- names(gam_data)
  safe_names <- make.names(orig_names, unique = TRUE)
  names(gam_data) <- safe_names

  name_map <- setNames(safe_names, orig_names)

  tgt_safe   <- name_map[tgt]
  preds_safe <- name_map[beheer_gam_preds_avail]

  gam_data[[tgt_safe]] <- as.numeric(gam_data[[tgt_safe]])

  k_val <- min(5, floor(nrow(gam_data) / 10))

  smooth_terms <- paste0('s(', preds_safe, ', k=', k_val, ')', collapse = ' + ')
  spatial_term <- paste0('s(lon, lat, bs="sos", k=', min(10, floor(nrow(gam_data) / 8)), ')')
  gam_formula  <- as.formula(paste(tgt_safe, '~', smooth_terms, '+', spatial_term))

  gam_fit <- tryCatch(
    mgcv::gam(gam_formula, data = gam_data, method = "REML", select = TRUE),
    error = function(e) { cat("  GAM fout:", conditionMessage(e), "\n"); NULL }
  )
  if (is.null(gam_fit)) next

  pred_gam <- predict(gam_fit, gam_data)
  r2_gam   <- cor(gam_data[[tgt_safe]], pred_gam)^2
  rmse_gam <- sqrt(mean((gam_data[[tgt_safe]] - pred_gam)^2))
  dev_exp  <- summary(gam_fit)$dev.expl

  # Significantie per smooth-term (uit de mgcv-summary): laat zien welke
  # beheervariabelen door select=TRUE niet naar nul zijn getrokken.
  smry <- summary(gam_fit)
  s_table <- as.data.table(smry$s.table, keep.rownames = "term")
  s_table[, predictor_safe := gsub("^s\\(|\\)$", "", term)]
  s_table[, predictor := names(preds_safe)[match(predictor_safe, preds_safe)]]
  s_table[is.na(predictor), predictor := "lon,lat (ruimtelijk)"]
  s_table[, predictor_nl := fifelse(
    predictor == "lon,lat (ruimtelijk)", predictor, nederlandse_namen[predictor]
  )]

  beheer_gam_results[[tgt]] <- data.table(
    target      = tgt,
    target_nl   = beheer_gam_target_nl[tgt],
    r2          = r2_gam,
    rmse        = rmse_gam,
    dev_expl    = dev_exp,
    n           = nrow(gam_data),
    predictoren = paste(beheer_gam_preds_avail, collapse = ", ")
  )

  # Richting van elk beheereffect (teken van de correlatie tussen voorspeller en
  # zijn partiële effect), t.b.v. de interpretatiecontrole in het rapport
  pt <- predict(gam_fit, type = "terms")
  s_table[, richting := vapply(seq_len(.N), function(i) {
    if (predictor[i] == "lon,lat (ruimtelijk)" || !term[i] %in% colnames(pt)) return(NA_character_)
    r <- suppressWarnings(cor(gam_data[[predictor_safe[i]]], pt[, term[i]]))
    if (is.na(r)) NA_character_ else if (r > 0) "+" else "-"
  }, character(1))]
  beheer_gam_terms_list[[tgt]] <- copy(s_table)[, target_nl := beheer_gam_target_nl[tgt]]

  cat("  Significantie per smooth-term:\n")
  print(s_table[, .(predictor_nl, edf = round(`edf`, 2), p_waarde = round(`p-value`, 4))])

  # Smooth-plots per beheervariabele (analoog aan sectie 4/4b) --------------
  plot_list <- lapply(seq_along(preds_safe), function(i) {
    feat_safe <- preds_safe[i]
    feat_orig <- beheer_gam_preds_avail[i]
    feat_nl   <- nederlandse_namen[feat_orig]
    if (is.na(feat_nl)) feat_nl <- feat_orig

    x_seq <- seq(min(gam_data[[feat_safe]], na.rm = TRUE),
                 max(gam_data[[feat_safe]], na.rm = TRUE),
                 length.out = 100)

    safe_pred_names <- safe_names[safe_names != tgt_safe]
    grid_df <- as.data.frame(lapply(safe_pred_names, function(v) {
      if (v == feat_safe) x_seq else rep(median(gam_data[[v]], na.rm = TRUE), 100)
    }))
    names(grid_df) <- safe_pred_names

    pred_obj       <- predict(gam_fit, newdata = grid_df, se.fit = TRUE)
    grid_df$fit    <- pred_obj$fit
    grid_df$se     <- pred_obj$se.fit
    grid_df$lo     <- grid_df$fit - 1.96 * grid_df$se
    grid_df$hi     <- grid_df$fit + 1.96 * grid_df$se
    grid_df$x_feat <- x_seq

    rug_df <- data.frame(x = gam_data[[feat_safe]])

    # p-waarde van deze smooth-term erbij in de titel, als leeshulp bij een
    # (bijna) vlakke lijn (= niet-significante term, weggepenaliseerd).
    p_val <- s_table[predictor == feat_orig, `p-value`]
    p_lab <- if (length(p_val) == 1 && !is.na(p_val)) {
      paste0(" (p=", formatC(p_val, format = "f", digits = 3), ")")
    } else ""

    ggplot(grid_df, aes(x = x_feat)) +
      geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#0072B2", alpha = 0.2) +
      geom_line(aes(y = fit), color = "#0072B2", linewidth = 1) +
      geom_rug(data = rug_df, aes(x = x),
               sides = "b", alpha = 0.3, length = unit(0.03, "npc")) +
      labs(
        title = paste0(feat_nl, p_lab),
        x     = feat_nl,
        y     = paste("Effect op", beheer_gam_target_nl[tgt])
      ) +
      theme_minimal(base_size = 9) +
      theme(
        plot.title   = element_text(size = 8, face = "bold", hjust = 0.5),
        panel.border = element_rect(colour = "grey80", fill = NA, linewidth = 0.4)
      )
  })

  perf_str <- paste0(
    "GAM (beheervariabelen) — ", beheer_gam_target_nl[tgt],
    "  |  R² (in-sample): ", round(r2_gam * 100, 1), "%",
    "  |  Dev. verklaard: ", round(dev_exp * 100, 1), "%",
    "  |  RMSE: ", round(rmse_gam, 3), "  |  n=", nrow(gam_data)
  )

  panel <- wrap_plots(plot_list, nrow = 1) +
    plot_annotation(
      title    = perf_str,
      subtitle = "Smooth effecten met 95% betrouwbaarheidsband (+ 2D ruimtelijke smooth lon/lat, niet getoond). Overige predictoren op mediaan gehouden; p-waarde in paneeltitel = significantie van de smooth-term.",
      theme    = theme(
        plot.title    = element_text(size = 10, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 8, hjust = 0.5, color = "grey40")
      )
    )

  beheer_gam_plots[[tgt]] <- panel

  outfile <- paste0("output/AlleGebieden/Tussenrapportage/GAM_beheervariabelen_", tgt, ".png")
  print(panel)
  ggsave(outfile, panel, width = 32, height = 10, units = "cm", dpi = 200)
  cat("  Opgeslagen:", outfile, "\n")
}

beheer_gam_summary <- rbindlist(beheer_gam_results)
# edf en p-waarde per smooth-term (incl. ruimtelijke term) van het volledige model
beheer_gam_terms   <- rbindlist(beheer_gam_terms_list)
if (nrow(beheer_gam_summary) > 0) {
  cat("\n=== GAM beheervariabelen: overzicht ===\n")
  print(beheer_gam_summary[, .(target_nl, predictoren, n,
                                r2_gam   = round(r2 * 100, 1),
                                dev_expl = round(dev_expl * 100, 1))])
}

# 4d. GAM beheervariabelen zonder ruimtelijke term: bovengrens beheereffect ----
## De GAM's in 4c bevatten een 2D ruimtelijke smooth s(lon,lat) die
## gebiedseffecten opvangt. Omdat de zes beheervariabelen sterk geclusterd
## zijn per gebied (zie sectie "Beheervariabelen per waterschap"; eta^2
## tussen gebieden 0.43-0.61) en gebied vrijwel samenvalt met lon/lat
## (eta^2 ~ 0.999), is er sterke concurvity tussen de ruimtelijke term en
## de beheertermen. Hierdoor worden de beheertermen in het volledige model
## (4c) door select=TRUE (nagenoeg) weggepenaliseerd, ook al zit er mogelijk
## een deel gebiedsgebonden beheer"effect" verscholen in de ruimtelijke term.
## Om een (optimistische) bovengrens te krijgen van wat beheer maximaal zou
## kunnen verklaren, herhalen we dezelfde GAM's zonder s(lon,lat). Deze
## bovengrens verwart locatie- en beheereffecten (kan niet onderscheiden of
## het gebied of het beheer verantwoordelijk is) en moet dus niet worden
## geinterpreteerd als een gezuiverd beheereffect.
beheer_gam_nospatial_results <- list()

for (tgt in beheer_gam_targets) {
  if (!tgt %in% colnames(abio_proj)) next
  cat("GAM (beheervariabelen, zonder ruimtelijke term) voor:", tgt, "\n")

  # Zelfde inclusiefilter als XGBoost/RF (MeenemenDataAnalyse_totaal == 'ja')
  gam_vars <- unique(c(tgt, beheer_gam_preds_avail, "lon", "lat"))
  gam_data <- as.data.frame(abio_proj[
    MeenemenDataAnalyse_totaal == 'ja' & complete.cases(abio_proj[, ..gam_vars]),
    ..gam_vars
  ])

  if (nrow(gam_data) < 20) {
    cat("  Te weinig complete waarnemingen (n =", nrow(gam_data), "), overgeslagen.\n")
    next
  }

  orig_names <- names(gam_data)
  safe_names <- make.names(orig_names, unique = TRUE)
  names(gam_data) <- safe_names
  name_map <- setNames(safe_names, orig_names)

  tgt_safe   <- name_map[tgt]
  preds_safe <- name_map[beheer_gam_preds_avail]
  gam_data[[tgt_safe]] <- as.numeric(gam_data[[tgt_safe]])

  k_val <- min(5, floor(nrow(gam_data) / 10))
  smooth_terms <- paste0('s(', preds_safe, ', k=', k_val, ')', collapse = ' + ')
  gam_formula_nospatial <- as.formula(paste(tgt_safe, '~', smooth_terms))

  gam_fit_nospatial <- tryCatch(
    mgcv::gam(gam_formula_nospatial, data = gam_data, method = "REML", select = TRUE),
    error = function(e) { cat("  GAM fout:", conditionMessage(e), "\n"); NULL }
  )
  if (is.null(gam_fit_nospatial)) next

  pred_gam <- predict(gam_fit_nospatial, gam_data)
  r2_gam   <- cor(gam_data[[tgt_safe]], pred_gam)^2
  dev_exp  <- summary(gam_fit_nospatial)$dev.expl

  smry <- summary(gam_fit_nospatial)
  s_table <- as.data.table(smry$s.table, keep.rownames = "term")
  s_table[, predictor_safe := gsub("^s\\(|\\)$", "", term)]
  s_table[, predictor := names(preds_safe)[match(predictor_safe, preds_safe)]]
  s_table[, predictor_nl := nederlandse_namen[predictor]]

  beheer_gam_nospatial_results[[tgt]] <- list(
    summary = data.table(
      target      = tgt,
      target_nl   = beheer_gam_target_nl[tgt],
      r2          = r2_gam,
      dev_expl    = dev_exp,
      n           = nrow(gam_data),
      predictoren = paste(beheer_gam_preds_avail, collapse = ", ")
    ),
    s_table = s_table
  )
}

beheer_gam_nospatial_summary <- rbindlist(lapply(beheer_gam_nospatial_results, `[[`, "summary"))
beheer_gam_nospatial_stable  <- rbindlist(
  lapply(names(beheer_gam_nospatial_results), function(tgt) {
    dt <- beheer_gam_nospatial_results[[tgt]]$s_table
    dt[, target_nl := beheer_gam_target_nl[tgt]]
    dt
  })
)
if (nrow(beheer_gam_nospatial_summary) > 0) {
  cat("\n=== GAM beheervariabelen zonder ruimtelijke term: overzicht (bovengrens) ===\n")
  print(beheer_gam_nospatial_summary[, .(target_nl, n,
                                          r2_gam   = round(r2 * 100, 1),
                                          dev_expl = round(dev_expl * 100, 1))])
}


# 5. Random Forest analyse met ruimtelijke cross-validatie ----------------------
## Zelfde target- en predictorvariabelen als sectie 3 (XGBoost)
## Ruimtelijke CV: leave-one-waterschap-out (analoog aan sectie 3)
## Package: ranger (snelle RF-implementatie, ondersteunt importance = "permutation")

library(ranger)
library(patchwork)
## ---------- herstel target/predictor definities (kunnen overschreven zijn in sectie 4) ----------
rf_target_vars <- c(
  "n_soorten_oev_zone2", "oeverindex", "Soortensamenstelling Helofyten",
  "waterzone_1_subm_tot_perc", "n_soorten_sub_zone1", "Soortensamenstelling Hydrofyten",
  "draagkracht_oever", "slib_redox_pH7", "P-AL mg p2o5/100g_SB", "max_slib"
)

rf_target_names_dutch <- c(
  "waterzone_1_subm_tot_perc"       = "Bedekking ondergedoken planten (%)",
  "n_soorten_oev_zone2"             = "Aantal oeversoorten",
  "oeverindex"                      = "Oeverindex",
  "n_soorten_sub_zone1"             = "Aantal waterplantensoorten",
  "Soortensamenstelling Helofyten"  = "Soortensamenstelling Helofyten",
  "Soortensamenstelling Hydrofyten" = "Soortensamenstelling Hydrofyten",
  "draagkracht_oever"               = "Draagkracht oever (MPa)",
  "slib_redox_pH7"                  = "Redox slib bij pH7 (mV)",
  "P-AL mg p2o5/100g_SB"           = "P-AL slib (mg P2O5/100g)",
  "max_slib"                        = "Slibdikte (m)"
)

# Identiek aan cols_corr in sectie 3 (XGBoost) zodat beide modellen
# op dezelfde rijen en predictoren worden vergeleken
rf_cols_corr <- cols_corr

rf_nederlandse_namen <- c(
  "drglg"                          = "Drooglegging (m)",
  "max_wtd"                        = "Maximale waterdiepte (m)",
  "zichtdiepte"                    = "Doorzicht/waterdiepte",
  "max_slib"                       = "Maximale slibdikte (m)",
  "watbte"                         = "Waterbreedte (m)",
  "oeverzone_2b_breedte_cm"        = "Breedte oevervegetatiezone 2b (cm)",
  "oeverzone_2b_kaal_perc"         = "Bedekking kale oever zone 2b (%)",
  "holleoever"                     = "Onderholling (cm)",
  "tldk_wtrwtr_perc"               = "Taludhoek onder waterlijn (%)",
  "tldk_oevrwtr_perc"              = "Taludhoek oever (%)",
  "slib_redox_pH7"                 = "Redox slib bij pH7 (mV)",
  "slib_pH"                        = "pH slib",
  "oevbte"                         = "Oeverbreedte (m)",
  "veentype_num"                   = "Veentype (numeriek)",
  "Z_CLAY_SA_OR_25"                = "Kleigehalte 25cm (%)",
  "OS_perc_OR_25"                  = "Organisch stofgehalte 25cm (%)",
  "CEC_CO_mmol+/kg_OR_25"         = "Cation Exchange Capacity (mmol+/kg)",
  "draagkracht_oever"              = "Draagkracht oever (MPa)",
  "dieptebin_min"                  = "Diepte laagste draagkracht (m)",
  "draagkracht_perceel"            = "Draagkracht perceel (MPa)",
  "water_pH"                       = "Water pH",
  "watertemp_C"                    = "Watertemperatuur (°C)",
  "Cl_µmol/l_PW"                  = "Chloride poriewater (µmol/l)",
  "NH4_µmol/l_PW"                 = "Ammonium poriewater (µmol/l)",
  "P-AL mg p2o5/100g_SB"          = "P-AL slib (mg P2O5/100g)",
  "feP_PW"                         = "FeP (mol/mol)",
  "Baggerfrequentie_per_jaar"      = "Baggerfrequentie per jaar",
  "Baggermoment_maand"             = "Baggermoment (maand)",
  "Maaifrequentie_oever_per_jaar"  = "Maaifrequentie oever per jaar",
  "Methode_toedienen_dierlijke_mest" = "Methode toedienen dierlijke mest",
  "koebelasting_drinkende_koeien"  = "Koebelasting drinkende koeien (koeien/100 m oever)",
  "koeien_drinken_correctie"       = "Koeien drinken correctie",
  "vernat_loc"                     = "Vernatting locatie",
  "afscheur_opp"       = "Oppervlak afscheurende oever (m2/m oever)",
  "kraggevorming_flag"             = "Kraggevorming (ja/nee)",
  "oeverzone_2b_grillig"           = "Grilligheid oeverlijn zone 2b"
)

rf_rmse_units <- c(
  "waterzone_1_subm_tot_perc"       = "%",
  "n_soorten_oev_zone2"             = "soorten",
  "n_soorten_sub_zone1"             = "soorten",
  "draagkracht_oever"               = "MPa",
  "slib_redox_pH7"                  = "mV",
  "max_slib"                        = "m",
  "oeverindex"                      = "-",
  "Soortensamenstelling Helofyten"  = "-",
  "Soortensamenstelling Hydrofyten" = "-",
  "P-AL mg p2o5/100g_SB"           = "mg P2O5/100g"
)

## ---------- hulpfunctie: data voorbereiden voor één target ----------
rf_prepare_data <- function(target, data, predictors) {
  model_vars <- c(target, predictors)
  model_vars <- model_vars[model_vars %in% colnames(data)]

  df <- as.data.frame(data[, ..model_vars])

  # Karakter-/factor-kolommen naar numeriek
  char_cols <- names(df)[sapply(df, function(x) is.character(x) | is.factor(x))]
  for (col in char_cols) df[[col]] <- as.numeric(as.factor(df[[col]]))

  # Verwijder rijen met NA in target of predictoren
  df <- df[complete.cases(df), ]
  df
}

## ---------- 1) RF modellen trainen (60 / 20 / 20 split) ----------
# Split: 60% train → model leren
#        20% validatie → onafhankelijke tussentijdse evaluatie
#        20% test      → finale, eenmalige evaluatie
# De validatieset is hier niet gebruikt voor hyperparameter-tuning,
# maar maakt het mogelijk om overfit te signaleren vóórdat de testset
# wordt bekeken (train ≫ val wijst op overfit; val ≈ test is gezond).

set.seed(5823)

rf_models          <- list()
rf_performance     <- list()
rf_importance_all  <- list()

rmse_fn <- function(y, yhat) sqrt(mean((y - yhat)^2, na.rm = TRUE))
r2_fn   <- function(y, yhat) {
  ss_res <- sum((y - yhat)^2, na.rm = TRUE)
  ss_tot <- sum((y - mean(y, na.rm = TRUE))^2, na.rm = TRUE)
  if (ss_tot == 0) NA_real_ else 1 - ss_res / ss_tot
}

for (target in rf_target_vars) {
  if (!target %in% colnames(abio_proj)) next
  cat("RF training voor:", target, "\n")

  preds <- rf_cols_corr[!rf_cols_corr %in% target & rf_cols_corr %in% colnames(abio_proj)]
  # Zelfde basisfilter als bij XGBoost (create_xgb_model hierboven): alleen
  # rijen met MeenemenDataAnalyse_totaal == 'ja' (proefbehandelingen/dubbele
  # metingen per sloot uitgesloten), zodat XGBoost en RF op dezelfde rijen
  # worden getraind en getest en de testset-R² vergelijkbaar is.
  df    <- rf_prepare_data(target, abio_proj[MeenemenDataAnalyse_totaal == 'ja', ], preds)
  if (nrow(df) < 30) next

  # Drie-weg split
  n         <- nrow(df)
  idx       <- sample(n)
  train_end <- floor(0.6 * n)
  val_end   <- floor(0.8 * n)

  train_df <- df[idx[1:train_end], ]
  val_df   <- df[idx[(train_end + 1):val_end], ]
  test_df  <- df[idx[(val_end + 1):n], ]

  # ranger verwacht kolomnamen zonder speciale tekens in de formula →
  # gebruik dependent.variable.name + data
  safe_target <- make.names(target)
  names(train_df)[names(train_df) == target] <- safe_target
  names(val_df  )[names(val_df)   == target] <- safe_target
  names(test_df )[names(test_df)  == target] <- safe_target

  rf_fit <- ranger(
    dependent.variable.name = safe_target,
    data                    = train_df,
    num.trees               = 500,
    mtry                    = max(1L, floor(sqrt(ncol(train_df) - 1))),
    min.node.size           = 5,
    importance              = "permutation",
    seed                    = 5823
  )

  ## Los tweede fit (zelfde hyperparameters/seed, dus dezelfde bomen) puur om
  ## ook de impurity_corrected ("gain"-achtige) importance te berekenen. Deze
  ## kan niet gecombineerd worden met importance = "permutation" in één
  ## ranger-fit; impurity_corrected corrigeert (i.t.t. gewone impurity) voor
  ## de bias richting variabelen met veel unieke waarden/niveaus.
  rf_fit_impurity <- ranger(
    dependent.variable.name = safe_target,
    data                    = train_df,
    num.trees               = 500,
    mtry                    = max(1L, floor(sqrt(ncol(train_df) - 1))),
    min.node.size           = 5,
    importance              = "impurity_corrected",
    seed                    = 5823
  )

  pred_val  <- predict(rf_fit, data = val_df )$predictions
  pred_test <- predict(rf_fit, data = test_df)$predictions

  rf_models[[target]]      <- rf_fit
  rf_performance[[target]] <- data.table(
    target     = target,
    r2_oob     = rf_fit$r.squared,
    rmse_oob   = sqrt(rf_fit$prediction.error),
    r2_val     = r2_fn(val_df[[safe_target]],   pred_val),
    rmse_val   = rmse_fn(val_df[[safe_target]],  pred_val),
    r2_test    = r2_fn(test_df[[safe_target]],  pred_test),
    rmse_test  = rmse_fn(test_df[[safe_target]], pred_test),
    n_train    = nrow(train_df),
    n_val      = nrow(val_df),
    n_test     = nrow(test_df)
  )

  # Variable importance (permutation + impurity_corrected "gain") → top 10
  # per maat, samengevoegd in lang formaat.
  imp_vec     <- rf_fit$variable.importance
  imp_vec_gain <- rf_fit_impurity$variable.importance
  imp_dt_perm <- data.table(
    Feature    = names(imp_vec),
    Importance = imp_vec,
    imp_type   = "Permutation",
    target_var = target
  )[order(-Importance)][1:min(.N, 10)]
  imp_dt_gain <- data.table(
    Feature    = names(imp_vec_gain),
    Importance = imp_vec_gain,
    imp_type   = "Gain (impurity)",
    target_var = target
  )[order(-Importance)][1:min(.N, 10)]
  imp_dt <- rbind(imp_dt_perm, imp_dt_gain)
  imp_dt[, Nederlandse_naam := rf_nederlandse_namen[Feature]]
  imp_dt[is.na(Nederlandse_naam), Nederlandse_naam := Feature]
  rf_importance_all[[target]] <- imp_dt
}

rf_perf_summary <- rbindlist(rf_performance)
cat("\n=== Random Forest – OOB / validatie / testset prestaties ===\n")
print(rf_perf_summary[, .(
  target,
  r2_oob   = round(r2_oob  * 100, 1),
  r2_val   = round(r2_val  * 100, 1),
  r2_test  = round(r2_test * 100, 1),
  rmse_val  = round(rmse_val,  3),
  rmse_test = round(rmse_test, 3),
  n_train, n_val, n_test
)])

## ---------- 2) VIP plot Random Forest ----------
all_rf_importance <- rbindlist(rf_importance_all)
all_rf_importance[, target_dutch := rf_target_names_dutch[target_var]]
all_rf_importance[, rmse_unit    := rf_rmse_units[target_var]]
all_rf_importance <- merge(
  all_rf_importance,
  rf_perf_summary[, .(target, r2_test, rmse_test)],
  by.x = "target_var", by.y = "target", all.x = TRUE
)
all_rf_importance[, plot_title := paste0(
  target_dutch, "\nR²: ", round(r2_test * 100, 1),
  "% | RMSE: ", round(rmse_test, 3), " ", rmse_unit
)]

# Correlatierichting (Pearson) voor kleur
all_rf_importance[, correlation_direction := mapply(
  function(tgt, feat) {
    tryCatch({
      if (!tgt %in% colnames(abio_proj) || !feat %in% colnames(abio_proj)) return(NA_character_)
      corr <- cor(as.numeric(abio_proj[[tgt]]), as.numeric(abio_proj[[feat]]), use = "complete.obs")
      ifelse(corr > 0, "+", "-")
    }, error = function(e) NA_character_)
  },
  tgt  = target_var,
  feat = Feature,
  USE.NAMES = FALSE
)]

# Sorteer per facet (target x importantiemaat) op importance; feat_label
# combineert target, maat en featurenaam zodat elk paneel zijn eigen
# gesorteerde as krijgt (zelfde truc als bij de losse VIP-plots).
plot_rf_vip <- all_rf_importance[!is.na(correlation_direction)][
  order(target_var, imp_type, Importance)
][, feat_label := factor(
  paste0(target_var, "__", imp_type, "__", Nederlandse_naam),
  levels = unique(paste0(target_var, "__", imp_type, "__", Nederlandse_naam))
)]
plot_rf_vip[, imp_type := factor(imp_type, levels = c("Permutation", "Gain (impurity)"))]

p_rf_vip <- ggplot(plot_rf_vip, aes(
    x    = feat_label,
    y    = Importance,
    fill = correlation_direction
  )) +
  geom_col() +
  geom_text(
    aes(label = correlation_direction),
    hjust = -0.2, size = 3.5, fontface = "bold", color = "grey20"
  ) +
  ggh4x::facet_grid2(plot_title ~ imp_type, scales = "free", independent = "all") +
  scale_x_discrete(labels = function(x) sub(".*__", "", x)) +
  coord_flip() +
  scale_fill_manual(
    values = c("+" = "#0072B2", "-" = "#D55E00"),
    labels = c("+" = "Positief verband", "-" = "Negatief verband"),
    name   = "Correlatierichting"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(
    title    = "Belangrijkste verklarende variabelen (Random Forest)",
    subtitle = paste0(
      "Permutation importance (\u0394MSE bij het schudden van de variabele) ",
      "en gain-achtige impurity_corrected importance naast elkaar, met ",
      "correlatierichting op basis van Pearson-correlatie"
    ),
    x        = NULL,
    y        = "Importance"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.y        = element_text(size = 9),
    axis.text.x        = element_text(size = 8),
    strip.text         = element_text(size = 8.5, face = "bold", lineheight = 1.1),
    strip.background   = element_rect(fill = "grey95", colour = "grey70", linewidth = 0.6),
    panel.border       = element_rect(colour = "grey80", fill = NA, linewidth = 0.5),
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank(),
    legend.position    = "bottom",
    plot.title         = element_text(size = 13, face = "bold", hjust = 0.5),
    plot.subtitle      = element_text(size = 9.5, hjust = 0.5, color = "grey40"),
    plot.margin        = margin(10, 15, 10, 10)
  )

print(p_rf_vip)
ggsave(
  "output/AlleGebieden/Tussenrapportage/RF_feature_importance.png",
  plot  = p_rf_vip,
  width = 35, height = 30, units = "cm", dpi = 300
)

## ---------- 3) Ruimtelijke cross-validatie: leave-one-waterschap-out ----------
# Elke fold: train op alle waterschappen behalve één, test op dat waterschap.
# Dit test of het model generaliseert naar een ruimtelijk nieuw gebied.

waterschappen_rf <- abio_proj[!is.na(waterschap), unique(waterschap)]
rf_cv_records    <- list()

for (target in rf_target_vars) {
  if (!target %in% colnames(abio_proj)) next
  cat("Ruimtelijke CV (RF) voor:", target, "\n")

  preds <- rf_cols_corr[!rf_cols_corr %in% target & rf_cols_corr %in% colnames(abio_proj)]

  for (ws in waterschappen_rf) {

    train_rows <- which(abio_proj$waterschap != ws & !is.na(abio_proj$waterschap))
    test_rows  <- which(abio_proj$waterschap == ws)

    if (length(train_rows) < 20 || length(test_rows) < 3) next

    train_df <- rf_prepare_data(
      target,
      abio_proj[train_rows],
      preds
    )
    test_df <- rf_prepare_data(
      target,
      abio_proj[test_rows],
      preds
    )

    # Houd alleen kolommen die in beide sets aanwezig zijn
    shared_cols <- intersect(names(train_df), names(test_df))
    train_df    <- train_df[, shared_cols]
    test_df     <- test_df[, shared_cols]

    if (nrow(train_df) < 20 || nrow(test_df) < 3) next

    safe_target <- make.names(target)
    names(train_df)[names(train_df) == target] <- safe_target
    names(test_df )[names(test_df)  == target] <- safe_target

    cv_fit <- tryCatch(
      ranger(
        dependent.variable.name = safe_target,
        data                    = train_df,
        num.trees               = 300,
        mtry                    = max(1L, floor(sqrt(ncol(train_df) - 1))),
        min.node.size           = 5,
        seed                    = 5823
      ),
      error = function(e) NULL
    )

    if (is.null(cv_fit)) next

    pred_test  <- predict(cv_fit, data = test_df)$predictions
    y_test     <- test_df[[safe_target]]
    residuals  <- y_test - pred_test
    rmse_ws    <- sqrt(mean(residuals^2))
    r2_ws      <- tryCatch({
      ss_res <- sum(residuals^2)
      ss_tot <- sum((y_test - mean(y_test))^2)
      if (ss_tot == 0) NA_real_ else 1 - ss_res / ss_tot
    }, error = function(e) NA_real_)
    mae_ws <- mean(abs(residuals))

    rf_cv_records[[length(rf_cv_records) + 1]] <- data.table(
      target      = target,
      target_nl   = rf_target_names_dutch[target],
      waterschap  = ws,
      n_test      = length(y_test),
      n_train     = nrow(train_df),
      rmse        = rmse_ws,
      r2          = r2_ws,
      mae         = mae_ws,
      mean_actual = mean(y_test, na.rm = TRUE),
      rmse_pct    = 100 * rmse_ws / mean(abs(y_test), na.rm = TRUE)
    )
  }
}

rf_cv_results <- rbindlist(rf_cv_records, fill = TRUE)

### CV samenvatting per waterschap
rf_cv_ws_summary <- rf_cv_results[, .(
  mean_r2       = mean(r2,       na.rm = TRUE),
  mean_rmse_pct = mean(rmse_pct, na.rm = TRUE),
  n_targets     = .N
), by = waterschap][order(-mean_rmse_pct)]

cat("\n=== RF ruimtelijke CV – prestatie per waterschap ===\n")
print(rf_cv_ws_summary)

### Plot: R² per waterschap per target
rf_cv_plot_dt <- rf_cv_results[!is.na(r2)]
rf_cv_plot_dt[, target_nl := rf_target_names_dutch[target]]

ws_order_rf <- rf_cv_results[, .(mean_r2 = mean(r2, na.rm = TRUE)), by = waterschap][
  order(mean_r2), waterschap
]
rf_cv_plot_dt[, waterschap := factor(waterschap, levels = ws_order_rf)]

# Clip y-as per facet op [-5, 1] om extreme uitschieters (bijv. HHSK Hydrofyten = -483)
# niet de schaal te laten domineren. Geclipt waterschap krijgt een annotatie.
r2_clip_lo <- -5
r2_clip_hi  <- 1

rf_cv_plot_clipped <- copy(rf_cv_plot_dt)
rf_cv_plot_clipped[, r2_clipped  := pmax(r2_clip_lo, pmin(r2_clip_hi, r2))]
rf_cv_plot_clipped[, is_clipped  := !is.na(r2) & (r2 < r2_clip_lo | r2 > r2_clip_hi)]
rf_cv_plot_clipped[, clip_label  := fifelse(is_clipped, paste0("R²=", round(r2, 0)), NA_character_)]

p_rf_cv_r2 <- ggplot(rf_cv_plot_clipped, aes(x = waterschap, y = r2_clipped, fill = waterschap)) +
  geom_col() +
  geom_hline(
    data = rf_cv_results[!is.na(r2), .(overall_r2 = mean(r2, na.rm = TRUE)), by = target][
      , .(target_nl = rf_target_names_dutch[target],
          overall_r2 = pmax(r2_clip_lo, pmin(r2_clip_hi, overall_r2)))
    ],
    aes(yintercept = overall_r2),
    linetype = "dashed", color = "grey40", linewidth = 0.5
  ) +
  geom_text(
    aes(label = n_test, y = -0.08),
    size = 2.3, color = "grey20", fontface = "bold", vjust = 1
  ) +
  # Rode annotatie voor extreme waarden (buiten y-as bereik)
  geom_text(
    data = rf_cv_plot_clipped[is_clipped == TRUE],
    aes(label = paste0("*", round(r2, 0)), y = -0.05),
    size = 2.4, color = "red", fontface = "bold", vjust = 0, hjust = 0.5
  ) +
  facet_wrap(~ target_nl, scales = "free_y", ncol = 3) +
  scale_y_continuous(
    labels = scales::label_percent(),
    limits = c(r2_clip_lo, r2_clip_hi),
    expand = expansion(mult = c(0.02, 0.05))
  ) +
  scale_fill_brewer(palette = "Set3", guide = "none") +
  labs(
    title    = "Ruimtelijke CV (RF): R² per waterschap (leave-one-out)",
    subtitle = paste0(
      "Elk waterschap is één keer weggelaten uit de trainset; de balk toont hoe goed het model dat waterschap voorspelt.\n",
      "R² > 0: beter dan gemiddelde  |  R² < 0: slechter dan gemiddelde  |  *Getal = werkelijke R² als buiten y-as bereik [-5, 1].\n",
      "Kleine getallen in de balkjes = aantal locaties in de testset."
    ),
    x        = NULL,
    y        = "R² (uit trainset weggelaten waterschap als testset)"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    axis.text.x      = element_text(angle = 45, hjust = 1, size = 7),
    strip.text       = element_text(size = 8, face = "bold"),
    strip.background = element_rect(fill = "grey95", colour = "grey70", linewidth = 0.6),
    panel.border     = element_rect(colour = "grey80", fill = NA, linewidth = 0.5),
    plot.title       = element_text(size = 13, face = "bold", hjust = 0.5),
    plot.subtitle    = element_text(size = 9, hjust = 0.5, color = "grey40")
  )

print(p_rf_cv_r2)
ggsave(
  "output/AlleGebieden/Tussenrapportage/RF_CV_waterschap_r2.png",
  plot  = p_rf_cv_r2,
  width = 35, height = 30, units = "cm", dpi = 300
)

### Plot: RMSE% per waterschap
rf_clip_pct    <- 200
rf_n_outliers  <- rf_cv_results[!is.na(rmse_pct) & rmse_pct > rf_clip_pct, .N]
rf_ws_rmse_ord <- rf_cv_ws_summary[order(-mean_rmse_pct), waterschap]
rf_cv_results[, waterschap_f := factor(waterschap, levels = rf_ws_rmse_ord)]

p_rf_cv_rmse <- ggplot(
    rf_cv_results[!is.na(rmse_pct) & rmse_pct <= rf_clip_pct],
    aes(x = waterschap_f, y = rmse_pct, fill = waterschap_f)
  ) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "red", alpha = 0.6) +
  annotate(
    "text", x = Inf, y = rf_clip_pct, hjust = 1.1, vjust = -0.4,
    label  = paste0(rf_n_outliers, " combinaties boven ", rf_clip_pct, "% weggelaten"),
    size   = 3, color = "grey40", fontface = "italic"
  ) +
  scale_fill_brewer(palette = "Set3", guide = "none") +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1),
    limits = c(0, rf_clip_pct)
  ) +
  labs(
    title    = "Ruimtelijke CV (RF): RMSE als % van gemiddelde targetwaarde",
    subtitle = paste0(
      "Rode lijn = 100% (RMSE = gemiddelde targetwaarde). Lager = beter. Y-as geclipped op ",
      rf_clip_pct, "%."
    ),
    x = NULL,
    y = "RMSE (% van gemiddelde)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.x   = element_text(angle = 45, hjust = 1),
    plot.title    = element_text(size = 13, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 9, hjust = 0.5, color = "grey40"),
    panel.border  = element_rect(colour = "grey80", fill = NA, linewidth = 0.5)
  )

print(p_rf_cv_rmse)
ggsave(
  "output/AlleGebieden/Tussenrapportage/RF_CV_waterschap_rmse.png",
  plot  = p_rf_cv_rmse,
  width = 25, height = 15, units = "cm", dpi = 300
)

## ---------- 4) RF vs XGBoost vergelijking (testset R²) ----------
# Koppel RF testset R² aan XGBoost testset R² voor alle targets
rf_vs_xgb <- merge(
  rf_perf_summary[, .(target, r2_rf = r2_test, rmse_rf = rmse_test)],
  performance_summary[, .(target, r2_xgb = r2_test, rmse_xgb = rmse_test)],
  by = "target", all = TRUE
)
rf_vs_xgb[, target_nl := rf_target_names_dutch[target]]
rf_vs_xgb[, rmse_unit := rf_rmse_units[target]]

cat("\n=== RF vs XGBoost (testset R²) ===\n")
print(rf_vs_xgb[, .(
  target_nl,
  r2_rf  = round(r2_rf  * 100, 1),
  r2_xgb = round(r2_xgb * 100, 1),
  diff   = round((r2_rf - r2_xgb) * 100, 1)
)][order(-r2_rf)])

# Vergelijkingsplot: RF vs XGBoost R²
rf_vs_xgb_long <- melt(
  rf_vs_xgb[, .(target_nl, r2_rf, r2_xgb)],
  id.vars       = "target_nl",
  variable.name = "model",
  value.name    = "r2"
)[, model := fifelse(model == "r2_rf", "Random Forest", "XGBoost")]

p_rf_xgb_compare <- ggplot(
    rf_vs_xgb_long[!is.na(r2)],
    aes(x = reorder(target_nl, r2), y = r2, fill = model)
  ) +
  geom_col(position = "dodge") +
  scale_fill_manual(
    values = c("Random Forest" = "#009E73", "XGBoost" = "#0072B2"),
    name   = "Model"
  ) +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(
    title    = "Random Forest vs XGBoost: R² op testset",
    subtitle = "Beide modellen getraind op dezelfde predictoren en 80/20 train-test split",
    x        = NULL,
    y        = "R² (testset)"
  ) +
  coord_flip() +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title      = element_text(size = 13, face = "bold", hjust = 0.5),
    plot.subtitle   = element_text(size = 9.5, hjust = 0.5, color = "grey40"),
    panel.border    = element_rect(colour = "grey80", fill = NA, linewidth = 0.5)
  )

print(p_rf_xgb_compare)
ggsave(
  "output/AlleGebieden/Tussenrapportage/RF_vs_XGBoost_r2.png",
  plot  = p_rf_xgb_compare,
  width = 22, height = 16, units = "cm", dpi = 300
)

## ---------- 5) Ruimtelijke CV vergelijking RF vs XGBoost ----------
rf_cv_summary_tgt <- rf_cv_results[!is.na(r2), .(
  r2_rf_cv = mean(r2, na.rm = TRUE)
), by = target]

xgb_cv_summary_tgt <- cv_results[!is.na(r2), .(
  r2_xgb_cv = mean(r2, na.rm = TRUE)
), by = target]

cv_compare <- merge(rf_cv_summary_tgt, xgb_cv_summary_tgt, by = "target", all = TRUE)
cv_compare[, target_nl := rf_target_names_dutch[target]]

cat("\n=== Ruimtelijke CV: RF vs XGBoost (gemiddelde R² over waterschappen) ===\n")
print(cv_compare[, .(
  target_nl,
  r2_rf_cv  = round(r2_rf_cv  * 100, 1),
  r2_xgb_cv = round(r2_xgb_cv * 100, 1),
  diff      = round((r2_rf_cv - r2_xgb_cv) * 100, 1)
)][order(-r2_rf_cv)])

cv_compare_long <- melt(
  cv_compare[, .(target_nl, r2_rf_cv, r2_xgb_cv)],
  id.vars       = "target_nl",
  variable.name = "model",
  value.name    = "r2_cv"
)[, model := fifelse(model == "r2_rf_cv", "Random Forest", "XGBoost")]

p_cv_compare <- ggplot(
    cv_compare_long[!is.na(r2_cv)],
    aes(x = reorder(target_nl, r2_cv), y = r2_cv, fill = model)
  ) +
  geom_col(position = "dodge") +
  scale_fill_manual(
    values = c("Random Forest" = "#009E73", "XGBoost" = "#0072B2"),
    name   = "Model"
  ) +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(
    title    = "Ruimtelijke CV: Random Forest vs XGBoost",
    subtitle = "Gemiddelde R² over alle leave-one-waterschap-out folds",
    x        = NULL,
    y        = "Gemiddelde R² (ruimtelijke CV)"
  ) +
  coord_flip() +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title      = element_text(size = 13, face = "bold", hjust = 0.5),
    plot.subtitle   = element_text(size = 9.5, hjust = 0.5, color = "grey40"),
    panel.border    = element_rect(colour = "grey80", fill = NA, linewidth = 0.5)
  )

print(p_cv_compare)
ggsave(
  "output/AlleGebieden/Tussenrapportage/RF_vs_XGBoost_CV_r2.png",
  plot  = p_cv_compare,
  width = 22, height = 16, units = "cm", dpi = 300
)

cat("\nSectie 5 (Random Forest + ruimtelijke CV) voltooid.\n")

# 6. Sla alle benodigde resultaatobjecten op als RDS -----------------------------------------------------
rds_dir <- paste0(workspace, "output/rapport/")
dir.create(rds_dir, recursive = TRUE, showWarnings = FALSE)

saveRDS(abio_proj,            paste0(rds_dir, "abio_proj.rds"))
saveRDS(nederlandse_namen,     paste0(rds_dir, "nederlandse_namen.rds"))

saveRDS(rf_perf_summary,    paste0(rds_dir, "rf_perf_summary.rds"))
saveRDS(rf_cv_results,      paste0(rds_dir, "rf_cv_results.rds"))
saveRDS(cv_results,         paste0(rds_dir, "cv_results.rds"))
saveRDS(performance_summary,paste0(rds_dir, "performance_summary.rds"))
saveRDS(all_rf_importance,  paste0(rds_dir, "all_rf_importance.rds"))
saveRDS(all_importance,     paste0(rds_dir, "all_importance.rds"))
saveRDS(all_xgb_importance, paste0(rds_dir, "all_xgb_importance.rds"))
saveRDS(all_perm_group_importance, paste0(rds_dir, "all_perm_group_importance.rds"))
saveRDS(plot_vip_compare,   paste0(rds_dir, "plot_vip_compare.rds"))
saveRDS(rf_target_names_dutch, paste0(rds_dir, "rf_target_names_dutch.rds"))
saveRDS(rf_rmse_units,      paste0(rds_dir, "rf_rmse_units.rds"))
saveRDS(p_ws_pred,          paste0(rds_dir, "p_ws_pred.rds"))
saveRDS(p_beheer,           paste0(rds_dir, "p_beheer.rds"))

# GAM (sectie 4): performance-samenvatting (GAM vs XGBoost) en de
# smooth-plots per doelvariabele, voor de sectie "GAM met ruimtelijke
# smoothing" in het rapport.
saveRDS(gam_summary,        paste0(rds_dir, "gam_summary.rds"))
saveRDS(gam_plots,          paste0(rds_dir, "gam_plots.rds"))
saveRDS(veg_bodem_summary,  paste0(rds_dir, "veg_bodem_summary.rds"))
saveRDS(veg_bodem_plots,    paste0(rds_dir, "veg_bodem_plots.rds"))
saveRDS(beheer_gam_summary, paste0(rds_dir, "beheer_gam_summary.rds"))
saveRDS(beheer_gam_plots,   paste0(rds_dir, "beheer_gam_plots.rds"))

# GAM (sectie 4d): beheervariabelen zonder ruimtelijke term (bovengrens
# beheereffect, ongezuiverd voor gebiedslocatie), voor de sectie
# "Effect van beheervariabelen op erosie- en vernattingsrisico" in het rapport.
saveRDS(beheer_gam_nospatial_summary, paste0(rds_dir, "beheer_gam_nospatial_summary.rds"))
saveRDS(beheer_gam_nospatial_stable,  paste0(rds_dir, "beheer_gam_nospatial_stable.rds"))
saveRDS(beheer_gam_terms,             paste0(rds_dir, "beheer_gam_terms.rds"))

# XGBoost validatie/diagnostiek (residuen, Q-Q, uitschieter-bias per target):
# samenvattende tabel voor alle doelvariabelen + het volledige 4-panel voor
# het uitgelichte model (P-AL slib), zie sectie "Validatie XGBoost-model" in het rapport.
saveRDS(diagnostics_summary, paste0(rds_dir, "xgb_diagnostics_summary.rds"))
saveRDS(xgb_diag_residuals,  paste0(rds_dir, "xgb_diag_residuals.rds"))
saveRDS(xgb_diag_best_plot,  paste0(rds_dir, "xgb_diag_best_plot.rds"))
saveRDS(xgb_diag_best_target, paste0(rds_dir, "xgb_diag_best_target.rds"))

# Kantelpunten van de belangrijkste voorspellers (top-2 per uitgelicht model,
# alleen "onderholling" voor Draagkracht oever) + betrouwbaarheidstabel,
# zie sectie "Belangrijkste kantelpunten" in het rapport.
saveRDS(kantelpunt_tbl,        paste0(rds_dir, "xgb_kantelpunt_tbl.rds"))
# Testset-R² en kantelpunten per splitsing (robuustheid over n_splits splitsingen)
saveRDS(xgb_multisplit,        paste0(rds_dir, "xgb_multisplit.rds"))
saveRDS(xgb_kantel_splits,     paste0(rds_dir, "xgb_kantel_splits.rds"))
# ALE-curves per splitsing + predictorwaarden (voor scripts/fig_ale_kantelpunten.R)
saveRDS(list(curves = xgb_ale_curves, xwaarden = xgb_ale_xwaarden),
        paste0(rds_dir, "xgb_ale_curves_splits.rds"))
saveRDS(xgb_kantelpunt_plot,   paste0(rds_dir, "xgb_kantelpunt_plot.rds"))

# Aantal unieke sloten in de gefilterde dataset (voor toelichting bij
# overfitting-risico in het rapport, sectie "Resultaten modelvergelijking").
n_unique_sloten <- nrow(unique(abio_proj[MeenemenDataAnalyse_totaal == 'ja', .(SlootID_kort)]))
saveRDS(n_unique_sloten,    paste0(rds_dir, "n_unique_sloten.rds"))
# afwijking_long is al eerder in dit script opgeslagen als "cluster_afwijking_long.rds"
# (zie regel ~432); cluster_afwijking_long bestond niet als object, dus deze
# regel gaf een fout. Verwijderd om duplicatie/undefined-object te vermijden.

cat("RDS bestanden opgeslagen in:", rds_dir, "\n")
list.files(rds_dir)

