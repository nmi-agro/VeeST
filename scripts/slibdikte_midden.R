# Slibdikte in het midden van de sloot voorspellen uit een peiling op 50 cm
# van de waterlijn (voor de slootwijzer / beslisboom).
#
# Data: de GPS-dwarsprofielen (2024-2026) uit Processed_data_workspace.RData
# (object `profiel`, verwerkt in data_import_ppr.R). Per waterpunt is daar de
# slibdikte = slibpeiling (stok tot vaste bodem) - waterdiepte.
#
# Per profiel:
# - slib50: slibdikte op 0,5 m van de waterlijn, per oever lineair
#   geinterpoleerd tussen de peilingen rond 0,5 m (of de dichtstbijzijnde
#   peiling binnen 0,25 m), daarna gemiddeld over beide oevers;
# - wtd50: waterdiepte op dezelfde plek;
# - slib_mid: slibdikte op de halve waterbreedte (interpolatie);
# - watbte: waterbreedte tussen de twee waterlijnpunten.
# Alleen profielen van WP1/WP2-sloten met een bekend gebied; elk profiel telt
# één keer (ook als het aan twee oevers/SlootID's gekoppeld is).
#
# Modellen (lm), gevalideerd met 10-voudige CV gegroepeerd per sloot en met
# leave-one-gebied-out. Gekozen model voor de slootwijzer:
#   slib_mid = b0 + b1 * slib50 + b2 * ln(watbte) + b3 * [Noordoost]
# De coefficienten staan vast in voorspel_slib_midden() in functions_veest.R;
# dit script controleert dat ze nog kloppen met de data.
#
# Output (lokaal, output/): slibdikte_midden_coef.csv, slibdikte_midden_cv.csv,
# figuur slibdikte_midden.png (via bewaar_figuur, ook in output/figuren_v2).

library(data.table)
library(ggplot2)
library(patchwork)
library(NMI.Themes)
source('scripts/functions/functions_veest.R', encoding = 'UTF-8')  # bepaal_regio, kleuren_regio, bewaar_figuur, voorspel_slib_midden

workspace <- paste0(Sys.getenv('NMI-SITE'), '/O 1900 - O 2000/1922.N.23 VeeST vwsloot vd toekomst/05. Data/')
rds_dir <- paste0(workspace, 'output/rapport/')
theme_set(theme_NMI())
nl <- function(x, d = 2) formatC(x, format = 'f', digits = d, decimal.mark = ',')

# 1. Data ---------------------------------------------------------------------
e <- new.env()
load(paste0(workspace, 'Processed_data_workspace.RData'), envir = e)
p <- as.data.table(e$profiel); rm(e); invisible(gc())
abio <- as.data.table(readRDS(paste0(rds_dir, 'abio_proj.rds')))

p[, peil := suppressWarnings(as.numeric(Opmerking))]
p[, `:=`(d_wl1 = dist[Puntnummer == numwl_min][1], d_wl2 = dist[Puntnummer == numwl_max][1]), by = ID]
w <- p[sectie == 'water' & !is.na(peil) & peil > 0 & !is.na(slib)]
w[, slib := pmax(slib, 0)]
w[, a1 := dist - d_wl1][, a2 := d_wl2 - dist]
w[, zijde := fifelse(abs(a1) <= abs(a2), 1L, 2L)][, afst := fifelse(zijde == 1L, a1, a2)]
w <- w[afst > 0 & afst < watbte]

#' Waarde op afstand x0 van de waterlijn: interpolatie tussen de peilingen
#' rond x0 (hooguit 0,6 m uit elkaar), anders de dichtstbijzijnde peiling
#' binnen 0,25 m, anders NA.
waarde_op <- function(afst, y, x0 = 0.5) {
  o <- order(afst); afst <- afst[o]; y <- y[o]
  lo <- suppressWarnings(max(which(afst <= x0))); hi <- suppressWarnings(min(which(afst >= x0)))
  if (is.finite(lo) && is.finite(hi)) {
    if (lo == hi) return(y[lo])
    if (afst[hi] - afst[lo] <= 0.6) return(approx(afst[c(lo, hi)], y[c(lo, hi)], x0)$y)
  }
  j <- which.min(abs(afst - x0))
  if (abs(afst[j] - x0) <= 0.25) y[j] else NA_real_
}
r50 <- w[, .(slib50 = waarde_op(afst, slib), wtd50 = waarde_op(afst, wtd)), by = .(ID, zijde)]
r50 <- r50[, .(slib50 = mean(slib50, na.rm = TRUE), wtd50 = mean(wtd50, na.rm = TRUE),
               n_oever = sum(!is.na(slib50))), by = ID]
mid <- w[, {
  xm <- watbte[1] / 2; o <- order(a1)
  ok <- min(abs(a1 - xm)) <= max(0.5, 0.15 * watbte[1])  # een peiling dicht bij het midden
  .(slib_mid = if (ok) approx(a1[o], slib[o], xm, rule = 2)$y else NA_real_, n_peil = .N)
}, by = ID]

prof <- unique(p[, .(ID, name, jaar, SlootID, watbte)])
prof <- merge(merge(prof, r50, by = 'ID'), mid, by = 'ID')
g1 <- unique(abio[!is.na(Gebiedsnaam), .(SlootID, Gebiedsnaam)])[!duplicated(SlootID)]
g2 <- unique(abio[!is.na(Gebiedsnaam), .(name = sub('_(N|Z|O|W)$', '', SlootID), Gebiedsnaam)])[!duplicated(name)]
prof[, Gebiedsnaam := g1[.SD, on = 'SlootID', x.Gebiedsnaam]]
prof[is.na(Gebiedsnaam), Gebiedsnaam := g2[.SD, on = 'name', x.Gebiedsnaam]]
prof <- prof[!is.na(Gebiedsnaam)][order(ID, is.na(SlootID))][!duplicated(ID)]
prof[, regio := bepaal_regio(Gebiedsnaam)]
prof[, sloot := sub('^([A-Za-z]+_[0-9A-Za-z]+).*', '\\1', name)]
d <- prof[is.finite(slib50) & is.finite(wtd50) & !is.na(slib_mid) & !is.na(watbte)]
cat(sprintf('Profielen: %d van %d sloten in %d gebieden (West %d, Noordoost %d)\n',
            nrow(d), uniqueN(d$sloot), uniqueN(d$Gebiedsnaam), d[regio == 'West', .N], d[regio == 'Noordoost', .N]))

# 2. Modellen en validatie ------------------------------------------------------
fm <- list(
  'alleen slib50'                  = slib_mid ~ slib50,
  'slib50 + breedte'               = slib_mid ~ slib50 + watbte,
  'slib50 + ln(breedte)'           = slib_mid ~ slib50 + log(watbte),
  'slib50 + ln(breedte) + regio'   = slib_mid ~ slib50 + log(watbte) + regio,
  'idem + waterdiepte op 50 cm'    = slib_mid ~ slib50 + log(watbte) + wtd50 + regio
)
set.seed(1)
fold <- setNames(sample(rep(1:10, length.out = uniqueN(d$sloot))), unique(d$sloot))
d[, fold := fold[sloot]]
cv_pred <- function(f, grp) {
  pr <- rep(NA_real_, nrow(d))
  for (k in unique(grp)) { tr <- grp != k; pr[!tr] <- predict(lm(f, d[tr]), d[!tr]) }
  pr
}
r2 <- function(o, p) 1 - sum((o - p)^2) / sum((o - mean(o))^2)
cv <- rbindlist(lapply(names(fm), function(nm) {
  ps <- cv_pred(fm[[nm]], d$fold); pg <- cv_pred(fm[[nm]], d$Gebiedsnaam)
  data.table(model = nm, r2 = summary(lm(fm[[nm]], d))$r.squared,
             r2_cv_sloot = r2(d$slib_mid, ps), rmse_cv_sloot = sqrt(mean((d$slib_mid - ps)^2)),
             rmse_cv_gebied = sqrt(mean((d$slib_mid - pg)^2)), mae_cv_gebied = mean(abs(d$slib_mid - pg)),
             bias_noordoost = mean((pg - d$slib_mid)[d$regio == 'Noordoost']),
             bias_west = mean((pg - d$slib_mid)[d$regio == 'West']))
}))
cv <- rbind(data.table(model = 'geen model (gemiddelde)', r2 = 0, r2_cv_sloot = 0, rmse_cv_sloot = sd(d$slib_mid)), cv, fill = TRUE)
print(cv, digits = 2)
fwrite(cv, 'output/slibdikte_midden_cv.csv', sep = ';', dec = ',')

# regio-effect met gebied en sloot als random effect (controle)
if (requireNamespace('lme4', quietly = TRUE)) {
  mm <- lme4::lmer(slib_mid ~ slib50 + log(watbte) + regio + (1 | Gebiedsnaam/sloot), d)
  cat('\nMixed model (gebied/sloot random):\n'); print(round(summary(mm)$coefficients, 3))
}

# 3. Gekozen model ----------------------------------------------------------------
m <- lm(slib_mid ~ slib50 + log(watbte) + regio, d)
coef_tbl <- data.table(term = names(coef(m)), schatting = coef(m), se = coef(summary(m))[, 2], p = coef(summary(m))[, 4])
print(coef_tbl, digits = 3)
fwrite(coef_tbl, 'output/slibdikte_midden_coef.csv', sep = ';', dec = ',')
# controle: vaste coefficienten in voorspel_slib_midden() kloppen met de fit
chk <- voorspel_slib_midden(d$slib50, d$watbte, d$regio, waarschuw = FALSE)
stopifnot(max(abs(chk - predict(m, d))) < 0.01)
s_res <- sigma(m)
cat('\nProfielen zonder slib op 50 cm en in het midden:\n')
print(d[slib50 < 0.02 & slib_mid < 0.02, .N, by = .(Gebiedsnaam, regio)])
cat('Profielen met slib50 < 0,05 m: slibdikte midden per regio\n')
print(d[slib50 < 0.05, .(n = .N, mediaan = median(slib_mid), aandeel_0 = mean(slib_mid < 0.02)), by = regio])
cat(sprintf('Residuele standaardafwijking %s m; 90%%-voorspelinterval ongeveer +/- %s m\n', nl(s_res), nl(qnorm(.95) * s_res)))

# 4. Figuur ---------------------------------------------------------------------
d[, pred_cv := cv_pred(slib_mid ~ slib50 + log(watbte) + regio, d$Gebiedsnaam)]
lijnen <- CJ(slib50 = seq(0, 1, 0.02), watbte = c(2, 4, 8), regio = factor(levels(d$regio), levels(d$regio)))
lijnen[, slib_mid := voorspel_slib_midden(slib50, watbte, regio, waarschuw = FALSE)]
lijnen[, breedte := factor(paste(watbte, 'm'), levels = paste(c(2, 4, 8), 'm'))]
n_lab <- label_regio_n(d$regio, d$sloot, eenheid = 'sloten')

pA <- ggplot(d, aes(slib50, slib_mid)) +
  geom_abline(slope = 1, intercept = 0, colour = palette_nmi()[['nmi_dgrey']], linetype = 'dotted') +
  geom_point(aes(colour = regio), alpha = 0.5, size = 1.4) +
  geom_line(data = lijnen, aes(linetype = breedte), colour = palette_nmi()[['nmi_dgreen']], linewidth = 0.7) +
  facet_wrap(~ regio) +
  scale_colour_manual(values = kleuren_regio, guide = 'none') +
  scale_linetype_manual(values = c('dotted', 'dashed', 'solid'), name = 'Waterbreedte') +
  scale_x_continuous(labels = nl) + scale_y_continuous(labels = nl) +
  labs(x = 'Slibdikte op 50 cm van de waterlijn (m)', y = 'Slibdikte midden sloot (m)')
pB <- ggplot(d, aes(pred_cv, slib_mid, colour = regio)) +
  geom_abline(slope = 1, intercept = 0, colour = palette_nmi()[['nmi_dgrey']]) +
  geom_point(alpha = 0.5, size = 1.4) +
  scale_colour_manual(values = kleuren_regio, name = NULL, labels = n_lab) +
  scale_x_continuous(labels = nl) + scale_y_continuous(labels = nl) +
  coord_cartesian(xlim = range(c(d$pred_cv, d$slib_mid)), ylim = range(c(d$pred_cv, d$slib_mid))) +
  labs(x = 'Voorspeld (m; model zonder het eigen gebied)', y = 'Gemeten slibdikte midden (m)')
cv_k <- cv[model == 'slib50 + ln(breedte) + regio']
gg <- pA / pB + plot_layout(heights = c(1, 1)) +
  plot_annotation(theme = theme(plot.caption = element_text(hjust = 0)), caption = sprintf(paste0(
    '%d dwarsprofielen (2024-2026) van %d sloten in %d gebieden.\n',
    'Lijnen: slib midden = %s + %s x slib50 + %s x ln(waterbreedte) %s (Noordoost).\n',
    'Validatie per gebied: RMSE %s m, gemiddelde afwijking %s m; R2 per sloot gevalideerd %s.'),
    nrow(d), uniqueN(d$sloot), uniqueN(d$Gebiedsnaam), nl(coef(m)[1]), nl(coef(m)[2]), nl(coef(m)[3]), nl(coef(m)[4]),
    nl(cv_k$rmse_cv_gebied), nl(cv_k$mae_cv_gebied), nl(cv_k$r2_cv_sloot)))
bewaar_figuur(gg, 'output/slibdikte_midden.png', width = 17, height = 20)
