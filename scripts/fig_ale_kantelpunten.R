# Figuur kantelpunten (ALE) voor het eindrapport VeeST
#
# Per kantelpunt dat in de rapporttekst wordt genoemd één paneel met:
#  - de ALE-curve van het model waarop de rapportfiguren zijn gebaseerd
#    (splitsing seed 123, donkergroen);
#  - de ALE-curves van dezelfde modelopzet op negen andere willekeurige
#    train/validatie/test-splitsingen (grijs): hoe meer die samenvallen, hoe
#    betrouwbaarder het kantelpunt;
#  - het kantelpunt (stippellijn) en streepjes onderaan voor de gemeten
#    waarden (sloten) van de voorspeller.
# Paneelkop: hoe vaak het kantelpunt terugkomt (op dezelfde plek, binnen 8%
# van het bereik, en met dezelfde richting), de mediane testset-R² over de tien
# splitsingen en de betrouwbaarheidsklasse uit Analyses_dev_db.R.
#
# Invoer (rapportmap, geschreven door Analyses_dev_db.R): xgb_kantelpunt_tbl.rds,
# xgb_ale_curves_splits.rds. Uitvoer: ale_kantelpunten_rapport.png (+ _v2).
# Standalone te draaien na Analyses_dev_db.R.

library(data.table)
library(ggplot2)
library(NMI.Themes)
source('scripts/functions/functions_veest.R', encoding = 'UTF-8')  # bewaar_figuur

workspace <- paste0(Sys.getenv('NMI-SITE'), '/O 1900 - O 2000/1922.N.23 VeeST vwsloot vd toekomst/05. Data/')
rds_dir <- paste0(workspace, 'output/rapport/')
out_dir <- paste0(workspace, 'output/AlleGebieden/Tussenrapportage/')

kt <- as.data.table(readRDS(paste0(rds_dir, 'xgb_kantelpunt_tbl.rds')))
ale <- readRDS(paste0(rds_dir, 'xgb_ale_curves_splits.rds'))
curves <- as.data.table(ale$curves)
xw <- as.data.table(ale$xwaarden)

# Kantelpunten die in de rapporttekst staan (doelvariabele, voorspeller);
# volgorde = volgorde van de panelen
selectie <- data.table(
  target = c('P-AL mg p2o5/100g_SB', 'P-AL mg p2o5/100g_SB', 'n_soorten_sub_zone1',
             'waterzone_1_subm_tot_perc', 'waterzone_1_subm_tot_perc', 'draagkracht_oever'),
  pred_patroon = c('^FeP', '^Totaal P', '^P-AL', '^P-AL', 'slibdikte', '^Onderholling')
)
selectie[, predictor := mapply(function(t, pp) {
  k <- kt[target == t & grepl(pp, pred_nl, ignore.case = TRUE), predictor]
  if (length(k) == 0) NA_character_ else k[1]
}, target, pred_patroon)]
if (anyNA(selectie$predictor)) {
  warning('Niet in xgb_kantelpunt_tbl (andere top-2 na hertraining?): ',
          paste(selectie[is.na(predictor), paste(target, pred_patroon)], collapse = '; '))
  selectie <- selectie[!is.na(predictor)]
}
selectie[, paneel := seq_len(.N)]

kort_doel <- c('P-AL mg p2o5/100g_SB' = 'P-AL slib', 'n_soorten_sub_zone1' = 'Aantal waterplantensoorten',
               'waterzone_1_subm_tot_perc' = 'Bedekking ondergedoken planten', 'draagkracht_oever' = 'Draagkracht oever')
#' Getal met decimale komma; 2 decimalen onder 10, anders geheel
#'
#' @param x Numerieke vector.
#' @return Character-vector.
nl <- function(x) vapply(x, function(v) formatC(v, format = 'f', digits = if (abs(v) < 10) 2L else 0L,
                                                 decimal.mark = ',', big.mark = '.'), character(1))
eenheid <- function(pred_nl) {
  e <- sub('.*\\((.*)\\)$', '\\1', pred_nl)
  fifelse(e == pred_nl, '', paste0(' ', sub('mg P2O5/100g', 'mg P2O5/100 g', e)))
}

info <- merge(selectie, kt, by = c('target', 'predictor'), sort = FALSE)[order(paneel)]
info[, betr := sub(' betrouwbaar$', '', betrouwbaarheid)]
info[, kop := sprintf('%s\nvoorspeller: %s (%s)\nkantelpunt %s%s; %d van %d splitsingen; R² %s%%',
                      kort_doel[target], sub('FeP', 'Fe/P', sub(' \\(.*', '', pred_nl)), tolower(betr),
                      nl(x_omslag), eenheid(pred_nl), kantel_stabiel_n, n_splits,
                      round(100 * r2_test_mediaan))]
info[, kop := factor(kop, levels = kop)]

cv <- merge(curves, info[, .(target, predictor, kop)], by = c('target', 'predictor'))
xr <- merge(xw, info[, .(target, predictor, kop)], by = c('target', 'predictor'))
cv[, rapport := seed == 123L]
# x-as per paneel tot het 97,5e percentiel van de gemeten waarden, zodat een
# paar uitschieters (bv. Fe/P > 40) het kantelpunt niet wegdrukken
xmax <- xr[, .(x_max = quantile(x, 0.975, na.rm = TRUE)), by = kop]
cv <- merge(cv, xmax, by = 'kop')[x <= x_max]
xr <- merge(xr, xmax, by = 'kop')[x <= x_max]

kleur_betr <- c(Redelijk = palette_nmi()[['nmi_dgreen']], Matig = palette_nmi()[['nmi_orange']],
                Beperkt = palette_nmi()[['nmi_dgrey']])

p <- ggplot() +
  geom_hline(yintercept = 0, colour = 'grey70', linewidth = 0.3) +
  geom_line(data = cv[rapport == FALSE], aes(x = x, y = ale, group = seed), colour = 'grey65', linewidth = 0.4, alpha = 0.8) +
  geom_line(data = cv[rapport == TRUE], aes(x = x, y = ale), colour = palette_nmi()[['nmi_dgreen']], linewidth = 1.1) +
  geom_vline(data = info, aes(xintercept = x_omslag, colour = betr), linetype = 'dashed', linewidth = 0.8) +
  geom_rug(data = xr, aes(x = x), sides = 'b', alpha = 0.35, length = unit(0.03, 'npc')) +
  facet_wrap(~kop, scales = 'free', ncol = 2) +
  scale_colour_manual(values = kleur_betr, name = 'Betrouwbaarheid kantelpunt', drop = FALSE) +
  scale_x_continuous(labels = scales::label_number(decimal.mark = ',', big.mark = '.')) +
  scale_y_continuous(labels = scales::label_number(decimal.mark = ',', big.mark = '.')) +
  labs(x = 'Waarde van de voorspeller (eenheid in de paneelkop)',
       y = 'ALE-effect op de doelvariabele (t.o.v. gemiddelde voorspelling)',
       title = 'Kantelpunten uit de XGBoost-modellen',
       subtitle = paste0('Groen = model van de rapportsplitsing; grijs = zelfde model op negen andere splitsingen;\n',
                         'stippellijn = kantelpunt (steilste verandering); streepjes onderaan = gemeten sloten'),
       caption = paste0('"x van 10 splitsingen": hoe vaak het kantelpunt op dezelfde plek (binnen 8% van het bereik) en met\n',
                        'dezelfde richting terugkomt bij tien willekeurige verdelingen van de sloten over train-, validatie- en testset.\n',
                        'R² = mediane testset-R² over die tien splitsingen. x-as tot het 97,5e percentiel van de gemeten waarden.')) +
  theme_NMI(base_size = 11) +
  theme(legend.position = 'bottom', panel.grid = element_blank(),
        strip.text = element_text(size = 9, hjust = 0, lineheight = 1.05, margin = margin(4, 4, 4, 6)),
        plot.caption = element_text(hjust = 0, size = 8.5), plot.caption.position = 'plot')

bewaar_figuur(p, paste0(out_dir, 'ale_kantelpunten_rapport.png'), width = 22, height = 23)
fwrite(info[, .(doelvariabele = kort_doel[target], voorspeller = pred_nl, kantelpunt = x_omslag,
                kantelpunt_mediaan_splitsingen = x_omslag_mediaan, richting, vorm,
                splitsingen_terug = kantel_stabiel_n, n_splits, r2_test_rapportsplitsing = r2_test,
                r2_test_mediaan, r2_test_min, r2_test_max, n_sloten_bij_omslag, betrouwbaarheid,
                betrouwbaarheid_enkele_split)],
       'output/tabel_kantelpunten_rapport.csv', sep = ';', dec = ',', bom = TRUE)
message('geschreven: output/tabel_kantelpunten_rapport.csv')
