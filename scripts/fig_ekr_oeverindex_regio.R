# Figuur: EKR-score watervegetatie en oeverindex per regio (west / noordoost)
# tegen een achtergrond van kwaliteitsklassen.
#
# Per regio een bolletje bij het gemiddelde met een balk van +/- 1 SD en een
# horizontale streep bij de mediaan. Achtergrondkleuren (slecht = rood, goed =
# groen):
#  - EKR:        0-0,2 slecht, 0,2-0,4 ontoereikend, 0,4-0,6 matig, 0,6-1 goed
#  - oeverindex: 0-2 rood, 2-3 oranje, 3-4 geel, 4-5 lichtgroen, 5-6 donkergroen
# Selectie: WP1-analyseselectie (193 sloten, selectierij per sloot).
# Uitvoer: output/AlleGebieden/Eindrapportage/ekr_oeverindex_regio.png

library(data.table)
library(ggplot2)
library(NMI.Themes)
source('scripts/functions/functions_veest.R', encoding = 'UTF-8')  # bepaal_regio, label_regio_n, bewaar_figuur, controleer_aantallen

script_naam <- 'fig_ekr_oeverindex_regio.R'
workspace <- paste0(Sys.getenv('NMI-SITE'), '/O 1900 - O 2000/1922.N.23 VeeST vwsloot vd toekomst/05. Data/')
out_dir <- paste0(workspace, 'output/AlleGebieden/Eindrapportage/')
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
nl_num <- scales::label_number(decimal.mark = ',', big.mark = '.')

## 1) data -------------------------------------------------------------------
abio <- as.data.table(readRDS(paste0(workspace, 'output/rapport/abio_proj.rds')))
sel <- abio[MeenemenDataAnalyse_totaal == 'ja' & !is.na(SlootID) & !is.na(Gebiedsnaam),
            .(SlootID, Gebiedsnaam, ekr = suppressWarnings(as.numeric(EKR_score)), oeverindex = suppressWarnings(as.numeric(oeverindex)))]
stopifnot(!anyDuplicated(sel$SlootID))
sel[, regio := bepaal_regio(Gebiedsnaam)]

long <- melt(sel, id.vars = c('SlootID', 'Gebiedsnaam', 'regio'), measure.vars = c('ekr', 'oeverindex'),
             variable.name = 'maat', value.name = 'waarde')[!is.na(waarde)]
long[, maat := factor(maat, c('ekr', 'oeverindex'), c('EKR-score watervegetatie', 'Oeverindex'))]

stat <- long[, .(n = .N, gem = mean(waarde), sd = sd(waarde), mediaan = median(waarde)), by = .(maat, regio)]
toets <- long[, .(p = wilcox.test(waarde ~ regio, exact = FALSE)$p.value), by = maat]
message('per maat en regio:'); print(stat[order(maat, regio)])
message('Wilcoxon west tegen noordoost:'); print(toets)

## 2) kwaliteitsklassen (achtergrond) -----------------------------------------
klassen <- rbindlist(list(
  data.table(maat = 'EKR-score watervegetatie', van = c(0, 0.2, 0.4, 0.6), tot = c(0.2, 0.4, 0.6, 1),
             kleur = c('#D7301F', '#FC8D59', '#FEE08B', '#66BD63'), lab = c('slecht', 'ontoereikend', 'matig', 'goed')),
  data.table(maat = 'Oeverindex', van = c(0, 2, 3, 4, 5), tot = c(2, 3, 4, 5, 6),
             kleur = c('#D7301F', '#FC8D59', '#FEE08B', '#A6D96A', '#1A9850'), lab = c('', '', '', '', ''))))
klassen[, maat := factor(maat, levels(long$maat))]
klassen[, midden := (van + tot) / 2]

## 3) figuur -----------------------------------------------------------------
lab_regio <- label_regio_n(long$regio, long$SlootID, eenheid = 'sloten')
toets[, lab := sprintf('West tegen noordoost: p %s', ifelse(p < 0.001, '< 0,001', paste('=', nl_num(signif(p, 2)))))]
toets[, `:=`(x = 1.5, y = c(1, 6)[as.integer(maat)])]

p <- ggplot() +
  geom_rect(data = klassen, aes(xmin = -Inf, xmax = Inf, ymin = van, ymax = tot, fill = I(kleur)), alpha = 0.45) +
  geom_text(data = klassen[lab != ''], aes(x = 0.45, y = midden, label = lab), hjust = 0, size = 3, colour = 'grey25', fontface = 'italic') +
  geom_errorbar(data = stat, aes(x = regio, ymin = gem - sd, ymax = gem + sd), width = 0.18, linewidth = 0.8, colour = 'black') +
  geom_segment(data = stat, aes(x = as.numeric(regio) - 0.3, xend = as.numeric(regio) + 0.3, y = mediaan, yend = mediaan, linetype = 'mediaan'),
               linewidth = 1.2, colour = 'black') +
  geom_point(data = stat, aes(x = regio, y = gem, shape = 'gemiddelde ± SD'), size = 4, colour = 'black', fill = 'white', stroke = 1.3) +
  geom_text(data = toets, aes(x = x, y = y, label = lab), vjust = 1.4, size = 3, colour = 'grey25') +
  facet_wrap(~ maat, scales = 'free_y') +
  scale_x_discrete(labels = lab_regio, expand = expansion(add = 0.6)) +
  scale_y_continuous(labels = nl_num, expand = expansion(mult = 0)) +
  scale_shape_manual(values = c('gemiddelde ± SD' = 21), name = NULL) +
  scale_linetype_manual(values = c(mediaan = 'solid'), name = NULL) +
  guides(shape = guide_legend(order = 1, override.aes = list(size = 3.5)),
         linetype = guide_legend(order = 2, override.aes = list(linewidth = 1.2))) +
  labs(x = NULL, y = NULL,
       title = 'EKR watervegetatie en oeverindex per regio',
       caption = paste0('Per sloot de meting uit de analyseselectie (WP1). Bolletje = gemiddelde, balk = ± 1 standaardafwijking, streep = mediaan.\n',
                        'Achtergrond EKR: slecht 0–0,2, ontoereikend 0,2–0,4, matig 0,4–0,6, goed 0,6–1 (KRW-klassen).\n',
                        'Achtergrond oeverindex: 0–2 rood, 2–3 oranje, 3–4 geel, 4–5 lichtgroen, 5–6 donkergroen. Toets: Wilcoxon.')) +
  theme_NMI(base_size = 11) +
  theme(legend.position = 'bottom', panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        strip.text = element_text(face = 'bold'), panel.border = element_rect(colour = 'grey60', fill = NA),
        plot.caption = element_text(hjust = 0, size = 7.5, lineheight = 1.1), plot.caption.position = 'plot')

controleer_aantallen(unique(long[, .(SlootID, Gebiedsnaam)]), script_naam, 'ekr_oeverindex_regio.png',
                     subset_reden = 'sloten met EKR-score of oeverindex')
bewaar_figuur(p, paste0(out_dir, 'ekr_oeverindex_regio.png'), width = 18, height = 12)
