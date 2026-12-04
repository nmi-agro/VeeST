# Figuur: samenstelling van het slib volgt de toplaag van de oever (Si/Al).
#
# Si/Al van het slib tegen Si/Al van de oeverlaag 0–25 cm (links) en 25–50 cm
# (rechts), per sloot, met de 1:1-lijn en de rangcorrelatie (Spearman) per
# paneel. Vervangt het bovenste paneel van de oude samengestelde figuur
# (Figuur E.5 in de concept-eindrapportage van 3 dec 2026, toen nog op alle
# 230 sloten); hier de WP1-analyseselectie (193 sloten, één rij per sloot),
# sloten zonder XRF van slib of een van beide oeverlagen vallen af.
#
# XRF-kolommen heten naar het oxide maar bevatten het totaal van het element;
# de verhouding Si/Al is onafhankelijk van die naamgeving.
#
# Uitvoer: output/AlleGebieden/fingerprints/si_al_slib_oever.png (+ output/figuren_v2)

library(data.table)
library(ggplot2)
library(NMI.Themes)
source('scripts/functions/functions_veest.R', encoding = 'UTF-8')  # bepaal_regio, kleuren_regio, label_regio_n, bewaar_figuur, controleer_aantallen, hulplijnen_nmi

script_naam <- 'fig_slib_si_al_oever.R'
workspace <- paste0(Sys.getenv('NMI-SITE'), '/O 1900 - O 2000/1922.N.23 VeeST vwsloot vd toekomst/05. Data/')
rds_dir <- paste0(workspace, 'output/rapport/')
out_dir <- paste0(workspace, 'output/AlleGebieden/fingerprints/')
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

num <- function(x) suppressWarnings(as.numeric(x))
nl <- function(x, d = 2) formatC(x, format = 'f', digits = d, decimal.mark = ',')

## 1) data -------------------------------------------------------------------
abio <- as.data.table(readRDS(paste0(rds_dir, 'abio_proj.rds')))
sel <- abio[MeenemenDataAnalyse_totaal == 'ja' & !is.na(SlootID) & !is.na(Gebiedsnaam)]  # WP1-analyseselectie (193)
stopifnot(!anyDuplicated(sel$SlootID))
controleer_aantallen(sel, script_naam, 'analyseselectie')

si_al <- function(laag) num(sel[[paste0('SiO2_xrf_g/kg_', laag)]]) / num(sel[[paste0('Al2O3_xrf_g/kg_', laag)]])
d <- sel[, .(SlootID, Gebiedsnaam, regio = bepaal_regio(Gebiedsnaam), slib = si_al('SB'), OR_25 = si_al('OR_25'), OR_50 = si_al('OR_50'))]
d <- d[is.finite(slib) & is.finite(OR_25) & is.finite(OR_50)]
controleer_aantallen(d, script_naam, 'si_al_slib_oever.png', subset_reden = 'sloten met XRF in slib en beide oeverlagen')

lagen <- c(OR_25 = 'Toplaag oever (0–25 cm)', OR_50 = 'Diepere laag oever (25–50 cm)')
long <- melt(d, id.vars = c('SlootID', 'Gebiedsnaam', 'regio', 'slib'), measure.vars = names(lagen), variable.name = 'laag', value.name = 'oever')
long[, laag := factor(lagen[as.character(laag)], levels = lagen)]

# Spearman per laag (alle sloten samen) en partieel voor de andere laag
# assen ingezoomd: boven 15 liggen alleen uitschieters (in 25–50 cm door Al op de
# detectiegrens van 0,09 g/kg, Si/Al > 400); ρ en n over alle sloten
lim <- c(2.5, 15)
rho <- long[, .(rho = cor(slib, oever, method = 'spearman'), n = .N, buiten = sum(slib > lim[2] | oever > lim[2])), by = laag]
rho[, lab := sprintf('ρ = %s (n = %d)%s', nl(rho, 2), n, fifelse(buiten > 0, sprintf('
%d buiten beeld', buiten), ''))]
message(paste(sprintf('%s: rho = %.2f (n = %d, %d buiten beeld)', rho$laag, rho$rho, rho$n, rho$buiten), collapse = '; '))

## 2) figuur -----------------------------------------------------------------
p <- ggplot(long, aes(x = oever, y = slib)) +
  geom_abline(slope = 1, intercept = 0, colour = palette_nmi()[['nmi_dgrey']], linetype = 'dashed', linewidth = 0.5) +
  geom_point(aes(fill = regio), shape = 21, colour = 'grey25', size = 2.2, alpha = 0.8, stroke = 0.3) +
  geom_text(data = rho, aes(x = lim[1] + 0.3, y = lim[2] - 0.3, label = lab), hjust = 0, vjust = 1, size = 3.2, lineheight = 0.9, inherit.aes = FALSE) +
  facet_wrap(~ laag) +
  scale_fill_manual(values = kleuren_regio, labels = label_regio_n(d$regio, d$SlootID, 'sloten'), name = NULL,
                    guide = guide_legend(override.aes = list(size = 3, alpha = 1))) +
  scale_x_continuous(labels = scales::label_number(decimal.mark = ','), breaks = scales::breaks_width(2.5)) +
  scale_y_continuous(labels = scales::label_number(decimal.mark = ','), breaks = scales::breaks_width(2.5)) +
  coord_equal(xlim = lim, ylim = lim, expand = FALSE) +
  labs(title = 'Samenstelling slib volgt de toplaag van de oever',
       x = 'Si/Al oeverlaag (–)', y = 'Si/Al slib (–)',
       caption = paste0('Per sloot de meting uit de analyseselectie (n = ', nrow(d), '). Si/Al uit XRF (totaal Si en Al).\n',
                        'Stippellijn: 1:1-lijn (gelijke samenstelling); ρ = rangcorrelatie (Spearman) over alle sloten, ook die buiten beeld
',
                        '(Si/Al > 15: in de laag 25–50 cm vooral door Al op de detectiegrens van 0,09 g/kg).')) +
  theme_NMI(base_size = 10) + hulplijnen_nmi(as = 'xy') +
  theme(legend.position = 'top', plot.caption = element_text(hjust = 0, size = 7.5),
        panel.border = element_rect(colour = 'grey60', fill = NA))

bewaar_figuur(p, paste0(out_dir, 'si_al_slib_oever.png'), width = 18, height = 11)
