# 18_a13_fingerprint.R -------------------------------------------------------
# A13 Regionale vingerafdruk van slib en oever (west tegen oost): paperversie
# van scripts/fig_fingerprint_verdunning.R (rapport, 193 sloten). Per
# parameter alleen de vormen die inhoudelijk zinvol zijn:
#   * per kg droge stof (zoals gemeten);
#   * per kg minerale delen (x / (1 - OS)) voor de lithogene elementen Si, Al,
#     Ti, Mg en Fe en voor Ca (bindt aan klei en organische stof);
#   * per kg organische stof (x / OS) voor P (totaal, P-AL, P-CaCl2), S en Ca;
#   * verhoudingen zoals gemeten: Fe/P (poriewater en XRF), Fe/S (slib:
#     destructie en XRF; oever: XRF) en pH-CaCl2.
# OS slib = gloeiverlies (B-Ware); OS oever = TOC x 1,72 (geen gloeiverlies in
# dt_bank); OS afgetopt op 99%. De vorm 'per kg minerale delen' is instabiel
# bij bijna puur veen. Wilcoxon west tegen oost per laag, Holm per parameter.
#
# Uitvoer: figures/a13_fingerprint_lithogenic.png,
#   figures/a13_fingerprint_ca_fe_s.png, figures/a13_fingerprint_p.png,
#   figures/a13_fingerprint_ratios.png, tables/a13_fingerprint_tests.csv

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
suppressPackageStartupMessages(library(patchwork))
tb <- laad_pub_data()

sed  <- campagne(tb$dt_sed, tb)
bank <- campagne(tb$dt_bank, tb)
pw   <- campagne(tb$dt_pw, tb)[, .(site_id, region, Fe_P_pw = pw_Fe / pw_P)]
sed[, OM := pmin(OM_pct, 99) / 100]
bank[, OM := pmin(TOC * mm[['C']] * 1.72 / 10, 99) / 100]       # TOC mol/kg -> % OS
for (x in list(sed, bank)) x[, `:=`(Fe_P_xrf = xrf_Fe / xrf_P, Fe_S_xrf = xrf_Fe / xrf_S)]
sed[, Fe_S_dest := dest_Fe / dest_S]

vars <- c('xrf_Si', 'xrf_Al', 'xrf_Ti', 'xrf_Mg', 'xrf_Ca', 'xrf_Fe', 'xrf_S', 'xrf_P',
          'P_AL', 'P_CaCl2', 'pH_CaCl2', 'Fe_P_xrf', 'Fe_S_xrf')
comp <- rbindlist(list(
  sed[, c('site_id', 'region', 'OM', vars, 'Fe_S_dest'), with = FALSE][, layer := 'sludge'],
  bank[, c('site_id', 'region', 'OM', 'layer', vars), with = FALSE]
), fill = TRUE)
comp[, xrf_Ti := xrf_Ti * 1000]                                    # mmol/kg
labels_x <- c(sludge = 'sludge', top = 'bank\n0-25 cm', sub = 'bank\n25-50 cm')
forms_lab <- c(dm = 'per kg dry matter', min = 'per kg mineral matter', om = 'per kg organic matter', raw = 'as measured')

#' Waarden van één variabele in de drie compartimenten
#'
#' @param var Kolomnaam in `comp`.
#' @param layers Lagen (sludge, top, sub).
#' @param suffix Tekst onder de laagnaam op de x-as (bv. meetmethode).
#' @param group Groepsnummer; tussen groepen komt een scheidingslijn.
#' @return data.table met site_id, region, xlab, xorder, group, OM en x.
item <- function(var, layers = c('sludge', 'top', 'sub'), suffix = NULL, group = 1L) {
  out <- comp[layer %in% layers, .(site_id, region, layer, OM, x = get(var))]
  out[, xlab := if (is.null(suffix)) labels_x[layer] else paste0(labels_x[layer], '\n', suffix)]
  out[, xorder := match(layer, names(labels_x))][, group := group][, layer := NULL]
  out[]
}

#' Lange tabel voor één parameter in alle gevraagde vormen
#'
#' @param name Korte naam.
#' @param label Kop van het paneel (met eenheid).
#' @param items data.table uit [item()], eventueel rbind van meerdere.
#' @param forms Deelset van names(forms_lab).
#' @return data.table met par, label, form, xlab, xorder, group, region, value.
par_long <- function(name, label, items, forms) {
  rbindlist(lapply(forms, function(f) {
    items[, .(par = name, label = label, form = f, xlab, xorder = 10L * group + xorder, group, region,
              value = switch(f, dm = x, raw = x, min = x / (1 - OM), om = x / OM))]
  }))
}

long <- rbindlist(list(
  par_long('Si', 'Si (mol/kg)', item('xrf_Si'), c('dm', 'min')),
  par_long('Al', 'Al (mol/kg)', item('xrf_Al'), c('dm', 'min')),
  par_long('Ti', 'Ti (mmol/kg)', item('xrf_Ti'), c('dm', 'min')),
  par_long('Mg', 'Mg (mol/kg)', item('xrf_Mg'), c('dm', 'min')),
  par_long('Ca', 'Ca (mol/kg)', item('xrf_Ca'), c('dm', 'min', 'om')),
  par_long('Fe', 'Fe (mol/kg)', item('xrf_Fe'), c('dm', 'min')),
  par_long('S', 'S (mol/kg)', item('xrf_S'), c('dm', 'om')),
  par_long('P', 'Total P (mol/kg, XRF)', item('xrf_P'), c('dm', 'om')),
  par_long('P_AL', 'P-AL (mmol/kg)', item('P_AL'), c('dm', 'om')),
  par_long('P_CaCl2', 'P-CaCl2 (mmol/kg)', item('P_CaCl2'), c('dm', 'om')),
  par_long('Fe_P_pw', 'Fe/P pore water (mol/mol)',
           pw[, .(site_id, region, xlab = 'pore\nwater', xorder = 1L, group = 1L, OM = NA_real_, x = Fe_P_pw)], 'raw'),
  par_long('Fe_P', 'Fe/P solid, XRF (mol/mol)', item('Fe_P_xrf'), 'raw'),
  par_long('Fe_S', 'Fe/S solid (mol/mol)',
           rbind(item('Fe_S_dest', 'sludge', 'digestion', 1L), item('Fe_S_xrf', suffix = 'XRF', group = 2L)), 'raw'),
  par_long('pH', 'pH-CaCl2 (-)', item('pH_CaCl2'), 'raw')
))[is.finite(value)]
long[, region := factor(region, levels = c('west', 'east'))]

# Toetsen -------------------------------------------------------------------
tst <- long[, .(n_west = sum(region == 'west'), n_east = sum(region == 'east'),
                median_west = median(value[region == 'west']), median_east = median(value[region == 'east']),
                p = if (uniqueN(region) == 2) wilcox.test(value ~ region, exact = FALSE)$p.value else NA_real_),
            by = .(par, label, form, xlab, xorder)]
tst[, p_holm := p.adjust(p, 'holm'), by = par]
tst[, star := fcase(p_holm < 0.001, '***', p_holm < 0.01, '**', p_holm < 0.05, '*', default = 'n.s.')]
tst[, xlab_flat := gsub('\n', ' ', xlab)]
fwrite(tst[order(par, form, xorder), .(par, label, form = forms_lab[form], layer = xlab_flat, n_west, n_east,
                                       median_west, median_east, p, p_holm)],
       'tables/a13_fingerprint_tests.csv', sep = ';', dec = ',')

# Figuren -------------------------------------------------------------------
ref_lines <- list(Fe_P_pw = c(1, 3), Fe_P = c(1, 3), Fe_S = 1)

#' Eén paneel: boxplots per laag en regio, met sterren voor west tegen oost
#'
#' @param dd Subset van `long` voor één parameter en vorm.
#' @param top,left Kop (kolomkop) en y-aslabel (rijlabel) tonen.
#' @return ggplot.
cel <- function(dd, top, left) {
  pn <- dd$par[1]; f <- dd$form[1]
  dd <- copy(dd)[order(xorder)]
  dd[, xlab := factor(xlab, levels = unique(xlab))]
  log_axis <- all(dd$value > 0) && max(dd$value) / min(dd$value) > 30
  tt <- merge(tst[par == pn & form == f, .(xlab, star)], dd[, .(y = max(value)), by = xlab], by = 'xlab')
  tt[, xlab := factor(xlab, levels = levels(dd$xlab))]
  if (log_axis) tt[, y := y * 1.3] else tt[, y := y + 0.06 * diff(range(dd$value))]
  g <- ggplot(dd, aes(x = xlab, y = value, fill = region))
  if (uniqueN(dd$group) > 1L) {
    n_per_group <- dd[, .(n = uniqueN(xlab)), keyby = group]$n
    g <- g + geom_vline(xintercept = cumsum(n_per_group)[-length(n_per_group)] + 0.5, colour = 'grey60', linewidth = 0.4)
  }
  if (!is.null(ref_lines[[pn]])) g <- g + geom_hline(yintercept = ref_lines[[pn]], colour = palette_nmi()[['nmi_dgrey']],
                                                   linetype = 'dashed', linewidth = 0.4)
  g <- g +
    geom_boxplot(outlier.size = 0.4, outlier.alpha = 0.4, linewidth = 0.3, position = position_dodge(width = 0.8), width = 0.7) +
    geom_text(data = tt, aes(x = xlab, y = y, label = star), inherit.aes = FALSE, size = 2.6, colour = palette_nmi()[['nmi_dgrey']]) +
    scale_fill_manual(values = kleuren_regio, name = 'Region', labels = c(west = 'West', east = 'East')) +
    labs(x = NULL, y = if (left) forms_lab[[f]] else NULL, title = if (top) dd$label[1] else NULL) +
    grid_lines_nmi(log_axis) +
    theme(plot.title = element_text(size = 8, face = 'bold'), axis.text.x = element_text(size = 6.5),
          axis.title.y = element_text(size = 8), axis.text.y = element_text(size = 7))
  if (log_axis) g <- g + scale_y_log10(labels = scales::label_number(drop0trailing = TRUE), expand = expansion(mult = c(0.02, 0.12)))
  else g <- g + scale_y_continuous(expand = expansion(mult = c(0.02, 0.12)))
  g
}

#' Figuur met kolommen = parameters en rijen = vormen
#'
#' @param pars Parameternamen (kolommen) in volgorde.
#' @param file Bestandsnaam van de png.
#' @return patchwork (onzichtbaar).
plot_fingerprint <- function(pars, file) {
  sub <- long[par %in% pars]
  forms <- intersect(names(forms_lab), unique(sub$form))
  cells <- list()
  for (f in forms) for (p in pars) {
    dd <- sub[par == p & form == f]
    cells[[length(cells) + 1L]] <- if (nrow(dd) == 0) plot_spacer() else cel(dd, top = f == forms[1], left = p == pars[1])
  }
  widths <- pmax(sub[, .(n = uniqueN(xlab)), by = par][match(pars, par), n], 3)
  p <- wrap_plots(cells, ncol = length(pars), byrow = TRUE, guides = 'collect', widths = widths) +
    plot_annotation(caption = 'Wilcoxon west vs east per layer, Holm-corrected per parameter: *** p < 0.001, ** p < 0.01, * p < 0.05.') &
    theme(legend.position = 'bottom')
  ggsave_nmi(file, plot = p, width = 4 + 1.2 * sum(widths), height = 3 + 5.5 * length(forms), units = 'cm', dpi = 300)
  invisible(p)
}

plot_fingerprint(c('Si', 'Al', 'Ti', 'Mg'), 'figures/a13_fingerprint_lithogenic.png')
plot_fingerprint(c('Ca', 'Fe', 'S'), 'figures/a13_fingerprint_ca_fe_s.png')
plot_fingerprint(c('P', 'P_AL', 'P_CaCl2'), 'figures/a13_fingerprint_p.png')
plot_fingerprint(c('Fe_P_pw', 'Fe_P', 'Fe_S', 'pH'), 'figures/a13_fingerprint_ratios.png')

message('A13: n sloten = ', uniqueN(comp$site_id))
print(tst[order(par, form, xorder), .(par, form, layer = xlab_flat, n_west, n_east, med_w = signif(median_west, 3),
                                      med_e = signif(median_east, 3), p_holm = signif(p_holm, 2))], nrows = 200)
