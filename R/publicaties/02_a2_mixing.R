# 02_a2_mixing.R ------------------------------------------------------------
# A2 Mengmodel voor de herkomst van het slib op basis van inerte elementen
# (Si, Al, Ti, Ga, Nb; Nb vervangt Zr dat niet in de XRF zit).
#
# Mengen van mineraal materiaal is lineair in de samenstelling van de minerale
# fractie. Per sloot wordt daarom de samenstelling van de vijf inerte elementen
# (gesloten op som 1) van het slib ontleed in de toplaag (0-25 cm) en de
# diepe laag (25-50 cm) van de oever met NNLS en de nevenvoorwaarde som = 1.
# Onzekerheid per sloot: jackknife over de vijf elementen. Een derde, externe
# bron met onbekende samenstelling wordt op datasetniveau geschat (optim over
# de gesloten samenstelling, NNLS per sloot). De log-ratio's Si/Al, Ti/Al,
# Nb/Ti en Ga/Al worden gebruikt voor de figuur en als controle
# (clr-afstand slib tot elke laag, zoals in scripts/fig_veentypering.R).
#
# Uitvoer: figures/a2_mixing_ratios.png, figures/a2_mixing_fractions.png,
#   tables/a2_mixing_summary.csv, tables/a2_mixing_area.csv,
#   tables/a2_mixing_external.csv, (SharePoint) publicaties/a2_mix_site.rds

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
library(nnls)
tb <- laad_pub_data()
inert <- c('Si', 'Al', 'Ti', 'Ga', 'Nb')

#' Samenstelling van de inerte elementen per compartiment (gesloten op 1)
#'
#' @param tb Uitvoer van [laad_pub_data()].
#' @return list met matrices sed, top, sub (rijen = sloten) en de sleutel.
maak_inert <- function(tb) {
  sed <- campagne(tb$dt_sed, tb)
  bank <- campagne(tb$dt_bank, tb)
  pak <- function(d) {
    m <- as.matrix(d[, .(Si = xrf_Si, Al = xrf_Al, Ti = xrf_Ti, Ga = xrf_Ga / 1000, Nb = xrf_Nb / 1000)])
    rownames(m) <- d$site_id
    m
  }
  s <- pak(sed); t <- pak(bank[layer == 'top']); u <- pak(bank[layer == 'sub'])
  ids <- Reduce(intersect, list(rownames(s), rownames(t), rownames(u)))
  ok <- ids[complete.cases(s[ids, ], t[ids, ], u[ids, ])]
  sluit <- function(m) m / rowSums(m)
  list(sed = sluit(s[ok, ]), top = sluit(t[ok, ]), sub = sluit(u[ok, ]),
       key = sed[match(ok, site_id), .(site_id, area, region, campaign_year)])
}

#' NNLS-ontleding van één monster in bronnen met som = 1
#'
#' @param y Samenstelling van het monster (vector, som 1).
#' @param bronnen Matrix met een kolom per bron.
#' @param w Gewicht per element (schaal: 1 / sd over de dataset).
#' @param lambda Gewicht van de som-nevenvoorwaarde.
#' @return list(f = fracties, misfit = gewogen residu).
ontleed <- function(y, bronnen, w, lambda = 100) {
  A <- rbind(bronnen * w, rep(lambda, ncol(bronnen)))
  b <- c(y * w, lambda)
  fit <- nnls::nnls(A, b)
  f <- fit$x / sum(fit$x)
  list(f = f, misfit = sqrt(sum((bronnen %*% f - y)^2 * w^2) / length(y)))
}

#' Mengmodel voor alle sloten, met jackknife over de elementen
#'
#' @param inert Uitvoer van [maak_inert()].
#' @param ext Samenstelling van een externe bron (NULL = tweebronnenmodel).
#' @return data.table met fracties, jackknife-bereik en misfit per sloot.
meng_alle <- function(inert, ext = NULL) {
  w <- 1 / apply(rbind(inert$sed, inert$top, inert$sub), 2, sd)
  n_el <- ncol(inert$sed)
  rbindlist(lapply(seq_len(nrow(inert$sed)), function(i) {
    B <- cbind(top = inert$top[i, ], sub = inert$sub[i, ])
    if (!is.null(ext)) B <- cbind(B, ext = ext)
    fit <- ontleed(inert$sed[i, ], B, w)
    jk <- sapply(seq_len(n_el), function(j) ontleed(inert$sed[i, -j], B[-j, , drop = FALSE], w[-j])$f)
    data.table(site_id = rownames(inert$sed)[i],
               f_top = fit$f[1], f_sub = fit$f[2], f_ext = if (is.null(ext)) 0 else fit$f[3],
               f_top_min = min(jk[1, ]), f_top_max = max(jk[1, ]), misfit = fit$misfit)
  }))
}

inert_dt <- maak_inert(tb)
mix2 <- meng_alle(inert_dt)

# Externe bron: samenstelling op datasetniveau geschat (softmax-parametrisatie)
doel_ext <- function(theta) {
  ext <- exp(c(0, theta)); ext <- ext / sum(ext)
  mean(meng_alle(inert_dt, ext)$misfit)
}
start <- log(colMeans(inert_dt$sed) / colMeans(inert_dt$sed)[1])[-1]
opt <- optim(start, doel_ext, method = 'Nelder-Mead', control = list(maxit = 300))
ext_comp <- exp(c(0, opt$par)); ext_comp <- ext_comp / sum(ext_comp); names(ext_comp) <- inert
mix3 <- meng_alle(inert_dt, ext_comp)

# clr-afstand als controle (zelfde maat als het bestaande resultaat)
clr <- function(m) { l <- log(m); l - rowMeans(l) }
d_top <- sqrt(rowSums((clr(inert_dt$sed) - clr(inert_dt$top))^2))
d_sub <- sqrt(rowSums((clr(inert_dt$sed) - clr(inert_dt$sub))^2))

mix <- merge(inert_dt$key, mix2, by = 'site_id')
mix[, f_ext := NULL]
setnames(mix, c('f_top', 'f_sub', 'f_top_min', 'f_top_max', 'misfit'),
         c('f_top2', 'f_sub2', 'f_top2_min', 'f_top2_max', 'misfit2'))
mix <- merge(mix, mix3, by = 'site_id')
mix[, `:=`(d_clr_top = d_top[site_id], d_clr_sub = d_sub[site_id])]
mix[, nearest := fifelse(d_clr_top <= d_clr_sub, 'top', 'sub')]
saveRDS(mix, paste0(pub_dir, 'a2_mix_site.rds'))

# Tabellen ------------------------------------------------------------------
vat <- function(d, by) d[, .(
  n = .N,
  f_top_2src = med_iqr(f_top2), share_top_dominant_2src = mean(f_top2 > 0.5),
  f_top_3src = med_iqr(f_top), f_sub_3src = med_iqr(f_sub), f_ext_3src = med_iqr(f_ext),
  share_nearest_top_clr = mean(nearest == 'top'),
  misfit_2src = med_iqr(misfit2, 3), misfit_3src = med_iqr(misfit, 3)
), by = by]
mix_summary <- rbindlist(list(vat(mix, NULL)[, region := 'all'], vat(mix, 'region')), use.names = TRUE, fill = TRUE)
mix_area <- vat(mix, c('region', 'area'))[n >= 3][order(region, area)]
ext_tab <- data.table(element = inert, external = round(ext_comp, 4),
                      sludge_mean = round(colMeans(inert_dt$sed), 4),
                      top_mean = round(colMeans(inert_dt$top), 4), sub_mean = round(colMeans(inert_dt$sub), 4))
fwrite(mix_summary, 'tables/a2_mixing_summary.csv', sep = ';', dec = ',')
fwrite(mix_area, 'tables/a2_mixing_area.csv', sep = ';', dec = ',')
fwrite(ext_tab, 'tables/a2_mixing_external.csv', sep = ';', dec = ',')

# Figuren -------------------------------------------------------------------
ratio_dt <- rbindlist(lapply(c('sed', 'top', 'sub'), function(k) {
  m <- inert_dt[[k]]
  data.table(site_id = rownames(m), compartment = k, Si_Al = m[, 'Si'] / m[, 'Al'], Ti_Al = m[, 'Ti'] / m[, 'Al'])
}))
ratio_dt <- merge(ratio_dt, inert_dt$key[, .(site_id, region)], by = 'site_id')
ratio_dt[, compartment := factor(compartment, levels = c('sed', 'top', 'sub'),
                                 labels = c('Sludge', 'Bank 0-25 cm', 'Bank 25-50 cm'))]
kleuren_comp <- c('Sludge' = palette_nmi()[['nmi_dgrey']], 'Bank 0-25 cm' = kleuren_laag[['top']],
                  'Bank 25-50 cm' = kleuren_laag[['sub']])
p_a2 <- ggplot(ratio_dt, aes(x = Ti_Al, y = Si_Al, colour = compartment)) +
  geom_point(size = 1.2, alpha = 0.6) +
  stat_ellipse(level = 0.68, linewidth = 0.7) +
  facet_wrap(~region, labeller = labeller(region = c(west = 'West', east = 'East'))) +
  scale_colour_manual(values = kleuren_comp, name = NULL) +
  scale_x_log10() + scale_y_log10() +
  coord_cartesian(xlim = c(0.008, 0.1), ylim = c(2, 40)) +
  labs(x = 'Ti/Al (mol/mol)', y = 'Si/Al (mol/mol)',
       caption = sprintf('%d of %d points outside the plotted range (near-pure sand, Al close to detection limit)',
                         ratio_dt[Si_Al > 40 | Ti_Al > 0.1, .N], nrow(ratio_dt)))
ggsave_nmi('figures/a2_mixing_ratios.png', plot = p_a2, width = 16, height = 10, units = 'cm', dpi = 300)

frac_l <- melt(mix[, .(site_id, region, `2 sources: top` = f_top2, `3 sources: top` = f_top,
                        `3 sources: sub` = f_sub, `3 sources: external` = f_ext)],
               id.vars = c('site_id', 'region'), variable.name = 'fraction', value.name = 'f')
p_a2b <- ggplot(frac_l, aes(x = f, fill = region)) +
  geom_histogram(binwidth = 0.1, boundary = 0, position = 'stack', colour = 'white', linewidth = 0.2) +
  facet_wrap(~fraction, nrow = 1) +
  scale_fill_manual(values = kleuren_regio, name = 'Region', labels = c(west = 'West', east = 'East')) +
  scale_x_continuous(labels = scales::label_percent()) +
  labs(x = 'Estimated contribution to the sludge mineral fraction', y = 'Number of ditches')
ggsave_nmi('figures/a2_mixing_fractions.png', plot = p_a2b, width = 16, height = 8, units = 'cm', dpi = 300)

message('A2: n sloten = ', nrow(mix))
print(mix_summary)
print(ext_tab)
print(mix[, .(share_top2 = mean(f_top2 > 0.5), median_f_top2 = median(f_top2), jk_width = median(f_top2_max - f_top2_min)), by = campaign_year])
