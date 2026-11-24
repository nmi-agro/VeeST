# 07_a8_variance.R ----------------------------------------------------------
# A8 Variantie-opdeling van de P-verrijking: tussen gebieden, tussen sloten
# binnen gebieden en binnen sloten (herhaalmetingen). Binnen-slootvariantie
# komt uit de WP2-sloten die in 2024 en 2026 op dezelfde locaties zijn
# bemonsterd (plus de WP1-sloten met een enkele meting). Model:
#   y ~ 1 + (1 | gebied) + (1 | sloot), y op log-schaal, voor log(EF_P),
#   log(P-AL slib), log(P-totaal slib, destructie) en log(poriewater-P).
# Let op: de oevermonsters van 2026 zijn in het lab anders behandeld dan die
# van 2024 (restvocht, TOC); de binnen-slootvariantie van EF_P bevat dus ook
# dat labverschil. P-AL, P-totaal en poriewater-P van het slib niet.
#
# Uitvoer: figures/a8_variance_components.png, tables/a8_variance_components.csv,
#   tables/a8_repeatability_wp2.csv

source('R/publicaties/00_setup.R', encoding = 'UTF-8')
suppressPackageStartupMessages(library(lme4))
tb <- laad_pub_data()

# Alle jaren met slibchemie voor de geselecteerde sloten (campagnejaar + WP2 2026)
site <- tb$dt_site[selected == TRUE, .(site_id, area, region, campaign_year)]
sed <- merge(tb$dt_sed, site, by = 'site_id')[!is.na(P_AL)]
pw  <- tb$dt_pw[, .(site_id, year, pw_P)]
bank <- tb$dt_bank[layer == 'top', .(site_id, year, bank_P_Ti = xrf_P / xrf_Ti)]
d <- Reduce(function(x, y) merge(x, y, by = c('site_id', 'year'), all.x = TRUE), list(sed, pw, bank))
d[, `:=`(log_EF_P = log((xrf_P / xrf_Ti) / bank_P_Ti), log_P_AL = log(P_AL), log_P_tot = log(dest_P), log_pw_P = log(pw_P))]
resp <- c('log_EF_P', 'log_P_AL', 'log_P_tot', 'log_pw_P')
label_resp <- c(log_EF_P = 'log EF P', log_P_AL = 'log P-AL sludge', log_P_tot = 'log total P sludge', log_pw_P = 'log pore-water P')

#' Variantiecomponenten van een respons
#'
#' @param y Responsnaam.
#' @param d Data met area, site_id en de respons.
#' @return data.table met variantie en aandeel per niveau.
var_comp <- function(y, d) {
  dd <- d[is.finite(get(y))]
  m <- lme4::lmer(as.formula(paste(y, '~ 1 + (1 | area) + (1 | site_id)')), data = dd, REML = TRUE)
  vc <- as.data.table(lme4::VarCorr(m))[, .(level = grp, variance = vcov)]
  vc[, level := factor(level, levels = c('area', 'site_id', 'Residual'), labels = c('between areas', 'between ditches', 'within ditches'))]
  vc[, `:=`(share = variance / sum(variance), response = y, n_obs = nrow(dd), n_sites = uniqueN(dd$site_id),
            n_repeat = dd[, .N, by = site_id][N > 1, .N], n_area = uniqueN(dd$area))]
  vc[]
}
vc <- rbindlist(lapply(resp, var_comp, d = d))
vc[, response := factor(response, levels = resp, labels = label_resp)]
# Herhaalbaarheid WP2 2024-2026: SD van het verschil / sqrt(2), als factor
rep_tab <- d[wp == 'WP2' & year %in% c(2024, 2026)]
rep_tab <- rbindlist(lapply(resp, function(y) {
  w <- dcast(rep_tab[is.finite(get(y))], site_id ~ year, value.var = y)
  w <- w[!is.na(`2024`) & !is.na(`2026`)]
  dif <- w$`2026` - w$`2024`
  data.table(response = label_resp[[y]], n_pairs = nrow(w), median_ratio_2026_2024 = exp(median(dif)),
             repeatability_sd_log = sd(dif) / sqrt(2), repeatability_factor = exp(sd(dif) / sqrt(2)),
             p_change = wilcox.test(dif, exact = FALSE)$p.value)
}))
fwrite(vc, 'tables/a8_variance_components.csv', sep = ';', dec = ',')
fwrite(rep_tab, 'tables/a8_repeatability_wp2.csv', sep = ';', dec = ',')

kleuren_niveau <- c('between areas' = palette_nmi()[['nmi_dgreen']], 'between ditches' = palette_nmi()[['nmi_lgreen']],
                    'within ditches' = palette_nmi()[['nmi_dgrey']])
p_a8 <- ggplot(vc, aes(x = response, y = share, fill = level)) +
  geom_col(width = 0.65, colour = 'white', linewidth = 0.3) +
  scale_fill_manual(values = kleuren_niveau, name = NULL) +
  scale_y_continuous(labels = scales::label_percent(), expand = expansion(mult = c(0, 0.02))) +
  labs(x = NULL, y = 'Share of variance',
       caption = sprintf('Within-ditch variance: %d WP2 ditches sampled in 2024 and 2026\n(EF P also includes the 2026 bank lab difference)',
                         vc[response == 'log P-AL sludge', n_repeat][1]))
ggsave_nmi('figures/a8_variance_components.png', plot = p_a8, width = 16, height = 9, units = 'cm', dpi = 300)

print(vc[, .(response, level, variance = round(variance, 3), share = round(share, 2), n_obs, n_sites, n_repeat, n_area)])
print(rep_tab)
