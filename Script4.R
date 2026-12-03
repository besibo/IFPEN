library(tidyverse)
library(readxl)
library(skimr)
library(janitor)
library(ggcorrplot)
library(GGally)

dat_raw <- read_excel("Data/RockEval/RE-data-IK-30112026.xlsx")
dat_raw

glimpse(dat_raw)
dat_raw |>
  count(Sample)

dat <- dat_raw |>
  clean_names() |>
  mutate(sample = if_else(sample == "DVB-104-2019", "DVB104-2019", sample)) |>
  select(-(toc_corr_percent_soc_percent:ismo_percent)) |>
  filter_out(is.na(i)) |>
  separate(sample, into = c("ech", "annee"), sep = -4) |>
  mutate_if(is.character, as.factor)

dat_num <- dat |>
  select_if(is.numeric)

# Corrélation
dat_num |>
  select(-starts_with("S"), -rc_percent, s2_mg_g) |>
  cor() |>
  ggcorrplot(hc.order = TRUE)


###########

# Données Sensa et Marie-Liesse
dat_raw <- read_excel("Data/RockEval/Data_StatFormation.xlsx")
dat_raw

# Mise en forme
dat <- dat_raw |>
  mutate_if(is.character, as.factor) |>
  clean_names() |>
  select(-toc, -s2)


dat_num <- dat |>
  select_if(is.numeric)

dat_num |>
  cor() |>
  ggcorrplot(hc.order = TRUE, )

dat_num |>
  cor() |>
  round(2)

dat_num |>
  select(i_index, r_index) |>
  cor()

dat_num |>
  select(hi, r_index, bact_nb, bact_div) |>
  ggpairs()

## ACP
nvar <- ncol(dat_num)
res <- dudi.pca(dat_num, scannf = FALSE, nf = nvar)
aide <- inertia.dudi(res, col.inertia = TRUE)

aide$tot.inertia |>
  round(2)

100 / nvar

aide$col.abs |>
  round(2)

aide$col.rel |>
  round(2)

# Axe F1 : fung_div, tc, i_index, r_index, minc
# Axe F2 : fung_nb, bact_nb, fung_div, bact_div, hi, r_index
# Axe F3 : bact_nb, tc, oi, hi
# Axe F4 : min_substrat, bact_div, ratio_bn_nb, oi

# Cercles des corrélations
s.corcircle(res$co, xax = 1, yax = 2)
s.corcircle(res$co, xax = 3, yax = 4)

# Graphique des individus
dat_all <- dat |>
  cbind(res$li)

dat_all |>
  ggplot(aes(x = Axis1, y = Axis2, color = soil)) +
  geom_point() +
  stat_ellipse() +
  geom_segment(
    data = res$co,
    aes(x = 0, y = 0, xend = 2 * Comp1, yend = 2 * Comp2),
    inherit.aes = FALSE
  ) +
  geom_text(
    data = res$co,
    aes(label = rownames(res$co), x = 2.1 * Comp1, y = 2.1 * Comp2),
    inherit.aes = FALSE
  ) +
  labs(x = "F1 (29.2%)", y = "F2 (26.8%)")


dat_all |>
  ggplot(aes(
    x = Axis1,
    y = Axis2,
    color = substrat,
    shape = soil,
    group = substrat
  )) +
  geom_point() +
  geom_line() +
  labs(x = "F1 (29.2%)", y = "F2 (26.8%)")

dat_all |>
  ggplot(aes(x = Axis3, y = Axis4, color = substrat, group = substrat)) +
  geom_point() +
  geom_line() +
  labs(x = "F3 (15%)", y = "F4 (10%)")
