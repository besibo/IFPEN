# Installation des packages
library(tidyverse)

# Test Binomial
boys <- 5218
girls <- 4683
n <- boys + girls
binom.test(boys, n, p = 0.5)

# Comparaison de proportions
manges <- c(1, 10)
totaux <- c(50, 45)
prop.test(manges, totaux)

# Exercice
library(readr)
squid <- read_delim(
  "Data/squid.txt",
  delim = "\t",
  escape_double = FALSE,
  trim_ws = TRUE
)

# Si vous avez importé avec base au lieu de readr
squid <- as_tibble(squid)

squid

# Au site 2, la proportion de femelles est-elle égale à 50% ?
n_femelles_2 <- squid |>
  filter(Location == 2, Sex == 2) |>
  nrow()

n_indiv_2 <- squid |>
  filter(Location == 2) |>
  nrow()

# H0 : prop femelles au site 2 vaut 50%
# HA : prop femelles au site 2 ne vaut pas 50%
binom.test(x = n_femelles_2, n = n_indiv_2, p = 0.5)

#
# La proportion de femelles est-elle différente entre sites 1 et 3 ?
# H0 : p1 = p3
# HA : p1 ≠ p3

# Nombres de femelles
squid |>
  filter(Location %in% c(1, 3)) |>
  summarise(
    femelles = sum(Sex == 2),
    total = n(),
    pourcent_fem = 100 * femelles / total,
    .by = Location
  )

# Réalisation du test
prop.test(x = c(960, 186), n = c(1991, 447))


# Paradoxe de Simpson
library(palmerpenguins)
penguins |>
  ggplot(aes(x = bill_depth_mm, y = bill_length_mm, color = species)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE)


old <- read_csv("Data/old_faithful.csv")
old

old |>
  ggplot(aes(x = eruptions, y = waiting)) +
  geom_point()

old |>
  ggplot(aes(sample = eruptions)) +
  geom_qq_line() +
  geom_qq(alpha = 0.5)

old |>
  ggplot(aes(x = eruptions)) +
  geom_density(fill = "steelblue", alpha = 0.2) +
  geom_histogram(bins = 30, aes(y = after_stat(density)))


old |>
  ggplot(aes(x = eruptions)) +
  geom_density(fill = "steelblue")

shapiro.test(old$eruptions)


old |>
  ggplot(aes(sample = waiting)) +
  geom_qq_line() +
  geom_qq(alpha = 0.5)


cor.test(old$eruptions, old$waiting, method = "spearman")

# ---- Ref pour analyse discriminante
# --------
library(MASS)
data(crabs)
crabs
?crabs

crabs <- as_tibble(crabs) |>
  mutate(id = row_number()) |>
  unite("group", sp, sex, remove = FALSE)

crabs |>
  count(sp, sex)

library(tidymodels)

split <- initial_split(crabs, prop = 0.70, strata = group) # 70% train, 30% test
apprentissage <- training(split)
test <- testing(split)

apprentissage |>
  select(FL:BD)

mesures <- c("FL", "RW", "CL", "CW", "BD")

library(GGally)

apprentissage |>
  dplyr::select(all_of(mesures)) |>
  ggpairs(aes(colour = apprentissage$group))

apprentissage |>
  dplyr::select(all_of(mesures), group) |>
  group_by(group) |>
  skimr::skim()
