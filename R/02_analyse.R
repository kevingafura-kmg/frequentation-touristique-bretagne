# =====================================================================
# 02_analyse.R
# Objectif : calculer les indicateurs clés de la fréquentation touristique
#            en Bretagne et produire les graphiques du projet.
# Entrée   : les tables propres créées par 01_nettoyage.R (data/clean/)
# Sorties  : figures/*.png et data/clean/indicateurs_cles.csv
# =====================================================================

library(tidyverse)
library(scales)

# --- 0. Lecture des tables propres ------------------------------------------

annuel   <- read_csv("C:/Users/22015708/Downloads/projet-tourisme-bretagne/data/clean/nuitees_annuelles.csv")
nonres   <- read_csv("C:/Users/22015708/Downloads/projet-tourisme-bretagne/data/clean/part_non_residents.csv")
cat_hot  <- read_csv("C:/Users/22015708/Downloads/projet-tourisme-bretagne/data/clean/categories_hotels.csv")
mensuel  <- read_csv("C:/Users/22015708/Downloads/projet-tourisme-bretagne/data/clean/hotel_mensuel.csv")

deps <- c("Côtes-d'Armor", "Finistère", "Ille-et-Vilaine", "Morbihan")

# Thème commun à tous les graphiques (pour un rendu homogène)
theme_set(theme_minimal(base_size = 12) +
            theme(plot.title = element_text(face = "bold"),
                  panel.grid.minor = element_blank()))
couleurs <- c("Bretagne" = "#0B5394", "France" = "#999999")

dir.create("figures", showWarnings = FALSE)

# =====================================================================
# A. Évolution des nuitées depuis 2019 (indice base 100 = 2019)
# =====================================================================
# Pourquoi un indice ? Pour comparer la Bretagne (petit volume) et la France
# (gros volume) sur une même échelle : 100 = niveau de 2019, avant le Covid.
# Hôtels : Bretagne vs "France entière" ; campings : Bretagne vs "France métropolitaine".
indice <- annuel |>
  filter(annee >= 2019,
         (hebergement == "Hôtels"   & territoire %in% c("Bretagne", "France entière")) |
         (hebergement == "Campings" & territoire %in% c("Bretagne", "France métropolitaine"))) |>
  mutate(zone = if_else(territoire == "Bretagne", "Bretagne", "France")) |>
  group_by(hebergement, zone) |>
  mutate(indice_2019 = nuitees_milliers / nuitees_milliers[annee == 2019] * 100) |>
  ungroup()

g_indice <- ggplot(indice, aes(annee, indice_2019, colour = zone)) +
  geom_hline(yintercept = 100, linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = 1.1) + geom_point(size = 2) +
  facet_wrap(~hebergement) +
  scale_colour_manual(values = couleurs) +
  labs(title = "Campings au-dessus de 2019, hôtels encore en deçà",
       subtitle = "Nuitées, indice base 100 = 2019",
       x = NULL, y = "Indice (2019 = 100)", colour = NULL,
       caption = "Source : Insee, enquête de fréquentation dans les hébergements touristiques")
ggsave("figures/01_indice_2019.png", g_indice, width = 9, height = 4.8, dpi = 150)

# =====================================================================
# B. Saisonnalité hôtelière : part de chaque mois dans l'année
# =====================================================================
saison <- mensuel |>
  filter(territoire == "Bretagne", annee %in% c(2019, 2024)) |>
  group_by(annee) |>
  mutate(part_annee_pct = nuitees_milliers / sum(nuitees_milliers) * 100) |>
  ungroup() |>
  mutate(annee = factor(annee))

g_saison <- ggplot(saison, aes(num_mois, part_annee_pct, colour = annee)) +
  geom_line(linewidth = 1.1) + geom_point(size = 2) +
  scale_x_continuous(breaks = 1:12,
                     labels = c("Jan","Fév","Mar","Avr","Mai","Juin","Juil","Août","Sep","Oct","Nov","Déc")) +
  scale_colour_manual(values = c("2019" = "#999999", "2024" = "#0B5394")) +
  labs(title = "Hôtels bretons : une saison concentrée sur l'été",
       subtitle = "Part de chaque mois dans les nuitées de l'année (%)",
       x = NULL, y = "% des nuitées annuelles", colour = NULL,
       caption = "Source : Insee, enquête de fréquentation dans les hébergements touristiques")
ggsave("figures/02_saisonnalite_hotels.png", g_saison, width = 9, height = 4.8, dpi = 150)

# Poids de juillet-août dans l'année
poids_ete <- saison |>
  group_by(annee) |>
  summarise(part_juil_aout_pct = sum(part_annee_pct[num_mois %in% c(7, 8)]), .groups = "drop")

# =====================================================================
# C. Les départements bretons (hôtels)
# =====================================================================
dep_hotels <- annuel |>
  filter(hebergement == "Hôtels", territoire %in% deps, annee %in% c(2019, 2023, 2024)) |>
  pivot_wider(names_from = annee, values_from = nuitees_milliers, names_prefix = "n_") |>
  mutate(evol_2023_2024_pct = (n_2024 / n_2023 - 1) * 100,
         evol_2019_2024_pct = (n_2024 / n_2019 - 1) * 100,
         poids_2024_pct     = n_2024 / sum(n_2024) * 100) |>
  left_join(nonres |> filter(hebergement == "Hôtels", annee == 2024) |>
              select(territoire, part_non_res_2024 = part_non_residents_pct),
            by = "territoire") |>
  arrange(desc(n_2024))

g_dep <- dep_hotels |>
  ggplot(aes(reorder(territoire, evol_2019_2024_pct), evol_2019_2024_pct)) +
  geom_col(fill = "#0B5394") +
  geom_text(aes(label = sprintf("%+.1f %%", evol_2019_2024_pct)), hjust = -0.1, size = 4) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.25))) +
  labs(title = "Nuitées hôtelières par département : évolution 2019-2024",
       x = NULL, y = "Évolution 2024 vs 2019 (%)",
       caption = "Source : Insee, enquête de fréquentation dans les hébergements touristiques")
ggsave("figures/03_departements_hotels.png", g_dep, width = 9, height = 4.5, dpi = 150)

# =====================================================================
# D. Taux d'occupation des hôtels : Bretagne vs France (moyenne 2022-2024)
# =====================================================================
occup <- mensuel |>
  filter(annee %in% 2022:2024, territoire %in% c("Bretagne", "France entière")) |>
  group_by(territoire, num_mois) |>
  summarise(taux = mean(taux_occupation_pct, na.rm = TRUE), .groups = "drop") |>
  mutate(zone = if_else(territoire == "Bretagne", "Bretagne", "France"))

g_occup <- ggplot(occup, aes(num_mois, taux, colour = zone)) +
  geom_line(linewidth = 1.1) + geom_point(size = 2) +
  scale_x_continuous(breaks = 1:12,
                     labels = c("Jan","Fév","Mar","Avr","Mai","Juin","Juil","Août","Sep","Oct","Nov","Déc")) +
  scale_colour_manual(values = couleurs) +
  labs(title = "Taux d'occupation des hôtels : un pic d'août bien supérieur à la moyenne nationale",
       subtitle = "Moyenne 2022-2024, par mois (%)",
       x = NULL, y = "Taux d'occupation (%)", colour = NULL,
       caption = "Source : Insee, enquête de fréquentation dans les hébergements touristiques")
ggsave("figures/04_taux_occupation.png", g_occup, width = 9, height = 4.8, dpi = 150)

# =====================================================================
# E. Montée en gamme de l'hôtellerie bretonne
# =====================================================================
gamme <- cat_hot |>
  filter(territoire == "Bretagne") |>
  group_by(annee) |>
  mutate(part_pct = nuitees_milliers / sum(nuitees_milliers) * 100) |>
  ungroup()

g_gamme <- gamme |>
  mutate(categorie = factor(categorie, levels = c("NC", "1-2 étoiles", "3 étoiles", "4-5 étoiles"))) |>
  ggplot(aes(annee, part_pct, fill = categorie)) +
  geom_area(alpha = 0.9) +
  scale_fill_brewer(palette = "Blues") +
  labs(title = "Hôtels bretons : la part des 4-5 étoiles progresse",
       subtitle = "Répartition des nuitées par catégorie (%)",
       x = NULL, y = "% des nuitées", fill = NULL,
       caption = "Source : Insee, enquête de fréquentation dans les hébergements touristiques")
ggsave("figures/05_montee_en_gamme.png", g_gamme, width = 9, height = 4.8, dpi = 150)

part_haut_de_gamme <- gamme |> filter(categorie == "4-5 étoiles", annee %in% c(2011, 2019, 2024)) |>
  select(annee, part_pct)

# =====================================================================
# F. Campings par département (2019-2024)
# =====================================================================
camp_dep <- annuel |>
  filter(hebergement == "Campings", territoire %in% deps)

g_camp <- ggplot(camp_dep, aes(annee, nuitees_milliers / 1000, colour = territoire)) +
  geom_line(linewidth = 1.1) + geom_point(size = 2) +
  scale_colour_brewer(palette = "Set1") +
  labs(title = "Campings : le Finistère et le Morbihan concentrent la fréquentation",
       subtitle = "Nuitées de la saison (avril-septembre), en millions",
       x = NULL, y = "Millions de nuitées", colour = NULL,
       caption = "Source : Insee, enquête de fréquentation dans les hébergements touristiques")
ggsave("figures/06_campings_departements.png", g_camp, width = 9, height = 4.8, dpi = 150)

# =====================================================================
