# =====================================================================
# 01_nettoyage.R
# Objectif : transformer le fichier Excel de l'Insee (une feuille par
#            tableau, avec des lignes de titre) en tables propres (CSV)
#            utilisables dans R et dans Power BI.
# Source   : Insee, Conjoncture Bretagne n°54 (juin 2025),
#            enquête de fréquentation dans les hébergements touristiques.
# Lancer   : depuis la racine du projet (setwd("chemin/vers/projet-tourisme-bretagne"))
# =====================================================================

# --- 0. Packages -------------------------------------------------------
# readxl : lire les fichiers Excel / tidyverse : manipuler et tracer les données
library(readxl)
library(tidyverse)

fichier <- "data/raw/br_inc_54_tourisme.xlsx"

# --- 1. Une fonction pour lire une feuille ---------------------------------
# Chaque feuille commence par 5 ou 6 lignes de métadonnées (titre, unité,
# source...), puis une ligne d'en-tête dont la 1re cellule vaut "periode".
# On lit tout sans en-tête, on repère cette ligne, puis on garde ce qui suit.
lire_feuille <- function(nom_feuille) {
  # On retrouve la feuille en ignorant les accents (mais pas les majuscules :
  # "Hotel_Nuitées" et "hotel_nuitees" sont deux feuilles différentes).
  # Cela évite les problèmes d'encodage entre Windows, Mac et Linux.
  gommer <- function(x) stringi::stri_trans_general(x, "Latin-ASCII")
  vrai_nom <- excel_sheets(fichier)[gommer(excel_sheets(fichier)) == gommer(nom_feuille)]
  brut <- read_excel(fichier, sheet = vrai_nom, col_names = FALSE,
                     .name_repair = "unique_quiet")
  brut <- brut |> mutate(across(everything(), as.character))  # tout en texte pour commencer
  ligne_entete <- which(brut[[1]] == "periode")[1]            # position de la ligne "periode"
  noms <- as.character(unlist(brut[ligne_entete, ]))          # noms de colonnes
  donnees <- brut[(ligne_entete + 1):nrow(brut), ]
  names(donnees) <- noms
  donnees <- donnees |> filter(!is.na(periode))               # on retire les lignes vides
  donnees
}

# --- 2. Passer du format "large" au format "long" ---------------------------
# Format large : une colonne par territoire (Bretagne, Finistère...).
# Format long  : une ligne = (période, territoire, valeur). C'est le format
# idéal pour ggplot2 et pour Power BI.
vers_long <- function(df, nom_valeur) {
  df |>
    pivot_longer(cols = -periode, names_to = "territoire", values_to = nom_valeur) |>
    mutate(!!nom_valeur := as.numeric(.data[[nom_valeur]]))   # texte -> nombre (les vides deviennent NA)
}

# --- 3. Tables ANNUELLES ----------------------------------------------------
hotel_nuitees_an <- lire_feuille("Hotel_Nuitées") |>
  vers_long("nuitees_milliers") |>
  rename(annee = periode) |>
  mutate(annee = as.integer(annee), hebergement = "Hôtels")

camping_nuitees_an <- lire_feuille("Camping_Nuitées") |>
  vers_long("nuitees_milliers") |>
  rename(annee = periode) |>
  mutate(annee = as.integer(annee), hebergement = "Campings")

# Table unique "nuitées annuelles par hébergement et territoire"
nuitees_annuelles <- bind_rows(hotel_nuitees_an, camping_nuitees_an) |>
  filter(!is.na(nuitees_milliers)) |>
  select(annee, hebergement, territoire, nuitees_milliers)

# Part de la clientèle non résidente (venue de l'étranger)
hotel_nonres <- lire_feuille("Hotel_Part_nuitées_non_res") |>
  vers_long("part_non_residents_pct") |>
  rename(annee = periode) |>
  mutate(annee = as.integer(annee), hebergement = "Hôtels")

camping_nonres <- lire_feuille("Camping_Part_nuitées_non_res") |>
  vers_long("part_non_residents_pct") |>
  rename(annee = periode) |>
  mutate(annee = as.integer(annee), hebergement = "Campings")

part_non_residents <- bind_rows(hotel_nonres, camping_nonres) |>
  filter(!is.na(part_non_residents_pct)) |>
  select(annee, hebergement, territoire, part_non_residents_pct)

# Hôtels : nuitées par catégorie (Bretagne et France entière)
categories_hotels <- map_dfr(
  c("NC" = "Hotel_Nuitées_NC", "1-2 étoiles" = "Hotel_Nuitées_1_2_étoiles",
    "3 étoiles" = "Hotel_Nuitées_3_étoiles", "4-5 étoiles" = "Hotel_Nuitées_4_5_étoiles"),
  \(feuille) lire_feuille(feuille) |> vers_long("nuitees_milliers"),
  .id = "categorie"
) |>
  rename(annee = periode) |>
  mutate(annee = as.integer(annee)) |>
  filter(!is.na(nuitees_milliers))

# Total hôtels + campings + autres hébergements (AHCT), Bretagne et France métropolitaine
total_hebergements <- lire_feuille("Total_Hotel_AHCT_Camping") |>
  vers_long("nuitees_milliers") |>
  rename(annee = periode) |>
  mutate(annee = as.integer(annee))

# --- 4. Tables MENSUELLES ------------------------------------------------
# La période est écrite "2011M01". On la transforme en vraie date (1er du mois).
vers_date <- function(p) as.Date(paste0(substr(p, 1, 4), "-", substr(p, 6, 7), "-01"))

hotel_mensuel <- lire_feuille("hotel_nuitees") |>
  vers_long("nuitees_milliers") |>
  rename(mois = periode) |>
  left_join(
    lire_feuille("Hotel_Taux_occupation") |> vers_long("taux_occupation_pct") |>
      rename(mois = periode),
    by = c("mois", "territoire")
  ) |>
  left_join(
    lire_feuille("chambres") |> vers_long("chambres_offertes_milliers") |>
      rename(mois = periode),
    by = c("mois", "territoire")
  ) |>
  mutate(date = vers_date(mois),
         annee = as.integer(format(date, "%Y")),
         num_mois = as.integer(format(date, "%m"))) |>
  select(date, annee, num_mois, territoire,
         nuitees_milliers, taux_occupation_pct, chambres_offertes_milliers) |>
  filter(!is.na(nuitees_milliers))

camping_taux_mensuel <- lire_feuille("Camping_Taux_occupation") |>
  vers_long("taux_occupation_pct") |>
  rename(mois = periode) |>
  mutate(date = vers_date(mois)) |>
  filter(!is.na(taux_occupation_pct)) |>   # les campings ne sont enquêtés que d'avril à septembre
  select(date, territoire, taux_occupation_pct)

# --- 5. Vérifications rapides (toujours contrôler ses données !) ---------------------------------------
cat("Hôtels, Bretagne 2024 (attendu : 7 595 milliers de nuitées) :\n")
print(nuitees_annuelles |> filter(hebergement == "Hôtels", territoire == "Bretagne", annee == 2024))
cat("\nPériode des données mensuelles hôtels :", format(min(hotel_mensuel$date)), "->", format(max(hotel_mensuel$date)), "\n")
cat("Territoires :", paste(unique(nuitees_annuelles$territoire), collapse = ", "), "\n")

# --- 6. Export des tables propres ------------------------------------------
# write_excel_csv() écrit un CSV en UTF-8 avec BOM : les accents s'affichent bien dans Excel et Power BI.
write_excel_csv(nuitees_annuelles,    "data/clean/nuitees_annuelles.csv")
write_excel_csv(part_non_residents,   "data/clean/part_non_residents.csv")
write_excel_csv(categories_hotels,    "data/clean/categories_hotels.csv")
write_excel_csv(total_hebergements,   "data/clean/total_hebergements.csv")
write_excel_csv(hotel_mensuel,        "data/clean/hotel_mensuel.csv")
write_excel_csv(camping_taux_mensuel, "data/clean/camping_taux_mensuel.csv")
cat("\nTables propres écrites dans data/clean/\n")
