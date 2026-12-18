# Fréquentation touristique en Bretagne : analyse et tableau de bord

Projet personnel d'analyse de la fréquentation des hébergements touristiques bretons
(hôtels et campings), de 2011 à 2024, à partir des données publiques de l'Insee.

## Questions posées

1. La fréquentation est-elle revenue au niveau d'avant la crise sanitaire (2019) ?
2. Comment se répartit elle entre les départements bretons ?
3. Quelle est la saisonnalité de l'hôtellerie, et comment évolue-t-elle ?
4. Quelle est la part de la clientèle étrangère, et la montée en gamme de l'offre ?

## Données

* **Source** : Insee, enquête de fréquentation dans les hébergements touristiques,
publication *Insee Conjoncture Bretagne n° 54* (juin 2025), fichier `br\_inc\_54\_tourisme.xlsx`.
* **Contenu utilisé** : nuitées annuelles des hôtels (2011-2024) et des campings (2019-2024)
par département, part de clientèle non résidente, nuitées hôtelières par catégorie,
nuitées et taux d'occupation mensuels des hôtels (2011 à janvier 2025).
* **Licence** : Licence Ouverte Etalab 2.0 (données publiques).

## Limites à connaître

* Les campings ne sont enquêtés que d'avril à septembre : leurs nuitées sont celles de la saison.
* Les données par département des campings ne couvrent que 2019-2024 dans ce fichier.
* Les données mensuelles s'arrêtent à janvier 2025.
* Les hébergements proposés via des plateformes de location (Airbnb, etc.) ne sont pas inclus.
* Les données sont issues d'une enquête par sondage : ce sont des estimations.

## Structure du projet

```
data/raw/      fichier Insee d'origine (non modifié)
data/clean/    tables propres produites par le script 01
R/01\_nettoyage.R   import, mise en forme (format long), export CSV
R/02\_analyse.R     indicateurs et graphiques (ggplot2)
figures/       graphiques PNG
powerbi/       guide de construction du tableau de bord Power BI
NOTE\_SYNTHESE.md   note de synthèse de 2 pages
```

## Reproduire l'analyse

1. Installer R et les packages : `install.packages(c("tidyverse", "readxl", "scales"))`.
2. Définir le dossier du projet comme répertoire de travail : `setwd("chemin/vers/projet-tourisme-bretagne")`.
3. Exécuter `R/01\_nettoyage.R`, puis `R/02\_analyse.R`.

## Outils

R (tidyverse, readxl, ggplot2), Power BI.

