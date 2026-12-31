# Changements v 0.1.4

- Fonction pour extraire le nom des espèces à statut de la
  [Loi sur les espèces en péril (L.C. 2002, ch. 29)](https://laws-lois.justice.gc.ca/fra/lois/S-15.3/TexteComplet.html)
- Fonction pour extraire le nom des espèces à statut du Québec et les espèces
  exotiques envahissantes.

# Changements v 0.1.3

- Log est plus clair dans sa documentation
- La préparation des données GBIF (`join_gbif_admin()`) applique un inner join
  entre les points GBIF et la zone du Québec (comme pour filtrer les données)

# Changements v 0.1.2

- Meilleure doc pour transform_gbif_parquet.R.
- Ajout de compression et level pour passer à la copie parquet.
- join_gbif_admin peut filtrer dynamiquement. Sélection des filtres pour
  certaine9s colonnes dont les kindoms et l'incertitude.

# Changements v 0.1.1

- Ajout de fonction pour télécharger les données de hotspots eBird
- Ajout de description pour la formation de la grille.
