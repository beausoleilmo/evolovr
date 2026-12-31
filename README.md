
<!-- README.md is generated from README.Rmd. Please edit that file -->

# evolovr

<!-- badges: start -->

<!-- badges: end -->

Le but d’*evolovr* est d’offrir des fonctions pour manipuler des données
de biodiversité automatiquement pour le projet de blogue
[Évologie](https://evologie.netlify.app).

## Installation

Pour installer evolovr depuir
[GitHub](https://github.com/beausoleilmo/evolovr) avec:

``` r
# install.packages("pak")
pak::pak("beausoleilmo/evolovr")
```

## Example

``` r
library(evolovr)
# Partir une connection duckdb
con <- setup_duckdb()
## Faire des opérations 

discon_duckdb(con = con)
```

## Liste de fonctions 

### Pilote duckdb
- `setup_duckdb()` : ouvre une connection duckdb avec extensions `spatial` et `h3`. Voir aussi `discon_duckdb()`

### Liste espèces à statut de conservation
- `extraire_especes_s15_3()` : extraire les espèces de la loi Loi sur les espèces en péril (L.C. 2002, ch. 29). 

### Gestion données GBIF 
- `transforme_gbif()` : transforme les données GBIF parquet brute (`SIMPLE_PARQUET`), vers parquet simple.
- `generate_gbif_log()` : génère un fichier de métadonnées d'un fichier GBIF au format .parquet
- `join_gbif_admin()` : prépare les données GBIF avec grille H3 et région administratives

### Gestion données spatiales
- `xy_convert()` : convertir des coordonnées spatiales d'un CRS vers un autre. 
