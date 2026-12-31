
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
- `extraire_especes_s15_3()` : extraire les espèces de la Loi sur les espèces en péril (L.C. 2002, ch. 29).
- `extraire_especes_envahissantes()` : extraire les [espèces envahissantes du Québec](https://www.quebec.ca/agriculture-environnement-et-ressources-naturelles/biodiversite/faune/gestion-faune-habitats-fauniques/gestion-especes-exotiques-envahissantes-animales/liste-especes)
- `extraire_faune_menacee()` : extraire les [espèces fauniques menacées ou vulnérables](https://www.quebec.ca/agriculture-environnement-et-ressources-naturelles/biodiversite/faune/gestion-faune-habitats-fauniques/especes-fauniques-menacees-vulnerables/liste)
- `extraire_flore_menacee()` : extraire les [espèces floristiques menacées ou vulnérables](https://www.quebec.ca/agriculture-environnement-et-ressources-naturelles/biodiversite/flore/especes-floristiques-menacees-ou-vulnerables/liste-especes)


### Gestion données GBIF 
- `transforme_gbif()` : transforme les données GBIF (`SIMPLE_PARQUET`), vers un seul fichier `.parquet`
- `generate_gbif_log()` : génère les métadonnées des données GBIF en `.parquet`
- `join_gbif_admin()` : prépare les données GBIF avec grille H3 et région administratives

### Gestion données spatiales
- `xy_convert()` : convertir des coordonnées spatiales d'un CRS vers un autre. 
