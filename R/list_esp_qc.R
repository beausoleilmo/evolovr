#' Extraire les tableaux d'espèces exotiques envahissantes du Québec
#'
#' Télécharge la page « Liste des espèces » de Québec.ca et réunit tous ses
#' tableaux (faune, flore, champignons) en un seul [tibble::tibble()].
#'
#' @param url Chaîne de caractères. Adresse de la page à extraire.
#'
#' @return Un tibble comptant une ligne par espèce et les colonnes suivantes :
#' - `categorie` : titre de section (`Faune`, `Flore` ou `Champignons`).
#' - `groupe` : sous-titre, groupe taxonomique (faune) ou niveau de risque
#'   (flore). `NA` pour les champignons.
#' - `nom_commun` : nom commun, sans astérisque ni mention de fichier PDF.
#' - `nom_scientifique` : nom scientifique.
#' - `presence` : présence au Québec.
#' - `interdiction` : sigle du règlement (`RAVP`, `REFEE`) ou `NA`.
#' - `note` : numéro de la note de bas de page liée à l'interdiction.
#' - `prioritaire` : `TRUE` si le nom porte un astérisque (espèce floristique
#'   prioritaire).
#'
#' @examples
#' \dontrun{
#' especes <- extraire_especes_envahissantes()
#' dplyr::count(especes, categorie, groupe)
#'
#' # Un tableau par catégorie
#' split(especes, especes$categorie)
#' }
#'
#' @importFrom rlang .data
#' @export
extraire_especes_envahissantes <- function(
  url = paste0(
    "https://www.quebec.ca/agriculture-environnement-et-ressources-naturelles/",
    "biodiversite/faune/gestion-faune-habitats-fauniques/",
    "gestion-especes-exotiques-envahissantes-animales/liste-especes"
  )
) {
  page <- url |>
    httr2::request() |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform() |>
    httr2::resp_body_html()

  tableaux <- page |>
    rvest::html_elements("table")

  if (length(tableaux) == 0) {
    rlang::abort(
      "Aucun tableau trouvé : la structure de la page a peut-être changé."
    )
  }

  tableaux |>
    purrr::map(lire_tableau) |>
    purrr::list_rbind() |>
    dplyr::mutate(
      prioritaire = stringr::str_detect(.data$nom_commun, stringr::fixed("*")),
      nom_commun = .data$nom_commun |>
        stringr::str_remove_all("\\*|\\(PDF[^)]*\\)") |>
        stringr::str_squish(),
      note = .data$interdiction |>
        stringr::str_extract("\\d+") |>
        as.integer(),
      interdiction = stringr::str_extract(.data$interdiction, "[A-Z]+")
    ) |>
    dplyr::relocate("note", .after = "interdiction")
}

#' Lire un tableau et lui associer ses titres de section
#'
#' @param tableau Noeud HTML `<table>`.
#'
#' @return Un tibble aux noms de colonnes normalisés.
#'
#' @noRd
lire_tableau <- function(tableau) {
  categorie <- tableau |>
    rvest::html_element(xpath = "preceding::h2[1]") |>
    rvest::html_text2() |>
    stringr::str_squish()

  # Titre le plus proche : un h3 (groupe) ou, à défaut, le h2 lui-même
  titre <- tableau |>
    rvest::html_element(xpath = "preceding::*[self::h2 or self::h3][1]")

  groupe <- if (rvest::html_name(titre) == "h3") {
    titre |>
      rvest::html_text2() |>
      stringr::str_squish()
  } else {
    NA_character_
  }

  donnees <- tableau |>
    rvest::html_table(header = TRUE, convert = FALSE) |>
    dplyr::rename_with(normaliser_nom) |>
    dplyr::mutate(dplyr::across(
      dplyr::everything(),
      \(x) {
        x |>
          stringr::str_squish() |>
          dplyr::na_if("")
      }
    ))

  # Certains tableaux n'ont pas de colonne sur les interdictions
  if (!"interdiction" %in% names(donnees)) {
    donnees <- donnees |>
      dplyr::mutate(interdiction = NA_character_)
  }

  donnees |>
    dplyr::mutate(categorie = categorie, groupe = groupe, .before = 1)
}

#' Normaliser les en-têtes de colonnes
#'
#' @param noms Vecteur des en-têtes bruts.
#'
#' @return Vecteur de noms normalisés.
#'
#' @noRd
normaliser_nom <- function(noms) {
  minuscules <- stringr::str_to_lower(noms)

  dplyr::case_when(
    stringr::str_detect(minuscules, "commun") ~ "nom_commun",
    stringr::str_detect(minuscules, "scientifique") ~ "nom_scientifique",
    stringr::str_detect(minuscules, "présence") ~ "presence",
    stringr::str_detect(minuscules, "interdiction|visée") ~ "interdiction",
    .default = noms
  )
}


#' Extraire les listes d'espèces menacées ou vulnérables du Québec
#'
#' Télécharge la page de Québec.ca sur les espèces fauniques ou floristiques
#' et réunit tous ses tableaux en un seul [tibble::tibble()].
#'
#' @param url Chaîne de caractères. Adresse de la page à extraire.
#'
#' @return Un tibble comptant une ligne par inscription et les colonnes
#'   suivantes :
#' - `statut` : `"menacée"`, `"vulnérable"`, `"vulnérable à la récolte"`
#'   (flore seulement) ou `"susceptible"`.
#' - `groupe` : groupe taxonomique. Pour la flore, renseigné seulement pour les
#'   espèces susceptibles (vasculaires ou invasculaires), sinon `NA`.
#' - `nom_commun` : nom commun, sans astérisque.
#' - `nom_scientifique` : nom scientifique.
#' - `aussi_designee` : `TRUE` si la page marque l'espèce d'un astérisque
#'   (espèce susceptible aussi inscrite comme menacée ou vulnérable pour la
#'   faune).
#'
#' @examples
#' \dontrun{
#' faune <- extraire_faune_menacee()
#' flore <- extraire_flore_menacee()
#'
#' dplyr::count(faune, statut, groupe)
#' dplyr::count(flore, statut, groupe)
#' }
#'
#' @name especes_menacees
#' @importFrom rlang .data
NULL

#' @rdname especes_menacees
#' @export
extraire_faune_menacee <- function(
  url = paste0(
    "https://www.quebec.ca/agriculture-environnement-et-ressources-naturelles/",
    "biodiversite/faune/gestion-faune-habitats-fauniques/",
    "especes-fauniques-menacees-vulnerables/liste"
  )
) {
  especes <- extraire_tableaux_statut(url)

  if (anyNA(especes$groupe)) {
    rlang::warn(
      "Groupe taxonomique introuvable pour certaines espèces fauniques."
    )
  }

  especes
}

#' @rdname especes_menacees
#' @export
extraire_flore_menacee <- function(
  url = paste0(
    "https://www.quebec.ca/agriculture-environnement-et-ressources-naturelles/",
    "biodiversite/flore/especes-floristiques-menacees-ou-vulnerables/",
    "liste-especes"
  )
) {
  extraire_tableaux_statut(url)
}

#' Extraire et nettoyer les tableaux d'une page
#'
#' @inheritParams especes_menacees
#'
#' @return Un tibble.
#'
#' @noRd
extraire_tableaux_statut <- function(url) {
  tableaux <- url |>
    httr2::request() |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform() |>
    httr2::resp_body_html() |>
    rvest::html_elements("table")

  if (length(tableaux) == 0) {
    rlang::abort(
      "Aucun tableau trouvé : la structure de la page a peut-être changé."
    )
  }

  especes <- tableaux |>
    purrr::map(lire_tableau_statut) |>
    purrr::list_rbind()

  especes |>
    dplyr::mutate(
      aussi_designee = stringr::str_detect(
        .data$nom_commun,
        stringr::fixed("*")
      ),
      nom_commun = .data$nom_commun |>
        stringr::str_remove_all(stringr::fixed("*")) |>
        stringr::str_squish()
    )
}

#' Lire un tableau et déterminer son statut et son groupe
#'
#' @param tableau Noeud HTML `<table>`.
#'
#' @return Un tibble.
#'
#' @noRd
lire_tableau_statut <- function(tableau) {
  # Le filtre sur « spèces » écarte l'intertitre « Liste en cours de révision »
  section <- tableau |>
    rvest::html_element(xpath = "preceding::h2[contains(., 'spèces')][1]") |>
    rvest::html_text2() |>
    stringr::str_to_lower()

  statut <- dplyr::case_when(
    stringr::str_detect(section, "susceptibles") ~ "susceptible",
    stringr::str_detect(section, "récolte") ~ "vulnérable à la récolte",
    stringr::str_detect(section, "vulnérables") ~ "vulnérable",
    stringr::str_detect(section, "menacées") ~ "menacée"
  )

  donnees <- tableau |>
    rvest::html_table(header = TRUE, convert = FALSE)

  if (ncol(donnees) != 2) {
    rlang::abort("Un tableau n'a pas les deux colonnes attendues.")
  }

  donnees |>
    rlang::set_names(c("nom_commun", "nom_scientifique")) |>
    dplyr::mutate(
      dplyr::across(dplyr::everything(), stringr::str_squish),
      statut = statut,
      groupe = trouver_groupe(tableau),
      .before = 1
    )
}

#' Trouver le groupe taxonomique d'un tableau
#'
#' Le groupe est soit la légende du tableau, soit l'intertitre ou le
#' paragraphe non vide qui le précède.
#'
#' @param tableau Noeud HTML `<table>`.
#'
#' @return Une chaîne de caractères, ou `NA` si seul un titre h2 précède.
#'
#' @noRd
trouver_groupe <- function(tableau) {
  noeud <- tableau |>
    rvest::html_element(xpath = "./caption[normalize-space()]")

  if (inherits(noeud, "xml_missing")) {
    noeud <- tableau |>
      rvest::html_element(
        xpath = paste0(
          "preceding::*[self::h2 or self::h3 or self::h4 or self::p]",
          "[normalize-space()][1]"
        )
      )
  }

  if (rvest::html_name(noeud) == "h2") {
    return(NA_character_)
  }

  noeud |>
    rvest::html_text2() |>
    stringr::str_squish()
}
