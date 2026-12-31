#' Extraire toutes les espèces des annexes de la Loi sur les espèces en péril (S-15.3)
#'
#' Télécharge et analyse le fichier XML officiel de la *Loi sur les espèces en
#' péril* (`S-15.3.xml`, Justice Canada). Les annexes utilisent des nœuds
#' `BilingualGroup` / `BilingualItemFr` et `GroupHeading` plutôt que des
#' tableaux `<row>`/`<entry>`.
#'
#' @param source URL ou chemin du XML officiel (S-15.3.xml, Justice Canada).
#'
#' @return Un tibble : annexe, statut, groupe, nom_commun, nom_latin, population,
#'   nom_anglais.
#'
#' @examples
#' \dontrun{
#' especes <- extraire_especes_s15_3()
#' dplyr::glimpse(especes)
#' }
#'
#' @importFrom xml2 read_xml xml_find_all xml_text xml_name xml_children xml_attr
#' @importFrom dplyr bind_rows filter mutate select distinct across na_if
#' @importFrom tibble tibble
#' @importFrom stringr str_squish str_trim str_detect str_extract str_remove fixed regex
#' @export
#'
extraire_especes_s15_3 <- function(
  source = paste0(
    "https://raw.githubusercontent.com/",
    "justicecanada/laws-lois-xml/main/fra/lois/S-15.3.xml"
  )
) {
  # Retire les caractères invisibles présents dans le XML et normalise les espaces
  nettoyer <- function(x) {
    stringr::str_squish(stringr::str_remove_all(x, "\\p{Cf}"))
  }
  texte <- function(node, xpath) {
    nettoyer(xml2::xml_text(xml2::xml_find_first(node, xpath)))
  }

  doc <- xml2::read_xml(source)
  items <- xml2::xml_find_all(doc, "//Schedule//BilingualItemFr")
  if (length(items) == 0L) {
    stop("Aucune espèce trouvée : structure XML modifiée ?")
  }

  # xml_find_first() est vectorisé : un résultat par espèce, dans l'ordre
  annexe <- texte(items, "ancestor::Schedule/ScheduleFormHeading/Label")
  # Statut : titre de la partie (annexes 1 et 2) ou de l'annexe (annexe 3)
  partie <- texte(
    items,
    "ancestor::Group[GroupHeading][1]/GroupHeading/TitleText"
  )
  titre_annexe <- texte(
    items,
    "ancestor::Schedule/ScheduleFormHeading/TitleText"
  )
  groupe <- texte(items, "ancestor::BilingualGroup[1]/TitleText")
  brut <- nettoyer(xml2::xml_text(items))

  # « Nom commun (Nom latin) population ... »
  morceaux <- stringr::str_match(brut, "^([^(]+?)\\s*\\((.+)\\)\\s*(.*)$")
  rates <- is.na(morceaux[, 1])
  if (any(rates)) {
    warning("Entrées non découpées : ", paste(brut[rates], collapse = " ; "))
  }

  # Noms anglais : « Ferret, Black-footed » devient « Black-footed Ferret ».
  # Les noms suivis d'une population restent tels qu'écrits dans la loi, car
  # rien n'y sépare le nom de l'espèce de celui de la population.
  nom_en <- texte(items, "following-sibling::BilingualItemEn[1]") |>
    # Deux entrées répètent le nom latin dans le nom anglais
    stringr::str_remove(" \\([^)]*\\)") |>
    stringr::str_replace(
      "^(?!.*population)([^,]+), ([^,]+)$",
      "\\2 \\1"
    )

  tibble::tibble(
    annexe = annexe,
    statut = dplyr::coalesce(partie, titre_annexe),
    groupe = groupe,
    nom_commun = dplyr::coalesce(morceaux[, 2], brut),
    nom_latin = morceaux[, 3],
    population = dplyr::na_if(morceaux[, 4], ""),
    nom_anglais = nom_en
  )
}
