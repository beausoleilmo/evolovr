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
#'   nom_anglais, population_anglais et nom_anglais_officiel (tel qu'écrit dans la loi).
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
  source = "https://raw.githubusercontent.com/justicecanada/laws-lois-xml/main/fra/lois/S-15.3.xml"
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

  # Noms anglais : le XML écrit « Ferret, Black-footed » au lieu de
  # « Black-footed Ferret », et colle la population à la suite sans séparateur.
  # Il faut donc connaître les noms de populations pour les détacher.
  populations_en <- c(
    "Small-mouthed Salamander dependent",
    "Westslope",
    "Southeastern United States / Gulf of Mexico / Caribbean wintering",
    "Great Lakes ?/ ?St\\. Lawrence \\p{Pd} Canadian Shield",
    "Southeast Baffin Island \\p{Pd} Cumberland Sound",
    "Great Lakes \\p{Pd} Western St\\. Lawrence",
    "Tierra del Fuego and Patagonia wintering",
    "Great Lakes \\p{Pd} Upper St\\. Lawrence",
    "Northeastern South America wintering",
    "Southern Hudson Bay \\p{Pd} James Bay",
    "Intermountain \\p{Pd} Rocky Mountain",
    "Northeast Pacific northern resident",
    "Northeast Pacific southern resident",
    "Saskatchewan \\p{Pd} Nelson Rivers?",
    "Lacs des Loups Marins landlocked",
    "Eastern High Arctic/Baffin Bay",
    "Jefferson Salamander dependent",
    "Great Lakes ?/ ?St\\. Lawrence",
    "Pacific Ocean outside waters",
    "South Coast British Columbia",
    "Northeast Pacific transient",
    "Pacific Ocean inside waters",
    "Northeast Pacific offshore",
    "Western Boreal ?/ ?Prairie",
    "Adirondack / Appalachian",
    "Atlantic \\p{Pd} Gaspésie",
    "Lake Utopia large-bodied",
    "Lake Utopia small-bodied",
    "Bering-Chukchi-Beaufort",
    "Eastern North Pacific",
    "St\\. Lawrence Estuary",
    "Upper Columbia River",
    "Upper Kootenay River",
    "St\\. Lawrence River",
    "Eastern Hudson Bay",
    "Great Lakes Plains",
    "Inner Bay of Fundy",
    "Northwest Atlantic",
    "Prairie ?/ ?Boreal",
    "Upper Fraser River",
    "Dolphin and Union",
    "Northern Mountain",
    "Southern Mountain",
    "British Columbia",
    "Cumberland Sound",
    "Magdalen Islands",
    "Athabasca River",
    "Eastern Arctic",
    "Morrison Creek",
    "Rocky Mountain",
    "Western Arctic",
    "Barren-ground",
    "Nechako River",
    "North Pacific",
    "Pacific Coast",
    "Pacific Ocean",
    "Scotian Shelf",
    "St\\. Lawrence",
    "Lake Ontario",
    "Newfoundland",
    "Appalachian",
    "Great Lakes",
    "Non-calling",
    "Nova Scotia",
    "Carolinian",
    "Milk River",
    "Ungava Bay",
    "Allegheny",
    "Eastslope",
    "Lake Erie",
    "West Lake",
    "Atlantic",
    "Bathurst",
    "Alberta",
    "Calling",
    "Eastern",
    "Ontario",
    "Pacific",
    "Prairie",
    "Western",
    "Boreal",
    "Cultus",
    "Quebec"
  )
  motif_pop <- paste0(
    "[ ,]+((?:",
    paste(populations_en, collapse = "|"),
    ") populations?|Freshwater form)$"
  )

  anglais <- texte(items, "following-sibling::BilingualItemEn[1]")
  # Deux entrées répètent le nom latin dans le nom anglais
  sans_latin <- stringr::str_remove(anglais, " \\([^)]*\\)")
  pop_en <- stringr::str_match(sans_latin, motif_pop)[, 2]
  nom_en <- sans_latin |>
    stringr::str_remove(motif_pop) |>
    stringr::str_remove(",$") |>
    # « Lichen, Golden-eye » devient « Golden-eye Lichen »
    stringr::str_replace("^([^,]+), ([^,]+)$", "\\2 \\1")

  # Signale une population présente en français mais non détachée en anglais
  a_verifier <- stringr::str_detect(morceaux[, 4], "^population") &
    is.na(pop_en) &
    # Exception : la loi ne mentionne pas la population en anglais
    anglais != "Heron, Pacific Great Blue"
  if (any(a_verifier, na.rm = TRUE)) {
    warning(
      "Population anglaise à ajouter à populations_en : ",
      paste(anglais[which(a_verifier)], collapse = " ; ")
    )
  }

  tibble::tibble(
    annexe = annexe,
    statut = dplyr::coalesce(partie, titre_annexe),
    groupe = groupe,
    nom_commun = dplyr::coalesce(morceaux[, 2], brut),
    nom_latin = morceaux[, 3],
    population = dplyr::na_if(morceaux[, 4], ""),
    nom_anglais = nom_en,
    population_anglais = pop_en,
    nom_anglais_officiel = anglais
  )
}
