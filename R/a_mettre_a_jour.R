#' Vérifier si la mise à jour de données est nécessaire
#'
#' Les dates de modification des deux fichers sont comparées et la fonction retourne TRUE si la date
#'  du fichier `reference` est postérieur à la date du fichier `local`. Si le fichier `reference`
#'  n'existe pas, la fontion retourne FALSE.
#'
#' @param reference Nom et chemin d'accès pour le fichier original de référence
#' @param local Nom et chemin d'accès pour la copie local à potentiellement mettre à jour
#'
#' @returns TRUE or FALSE, selon qu'un mise à jour est nécessaire
#' @export
#'
#' @examples ##à venir
a_mettre_a_jour <- function(reference, local) {
  ##
  besoin_maj <- TRUE
  if (is.null(reference) || !file.exists(reference)) {
    message(
      ("Avertissement: Le fichier référence n'existe pas. La mise à jour est impossible")
    )
    besoin_maj <- FALSE
  } else {
    if (is.null(local) || !file.exists(local)) {
      message(
        paste("Il n'y a pas de version locale du fichier des stations")
      )
    } else {
      temps.f_reseau <- file.info(file.path(reference))$mtime
      temps.f_local <- file.info(file.path(local))$mtime
      besoin_maj <- is.na(temps.f_reseau) ||
        is.na(temps.f_local) ||
        (temps.f_reseau > temps.f_local)
    }
  }
  besoin_maj
}
