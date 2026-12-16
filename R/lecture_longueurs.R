#' Lecture de la base de données de longueur du relevé à la palangre.
#'
#' Contient toutes les espèces mesurées durant le relevé.
#' Des données supplémentaires ont aussi récoltées durant la pêche scientifique où des flétan sont conservés pour financement.
#'
#' À faire: considérer 3Pn
#'
#' @param origine chemin d'accès de la base de données
#' @param destination chemin d'accès où enregistrer la base de données de travail
#' @param lpFletan_alpha `numeric` alpha de la relation longueur-poids du flétan de l'Atlantique: `poids=alpha*longueur^beta`
#' @param lpFletan_beta `numeric` beta de la relation longueur-poids du flétan de l'Atlantique: `poids=alpha*longueur^beta`
#' @param lpMorue_alpha `numeric` alpha de la relation longueur-poids de la morue: `poids=alpha*longueur^beta`
#' @param lpMorue_beta `numeric` beta de la relation longueur-poids de la morue: `poids=alpha*longueur^beta`
#' @param donneesSupplementaires Si les données recueillies dans les stations où le poisson est conservé doivent être inclues
#' @param ne_pas_mettre_a_jour_version_locale si TRUE, aucune modification ne sera faite sur
#' la base de données locale, si FALSE force la mise à jour, et NULL mets à jour si nécessaire
#'
#' @returns `data.frame` de la base de données lue et mise en forme
#' @export
#'
#' @importFrom utils read.csv2 write.csv2
#'
#' @examples print('non disponible')
lecture_longueurs <- function(
  origine,
  destination,
  lpFletan_alpha = 0.000005262,
  lpFletan_beta = 3.167,
  lpMorue_alpha = 0.00000574,
  lpMorue_beta = 3.1160,
  donneesSupplementaires = FALSE,
  ne_pas_mettre_a_jour_version_locale = NULL
) {
  exist_dossier_v_locale <- !is.null(destination) &&
    dir.exists(paths = destination)
  exist_fichier_v_locale <- exist_dossier_v_locale &&
    file.exists(file.path(
      destination,
      'longueurs_vTrav.rds'
    ))
  besoin_maj <- a_mettre_a_jour(
    origine,
    file.path(destination, 'longueurs_vTrav.rds')
  )
  ##
  ## lire le ficher local si approprié, sinon lire le fichier réseau, polir celui et possiblement l'enregistrer localement
  if (
    exist_fichier_v_locale &&
      (isTRUE(ne_pas_mettre_a_jour_version_locale) ||
        (!isFALSE(ne_pas_mettre_a_jour_version_locale) &&
          !besoin_maj))
  ) {
    message(
      "Longueurs: lecture de la sauvegarde local."
    )
    longueurs.init <- readRDS(file.path(
      destination,
      'longueurs_vTrav.rds'
    ))
  } else {
    message("Longueurs: lecture réseau...")
    longueurs.init <- read.csv2(
      file = origine,
      stringsAsFactors = FALSE,
      dec = '.',
      na.strings = 'NA'
    )
    ##
    if (donneesSupplementaires) {
      longueurs.init.supp <- read.csv2(
        file = 'C:/gccode/releve4RST/Donnees/donneesReleveFletanDirigee_longueur.csv',
        stringsAsFactors = FALSE,
        dec = '.'
      )
      file.info(
        'C:/gccode/releve4RST/Donnees/donneesReleveFletanDirigee_longueur.csv'
      )$mtime
    }
    ##
    ## formatage
    longueurs.init$longueur_cm <- as.numeric(longueurs.init$longueur_cm)
    longueurs.init$espece <- standardiser_nom_espece(longueurs.init$espece)
    table(longueurs.init$espece)
    longueurs.init[
      longueurs.init$espece == 'fletan',
      'poidsEstime.kg'
    ] <- lpFletan_alpha *
      longueurs.init[
        longueurs.init$espece == 'fletan',
        'longueur_cm'
      ]^lpFletan_beta
    longueurs.init[
      longueurs.init$espece == 'morue',
      'poidsEstime.kg'
    ] <- lpMorue_alpha *
      longueurs.init[
        longueurs.init$espece == 'morue',
        'longueur_cm'
      ]^lpMorue_beta
    ##
    write.csv2(
      longueurs.init,
      file = file.path(destination, 'longueurs_vTrav.csv'),
      row.names = FALSE
    )
    message("Longueurs: mise à jour du cache local.")
    saveRDS(
      longueurs.init,
      file.path(destination, 'longueurs_vTrav.rds'),
      compress = TRUE
    )
  }

  return(longueurs.init)
}
## longueurs.tt <- chargerLongueurs(fichierBD=file.path('S:','Flétan','Relevé 4RST','Donnees','2023','donneesReleveFletan_longueur.csv'), recalc=TRUE)
