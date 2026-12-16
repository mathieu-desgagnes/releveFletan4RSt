#' Sélectionner les stations considérées comme aléatoires et à utiliser dans les calculs d'abondance
#' Mettre à jour dans le code les stations considérées comme aléatoires
#' À FAIRE
#'
#' @param stations.tt un data.frame() de toutes les stations échantillonnées
#' @param longueurs.tt un data.frame() de toutes les longueurs échantillonnées
#' @param cph.tt un data.frame() de toutes les conditions d'hameçons échantillonnées
#' @param verbose
#'
#' @return une list() des 3 data.frame() modifiés
#'
select_stations_aleatoires <- function(
  x,
  verbose = 0
) {
  ## combiner les stations divisées en parties dans la base de donnée(différent appats, plusieurs lignes entrées séparément, etc.)
  st2017 <- c(1:12, 16:17, 19:25, 27:32, 36:102, 104:108, 110:120) #33:35 non réalisées -> PEIFA baie des chaleurs
  st2018 <- c(1:61, 63:65, 67:120) #62et66 non réalisées -> FFAW sud-est de Anticosti
  st2019 <- c(1:24, 26:27, 29:31, '31b', 34:120, 126:131) #32et33 non réalisées -> PEIFA baie des chaleurs; ajout de stations aléatoires (126:131) dans 4Ra
  st2020 <- c(1:120, 123:124, 126:131) #123et124 aléatoires par GNSFPB cap Breton; 126:131 aléatoires par FFAW dans 4Ra
  st2021 <- c(1:121, 123:124, 126:131) #121 aléatoire peifa; 123et124 aléatoires par GNSFPB cap Breton; 126:131 aléatoires par FFAW dans 4Ra
  st2022 <- c(1:124, 126:131) #121 aléatoire peifa; 122et124 aléatoires par GNSFPB cap Breton; 126:131 aléatoires par FFAW dans 4Ra
  st2023 <- c(1:124, 126:137) #121,122 et 124 fixées par GNSFPB; 123 et 125 fixées par PEIFA; 126:137 aléatoires par FFAW dans 4Ra(129 n'existe pas)
  st2024 <- c(1, 3:8, 10, 13:39, 41, 44:50, 52:116, 118:119, 121:128, 130)
  st2025 <- c(1:132)
  st2026 <- c(1:132)
  stations.temp <- subset(
    stations.tt,
    (annee == 2017 & noStation %in% st2017) |
      (annee == 2018 & noStation %in% st2018) |
      (annee == 2019 & noStation %in% st2019) |
      (annee == 2020 & noStation %in% st2020) |
      (annee == 2021 & noStation %in% st2021) |
      (annee == 2022 & noStation %in% st2022) |
      (annee == 2023 & noStation %in% st2023) |
      (annee == 2024 & noStation %in% st2024) |
      (annee == 2025 & noStation %in% st2025) |
      (annee == 2026 & noStation %in% st2026)
  )
  nrow(stations.temp)
  stations.temp$dupliquee <- FALSE
  cph.temp <- subset(cph.tt, cleStation %in% stations.temp$cleStation)
  nrow(cph.temp)
  ## stations.tt[which(duplicated(stations.tt[,c('annee','noStation')])),c('annee','noStation')] #seulement celles aléatoires
  st2017.combine <- c(13:15, 18, 26, 103, 109)
  st2018.combine <- c()
  st2019.combine <- c(25, 28)
  st2020.combine <- c()
  st2021.combine <- c()
  st2022.combine <- c()
  st2023.combine <- c()
  st2024.combine <- c()
  st2025.combine <- c()
  st2026.combine <- c()
  stations.temp.combine <- subset(
    stations.tt,
    (annee == 2017 & noStation %in% st2017.combine) |
      (annee == 2018 & noStation %in% st2018.combine) |
      (annee == 2019 & noStation %in% st2019.combine) |
      (annee == 2020 & noStation %in% st2020.combine) |
      (annee == 2021 & noStation %in% st2021.combine) |
      (annee == 2022 & noStation %in% st2022.combine) |
      (annee == 2023 & noStation %in% st2023.combine) |
      (annee == 2024 & noStation %in% st2024.combine) |
      (annee == 2025 & noStation %in% st2025.combine) |
      (annee == 2026 & noStation %in% st2026.combine)
  )
  nrow(stations.temp.combine)
  ## combiner les stations dupliquées
  st.aCombiner <- unique(stations.temp.combine[, c('annee', 'noStation')])
  for (i.comb in 1:nrow(st.aCombiner)) {
    lesquelles <- which(
      stations.temp.combine$annee == st.aCombiner$annee[i.comb] &
        stations.temp.combine$noStation == st.aCombiner$noStation[i.comb]
    )
    temp <- stations.temp.combine[lesquelles, ]
    if (verbose > 0) {
      print(temp[, c(
        'cleStation',
        'noStation',
        'annee',
        'nbfletan',
        'nbmorue',
        'nbsebaste',
        'nbturbot',
        'poidsfletan'
      )])
    }
    st.new <- temp[1, ]
    st.new$cleStation <- paste0(
      's',
      temp[1, 'noStation'],
      '-',
      temp[1, 'annee']
    )
    for (i.nom in c(
      'nbfletan',
      'nbmorue',
      'nbsebaste',
      'nbturbot',
      'poidsfletan',
      'nbHamCPH'
    )) {
      st.new[i.nom] <- sum(temp[i.nom])
    }
    ## for(i.nom in c('cph.v','cph.a','cph.m','cph.x','cph.f','cph.i','cph.s','cph.t')){
    ##     if(!all(is.na(temp[i.nom]))) st.new[i.nom] <- sum(temp[i.nom]*temp['nbHamCPH'], na.rm=TRUE)/sum(temp['nbHamCPH']) #moyenne pondérée
    ## }
    st.new$dupliquee <- TRUE
    if (st.new$cleStation != 's28-2019') {
      st.new$appatType <- 'Herring-Mackerel'
    }
    if (verbose > 0) {
      print(st.new)
    }
    stations.temp <- rbind(stations.temp, st.new)
    ## cph
    lesquelles.cleStation <- stations.temp.combine[lesquelles, 'cleStation']
    temp <- cph.tt[cph.tt$cleStation %in% lesquelles.cleStation, -1]
    if (verbose) {
      print(table(unlist(temp[, -1])))
    }
    for (i in 2:nrow(temp)) {
      temp[
        1,
        which(is.na(temp[1, ]) | temp[1, ] == 'Na' | temp[1, ] == 'NA')
      ] <- temp[
        i,
        which(is.na(temp[1, ]) | temp[1, ] == 'Na' | temp[1, ] == 'NA')
      ]
    }
    if (verbose) {
      print(table(unlist(temp[1, -1])))
    }
    cph.new <- temp[1, ]
    cph.new$cleStation <- paste0(
      's',
      st.aCombiner$noStation[i.comb],
      '-',
      st.aCombiner$annee[i.comb]
    )
    cph.temp <- rbind(cph.temp, cph.new)
    ## longueurs
    lesquelles.cleStation <- stations.temp.combine[lesquelles, 'cleStation']
    longueurs.tt[
      longueurs.tt$cleStation %in% lesquelles.cleStation,
      'cleStation'
    ] <- paste0(
      's',
      st.aCombiner$noStation[i.comb],
      '-',
      st.aCombiner$annee[i.comb]
    )
  }
  nrow(stations.temp)
  print(table(stations.temp$annee))
  ##
  ## ## ajout de distance avec station prévue
  ## stations.temp$distAcPrevue <- NA
  ## stations.temp$Xprevue <- NA
  ## stations.temp$Yprevue <- NA
  ## for(i in 1:nrow(stations.prevues)){
  ##     laquelle <- which(stations.temp$annee==stations.prevues[i,'annee'] & stations.temp$noStation==stations.prevues[i,'id'])
  ##     ## stations.temp[laquelle,]
  ##     if(length(laquelle)>0){
  ##         if(!is.na(stations.temp[laquelle,c('X')]) | !is.na(stations.temp[laquelle,c('Y')])){
  ##             stations.temp[laquelle,'distAcPrevue'] <- spDistsN1(as.matrix(stations.temp[laquelle,c('X','Y')]),
  ##                                                                 as.matrix(stations.prevues[i,c('X','Y')]), longlat=TRUE)
  ##         }
  ##         stations.temp[laquelle,c('Xprevue','Yprevue')] <- stations.prevues[i,c('X','Y')]
  ##     }
  ## }
  ##
  return(list(stations.temp, cph.temp, longueurs.tt))
}
