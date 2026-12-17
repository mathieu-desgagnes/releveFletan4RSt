#' Compléter l'information des stations en calculant le nombre et le poids par espèce par stations, ajusté pour le nombre d'hamecon, et cph.
#' Le .std signifie que la valeur a été ramenée à un nombre standard de 500 hamecons
#'
#' @param stations.tt un data.frame() de toutes les stations échantillonnées
#' @param longueurs.tt un data.frame() de toutes les longueurs échantillonnées
#' @param cph.tt un data.frame(0 de toutes les captures par hamecon
#'
#' @return
#'
completer_stations <- function(
  stations.tt,
  longueurs.tt,
  cph.tt
) {
  choixSp <- sort(table(unlist(cph.tt[, -1])), decreasing = TRUE)
  # cph.prop <- array(
  #   dim = c(length(choixSp), dim(cph.tt[, -1])),
  #   dimnames = list(
  #     capture = names(choixSp),
  #     cleStation = cph.tt$cleStation,
  #     ham = dimnames(cph.tt[, -1])[[2]]
  #   )
  # )
  cph.resume <- array(
    0,
    dim = c(length(choixSp), nrow(cph.tt)),
    dimnames = list(capture = names(choixSp), cleStation = cph.tt$cleStation)
  )
  cph.ham <- cph.tt[, -1]
  for (i.station in seq_along(cph.tt$cleStation)) {
    #un peu long...
    avecVal <- which(!is.na(cph.ham[i.station, ]))
    # if (complet) {
    #   i.avecVal <- 1
    #   cph.prop[, i.station, avecVal[i.avecVal]] <- 0
    #   cph.prop[
    #     which(
    #       dimnames(cph.prop)[[1]] == cph.ham[i.station, avecVal[i.avecVal]]
    #     ),
    #     i.station,
    #     avecVal[i.avecVal]
    #   ] <- 1
    #   for (i.ham in avecVal[2]:dim(cph.prop)[[3]]) {
    #     print(c(i.station, i.ham))
    #     if (i.ham %in% avecVal) {
    #       cph.prop[, i.station, i.ham] <- cph.prop[,
    #         i.station,
    #         avecVal[i.avecVal]
    #       ] *
    #         (1 - 1 / (i.avecVal + 1))
    #       cph.prop[
    #         which(dimnames(cph.prop)[[1]] == cph.ham[i.station, i.ham]),
    #         i.station,
    #         i.ham
    #       ] <-
    #         cph.prop[
    #           which(dimnames(cph.prop)[[1]] == cph.ham[i.station, i.ham]),
    #           i.station,
    #           i.ham
    #         ] +
    #         1 / (i.avecVal + 1)
    #       i.avecVal <- i.avecVal + 1
    #     }
    #   }
    # }
    if (
      !all(cph.ham[i.station, ] == '') &&
        !is.na(all(cph.ham[i.station, ] == ''))
    ) {
      temp <- table(unlist(cph.ham[i.station, ]))
      cph.resume[names(temp), i.station] <- temp
    } else {
      cph.resume[names(temp), i.station] <- NA
    }
  }

  # if (!is.null(cph.prop)) {
  #   temp <- apply(cph.prop, c(2, 1), function(x) {
  #     tail(x[!is.na(x)], 1)
  #   })
  #   dimnames(temp)[[2]] <- paste('cph', dimnames(temp)[[2]], sep = '-')
  #   temp <- as.data.frame(
  #     list(
  #       cleStation = dimnames(temp)[[1]],
  #       temp,
  #       nbHamCPH = apply(cph.prop[1, , ], 1, function(x) {
  #         length(which(!is.na(x)))
  #       })
  #     ),
  #     stringAsFactors = FALSE
  #   )
  #   temp <- temp[match(unique(temp$cleStation), temp$cleStation), ]
  # } else {
  temp <- as.data.frame(t(cph.resume)) /
    apply(cph.resume, 2, sum, na.rm = TRUE)
  temp$nbHamCPH <- apply(cph.resume, 2, sum, na.rm = TRUE)
  temp$cleStation <- dimnames(cph.resume)[[2]]
  temp <- temp[match(unique(temp$cleStation), temp$cleStation), ]
  # }
  temp2 <- as.data.frame(t(cph.resume))
  temp2$cleStation <- dimnames(cph.resume)[[2]]
  temp2$nbHamCPH <- apply(cph.resume, 2, sum, na.rm = TRUE)
  stations.tt <- merge(stations.tt, temp2, by = 'cleStation', all.x = TRUE)
  ## stations.tt <- merge(stations.tt, temp, by='cleStation', all.x=TRUE)
  ##
  for (i.sp in unique(longueurs.tt$espece)) {
    temp <- subset(longueurs.tt, espece == i.sp)
    temp2 <- aggregate(temp$espece, by = temp[c('cleStation')], FUN = length)
    names(temp2)[which(names(temp2) == 'x')] <- paste0('nb', i.sp)
    ## stations <- merge(stations, temp2, by='cleStation', all.x=TRUE, all.y=FALSE)
    stations.tt <- merge(
      stations.tt,
      temp2,
      by = 'cleStation',
      all.x = TRUE,
      all.y = TRUE
    )
    ## stations[is.na(stations[,paste0('nb',i.sp)]),paste0('nb',i.sp)] <- 0
    stations.tt[
      is.na(stations.tt[, paste0('nb', i.sp)]),
      paste0('nb', i.sp)
    ] <- 0
    stations.tt[, paste0('nb', i.sp, 'Std')] <- stations.tt[, paste0(
      'nb',
      i.sp
    )] *
      500 /
      stations.tt$nbHamecon
  }
  for (i.sp in 'fletan') {
    #>=85
    temp <- subset(longueurs.tt, espece == i.sp & longueur_cm >= 84.5)
    temp2 <- aggregate(temp$espece, by = temp[c('cleStation')], FUN = length)
    names(temp2)[which(names(temp2) == 'x')] <- paste0('nb', i.sp, 'P85')
    ## stations <- merge(stations, temp2, by='cleStation', all.x=TRUE, all.y=FALSE)
    stations.tt <- merge(
      stations.tt,
      temp2,
      by = 'cleStation',
      all.x = TRUE,
      all.y = TRUE
    )
    ## stations[is.na(stations[,paste0('nb',i.sp)]),paste0('nb',i.sp)] <- 0
    stations.tt[
      is.na(stations.tt[, paste0('nb', i.sp, 'P85')]),
      paste0('nb', i.sp, 'P85')
    ] <- 0
    stations.tt[, paste0('nb', i.sp, 'P85', 'Std')] <- stations.tt[, paste0(
      'nb',
      i.sp,
      'P85'
    )] *
      500 /
      stations.tt$nbHamecon
  }
  ## aggregate(longueurs.tt$espece, longueurs.tt[,c('espece','annee')], FUN=length)
  ## aggregate(stations$nbfletan, stations[c('annee')], FUN=sum, na.rm=TRUE)
  ## apply(stations[,c('nbfletan','nbMorue','nbSebaste','nbTurbot')], 2, sum, na.rm=TRUE)
  ## unique(longueurs.tt$cleStation)[which(is.na(match(unique(longueurs.tt$cleStation), stations$cleStation)))]
  ##
  ## calculer le poids de la capture de flétan par station
  for (i.sp in 'fletan') {
    temp <- subset(longueurs.tt, espece == i.sp)
    temp2 <- aggregate(
      temp$poidsEstime.kg,
      by = temp['cleStation'],
      FUN = sum
    )
    ## attentions, certains longueur ou poids == NA: utiliser le poids moyen des autres captures
    lesquels <- which(is.na(temp2$x))
    for (i in lesquels) {
      test <- subset(temp, cleStation == temp2[i, 'cleStation'])
      temp2[i, 'x'] <- sum(test$poidsFletan.kg, na.rm = TRUE) *
        nrow(test) /
        sum(!is.na(test$poidsFletan.kg))
    }
    names(temp2)[which(names(temp2) == 'x')] <- paste0('poids', i.sp)
    ## stations <- merge(stations, temp2, by=c('cleStation'), all.x=TRUE)
    ## stations[is.na(stations[,paste0('poids',i.sp)]),paste0('poids',i.sp)] <- 0
    stations.tt <- merge(
      stations.tt,
      temp2,
      by = c('cleStation'),
      all.x = TRUE
    )
    stations.tt[
      is.na(stations.tt[, paste0('poids', i.sp)]),
      paste0('poids', i.sp)
    ] <- 0
    stations.tt[, paste0('poids', i.sp, 'Std')] <- stations.tt[, paste0(
      'poids',
      i.sp
    )] *
      500 /
      stations.tt$nbHamecon
    stations.tt[, paste0('poidsMoyen', i.sp)] <- stations.tt[, paste0(
      'poids',
      i.sp
    )] /
      stations.tt[, paste0('nb', i.sp)]
    ## P85
    temp <- subset(longueurs.tt, espece == i.sp & longueur_cm >= 84.5)
    temp2 <- aggregate(
      temp$poidsEstime.kg,
      by = temp['cleStation'],
      FUN = sum
    )
    names(temp2)[which(names(temp2) == 'x')] <- paste0('poids', i.sp, 'P85')
    ## attentions, certains longueur ou poids == NA: utiliser le poids moyen des autres captures
    lesquels <- which(is.na(temp2$x))
    for (i in lesquels) {
      test <- subset(temp, cleStation == temp2[i, 'cleStation'])
      temp2[i, 'x'] <- sum(test$poidsFletan.kg, na.rm = TRUE) *
        nrow(test) /
        sum(!is.na(test$poidsFletan.kg))
    }
    ## stations <- merge(stations, temp2, by=c('cleStation'), all.x=TRUE)
    ## stations[is.na(stations[,paste0('poids',i.sp)]),paste0('poids',i.sp)] <- 0
    stations.tt <- merge(
      stations.tt,
      temp2,
      by = c('cleStation'),
      all.x = TRUE
    )
    stations.tt[
      is.na(stations.tt[, paste0('poids', i.sp, 'P85')]),
      paste0('poids', i.sp, 'P85')
    ] <- 0
    stations.tt[, paste0(
      'poids',
      i.sp,
      'P85',
      'Std'
    )] <- stations.tt[, paste0(
      'poids',
      i.sp,
      'P85'
    )] *
      500 /
      stations.tt$nbHamecon
    stations.tt[, paste0('poidsMoyen', i.sp, 'P85')] <- stations.tt[, paste0(
      'poids',
      i.sp,
      'P85'
    )] /
      stations.tt[, paste0('nb', i.sp, 'P85')]
  }
  for (i.sp in 'morue') {
    temp <- subset(longueurs.tt, espece == i.sp)
    temp2 <- aggregate(temp$poidsEstime.kg, by = temp['cleStation'], FUN = sum)
    ## attentions, certains longueur ou poids == NA: utiliser le poids moyen des autres captures
    lesquels <- which(is.na(temp2$x))
    for (i in lesquels) {
      test <- subset(temp, cleStation == temp2[i, 'cleStation'])
      temp2[i, 'x'] <- sum(test$poidsEstime.kg, na.rm = TRUE) *
        nrow(test) /
        sum(!is.na(test$poidsEstime.kg))
    }
    names(temp2)[which(names(temp2) == 'x')] <- paste0('poids', i.sp)
    ## stations <- merge(stations, temp2, by=c('cleStation'), all.x=TRUE)
    ## stations[is.na(stations[,paste0('poids',i.sp)]),paste0('poids',i.sp)] <- 0
    stations.tt <- merge(
      stations.tt,
      temp2,
      by = c('cleStation'),
      all.x = TRUE
    )
    stations.tt[
      is.na(stations.tt[, paste0('poids', i.sp)]),
      paste0('poids', i.sp)
    ] <- 0
    stations.tt[, paste0('poids', i.sp, 'Std')] <- stations.tt[, paste0(
      'poids',
      i.sp
    )] *
      500 /
      stations.tt$nbHamecon
    stations.tt[, paste0('poidsMoyen', i.sp)] <- stations.tt[, paste0(
      'poids',
      i.sp
    )] /
      stations.tt[, paste0('nb', i.sp)]
  }
  ## aggregate(stations.tt[,c('poidsfletan')], by=stations.tt[c('annee')], FUN=sum, na.rm=TRUE)
  ## temp <- aggregate(stations.tt[,c('poidsfletan')], by=stations.tt[,c('annee','sZoneOpano')], FUN=mean, na.rm=TRUE); temp[order(temp$x),]
  ## temp <- aggregate(stations.tt[,c('poidsfletan')], by=stations.tt['sZoneOpano'], FUN=mean, na.rm=TRUE); temp[order(temp$x),]
  ## temp <- aggregate(stations.tt[,c('nbfletan')], by=stations.tt[,c('annee','sZoneOpano')], FUN=mean, na.rm=TRUE); temp[order(temp$x),]
  ## temp <- aggregate(stations.tt[,c('nbfletan')], by=stations.tt['sZoneOpano'], FUN=mean, na.rm=TRUE); temp[order(temp$x),]

  # strates <- read.csv2(
  #   file.path('dev', 'stratesEtNombreDeStations2025.csv'),
  #   stringsAsFactors = FALSE,
  #   dec = '.'
  # )
  ## associer une strate opano aux stations
  ## faire des correction à la mitaine
  # stations.tt[stations.tt$cleStation == 's124-2018', 'sZoneOpano'] <- '4Tg'
  # stations.tt[stations.tt$cleStation == 's125-2018', 'sZoneOpano'] <- '4Tg'
  ## groupe petites strates
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Ra', '4Rb') &
        (stations.tt$profDeb < 75 | stations.tt$profFin < 75)
    ),
    'strate'
  ] <- 'cote-4RA+'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Rc', '4Rd') &
        (stations.tt$profDeb < 75 | stations.tt$profFin < 75)
    ),
    'strate'
  ] <- 'cote-4RC+'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Si', '4Ss', '4Sx') &
        (stations.tt$profDeb < 75 | stations.tt$profFin < 75)
    ),
    'strate'
  ] <- 'cote-4SS+'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Sv', '4Sw', '4Sy') &
        (stations.tt$profDeb < 75 | stations.tt$profFin < 75)
    ),
    'strate'
  ] <- 'cote-4SV+'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Tf') &
        (stations.tt$profDeb < 75 | stations.tt$profFin < 75)
    ),
    'strate'
  ] <- 'cote-4TF'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Tg', '4Th') &
        (stations.tt$profDeb < 75 | stations.tt$profFin < 75)
    ),
    'strate'
  ] <- 'cote-4TG+'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Tj') &
        (stations.tt$profDeb < 75 | stations.tt$profFin < 75)
    ),
    'strate'
  ] <- 'cote-4TJ'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Tl') &
        (stations.tt$profDeb < 75 | stations.tt$profFin < 75)
    ),
    'strate'
  ] <- 'cote-4TL'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Tm', '4Tn', '4Tk') &
        (stations.tt$profDeb < 75 | stations.tt$profFin < 75)
    ),
    'strate'
  ] <- 'cote-4TN+'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Sz', '4To', '4Tp', '4Tq') &
        (stations.tt$profDeb < 75 | stations.tt$profFin < 75)
    ),
    'strate'
  ] <- 'cote-4TQ+'
  ##
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Ra', '4Rb') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4RB+'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Rc') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4RC'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Rd') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4RD'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Si') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4SI'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Si') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4SI'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Si') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4SI'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Si') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4SI'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Ss') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4SS'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Sv') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4SV'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Sw') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4SW'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Sx') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4SX'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Sy') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4SY'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Sz') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4SZ'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4To') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4TO'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Tp', '4Tq') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4TP+'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Tf', '4Tg', '4Th') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4TF+'
  stations.tt[
    which(
      stations.tt$sZoneOpano %in%
        c('4Tk', '4Tn', '4Tj', '4Tl', '4Tm') &
        (stations.tt$profDeb >= 75 | stations.tt$profFin >= 75)
    ),
    'strate'
  ] <- 'prof-4TK+'
  if (FALSE) {
    table(stations.tt$strate, useNA = 'ifany')
    table(stations.tt[is.na(stations.tt$strate), 'annee'], useNA = 'ifany')
    test <- subset(stations.tt, is.na(strate) & annee >= 2017)
    test <- test[order(test$annee), ]
    test
  }
  ## strate imposées à la mitaine...
  stations.tt[stations.tt$cleStation == 's106-2018', 'strate'] <- 'prof-4TF+'
  stations.tt[stations.tt$cleStation == 's27-2019', 'strate'] <- 'cote-4TL'
  stations.tt[stations.tt$cleStation == 's35-2019', 'strate'] <- 'cote-4TN+'
  stations.tt[stations.tt$cleStation == 's109-2020', 'strate'] <- 'prof-4TF+'
  stations.tt[stations.tt$cleStation == 's34-2020', 'strate'] <- 'cote-4TL'

  if (FALSE) {
    ## strate selon prof calculée avec la position enregistrée par l'observateur et le raster de bathymétrie
    stations.tt$strateTheorique <- NA
    stations.tt[
      which(stations.tt$profMoyBathy >= 20 & stations.tt$profMoyBathy <= 50),
      'strateTheorique'
    ] <-
      paste(
        'cote',
        stations.tt[
          which(
            stations.tt$profMoyBathy >= 20 & stations.tt$profMoyBathy <= 50
          ),
          'sZoneOpano'
        ],
        sep = '-'
      )
    stations.tt[
      which(stations.tt$profMoyBathy >= 100 & stations.tt$profMoyBathy <= 300),
      'strateTheorique'
    ] <-
      paste(
        'prof',
        stations.tt[
          which(
            stations.tt$profMoyBathy >= 100 & stations.tt$profMoyBathy <= 300
          ),
          'sZoneOpano'
        ],
        sep = '-'
      )
  }

  ##
  stations.tt$strateProf <- substring(stations.tt$strate, 1, 4)
  stations.tt$strateOpano <- substring(stations.tt$strate, 6, 9)
  ##

  return(stations.tt)
}
