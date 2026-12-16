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

  if (!is.null(cph.prop)) {
    temp <- apply(cph.prop, c(2, 1), function(x) {
      tail(x[!is.na(x)], 1)
    })
    dimnames(temp)[[2]] <- paste('cph', dimnames(temp)[[2]], sep = '-')
    temp <- as.data.frame(
      list(
        cleStation = dimnames(temp)[[1]],
        temp,
        nbHamCPH = apply(cph.prop[1, , ], 1, function(x) {
          length(which(!is.na(x)))
        })
      ),
      stringAsFactors = FALSE
    )
    temp <- temp[match(unique(temp$cleStation), temp$cleStation), ]
  } else {
    temp <- as.data.frame(t(cph.resume)) /
      apply(cph.resume, 2, sum, na.rm = TRUE)
    temp$nbHamCPH <- apply(cph.resume, 2, sum, na.rm = TRUE)
    temp$cleStation <- dimnames(cph.resume)[[2]]
    temp <- temp[match(unique(temp$cleStation), temp$cleStation), ]
  }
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
  ## aggregate(stations[,c('poidsfletan')], by=stations[c('annee')], FUN=sum, na.rm=TRUE)
  ## temp <- aggregate(stations[,c('poidsfletan')], by=stations[,c('annee','sZoneOpano')], FUN=mean, na.rm=TRUE); temp[order(temp$x),]
  ## temp <- aggregate(stations[,c('poidsfletan')], by=stations['sZoneOpano'], FUN=mean, na.rm=TRUE); temp[order(temp$x),]
  ## temp <- aggregate(stations[,c('nbfletan')], by=stations[,c('annee','sZoneOpano')], FUN=mean, na.rm=TRUE); temp[order(temp$x),]
  ## temp <- aggregate(stations[,c('nbfletan')], by=stations['sZoneOpano'], FUN=mean, na.rm=TRUE); temp[order(temp$x),]
  return(stations.tt)
}
