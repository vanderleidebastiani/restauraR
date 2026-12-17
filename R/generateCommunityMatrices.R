#' @title Internal function to generate community matrices
#' @description Create simulated community matrices through constrained species assembly from a regional pool. Supports multiple ecological constraints, including functional diversity optimisation, community-weighted mean constraints, co-occurrence patterns, and group-based sampling.
#' @encoding UTF-8
#' @importFrom stats rlnorm
#' @importFrom utils setTxtProgressBar
#' @param traits Data frame or matrix with species traits. Traits as columns and species as rows.
#' @param sppAvailable Character vector specifying the trait name that indicates the availability of species in traits data (binary: 1 = available, 0 = unavailable).
#' @param sppUndesired Character vector specifying the trait name that indicates undesired species in traits data (binary: 1 = undesired, 0 = desired).
#' @param iterations Number of iterations (communities) to generate.
#' @param richness Numeric vector of length 2 specifying the richness range in each community.
#' @param maxDiver Character vector specifying trait names to functional diversity optimisation (Rao Quadratic Entropy), or distance matrix (object of class "dist").
#' @param constCWM Character vector specifying trait names to constrain Community Weighted Mean (CWM) while maximising functional diversity. Constraints are driven across the range of each trait.
#' @param phi Numeric parameter bounded between 0 and 1 that weights the relative importance of either quadratic entropy or entropy.
#' @param nInd Numeric vector of length 2 specifying the number of individuals to draw. Used only in the method "individuals".
#' @param cvAbund Coefficient of variation (cv) of the relative abundances in the species pool. Used only in the method "individuals".
#' @param prob Character vector specifying the trait name that indicates the probabilities to draw individuals in each species. Used only in the method "individuals".
#' @param method Method to obtain the samples, "proportions" or "individuals" (Default method = "proportions").
#' @param cooccur Matrix with co-occurrence probabilities between species to constrain ecological assembly patterns.
#' @param minAbund Minimal abundance or proportion threshold to maintain for each species in simulated communities. 
#' @param sppGroup Character vector specifying the trait name that indicates the group to which the species belongs.
#' @param probGroupRich Numeric vector of probabilities to draw species richness in each species group.
#' @param probGroupAbund Numeric vector of probabilities to draw individuals or relative abundances in each species group.
#' @param progressbar An object of class txtProgressBar.
#' @param nTotal Total number of iterations to the progress bar.
#' @param nCurrent Current iteration to the progress bar.
#' @returns A community matrix with sites as rows and species as columns, containing either relative species proportions or raw species abundances counts.
#' @author See \code{\link{restauraR-package}}.
#' @seealso \code{\link{simulateCommunities}}, \code{\link{findSpecies}}
#' @keywords InternalFunction
generateCommunityMatrices <- function(traits, sppAvailable, sppUndesired, iterations, richness, maxDiver, constCWM, phi, nInd, cvAbund, prob, method, cooccur, minAbund, sppGroup, probGroupRich, probGroupAbund,
                                      progressbar, nTotal, nCurrent){
  # Remove undesired species
  if(!is.null(sppUndesired)){
    sppUndesiredLogical <- as.logical(traits[,sppUndesired])
    traits <- traits[!sppUndesiredLogical,] # remove undesired species
    if(!is.null(cooccur)){
      cooccur <- cooccur[!sppUndesiredLogical, !sppUndesiredLogical] # remove undesired species
    }
  }
  # Basic input parameters
  nSpecies <- nrow(traits)
  species <- rownames(traits)
  # Check
  if(richness[1] > nSpecies){
    stop("Minimum richness value exceeds total number of species")
  }
  if(!is.null(sppAvailable)){
    nAvailable <- sum(as.logical(traits[, sppAvailable]))
    if(richness[1] > nAvailable){
      stop("Minimum richness value exceeds number of available species")
    }
  }
  # Set number of iterations for simulations
  if(!is.null(maxDiver)){
    if(!is.null(sppAvailable)){
      itMax <- round(0.25*iterations)
      itMaxAva <- round(0.25*iterations)
      itAva <- round(0.25*iterations)
      itAll <- iterations - itMax - itMaxAva - itAva
    } else{
      itMax <- round(0.5*iterations)
      itAll <- iterations - itMax
    }
  } else {
    if(!is.null(sppAvailable)){
      itAva <- round(0.5*iterations)
      itAll <- iterations - itAva
    } else{
      itAll <- iterations
    }
  }
  # Probabilities to draw individuals
  if(!is.null(prob)){
    probVector <- traits[,prob]
  } else{
    probVector <- NULL
  }
  # Simulation in each group of species
  if(!is.null(sppGroup)){
    sppGroup <- as.character(traits[, sppGroup])
    uniqueGroups <- unique(sppGroup)
    # probGroupRich is optional
    if(!is.null(probGroupRich)){
      if(!all(names(probGroupRich) %in% uniqueGroups)){
        stop("The names in probGroupRich must match the species group names")
      }  
    }
    # probGroupAbund is mandatory with sppGroup argument
    if(!all(names(probGroupAbund) %in% uniqueGroups)){
      stop("The names in probGroupAbund must match the species group names")
    } 
  }
  # Run simulation with all available species
  if(!is.null(sppAvailable)){
    sppAvailableLogical <- as.logical(traits[,sppAvailable])
    if(sum(sppAvailableLogical) < richness[2]){
      nsp <- sum(sppAvailableLogical) 
      vLen <- nsp
    } else {
      nsp <- richness[2]
      vLen <- sum(sppAvailableLogical)
    }
    cooccurTemp <- cooccur[sppAvailableLogical, sppAvailableLogical, drop = FALSE]
    propMatrixAva <- matrix(0, ncol = nSpecies, nrow = itAva)
    for(i in 1:itAva){
      if (!is.null(progressbar)) {
        nCurrent <- nCurrent + 1
        utils::setTxtProgressBar(progressbar, nCurrent/nTotal)
      }
      if(!is.null(sppGroup)){
        propMatrixAva[i, sppAvailableLogical] <- sampleAbundanceGroups(nRich1 = richness[1],
                                                          nRich2 = nsp, 
                                                          nInd1 = nInd[1], 
                                                          nInd2 = nInd[2], 
                                                          cvAbund = cvAbund,
                                                          prob = probVector[sppAvailableLogical], 
                                                          method = method,
                                                          cooccur = cooccurTemp,
                                                          minAbund = minAbund,
                                                          group = sppGroup[sppAvailableLogical], 
                                                          probGroupRich = probGroupRich, 
                                                          probGroupAbund = probGroupAbund)
      } else{
        propMatrixAva[i, sppAvailableLogical] <- sampleAbundance(nRich1 = richness[1], 
                                                    nRich2 = nsp, 
                                                    nPool = vLen, 
                                                    nInd1 = nInd[1], 
                                                    nInd2 = nInd[2], 
                                                    cvAbund = cvAbund, 
                                                    prob = probVector[sppAvailableLogical], 
                                                    method = method,
                                                    cooccur = cooccurTemp,
                                                    minAbund = minAbund)  
      }
    }
  }
  # Run simulation with all species
  propMatrixPool <- matrix(0, ncol = nSpecies, nrow = itAll)
  for(i in 1:itAll){
    if (!is.null(progressbar)) {
      nCurrent <- nCurrent + 1
      utils::setTxtProgressBar(progressbar, nCurrent/nTotal)
    }
    if(!is.null(sppGroup)){
      propMatrixPool[i, ] <- sampleAbundanceGroups(nRich1 = richness[1],
                                                   nRich2 = richness[2], 
                                                   nInd1 = nInd[1], 
                                                   nInd2 = nInd[2], 
                                                   cvAbund = cvAbund,
                                                   prob = probVector, 
                                                   method = method,
                                                   cooccur = cooccur,
                                                   minAbund = minAbund,
                                                   group = sppGroup, 
                                                   probGroupRich = probGroupRich, 
                                                   probGroupAbund = probGroupAbund)
    } else{
      propMatrixPool[i,] <- sampleAbundance(nRich1 = richness[1], 
                                            nRich2 = richness[2], 
                                            nPool = nSpecies, 
                                            nInd1 = nInd[1], 
                                            nInd2 = nInd[2], 
                                            cvAbund = cvAbund, 
                                            prob = probVector, 
                                            method = method,
                                            cooccur = cooccur,
                                            minAbund = minAbund)
    }
  }
  # Maximize diversity
  if(!is.null(maxDiver)){
    # Find distant species 
    sppMax <- findSpecies(traits, maxDiver, constCWM, richness[1], phi)
    # Run simulation with species that maximise rao
    if(length(sppMax) < richness[2]){
      nsp <- length(sppMax)
      vLen <- nsp
    } else {
      nsp <- richness[2]
      vLen <- length(sppMax)
    }
    propMatrixSelSpp <- matrix(0, ncol = nSpecies, nrow = itMax)
    sppMaxPos <- species %in% sppMax
    cooccurTemp <- cooccur[sppMaxPos, sppMaxPos, drop = FALSE]
    for(i in 1:itMax){
      if (!is.null(progressbar)) {
        nCurrent <- nCurrent + 1
        utils::setTxtProgressBar(progressbar, nCurrent/nTotal)
      }
      if(!is.null(sppGroup)){
        propMatrixSelSpp[i, sppMaxPos] <- sampleAbundanceGroups(nRich1 = richness[1],
                                                                nRich2 = nsp, 
                                                                nInd1 = nInd[1], 
                                                                nInd2 = nInd[2], 
                                                                cvAbund = cvAbund,
                                                                prob = probVector[sppMaxPos], 
                                                                method = method,
                                                                cooccur = cooccurTemp,
                                                                minAbund = minAbund,
                                                                group = sppGroup[sppMaxPos], 
                                                                probGroupRich = probGroupRich, 
                                                                probGroupAbund = probGroupAbund)
      } else{
        propMatrixSelSpp[i, sppMaxPos] <- sampleAbundance(nRich1 = richness[1], 
                                                          nRich2 = nsp, 
                                                          nPool = vLen, 
                                                          nInd1 = nInd[1], 
                                                          nInd2 = nInd[2], 
                                                          cvAbund = cvAbund, 
                                                          prob = probVector[sppMaxPos], 
                                                          method = method,
                                                          cooccur = cooccurTemp,
                                                          minAbund = minAbund)
      }
    }
    if(!is.null(sppAvailable)){
      # Find distant species that are available
      sppAvailableLogical <- as.logical(traits[,sppAvailable])
      sppMaxAva <- findSpecies(traits[sppAvailableLogical, ], maxDiver, constCWM, richness[1], phi)
      # Run simulation with species that maximise rao and are available
      if(length(sppMaxAva) < richness[2]){
        nsp <- length(sppMaxAva) 
        vLen <- nsp
      } else {
        nsp <- richness[2]
        vLen <- length(sppMaxAva)
      }
      propMatrixSelSppAva <- matrix(0, ncol = nSpecies, nrow = itMaxAva)
      sppMaxAvaPos <- species %in% sppMaxAva
      cooccurTemp <- cooccur[sppMaxAvaPos, sppMaxAvaPos, drop = FALSE]
      for(i in 1:itMaxAva){
        if (!is.null(progressbar)) {
          nCurrent <- nCurrent + 1
          utils::setTxtProgressBar(progressbar, nCurrent/nTotal)
        }
        if(!is.null(sppGroup)){
          propMatrixSelSppAva[i, sppMaxAvaPos] <- sampleAbundanceGroups(nRich1 = richness[1],
                                                                        nRich2 = nsp, 
                                                                        nInd1 = nInd[1], 
                                                                        nInd2 = nInd[2], 
                                                                        cvAbund = cvAbund,
                                                                        prob = probVector[sppMaxAvaPos], 
                                                                        method = method,
                                                                        cooccur = cooccurTemp,
                                                                        minAbund = minAbund,
                                                                        group = sppGroup[sppMaxAvaPos], 
                                                                        probGroupRich = probGroupRich, 
                                                                        probGroupAbund = probGroupAbund)
        } else{
          propMatrixSelSppAva[i, sppMaxAvaPos] <- sampleAbundance(nRich1 = richness[1], 
                                                                  nRich2 = nsp, 
                                                                  nPool = vLen, 
                                                                  nInd1 = nInd[1], 
                                                                  nInd2 = nInd[2], 
                                                                  cvAbund = cvAbund, 
                                                                  prob = probVector[sppMaxAvaPos], 
                                                                  method = method,
                                                                  cooccur = cooccurTemp,
                                                                  minAbund = minAbund)
        }
      }
    }
  }
  # Bind all matrices
  if(!is.null(maxDiver)){
    if(!is.null(sppAvailable)){
      propMatrix <- rbind(propMatrixSelSpp, propMatrixSelSppAva,
                          propMatrixAva, propMatrixPool)
    } else{
      propMatrix <- rbind(propMatrixSelSpp,
                          propMatrixPool)
    }
  } else {
    if(!is.null(sppAvailable)){
      propMatrix <- rbind(propMatrixAva, propMatrixPool)
    } else{
      propMatrix <- propMatrixPool
    }
  }
  rownames(propMatrix) <- sprintf("sim_%d", seq_len(nrow(propMatrix)))
  colnames(propMatrix) <- species
  # propMatrix
  return(propMatrix)
}