#' @title Internal function for data validation of restauraR package inputs
#' @encoding UTF-8
#' @param traits Data frame or matrix with species traits. Traits as columns and species as rows.
#' @param restComp Community matrix with species composition in the restoration sites. NAs not accepted.
#' @param restInfo Data frame or matrix with complementary information for restoration sites.
#' @param reference Community matrix with species composition in the reference sites.
#' @param supplementary Community matrix with species composition in the supplementary sites.
#' @param sppDist Pairwise distance matrix between species (e.g., functional or phylogenetic distances).
#' @param cooccur A matrix with co-occurrence probabilities between species.
#' @param restRemoval Matrix with species proportion to remove in restoration sites.
#' @param asList A logical argument to specify if return the results in as list format or trigger errors/warnings directly.
#' @returns A list with the elements when `asList = TRUE`:
#' \item{checkStatus}{The global validation status: "success", "warning", or "error".}
#' \item{checkMessage}{Character vector containing error messages.}
#' \item{checkWarning}{Character vector containing warning messages.}
#' @author See \code{\link{restauraR-package}}.
#' @seealso \code{\link{selectCommunities}}
#' @keywords InternalFunction
checkRestauraRData <- function(traits = NULL, 
                               restComp = NULL, 
                               restInfo = NULL,
                               reference = NULL, 
                               supplementary = NULL,
                               sppDist = NULL,
                               cooccur = NULL,
                               restRemoval = NULL,
                               asList = TRUE)
{
  RES <- list()
  checkStatus <- "success"
  checkMessage <- NULL
  checkWarning <- NULL
  fCheckBasic <- function(x, objName = "obj", asList = TRUE){
    res <- NULL
    if (!inherits(x, c("data.frame", "matrix"))) {
      if(asList){
        res <- c(res, paste0("Error: The ", objName, " must be a matrix or data.frame"))  
      } else{
        stop(paste0("The ", objName, " must be a matrix or data.frame"), call. = FALSE)
      }
    }
    if (is.null(colnames(x))) {
      if(asList){
        res <- c(res, paste0("Error: The ", objName, " must have column names"))
      } else{
        stop(paste0("The ", objName, " must have column names"), call. = FALSE)
      }
    }
    if (is.null(rownames(x))) {
      if(asList){
        res <- c(res, paste0("Error: The ", objName, " must have row names"))
      } else{
        stop(paste0("The ", objName, " must have row names"), call. = FALSE)
      }
    }
    if(asList){
      return(res)
    }
  }
  fCheckDist <- function(x, objName = "obj", asList = TRUE){
    res <- NULL
    if(inherits(x, c("data.frame", "dist"))){
      x <- as.matrix(x)
    }
    # Check only if x is a matrix, data.frame or distance matrix
    if(inherits(x, "matrix")){
      nRow <- nrow(x)
      nCol <- ncol(x)
      if (nRow!=nCol){
        if(asList){
          res <- c(res, paste0("Error: The ", objName, " must be a square matrix or distance matrix"))  
        } else{
          stop(paste0("The ", objName, " must be a square matrix or distance matrix"), call. = FALSE)
        }
      }
      if (is.null(colnames(x))) {
        if(asList){
          res <- c(res, paste0("Error: The ", objName, " must have column names"))
        } else{
          stop(paste0("The ", objName, " must have column names"), call. = FALSE)
        }
      }
      if (is.null(rownames(x))) {
        if(asList){
          res <- c(res, paste0("Error: The ", objName, " must have row names"))
        } else{
          stop(paste0("The ", objName, " must have row names"), call. = FALSE)
        }
      }
      if (!any(suppressWarnings(rownames(x) == colnames(x)))){
        if(asList){
          res <- c(res, paste0("Error: The ", objName, " must be a distance matrix or square matrix with matching row and column names in the same order"))
        } else{
          stop(paste0("The ", objName, " must be a distance matrix or square matrix with matching row and column names in the same order"), call. = FALSE)
        }
      }
      if(asList){
        return(res)
      }
    }
  }
  fCheckNA <- function(x, objName = "obj", asList = TRUE){
    res <- NULL
    if (any(is.na(x))) {
      if(asList){
        res <- paste0("Warning: ", objName, " with NA values")  
      } else{
        warning(paste0(objName, " with NA values"), call. = FALSE)
      }
    }
    if(asList){
      return(res)
    }
  }
  if(!is.null(traits)){
    if(asList){
      checkMessage <- c(checkMessage, fCheckBasic(traits, objName = "traits"))
      checkWarning <- c(checkWarning, fCheckNA(traits, objName = "traits"))  
    } else{
      fCheckBasic(traits, objName = "traits", asList = FALSE)
      fCheckNA(traits, objName = "traits", asList = FALSE)
    }
    varClassTraits <- sapply(traits, vectorClass)
    if (any(varClassTraits == "character")) {
      if(asList){
        checkMessage <- c(checkMessage, "Error: The traits data must contain only numeric, binary, factor or ordinal variables")  
      } else{
        stop("The traits data must contain only numeric, binary, factor or ordinal variables", call. = FALSE)
      }
    }
    sppTraits <- rownames(traits)
  } else{
    if(asList){
      checkMessage <- c(checkMessage, "Error: The traits data is required")  
    } else{
      stop("The traits data is required", call. = FALSE)
    }
  }
  sppComp <- c()
  if(!is.null(restComp)){
    if(asList){
      checkMessage <- c(checkMessage, fCheckBasic(restComp, objName = "restComp"))
      checkWarning <- c(checkWarning, fCheckNA(restComp, objName = "restComp"))  
    } else{
      fCheckBasic(restComp, objName = "restComp", asList = FALSE)
      fCheckNA(restComp, objName = "restComp", asList = FALSE)
    }
    varClass <- sapply(restComp, vectorClass)
    if (any(varClass == "character") | any(varClass == "factor")) {
      if(asList){
        checkMessage <- c(checkMessage, "Error: The restComp data must contain only numeric or binary variables")  
      } else{
        stop("The restComp data must contain only numeric or binary variables", call. = FALSE)
      }
    }
    sppComp <- c(sppComp, colnames(restComp))
  }
  if(!is.null(restInfo)){
    if(asList){
      checkMessage <- c(checkMessage, fCheckBasic(restInfo, objName = "restInfo"))
      checkWarning <- c(checkWarning, fCheckNA(restInfo, objName = "restInfo"))  
    } else{
      fCheckBasic(restInfo, objName = "restInfo", asList = FALSE)
      fCheckNA(restInfo, objName = "restInfo", asList = FALSE)
    }
  }
  if(!is.null(reference)){
    if(asList){
      checkMessage <- c(checkMessage, fCheckBasic(reference, objName = "reference"))
      checkWarning <- c(checkWarning, fCheckNA(reference, objName = "reference"))
    } else{
      fCheckBasic(reference, objName = "reference", asList = FALSE)
      fCheckNA(reference, objName = "reference", asList = FALSE)
    }
    varClass <- sapply(reference, vectorClass)
    if (any(varClass == "character") | any(varClass == "factor")) {
      if(asList){
        checkMessage <- c(checkMessage, "Error: The reference data must contain only numeric or binary variables")  
      } else{
        stop("The reference data must contain only numeric or binary variables", call. = FALSE)
      }
    }
    sppComp <- c(sppComp, colnames(reference))
  }
  if(!is.null(supplementary)){
    if(asList){
      checkMessage <- c(checkMessage,  fCheckBasic(supplementary, objName = "supplementary"))
      checkWarning <- c(checkWarning, fCheckNA(supplementary, objName = "supplementary"))  
    } else{
      fCheckBasic(supplementary, objName = "supplementary", asList = FALSE)
      fCheckNA(supplementary, objName = "supplementary", asList = FALSE)
    }
    varClass <- sapply(supplementary, vectorClass)
    if (any(varClass == "character") | any(varClass == "factor")) {
      if(asList){
        checkMessage <- c(checkMessage, "Error: The supplementary data must contain only numeric or binary variables")  
      } else{
        stop("The supplementary data must contain only numeric or binary variables", call. = FALSE)
      }
    }
    sppComp <- c(sppComp, colnames(supplementary))
  }
  if(!is.null(sppDist)){
    # Check only if sppDist is a matrix or distance matrix
    if(asList){
      checkMessage <- c(checkMessage,  fCheckDist(sppDist, objName = "sppDist"))
      checkWarning <- c(checkWarning, fCheckNA(sppDist, objName = "sppDist"))  
    } else{
      fCheckDist(sppDist, objName = "sppDist", asList = FALSE)
      fCheckNA(sppDist, objName = "sppDist", asList = FALSE)
    }
    if(inherits(sppDist, c("data.frame", "dist", "matrix"))){
      sppDist <- as.matrix(sppDist)
      sppNamesDist <- colnames(sppDist)
    } else{
      sppNamesDist <- NULL
    }
  }
  if(!is.null(cooccur)){
    # Check only if cooccur is a matrix or distance matrix
    if(asList){
      checkMessage <- c(checkMessage,  fCheckDist(cooccur, objName = "cooccur"))
      checkWarning <- c(checkWarning, fCheckNA(cooccur, objName = "cooccur"))  
    } else{
      fCheckDist(cooccur, objName = "cooccur", asList = FALSE)
      fCheckNA(cooccur, objName = "cooccur", asList = FALSE)
    }
    if(inherits(cooccur, c("data.frame", "dist", "matrix"))){
      cooccur <- as.matrix(cooccur)
      sppCooc <- colnames(cooccur)
    } else{
      sppCooc <- NULL
    }
  } else{
    sppCooc <- NULL
  }
  if(!is.null(restRemoval)){
    if(asList){
      checkMessage <- c(checkMessage,  fCheckBasic(restRemoval, objName = "restRemoval"))
      checkWarning <- c(checkWarning, fCheckNA(restRemoval, objName = "restRemoval"))
    } else{
      fCheckBasic(restRemoval, objName = "restRemoval", asList = FALSE)
      fCheckNA(restRemoval, objName = "restRemoval", asList = FALSE)
    }
    varClass <- sapply(restRemoval, vectorClass)
    if (any(varClass == "character") | any(varClass == "factor")) {
      if(asList){
        checkMessage <- c(checkMessage, "Error: The restRemoval data must contain only numeric or binary variables")  
      } else{
        stop("The restRemoval data must contain only numeric or binary variables", call. = FALSE)
      }
    }
    sppComp <- c(sppComp, colnames(restRemoval))
  }
  if(!is.null(traits)){
    sppComp <- unique(sppComp)
    matchNames <- match(sppComp, sppTraits)
    if (sum(is.na(matchNames)) > 0) {
      # List difference species
      diffSpp <- setdiff(sppComp, sppTraits)
      nDiffSpp <- length(diffSpp)
      # Return only 10 species names
      if(nDiffSpp>10){
        diffSpp <- c(diffSpp[1:5], "...", diffSpp[(nDiffSpp-4):nDiffSpp])
      }
      if(asList){
        checkMessage <- c(checkMessage, paste0("Error: The following ", nDiffSpp, " species are missing from the traits data: ", paste0(diffSpp, collapse = "; "), collapse = " "))  
      } else{
        stop(paste0("The following ", nDiffSpp, " species are missing from the traits data: ", paste0(diffSpp, collapse = "; "), collapse = " "), call. = FALSE)
      }
    }
    if(!is.null(sppDist) && !is.null(sppNamesDist)){
      matchNamesDist <- match(sppTraits, sppNamesDist)
      if (sum(is.na(matchNamesDist)) > 0) {
        # List difference species
        diffSpp <- setdiff(sppTraits, sppNamesDist)
        nDiffSpp <- length(diffSpp)
        # Return only 10 species names
        if(nDiffSpp>10){
          diffSpp <- c(diffSpp[1:5], "...", diffSpp[(nDiffSpp-4):nDiffSpp])
        }
        if(asList){
          checkMessage <- c(checkMessage, paste0("Error: The following ", nDiffSpp, " species are missing from the distance matrix: ", paste0(diffSpp, collapse = "; "), collapse = " "))  
        } else{
          stop(paste0("The following ", nDiffSpp, " species are missing from the distance matrix: ", paste0(diffSpp, collapse = "; "), collapse = " "), call. = FALSE)
        }
      }
    }
    if(!is.null(sppCooc)){
      matchNamesCooc <- match(sppTraits, sppCooc)
      if (sum(is.na(matchNamesCooc)) > 0) {
        # List difference species
        diffSppCooc <- setdiff(sppTraits, sppCooc)
        nDiffSppCooc <- length(diffSppCooc)
        # Return only 10 species names
        if(nDiffSppCooc>10){
          diffSppCooc <- c(diffSppCooc[1:5], "...", diffSppCooc[(nDiffSppCooc-4):nDiffSppCooc])
        }
        if(asList){
          checkMessage <- c(checkMessage, paste0("Error: The following ", nDiffSppCooc, " species are missing from the co-occurrence matrix: ", paste0(diffSppCooc, collapse = "; "), collapse = " "))
        } else{
          stop(paste0("The following ", nDiffSppCooc, " species are missing from the co-occurrence matrix: ", paste0(diffSppCooc, collapse = "; "), collapse = " "), call. = FALSE)
        }
      }
    }
  }
  # Check if restComp and restRemoval are compatible
  if(!is.null(restRemoval)){
    if(is.null(restComp)){
      if(asList){
        checkMessage <- c(checkMessage, "Error: When the argument restRemoval is not null, the argument restComp must also be non-null")  
      } else{
        stop("When the argument restRemoval is not null, the argument restComp must also be non-null", call. = FALSE) 
      }
    } else{
      sppRestComp <- colnames(restComp)
      sppRestRemoval <- colnames(restRemoval)
      siteRestComp <- rownames(restComp)
      siteRestRemoval <- rownames(restRemoval)
      matchSppNames <- match(sppRestRemoval, sppRestComp)
      if (sum(is.na(matchSppNames)) > 0) {
        # List difference species
        diffSpp <- setdiff(sppRestRemoval, sppRestComp)
        nDiffSpp <- length(diffSpp)
        # Return only 10 species names
        if(nDiffSpp>10){
          diffSpp <- c(diffSpp[1:5], "...", diffSpp[(nDiffSpp-4):nDiffSpp])
        }
        if(asList){
          checkMessage <- c(checkMessage, paste0("Error: The following ", nDiffSpp, " species of restRemoval are missing from the restComp data: ", paste0(diffSpp, collapse = "; "), collapse = " "))  
        } else{
          stop(paste0("The following ", nDiffSpp, " species of restRemoval are missing from the restComp data: ", paste0(diffSpp, collapse = "; "), collapse = " "), call. = FALSE)
        }
      }
      matchSiteNames <- match(siteRestRemoval, siteRestComp)
      if (sum(is.na(matchSiteNames)) > 0) {
        # List difference sites
        diffSite <- setdiff(siteRestRemoval, siteRestComp)
        nDiffSite <- length(diffSite)
        # Return only 10 species names
        if(nDiffSite>10){
          diffSite <- c(diffSite[1:5], "...", diffSite[(nDiffSite-4):nDiffSite])
        }
        if(asList){
          checkMessage <- c(checkMessage, paste0("Error: The following ", nDiffSite, " sites of restRemoval data are missing from the restComp data: ", paste0(diffSite, collapse = "; "), collapse = " "))  
        } else{
          stop(paste0("The following ", nDiffSite, " sites of restRemoval data are missing from the restComp data: ", paste0(diffSite, collapse = "; "), collapse = " "), call. = FALSE)
        }
      }
    }
  }
  if(asList){
    # Change checkStatus
    if(!is.null(checkMessage)){
      checkStatus <- "error" 
    } else{
      if(!is.null(checkWarning)){
        checkStatus <- "warning" 
      } 
    }
    # Return list with the check results (only if asList is TRUE)
    RES <- list(checkStatus = checkStatus, 
                checkMessage = checkMessage,
                checkWarning = checkWarning)
    return(RES)  
  }
}