#' @title Internal function to format a vector of logical expressions for evaluation within a data frame context
#' @encoding UTF-8
#' @param prefix Character string specifying the name of the data frame object.
#' @param logicTest The vector containing logical expressions to be evaluated.
#' @returns The vector of formatted logical tests.
#' @author See \code{\link{restauraR-package}}.
#' @seealso \code{\link{selectCommunities}}
#' @keywords InternalFunction
adjString <- function(prefix, logicTest){
  if(any(grepl("&&|\\|\\|", logicTest))){
    stop("Logical tests must not contain double logical operators, such as double vertical bar or double ampersand")
  }
  res <- vector("character", length = length(logicTest))
  for(k in 1:length(logicTest)){
    multipleTests <- strsplit(logicTest[k], "&|\\|")[[1]]
    if(length(multipleTests)>1){
      if(grepl("&", logicTest[k]) && grepl("\\|", logicTest[k])){
        stop("Logical tests must contain only the OR operator (vertical bar) or the AND operator (ampersand)")
      }
      # Remove whitespace
      multipleTests <- trimws(multipleTests, which = "both")
      if(grepl("&", logicTest[k])){
        res[k] <- paste(paste0(prefix, "$", multipleTests), collapse = " & ")  
      } else{ # grepl("\\|", logicTest[k])
        res[k] <- paste(paste0(prefix, "$", multipleTests), collapse = " | ")  
      }
    } else{
      res[k] <- paste0(prefix, "$", logicTest[k])  
    }
  }
  return(res)
}