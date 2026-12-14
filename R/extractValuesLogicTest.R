#' @title Internal function to extract names and values of a vector of logic tests
#' @encoding UTF-8
#' @param parameters Character vector specifying the variable name for the x-axis.
#' @param logicTest Character vector of logical tests for selection.
#' @param allowMultiple Logical vector to specify whether allow a single test with multiple logical operators such as vertical bar or ampersand.
#' @returns A named list with all numeric thresholds in the logical test. The names correspond to the names of the variables in the tests.
#' @author See \code{\link{restauraR-package}}.
#' @seealso \code{\link{simulateCommunities}}
#' @keywords InternalFunction
extractValuesLogicTest <- function(parameters, logicTest, allowMultiple = FALSE){
  if(!is.character(logicTest) || any(is.na(logicTest)) || any(nchar(logicTest) == 0)){
    stop("The logicTest argument must be character without NA or empty strings")
  }
  if(!is.character(parameters) || any(is.na(parameters)) || any(nchar(parameters)==0)){
    stop("The parameters must be argument must be character without NA or empty strings")
  }
  if(allowMultiple){
    if(any(grepl("&&|\\|\\|", logicTest))){
      stop("Logical tests can not contain double logical operators, such as double vertical bar or double ampersand")
    }  
  } else{
    if(any(grepl("&&|\\|\\||\\||&", logicTest))){
      stop("Logical tests can not contain multiple tests such as single or double vertical bar and ampersands")
    }
  }
  # Pattern into three groups
  fullPattern <- "([^<=>![:space:]]+)[[:space:]]*(<=|>=|==|!=|<|>)[[:space:]]*([-+]?([0-9]+([.][0-9]*)?|[.][0-9]+)([eE][-+]?[0-9]+)?)"
  resString <- sapply(logicTest, function(x) regmatches(x, gregexpr(fullPattern, x)))
  # \\2 to access the group 2
  resStringOperator <- lapply(resString, function(x) sub(fullPattern, "\\2", x))
  if(any(sapply(resStringOperator, function(x) length(x)==0))){
    stop("Logical tests not contain any logical operator")
  }
  # \\3 to access the group 3
  resStringValue <- lapply(resString, function(x) as.numeric(sub(fullPattern, "\\3", x)))
  # \\1 to access the group 1
  resStringName <- lapply(resString, function(x) sub(fullPattern, "\\1", x))
  resStringName <- lapply(resStringName, unique)
  if(any(sapply(resStringName, length)>1)){
    stop("A single logicalTest must contain only one variable")
  }
  stringPosition <- match(parameters, resStringName)
  if(any(is.na(stringPosition))){
    stop("There is no exact correspondence between the logical tests and the parameter names")
  }
  res <- resStringValue[stringPosition]
  names(res) <- parameters
  return(res)
}
