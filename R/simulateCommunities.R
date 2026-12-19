#' @title Simulate ecological communities for restoration planning
#' @description Generates simulated communities for ecological restoration using trait-based approaches with multiple ecological constraints.
#' @details 
#' \strong{Overview}
#' 
#' The framework generates communities with distinct species compositions drawn from a species pool. The algorithm takes as input a data set with trait information for the species in the regional pool, that is, a list of species from which trait data are available that could be used to restore a particular ecosystem. Using species from the regional pool, the algorithm produces a set of N-simulated communities with species richness that ranges within a user-defined interval. 
#' 
#' \strong{Workflow}
#' 
#' The basic workflow includes:
#' \itemize{
#'   \item Set simulation input parameters and do the simulation (\code{simulateCommunities});
#'   \item Compute and standardise parameters in each simulated community (\code{computeParameters}, \code{standardiseParameters});
#'   \item Calculate multiple restoration targets (\code{computeMultifunctionality});
#'   \item Selections of simulated communities (\code{selectCommunities});
#'   \item Views, extract and save the results (\code{viewResults}, \code{explorePlot}, \code{extractResults}).
#' }
#' 
#' Note that \code{simulateCommunities} returns communities without calculated functional parameters. Use \code{computeParameters} to calculate CWM, Rao's, etc., before selection.
#' 
#' \strong{Traits and additional species information}
#' 
#' Each species in the pool can be described by functional traits that represent the ecological functions of communities, ecosystem services, or desirable characteristics for novel or restored communities. Those species can be classified into species that are available on the market and those that are not. Furthermore, the cost per individual, observed frequencies occurring in reference sites, and any additional information can be used to select species composition.
#' 
#' \strong{Simulations}
#' 
#' The species assemblages are generated in the \code{simulateCommunities} function. The species richness within simulated communities varies within a range defined by the user. Thus, it could be specified using the observed range in reference communities or desired restoration targets. 
#' 
#' The sampling of species can be performed completely at random or select species based on functional traits or a desired trait profile. If the `maxDiver` argument is specified, species selections optimise the functional diversity of a specific set of traits. Simultaneously, the `constCWM` argument can constrain the community-weighted mean trait values across the full range of each trait enabling local maximization of functional diversity within the specified community-weighted mean constraints. 
#' 
#' To obtain a high number of restoration solutions, all runs of the \code{simulateCommunities} function return a set of simulated communities with random species distribution, and composition based on rules set with `maxDiver` and `constCWM` arguments. Furthermore, if the species available is informed in the `sppAvailable` argument, the sample of species compositions is performed also with only available species on the market. Thus, the function returns a wide range of variability in composition to posterior selection, including compositions with available and not available species in the market.
#' 
#' Local species abundances or proportions can be simulated using two main strategies, depending on the chosen method. For `method = "proportions"`, a log‑normal is drawn (with mean equal to zero and standard deviation equal to 1 on the log scale) and then scaled to sum to 1. For `method = "individuals"`, a log‑normal distribution is drawn and then used to define the multinomial probabilities for allocating individuals among species. The implementation follows a simplified version of the abundance simulation approach used in the `mobsim` package. Thus, the log-normal distribution is used, with the expected abundance defined by the mean number of individuals per species. The log-normal distribution is parameterised by the coefficient of variation (CV). Therefore, the given coefficient of variation argument defines the spread of species abundance, which is negatively correlated to the evenness of species distribution. Alternatively, when the `prob` argument is given, the probabilities of drawing individuals for each species are specified directly in the multinomial sampling. 
#' 
#' When using the coefficient of variation option, the probabilities are calculated as:
#' \deqn{\bar{\text{x}} = \frac{\text{N}_\text{Ind}}{\text{N}_\text{Spp}}}
#' \deqn{\text{sd} = \bar{\text{x}} \times \text{cvAbund}}
#' \deqn{\sigma = \sqrt{\log\left(\frac{\text{sd}^2}{\bar{\text{x}}^2} + 1\right)}}
#' \deqn{\mu = \log(\bar{\text{x}}) - \frac{\sigma^2}{2}}
#'
#' Furthermore, if the `cooccur` argument is supplied, the co‑occurrence matrix is used to constrain species co‑occurrence in the sampling process. Finally, when the `sppGroup` argument is given, richness and/or abundances can be split among species groups according to specifications in the `probGroupRich` and `probGroupAbund` arguments. When using a co‑occurrence matrix or splitting richness among groups, the actual species richness in a simulated community may fall below the specified range if the co‑occurrence probabilities are too restrictive or if some groups have too few species.
#'
#' As a post-processing step, if `minAbund` is supplied, the abundances are recursively adjusted by removing individuals or proportions from species above the threshold. The readjustment may reduce total abundance to the minimum if the minimum is too high relative to the total.
#' 
#' The framework returns a community matrix indicating the composition of individuals that need to be added for each species. If no established communities are informed, the simulated communities are set as empty communities (sites to restore start with no species, and all species must be planted for restoration). Alternatively, if established communities are set, the new species and individuals are introduced into the established communities (sites to restore can start with pre-existing species). Thus, it is possible to increase the number of ecosystem functions in ongoing restoration sites and follow an approach of adaptive management.
#' 
#' \strong{Communities parameters}
#' 
#' After the initial step of species composition simulation, several functional parameters can be calculated for each community. In the restauraR package, this step is mandatory, given that those parameters are used to select a subset of simulated communities that fit the restoration target. Parameters such as species richness, Functional Diversity (FD), Community Weighted Means (CWM), the average functional dissimilarity between each simulated community, and restoration cost can be calculated. In general, those function parameters are used as a proxy for ecosystem functions relevant to the restoration under evaluation. The functions \code{computeParameters} and \code{computeMultifunctionality} can be used in this step. 
#' 
#' The function \code{computeParameters} is mandatory and computes basic parameters: richness, Community Weighted Mean, Community Weighted Variance, Rao’s Quadratic Entropy and functional dissimilarity. The user must define which traits will be used to calculate each metric. Additionally, if species cost per individual and planting density information are provided, restoration costs are estimated. When the availability of species is specified, the function counts species unavailable in each community. Furthermore, it is optional to compute functional dissimilarity between selected communities and reference sites. Functional dissimilarity is a pair-wise metric between each selected community and each reference site. If you have more than one reference site, functional dissimilarity will be the average dissimilarity between each selected community and the reference sites. Functional dissimilarity is calculated with the function discomQE from the package adiv using the default formula “QE”, corresponding to Rao's dissimilarity between communities. 
#' 
#' The function \code{standardiseParameters} allows the standardisation of the calculated parameters. Three methods are available: "max", which divides the values by the marginal maximum, "standardise", which scales the calculated parameters to zero mean and unit variance and "threshold", which scales the parameters using as the mean the threshold value. For example, the "max" method is useful to scale dissimilarity results by scaling the values in ranges from 0 (no dissimilarity) to 1 (maximum dissimilarity).
#' 
#' The function \code{computeMultifunctionality} is optional and computes the matrix of multifunctionality and alpha multifunctionality. See the multifunctionality topic below.
#' 
#' \strong{Select communities}
#' 
#' The selections of simulated communities are performed using the function \code{selectCommunities}. Selections are based on simple logical tests based on thresholds. The user must define parameter thresholds that indicate the level of functional composition above (or below) which the function is considered to be restored in each site. The thresholds can be set for one or more calculated parameters in the previous step. This is an essential step that must be based on previous studies that indicate the relationship between species traits and ecosystem functions related to the desired restoration targets. Knowledge of the regional species pool, species availability and reference sites are important to find solutions that adequately optimise restoration goals.
#' 
#' The logical tests are specified using a vector of character class. Each test uses the parameter name, a logical operator and the value threshold. All basic logical tests can be used, setting the default operators: <, <=, >, >=, == and !=.  Each test must be in double or single quote signs. The selection of character type can be performed using different quotation marks than those used to define the entire test (e.g., single quote inside the double quote).
#' 
#' Two selection options can be used, individually or interchangeably: filter selection and priority selection. In the filter selection, all simulations that satisfy all the provided test conditions are returned. In this case, all parameters evaluated must be true for a community to be selected. Multiple selection steps can be performed sequentially, using more restrictive criteria (although the practical results will be the same when applied in a single step with the most restrictive criterion). In the priority selection, the tests are evaluated hierarchically following an order until a single simulation is selected. When all simulations fail in the first test, the function tries the next test. In the end, the function samples only one simulation from among those that passed all the tests. In this case, an additional argument defines if the selection is performed inside a specific group. This allows, for example, the selection of one simulation for each site that will be restored. Furthermore, the priority selection supports two special keywords: MIN to select the minimal value for a specified parameter, and MAX to select the maximum value.
#' 
#' \strong{The reference sites}
#' 
#' Reference sites can be included in the \code{computeParameters} step. Thus, all calculated parameters are also calculated for reference sites and can be used in posterior analysis or as an auxiliary to the selection procedure by identifying the natural range and values of these parameters in the reference ecosystem. 
#' 
#' The restauraR package also allows the inclusion of supplementary sites to calculate the same set of functional parameters. These supplementary sites are only used to compare proposals, for example, to evaluate the parameters in naturally regenerated species sites.
#' 
#' \strong{The outputs}
#' 
#' The main outputs are a community matrix with species relative or raw abundances and a data frame with the functional parameters calculated for each community. These outputs allow the user to investigate the relationship among these parameters, select communities that meet the restoration goals, and identify functionally important species that are not available on the market. 
#' 
#' \strong{Multifunctionality}
#' 
#' Restoration projects can target restoring multiple ecosystem services, called multifunctionality. Thus, different restoration objectives should be assigned to distinct sites within a restoration landscape. However, when dealing with multiple functions, trade-offs are likely to arise, whereby the pursuit of one function may prevent the achievement of another. In the restauraR package, the matrix of multifunctionality can be calculated using simple logical tests on each available functional parameter. Thus, the multifunctionality of each restoration site is defined as the number of functions above (or below) a given threshold. The alpha multifunctionality index is defined as the number of individual tests that are true (i.e., the count of restored functions) for a given community.
#' 
#' The selection of simulated species composition can be performed using the alpha multifunctionality index to maximise multifunctionality across restored sites. The alpha multifunctionality index also allows the selection of a simulated community when no solution satisfies all initial criteria, thus allowing users to select a less restricted solution.
#' 
#' High values of the alpha multifunctionality index can be a preferred criterion for selection, meaning that, for each restoration site, the selection is performed in order to return a solution with the highest number of ecosystem functions recovered. 
#' 
#' \strong{Visualisation}
#' 
#' The results visualisation functions are auxiliary to checking parameters in reference sites, analysing the distribution of functional parameters in simulated communities and showing final solutions of selected species composition. 
#' 
#' The function \code{viewResults} allows the visualisation of basic results, including histograms and ridge plots for parameter distributions, scatter plots for trade-off analyses, parallel coordinates and forest plots for multi-parameter visualisation, rank-abundance plots, convex hulls to visualise the functional trait space,  before-and-after restoration target plots, and UpSet plots for multifunctionality results.
#' 
#' Reference and supplementary sites can be highlighted as distinct points in the scatter plots or as rug lines along the x-axis in the other plots.
#' 
#' The function \code{explorePlot} allows exploring the plots interactively.
#'  
#' \strong{Merge functions}
#' 
#' The restauraR package includes functions to merge result sets from different operations. 
#' 
#' The function \code{mergeSimulations} concatenates simulated communities generated under different scenarios. For example, some restoration sites can be generated from empty communities, while in another scenario, the species composition can be generated based on established communities. Thus, both scenarios can be concatenated for subsequent steps, such as parameter calculations. 
#' 
#' The function \code{mergeSelections} concatenates different selection procedures. For example, if restoration sites have diverse desired restoration targets, the selection can be performed in distinct steps and then concatenated.
#' 
#' \strong{Multi-site approach}
#' 
#' Selecting communities based solely on the local community may not be optimal for restoration planning across a landscape. The \code{optimiseSelection} function optimises the selection of simulated communities based on ecological indices calculated across multiple sites. The function generates all unique combinations of one simulated community per restoration site and calculates multi-site indices for each combination. Then, the selection of the simulated solutions can be performed on these multisite indices. 
#'
#' Two sets of indices are available: those derived from the multifunctionality matrix and those derived from species composition. The indices derived from the multifunctionality matrix include the landscape multifunctionality index, which represents the overall restoration success across the entire landscape; the beta multifunctionality index, which is calculated as Rao's quadratic entropy on the multifunctionality matrix, quantifying functional diversity among sites; and the average number of restored functions per site. The indices derived from species composition are calculated as Rao's quadratic entropy, either with or without considering species dissimilarities, and include total diversity across all samples, average Alpha and Beta diversity among-community diversity, and Fst, which can be interpreted as local species identity excess. These species composition indices are calculated using a modified version of the raoD function from the picante package.
#' 
#' @encoding UTF-8
#' @importFrom data.table rbindlist as.data.table
#' @importFrom utils txtProgressBar
#' @aliases mergeSimulations print.simRest
#' @param traits Data frame or matrix with species traits. Traits as columns and species as rows.
#' @param restComp Matrix with species composition for restoration sites. NAs not accepted.
#' @param restInfo Data frame or matrix with complementary site-specific information for restoration sites.
#' @param sppAvailable Character vector specifying the trait name that indicates the availability of species in traits data (binary: 1 = available, 0 = unavailable).
#' @param sppUndesired Character vector specifying the trait name that indicates undesired species in traits data (binary: 1 = undesired, 0 = desired).
#' @param iterations Number of iterations (communities) to generate.
#' @param richness Numeric vector specifying the richness range in each community, or a character vector specifying the restInfo columns that indicate the richness range within site-specific restoration targets.
#' @param maxDiver Character vector specifying trait names to functional diversity optimisation (Rao Quadratic Entropy), or distance matrix (object of class "dist").
#' @param constCWM Character vector specifying trait names to constrain Community Weighted Mean (CWM) while maximising functional diversity. Constraints are driven across the range of each trait.
#' @param prob Character vector specifying the trait name that indicates the probabilities to draw individuals in each species. Used only in the method "individuals".
#' @param phi Numeric parameter bounded between 0 and 1 that weights the relative importance of either quadratic entropy or entropy.
#' @param nInd Numeric vector with the number of individuals to draw, or a character vector specifying the restInfo column that indicates the number of individuals to draw within site-specific restoration targets. Used only in the method "individuals".
#' @param cvAbund Coefficient of variation (cv) of the relative abundances in the species pool. Used only in the method "individuals".
#' @param prefix Character prefix for naming simulation outputs.
#' @param method Method to obtain the samples, "proportions" or "individuals" (Default method = "proportions").
#' @param cooccur Matrix with co-occurrence probabilities between species to constrain ecological assembly patterns.
#' @param restRemoval Matrix with species proportion to remove in restoration sites.
#' @param minAbund Minimal abundance or proportion threshold to maintain for each species in simulated communities. 
#' @param sppGroup Character vector specifying the trait name that indicates the group to which the species belongs.
#' @param probGroupRich Numeric vector of probabilities to draw species richness in each species group.
#' @param probGroupAbund Numeric vector of probabilities to draw individuals or relative abundances in each species group.
#' @param progressbar Logical argument to specify if display a progress bar on the R console (Default progressbar = FALSE).
#' @param ... Objects of class "simRest" to be concatenated. Additional arguments for respective methods.
#' @param x Object of class "simRest" to print.
#' @param object Object of class "simRest" to summarise.
#' @returns A list (class "simRest") with the elements:
#' \item{call}{The arguments used.}
#' \item{simulation$composition}{A matrix with species composition for simulated communities.}
#' \item{simulation$info}{A data frame with complementary information for restoration sites.}
#' \item{simulation$baseline}{A matrix with baseline species composition for simulated communities (contains all zeros when restComp is not provided.)}
#' \item{simulation$removal}{A matrix with species removed for simulated communities (contains all zeros when restComp is not provided.)}
#' \item{reference$composition}{A matrix with species composition for reference sites}
#' \item{supplementary$composition}{A matrix with species composition for supplementary sites.}
#' @author See \code{\link{restauraR-package}}.
#' @seealso \code{\link{checkReference}}, \code{\link{computeParameters}}, \code{\link{selectCommunities}}, 
#' \code{\link{extractResults}}, \code{\link{viewResults}}, \code{\link{optimiseSelection}}
#' @references 
#' Coutinho, A. G., Carlucci, M. B., & Cianciaruso, M. V. (2023). A framework to apply trait-based ecological 
#' restoration at large scales. Journal of Applied Ecology, 60, 1562–1571. https://doi.org/10.1111/1365-2664.14439
#' 
#' Coutinho, A. G., Nunes, A., Branquinho, C., Debastiani, V. J., Carlucci, M. B., & Cianciaruso, M. V. (2026). Boosting 
#' multifunctionality through adaptive trait-based species addition in ongoing restoration projects. 
#' Ecological Applications, 36, e70197. https://doi.org/10.1002/eap.70197
#' @keywords MainFunction
#' @examples
#' data("cerrado")
#' head(cerrado$traits)
#' # Restoration new sites
#' scenarioA <- simulateCommunities(traits = cerrado$traits,
#'                          sppAvailable = "Available",
#'                          maxDiver = c("SLA", "Height", "Seed"),
#'                          constCWM = "BT",
#'                          richness = c(10, 15),
#'                          iterations = 100)
#' scenarioA
#' # Restoration existing sites
#' scenarioB <- simulateCommunities(traits = cerrado$traits, 
#'                                  restComp = cerrado$restoration, 
#'                                  sppAvailable = "Available", 
#'                                  maxDiver = c("SLA", "Height", "Seed"), 
#'                                  constCWM = "BT",
#'                                  richness = c(10, 15), 
#'                                  iterations = 100)
#' scenarioB
#' # Merge all scenarios
#' allScenarios <- mergeSimulations(scenarioA, scenarioB)
#' allScenarios
#' @export
simulateCommunities <- function(traits, restComp = NULL, restInfo = NULL, sppAvailable = NULL, sppUndesired = NULL, iterations = 1000, richness, maxDiver = NULL, constCWM = NULL, prob = NULL, phi = 1, nInd = NULL, cvAbund = 1, prefix = NULL, method = "proportions", cooccur = NULL, restRemoval = NULL, minAbund = NULL, sppGroup = NULL, probGroupRich = NULL, probGroupAbund = NULL, progressbar = FALSE){
  RES <- list(call = match.call())
  # Check method
  METHOD <- c("proportions", "individuals")
  methodTest <- pmatch(method, METHOD)
  if (length(methodTest) > 1) {
    stop("Only one method can be specified")
  }
  if (is.na(methodTest)) {
    stop("Invalid method. Choose either proportions or individuals")
  }
  if (methodTest == 2 && is.null(nInd)){
    stop("For the individuals method, the nInd argument is mandatory")
  }
  if(iterations<4){
    stop("The iterations argument must be at least 4")
  }
  if(!is.null(minAbund)){
    if(length(minAbund)>1 | !is.numeric(minAbund)){
      stop("The minAbund argument must be a scalar")
    }
    if(methodTest == 1 && ((minAbund<0) || minAbund>1)){ # Method individuals
      stop("For the proportions method, the minAbund argument must be NULL or a proportion value (between 0 and 1)")
    }
    if(methodTest == 2 && !(minAbund%%1 == 0)){ # Method individuals
      stop("For the individuals method, the minAbund argument must be NULL or a positive integer")
    }  
  }
  # Check data
  checkRestauraRData(traits = traits, 
                    restComp = restComp, 
                    restInfo = restInfo,
                    reference = NULL, 
                    supplementary = NULL,
                    sppDist = maxDiver,
                    cooccur = cooccur,
                    restRemoval = restRemoval,
                    asList = FALSE)
  # Traits names to check the arguments
  traitsNames <- colnames(traits)
  if(!is.null(sppAvailable)){
    if(!inherits(sppAvailable, "character") || !all(sppAvailable %in% traitsNames) || length(sppAvailable)>1){
      stop("The sppAvailable argument must be a character vector specifying a single column name from the traits data frame")
    }
    # Check if binary
    if(!all(traits[,sppAvailable] %in% c(0, 1))){
      stop("The sppAvailable column must contain only binary or logical values (1 = available, 0 = unavailable)")
    }
  }
  if(!is.null(sppUndesired)){
    if(!inherits(sppUndesired, "character") || !all(sppUndesired %in% traitsNames) || length(sppUndesired)>1){
      stop("The sppUndesired argument must be a character vector specifying a single column name from the traits data frame")
    }
    # Check if binary
    if(!all(traits[,sppUndesired] %in% c(0, 1))){
      stop("The sppUndesired column must contain only binary or logical values (1 = undesired, 0 = desired)")
    }
  }
  if(!is.null(sppGroup)){
    if(!inherits(sppGroup, "character") || !all(sppGroup %in% traitsNames) || length(sppGroup)>1){
      stop("The sppGroup argument must be a character vector specifying a single column name from the traits data frame")
    }
  }
  if(!is.null(prob)){
    if(!inherits(prob, "character") || !all(prob %in% traitsNames) || length(prob)>1){
      stop("The prob argument must be a character vector specifying a single column name from the traits data frame")
    }
    # Check if numeric and positive
    if(!is.numeric(traits[,prob]) || !all(traits[,prob]>=0)){
      stop("The prob column must contain only positive values")
    }
  }
  if(!is.null(constCWM)){
    if(!inherits(constCWM, "character") || !all(constCWM %in% traitsNames)){
      stop("The constCWM argument must be a character vector specifying one or more column names from the traits data frame")
    }
  }
  if(length(phi)>1 || !is.numeric(phi)){
    stop("The phi argument must be a scalar")
  }
  if(phi<0 || phi>1){
    stop("The phi argument must be between 0 and 1")
  }
  # Check cvAbund only in the individuals method
  if (methodTest == 2){
    if(length(cvAbund)>1 || !is.numeric(cvAbund)){
      stop("The cvAbund argument must be a scalar")
    }
    if(cvAbund<=0){
      stop("The cvAbund argument must be a positive number")
    }  
  }
  if(!is.null(cooccur)){
    # Organize co-occurrence matrix 
    matchNames <- match(rownames(traits), rownames(cooccur))
    cooccur <- cooccur[matchNames, matchNames, drop = FALSE]
    cooccur <- as.matrix(cooccur)
    # Set diagonal to zero
    diag(cooccur) <- 0
    # Check if any negative value
    if(min(cooccur)<0){
      stop("Co-occurrence matrix contains negative values")
    }
  }
  # Check if restComp and restInfo are compatible
  if(!is.null(restComp) && !is.null(restInfo)){
    if(nrow(restComp) != nrow(restInfo)){
      stop("The restInfo argument must have the same number of rows as restComp argument when both are provided")  
    }
  }
  # Create restComp if information is only available in the restInfo
  if(is.null(restComp) && !is.null(restInfo)){
    restComp <- matrix(0, nrow = nrow(restInfo), ncol = nrow(traits))
    rownames(restComp) <- rownames(restInfo)
    colnames(restComp) <- rownames(traits)
  }
  if(!is.null(restRemoval)){
    # Set NA to zero
    restRemoval[is.na(restRemoval)] <- 0
    # Check range values
    if(min(restRemoval)<0 || max(restRemoval)>1){
      stop("The restRemoval matrix must contain proportion values to remove (between 0 and 1)")
    }
    # restComp is previously checked
    # Columns rearrangement
    restRemoval <- rearrangementMatrix(template = restComp, restRemoval, fillNA = TRUE)
    # Rows rearrangement
    restRemoval <- t(rearrangementMatrix(template = t(restComp), t(restRemoval), fillNA = TRUE))
    # Calculate proportions to remove
    restRemoval <- restComp*restRemoval
    if(methodTest == 2){
      restRemoval <- round(restRemoval)
    }
    # Effectively remove
    restComp <- restComp-restRemoval
    # If "proportions" method (re)calculate species proportions
    if(methodTest == 1){
      restComp <- sweep(restComp, MARGIN = 1, rowSums(restComp), FUN = "/")
    }
  }
  # Get the number of total simulations
  nTotal <- iterations
  nCurrent <- 0
  if(!is.null(restComp)){
    nTotal <- iterations*nrow(restComp)
  }
  # Create text progress bar
  if(progressbar){
    progBar <- utils::txtProgressBar(style = 3)  
  } else{
    progBar <- NULL
  }
  # Basic parameters without information of restoration sites
  if(is.null(restComp)){
    # Transform the richness argument in range vector
    if(is.numeric(richness)){
      richness <- range(richness, na.rm = TRUE)
      if(!all(richness%%1 == 0)){
        stop("The richness argument must be a vector of integers")
      }
    } else{
      stop("The richness argument must be a vector of integers")
    }
    # Transform the nInd argument in range vector
    if(!is.null(nInd)){
      if(is.numeric(nInd)){
        nInd <- range(nInd, na.rm = TRUE)
        if(!all(nInd%%1 == 0)){
          stop("The nInd argument must be a vector of integers")
        }
      } else{
        stop("The nInd argument must be a vector of integers")
      }
    }
    # Generate species composition
    propMatrix <- generateCommunityMatrices(traits = traits, sppAvailable = sppAvailable, sppUndesired = sppUndesired, iterations = iterations, 
                             richness = richness, maxDiver = maxDiver, constCWM = constCWM, phi = phi, 
                             nInd = nInd, cvAbund = cvAbund, prob = prob, method = method,
                             cooccur = cooccur, minAbund = minAbund,
                             sppGroup = sppGroup, probGroupRich = probGroupRich, probGroupAbund = probGroupAbund,
                             progressbar = progBar, nTotal = nTotal, nCurrent = nCurrent)
    # Organize restInfo informations
    if(!is.null(prefix)){
      restInfo <- data.frame(Simulation = paste0(prefix, "_", rownames(propMatrix)))
    } else{
      restInfo <- data.frame(Simulation = rownames(propMatrix))
    }
    propMatrixTable <- propMatrix
    # Baseline composition (all zero)
    restCompBaseline <- propMatrix
    restCompBaseline[] <- 0
    # Removal composition (all zero)
    restCompRemoval <- propMatrix
    restCompRemoval[] <- 0
  } else {
    # Include species composition in restoration sites
    if(methodTest == 1){
      # Check if the sum of the rows is all 0 or 1
      rowSumsTemp <- rowSums(restComp)
      rowCheckAllZero <- rowSumsTemp == 0
      if(!all(rowCheckAllZero)){
        rowCheck <- isTRUE(all.equal(rowSumsTemp[rowSumsTemp!=0], rep(1, length(rowSumsTemp[rowSumsTemp!=0])), check.attributes = FALSE, check.class = FALSE))  
      } else{
        rowCheck <- TRUE
      }
      if(!rowCheck){
        stop("Species proportions in the restComp matrix must sum to 1 or 0 for each site")
      }
    } else{
      if(!all(restComp%%1==0)){
        stop("The restComp matrix must contain only integers when using the 'individuals' method")
      }
    }
    # Transform the richness argument in a list with range vector
    if(is.numeric(richness)){
      richness <- range(richness, na.rm = TRUE)
      if(!all(richness%%1 == 0)){
        stop("The richness argument must be a vector of integers")
      }
      parRichList <- lapply(1:nrow(restComp), function(i) richness)
    } else{
      if(!is.null(restInfo)){
        restInfoNames <- colnames(restInfo)
        if(!inherits(richness, "character") || !all(richness %in% restInfoNames)){
          stop("The richness argument must specify one or more valid column names from the restInfo data frame")
        } else{
          richnessDF <- restInfo[, richness, drop = FALSE] 
          if(!all(richnessDF%%1 == 0) || any(is.na(richnessDF)) || any(richnessDF<=0)){
            stop("The columns specified by the richness argument in restInfo data frame must contain only integer values")
          }
          parRichList <- apply(richnessDF, MARGIN = 1, range, na.rm = TRUE, simplify = FALSE)
        }
      } else{
        stop("The richness argument must be either a vector of integers or one or more valid column names from restInfo data frame representing richness values for each restoration site")
      }
    }
    # Transform the nInd argument in a list with range vector
    if(!is.null(nInd)){
      if(is.numeric(nInd)){
        nInd <- c(min(nInd, na.rm = TRUE), max(nInd, na.rm = TRUE))
        if(!all(nInd%%1 == 0)){
          stop("The nInd argument must be a vector of integers")
        }
        parIndList <- lapply(1:nrow(restComp), function(i) nInd)
      } else{
        if(!is.null(restInfo)){
          restInfoNames <- colnames(restInfo)
          if(!inherits(nInd, "character") || !all(nInd %in% restInfoNames)){
            stop("The nInd argument must specify one or more valid column names from the restInfo data frame")
          } else{
            nIndDF <- restInfo[, nInd, drop = FALSE]
            if(!all(nIndDF%%1 == 0) || any(is.na(nIndDF)) || any(nIndDF<=0)){
              stop("The columns specified by the nInd argument in restInfo data frame must contain only integer values")
            }
            parIndList <- apply(nIndDF, MARGIN = 1, range, na.rm = TRUE, simplify = FALSE)
          }
        } else{
          stop("The nInd argument must be either a vector of integers or one or more valid column names from restInfo data frame representing the number of individuals for each restoration site")
        } 
      }
    } else{
      parIndList <- NULL
    }
    propMatrixList <- vector("list", length = nrow(restComp))
    for(i in 1:nrow(restComp)){
      propMatrixList[[i]] <- generateCommunityMatrices(traits = traits, sppAvailable = sppAvailable, sppUndesired = sppUndesired, iterations = iterations, 
                                        richness = parRichList[[i]], maxDiver = maxDiver, constCWM = constCWM, phi = phi, 
                                        nInd = parIndList[[i]], cvAbund = cvAbund, prob = prob, method = method, 
                                        cooccur = cooccur, minAbund = minAbund,
                                        sppGroup = sppGroup, probGroupRich = probGroupRich, probGroupAbund = probGroupAbund,
                                        progressbar = progBar, nTotal = nTotal, nCurrent = nCurrent)
      # Update current simulation
      nCurrent <- iterations*i
    }
    rowNamePropMatrix <- rownames(propMatrixList[[1]])
    rowNameRest <- rownames(restComp)
    template0 <- makeMatrixTemplate(propMatrixList[[1]], restComp)
    for(i in 1:nrow(restComp)){
      propMatrixList[[i]] <- rearrangementMatrix(template = template0, propMatrixList[[i]], fillNA = TRUE)  
    }
    restComp <- rearrangementMatrix(template = template0, restComp, fillNA = TRUE)
    # Sum simulated species composition with species composition in the restoration sites
    propMatrixList <- lapply(1:nrow(restComp), function(i) sweep(propMatrixList[[i]], MARGIN = 2, STATS = restComp[i, ], FUN = "+"))
    propMatrixTable <- do.call(rbind, propMatrixList)
    # Baseline composition
    restCompBaseline <- restComp[rep(seq_len(nrow(restComp)), each = length(rowNamePropMatrix)),, drop = FALSE]
    # Removal composition
    if(!is.null(restRemoval)){
      restCompRemoval <- restRemoval[rep(seq_len(nrow(restRemoval)), each = length(rowNamePropMatrix)),, drop = FALSE]
    } else{
      restCompRemoval <- restCompBaseline
      restCompRemoval[] <- 0
    }
    # If "proportions" method (re)calculate species proportions
    if(methodTest == 1){
      propMatrixTable <- sweep(propMatrixTable, MARGIN = 1, rowSums(propMatrixTable), FUN = "/")
    }
    rownames(propMatrixTable) <- as.vector(t(outer(paste0(rowNameRest, "_"), rowNamePropMatrix, FUN = paste0)))
    restName <- rep(rowNameRest, each = length(rowNamePropMatrix))
    # Organize restInfo informations
    if(!is.null(restInfo)){
      restInfo <- restInfo[rep(seq_len(nrow(restInfo)), each = length(rowNamePropMatrix)),, drop = FALSE]
      if(!is.null(prefix)){
        restInfo <- data.frame(Simulation = paste0(prefix, "_", rownames(propMatrixTable)), Site = restName, restInfo)
      } else{
        restInfo <- data.frame(Simulation = rownames(propMatrixTable), Site = restName, restInfo)
      }
    } else{
      if(!is.null(prefix)){
        restInfo <- data.frame(Simulation = paste0(prefix, "_", rownames(propMatrixTable)), Site = restName)
      } else{
        restInfo <- data.frame(Simulation = rownames(propMatrixTable), Site = restName)
      }
    }
  }
  # Organize restInfo informations and set row names
  if(!is.null(prefix)){
    restInfo <- data.frame(Scenario = prefix, restInfo)
    rownames(propMatrixTable) <- paste0(prefix, "_", rownames(propMatrixTable))
  } else{
    restInfo <- data.frame(Scenario = NA, restInfo)
  }
  rownames(restInfo) <- NULL
  rownames(restCompBaseline) <- rownames(propMatrixTable)
  rownames(restCompRemoval) <- rownames(propMatrixTable)
  # Organize the results
  RES$simulation$composition <- propMatrixTable
  RES$simulation$info <- restInfo
  RES$simulation$baseline <- restCompBaseline
  RES$simulation$removal <- restCompRemoval
  # Close text progress bar 
  if(progressbar){
    close(progBar)
  }
  class(RES) <- "simRest"
  return(RES)
}