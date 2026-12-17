#' @rdname viewResults
#' @include viewResults.R
#' @encoding UTF-8
#' @keywords MainFunction
#' @export
plotResultsSpeciesRank <- function(x, highlight = c("ResultType", "Site", "Simulation"), showReference = TRUE, showSupplementary = FALSE){
  # Check object class
  if(!inherits(x, "simRestSelect")){
    stop("The x argument must be of class simRestSelect")
  }
  HIGHLIGHT <- c("ResultType", "Scenario", "Site", "Simulation")
  highlight <- match.arg(highlight, HIGHLIGHT)
  dataPlot <- extractResults(x, type = "simComposition", dbFormat = TRUE)
  dataPlot$Rank <- stats::ave(-dataPlot$Abundance, dataPlot$Site, FUN = rank)
  dataPlot$ResultType <- "Simulation"
  simInfo <- x$selection$info
  infoNames <- colnames(simInfo)
  if(!"Scenario" %in% infoNames){
    simInfo$Scenario <- NA
  }
  if(!"Site" %in% infoNames){
    simInfo$Site <- NA
  }
  # Change names, Site to Simulation
  dataPlot$Simulation <- as.character(dataPlot$Site)
  dataPlot$Site <- NULL
  # Merge
  dataPlot <- merge(x = dataPlot, y = simInfo, by = "Simulation", all.x = TRUE)
  dataPlot <- dataPlot[, c("ResultType", "Scenario", "Simulation", "Site", "Species", "Abundance", "Rank")]
  # "ResultType", "Simulation", "Site"
  if(showReference && !is.null(x$reference)){
    resRef <- extractResults(x, type = "refComposition", dbFormat = TRUE)
    resRef$Rank <- stats::ave(-resRef$Abundance, resRef$Site, FUN = rank)
    resRef$ResultType <- "Reference"
    resRef$Scenario <- NA
    resRef$Simulation <- NA
    resRef <- resRef[, c("ResultType", "Scenario", "Simulation", "Site", "Species", "Abundance", "Rank")]
    dataPlot <- rbind.data.frame(dataPlot, resRef)
  }
  if(showSupplementary && !is.null(x$supplementary)){
    resSupple <- extractResults(x, type = "supComposition", dbFormat = TRUE)
    resSupple$Rank <- stats::ave(-resSupple$Abundance, resSupple$Site, FUN = rank)
    resSupple$ResultType <- "Supplementary"
    resSupple$Scenario <- NA
    resSupple$Simulation <- NA
    resSupple <- resSupple[, c("ResultType", "Scenario", "Simulation", "Site", "Species", "Abundance", "Rank")]
    dataPlot <- rbind.data.frame(dataPlot, resSupple)
  }
  # Define unique names for drawing lines
  dataPlot$lineGroup <- paste0(dataPlot$ResultType, dataPlot$Scenario, dataPlot$Simulation, dataPlot$Site)
  if(highlight == "ResultType"){
    # pal <- c("#1d4b61", "#BD0026", "#C37614")
    pal <- paletteRestauraR()[c("DarkBlue", "Magenta", "Orange")]
    names(pal) <- c("Simulation", "Reference", "Supplementary")
    # Reorder levels
    dataPlot$ResultType <- factor(dataPlot$ResultType, levels = c("Simulation", "Reference", "Supplementary"))
  }
  if(highlight == "Scenario"){
    scenarioNames <- unique(dataPlot$Scenario)
    scenarioNames <- scenarioNames[!is.na(scenarioNames)]
    blues <- if(length(scenarioNames) == 0) character(0) else if (length(scenarioNames) == 1) paletteRestauraR()[["DarkBlue"]] else scales::pal_hue(h = c(195, 217), c = 100, l = 10)(length(scenarioNames))
    pal <- c(paletteRestauraR()[c("Magenta", "Orange")], blues)
    names(pal) <- c("Reference", "Supplementary", scenarioNames)
    dataPlot$Scenario <- ifelse(is.na(dataPlot$Scenario), dataPlot$ResultType, dataPlot$Scenario)
    dataPlot$Scenario <- factor(dataPlot$Scenario, levels = c(scenarioNames, "Reference", "Supplementary"))
  }
  if(highlight == "Site"){
    simNames <- unique(dataPlot$Site[dataPlot$ResultType == "Simulation"])
    refNames <- unique(dataPlot$Site[dataPlot$ResultType == "Reference"])
    suppleNames <- unique(dataPlot$Site[dataPlot$ResultType == "Supplementary"])
    if(any(suppleNames %in% simNames) && showSupplementary){
      stop("The supplementary sites have the same names as the Simulation sites. Highlighting individual sites is not permitted")
    }
    # Set colours
    blues <- if(length(simNames) == 0) character(0) else if (length(simNames) == 1) paletteRestauraR()[["DarkBlue"]] else scales::pal_hue(h = c(195, 217), c = 100, l = 10)(length(simNames))
    reds <- if(length(refNames) == 0) character(0) else if (length(refNames) == 1) paletteRestauraR()[["Magenta"]] else scales::pal_hue(h = c(326, 346), c = 100, l = 10)(length(refNames))
    yellows <- if(length(suppleNames) == 0) character(0) else if (length(suppleNames) == 1) paletteRestauraR()[["Orange"]] else scales::pal_hue(h = c(45, 75), c = 100, l = 60)(length(suppleNames))
    pal <- c(blues, reds, yellows)
    names(pal) <- c(simNames, refNames, suppleNames)
    # Reorder levels
    dataPlot$Site<- factor(dataPlot$Site, levels = c(simNames, refNames, suppleNames))
  }
  if(highlight == "Simulation"){
    simNames <- unique(dataPlot$Simulation)
    simNames <- simNames[!is.na(simNames)]
    blues <- if(length(simNames) == 0) character(0) else if (length(simNames) == 1) paletteRestauraR()[["DarkBlue"]] else scales::pal_hue(h = c(195, 217), c = 100, l = 10)(length(simNames))
    # pal <- c("#BD0026", "#C37614", blues)
    pal <- c(paletteRestauraR()[c("Magenta", "Orange")], blues)
    names(pal) <- c("Reference", "Supplementary", simNames)
    dataPlot$Simulation <- ifelse(is.na(dataPlot$Simulation), dataPlot$ResultType, dataPlot$Simulation)
    dataPlot$Simulation <- factor(dataPlot$Simulation, levels = c(simNames, "Reference", "Supplementary"))
  }
  p <- ggplot2::ggplot() +
    ggplot2::aes(x = .data[["Rank"]], y = .data[["Abundance"]], col = .data[[highlight]]) +
    suppressWarnings(ggplot2::geom_point(data = dataPlot, size = 1.6, mapping = ggplot2::aes(customdata = .data[["Species"]]))) +
    suppressWarnings(ggplot2::geom_line(data = dataPlot, mapping = ggplot2::aes(group = .data[["lineGroup"]]), linewidth	= 0.6)) +
    ggplot2::scale_color_manual(values = pal) +
    ggplot2::labs(colour = "Legend") +
    themeRestauraR(baseSize = 15)
  return(p)
}