#' @rdname viewResults
#' @include viewResults.R
#' @encoding UTF-8
#' @keywords MainFunction
#' @export
plotResultsForest <- function(x, parameters, highlight = c("ResultType", "Scenario", "Site"), showReference = TRUE, showSupplementary = FALSE, showPoints = FALSE){
  # Check object class
  if(!inherits(x, "simRestSelect")){
    stop("The x argument must be of class simRestSelect")
  }
  # Check names
  varNames <- colnames(x$selection$results)
  if(!inherits(parameters, "character") || !all(parameters %in% varNames)){
    stop("The parameters argument must be a character vector specifying column names from the results")
  }
  HIGHLIGHT <- c("ResultType", "Scenario", "Site")
  highlight <- match.arg(highlight, HIGHLIGHT)
  varClass <- sapply(x$selection$results[, parameters, drop = FALSE], vectorClass)
  if(any(!varClass %in% c("numeric"))){
    stop("All parameters must be numeric")
  }
  # Extract parameters data
  res <- extractParameters(x, parameters, showSimulation = TRUE, showReference = showReference, showSupplementary = showSupplementary)
  res <- data.table::data.table(res)
  # Reshape data, attribute not preserved
  dataPlot <- data.table::melt(res, id.vars = 1:4, measure.vars = parameters, value.name = "Value", variable.name = "Variable") 
  dataPlot <- data.frame(dataPlot)
  if(highlight == "ResultType"){
    pal <- paletteRestauraR()[c("DarkBlue", "Magenta", "Orange")]
    names(pal) <- c("Simulation", "Reference", "Supplementary")
    # Reorder levels
    dataPlot$ResultType <- factor(dataPlot$ResultType, levels = rev(c("Simulation", "Reference", "Supplementary")))
  }
  if(highlight == "Scenario"){
    scenarioNames <- unique(dataPlot$Scenario)
    scenarioNames <- scenarioNames[!is.na(scenarioNames)]
    blues <- if(length(scenarioNames) == 0) character(0) else if (length(scenarioNames) == 1) paletteRestauraR()[["DarkBlue"]] else scales::pal_hue(h = c(195, 217), c = 100, l = 10)(length(scenarioNames))
    pal <- c(paletteRestauraR()[c("Magenta", "Orange")], blues)
    names(pal) <- c("Reference", "Supplementary", scenarioNames)
    dataPlot$Scenario <- ifelse(is.na(dataPlot$Scenario), dataPlot$ResultType, dataPlot$Scenario)
    dataPlot$Scenario <- factor(dataPlot$Scenario, levels = rev(c(scenarioNames, "Reference", "Supplementary")))
  }
  if(highlight == "Site"){
    simNames <- unique(dataPlot$Site[dataPlot$ResultType == "Simulation"])
    # Set colours
    blues <- if(length(simNames) == 0) character(0) else if (length(simNames) == 1) paletteRestauraR()[["DarkBlue"]] else scales::pal_hue(h = c(195, 217), c = 100, l = 10)(length(simNames))
    pal <- c(paletteRestauraR()[c("Magenta", "Orange")], blues)
    names(pal) <- c("Reference", "Supplementary", simNames)
    # Use only Reference and Supplementary names
    dataPlot$Site <- ifelse(dataPlot$ResultType == "Simulation", dataPlot$Site, dataPlot$ResultType)
    dataPlot$Site <- factor(dataPlot$Site, levels = rev(c(simNames, "Reference", "Supplementary")))
  }
  # p <- ggplot2::ggplot() +
  #   ggplot2::aes(y = .data[["Value"]], x = .data[["Variable"]], fill = .data[[highlight]]) +
  #   ggplot2::geom_boxplot(data = dataPlot, position = ggplot2::position_dodge(width = 0.8, preserve = "single"), alpha = 0.4) +
  #   suppressWarnings(ggplot2::geom_point(data = dataPlot, size = 1.6, mapping = ggplot2::aes(customdata = .data[["Simulation"]], group = .data[[highlight]], colour = .data[[highlight]]), position = ggplot2::position_dodge(width = 0.8))) +
  #   # ggplot2::geom_hline(yintercept =  0) +
  #   ggplot2::scale_fill_manual(values = pal, guide = ggplot2::guide_legend(reverse = TRUE)) +
  #   ggplot2::scale_colour_manual(values = pal, guide = ggplot2::guide_legend(reverse = TRUE)) +
  #   ggplot2::labs(colour = "Legend", fill = "Legend") +
  #   ggplot2::coord_flip() +
  #   themeRestauraR(baseSize = 15)
  if(showPoints){
    boxAlpha <- 0.4
  } else {
    boxAlpha <- 1
  }
  p <- ggplot2::ggplot() +
    ggplot2::aes(y = .data[["Value"]], x = .data[["Variable"]], fill = .data[[highlight]]) +
    ggplot2::geom_boxplot(data = dataPlot, position = ggplot2::position_dodge(width = 0.8, preserve = "single"), alpha = boxAlpha) +
    # ggplot2::geom_hline(yintercept =  0) +
    ggplot2::scale_fill_manual(values = pal, guide = ggplot2::guide_legend(reverse = TRUE)) +
    ggplot2::labs(fill = "Legend") +
    ggplot2::coord_flip() +
    themeRestauraR(baseSize = 15)
  if(showPoints){
    p <- p +
      suppressWarnings(ggplot2::geom_point(data = dataPlot, size = 1.6, mapping = ggplot2::aes(customdata = .data[["Simulation"]], group = .data[[highlight]], colour = .data[[highlight]]), position = ggplot2::position_dodge(width = 0.8))) +
      ggplot2::scale_colour_manual(values = pal, guide = ggplot2::guide_legend(reverse = TRUE)) +
      ggplot2::labs(colour = "Legend")
    # Adding isSelectable attribute
    p <- structure(p, isSelectable = TRUE)  
  }
  # Adding isSelectable attribute
  # p <- structure(p, isSelectable = TRUE)  
  return(p)
}