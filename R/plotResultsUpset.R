#' @rdname viewResults
#' @include viewResults.R
#' @encoding UTF-8
#' @keywords MainFunction
#' @export
plotResultsUpset <- function(x, typeMultifunctionality = c("simulation", "reference", "supplementary", "simulationPlusReference"), orderBy = c("degree", "frequency"), nIntersections = NULL){
  # Check object class
  if(!c(inherits(x, "simRest") || inherits(x, "simRestSelect"))){
    stop("The x argument must be of class simRest or simRestSelect")
  }
  typeORDER <- c("degree", "frequency")
  typeOrder <- match.arg(orderBy, typeORDER)
  # scale_x_upset
  # if(typeOrder == "degree"){
  #   typeReverse <- TRUE
  # } else {
  #   # Change name to "freq"
  #   typeOrder <- "freq"
  #   typeReverse <- FALSE
  # }
  typeMULTI <- c("simulation", "reference", "supplementary", "simulationPlusReference")
  typeMultifunctionality <- match.arg(typeMultifunctionality, typeMULTI)
  if(typeMultifunctionality %in% c("simulation", "simulationPlusReference")){
    pal <- paletteRestauraR()[["DarkBlue"]]
    if(inherits(x, "simRest")){
      resMulti <- x$simulation$multifunctionality[, -1, drop =  FALSE]
    } else{
      resMulti <- x$selection$multifunctionality[, -1, drop =  FALSE]
    }
    if(typeMultifunctionality == "simulationPlusReference"){
      resMultiRef <- x$reference$multifunctionality[, -1, drop =  FALSE]
    }
  }
  if(typeMultifunctionality == "reference"){
    pal <- paletteRestauraR()[["Magenta"]]
    resMulti <- x$reference$multifunctionality[, -1, drop =  FALSE]
  }
  if(typeMultifunctionality == "supplementary"){
    pal <- paletteRestauraR()[["Orange"]]
    resMulti <- x$supplementary$multifunctionality[, -1, drop =  FALSE]
  }
  if(is.null(resMulti)){
    stop("The x argument must contain multifunctionality results")
  }
  # First column previously removed (Simulation or site)
  groupsMulti <- colnames(resMulti)
  if(typeMultifunctionality == "simulationPlusReference" && !is.null(resMultiRef)){
    # resMultiRef <- x$reference$multifunctionality[, -1, drop =  FALSE]
    template0 <- makeMatrixTemplate(resMulti, resMultiRef)
    resMulti <- rearrangementMatrix(template = template0, resMulti, fillNA = FALSE)
    resMultiRef <- rearrangementMatrix(template = template0, resMultiRef, fillNA = FALSE)
    resMulti <- rbind.data.frame(resMulti, resMultiRef)
  }
  if(nrow(resMulti)>0){
    # Organize dataPlot
    dataPlot <- data.frame(ID = seq_len(nrow(resMulti)))
    dataPlot$Sets <- sapply(dataPlot$ID, function(i) paste0(colnames(resMulti)[resMulti[i, ] == 1], character(1), collapse = ";"))
    dataPlot$Sets[rowSums(resMulti)==0] <- "Empty"
    # Calc frequency
    freq <- table(dataPlot$Sets)
    # Calc degree
    degree <- tapply(rowSums(resMulti),  dataPlot$Sets, unique)
    if(typeOrder == "degree"){
      # By degree and then by frequency
      allLevels <-  names(freq)[order(-degree, -freq)]
    } else {
      # By frequency only
      allLevels <- names(freq)[order(-freq)] 
    }
    # Intersection limit
    if (!is.null(nIntersections) && nIntersections < length(allLevels)) {
      allLevels <- allLevels[seq_len(nIntersections)]
      # Filter data
      dataPlot <- dataPlot[dataPlot$Sets %in% allLevels, , drop = FALSE]
    }
    # Transform as factor to order ib the plot
    dataPlot$Sets <- factor(dataPlot$Sets, levels = allLevels)
    p <- ggplot2::ggplot() +
      ggplot2::aes(x = .data[["Sets"]]) +
      ggplot2::geom_bar(data = dataPlot, fill = pal, col = paletteRestauraR()[["White"]]) +
      ggupset::axis_combmatrix(sep = ";", levels = colnames(resMulti), 
                               override_plotting_function = function(df){
                                 ggplot2::ggplot(df) +
                                   ggplot2::aes(x = at, y = single_label) +
                                   ggplot2::geom_rect(mapping = ggplot2::aes(fill = index %% 2 == 0), ymin = df$index-0.5, ymax = df$index+0.5, xmin = 0, xmax = 1) +
                                   ggplot2::geom_point(mapping = ggplot2::aes(color = observed), size = 4) +
                                   ggplot2::geom_line(data = function(dat) dat[dat$observed, ,drop = FALSE], mapping = ggplot2::aes(group = labels), linewidth = 1.2) +
                                   ggplot2::scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
                                   ggplot2::scale_fill_manual(values = c("TRUE" = "white", "FALSE" = "#F7F7F7")) +
                                   ggplot2::scale_color_manual(values = c("TRUE" = "black", "FALSE" = "#E0E0E0")) +
                                   ggplot2::guides(color = "none", fill = "none") +
                                   themeRestauraR(baseSize = 15) +
                                   ggplot2::theme(
                                     axis.text.x = ggplot2::element_blank(),
                                     axis.ticks = ggplot2::element_blank(),
                                     axis.title = ggplot2::element_blank(),
                                     axis.line = ggplot2::element_blank(),
                                     panel.border = ggplot2::element_blank()
                                   )
                               }) +
      ggplot2::labs(y = "Count") +
      themeRestauraR(baseSize = 15)
    # Adding isUpset attribute
    p <- structure(p, isUpset = TRUE)
    # ggupset scale_x_upset - Simple, but not fully customized
    # dataPlot <- data.frame(ID = seq_len(nrow(resMulti)))
    # # Sets as a list-column
    # dataPlot$Sets <- lapply(dataPlot$ID, function(i) sort(colnames(resMulti)[resMulti[i, ] == 1]))
    # p <- ggplot2::ggplot() +
    #   ggplot2::aes(x = .data[["Sets"]]) +
    #   ggplot2::geom_bar(data = dataPlot, fill = pal, col = paletteRestauraR()[["White"]]) +
    #   ggupset::scale_x_upset(order_by = typeOrder, reverse = typeReverse, sets = colnames(resMulti), n_intersections = nIntersections) +
    #   ggplot2::labs(y = "Count") +
    #   themeRestauraR(baseSize = 15)
    # ComplexUpset upset - OLD
    # p <- ComplexUpset::upset(resMulti, intersect = groupsMulti,
    #                          keep_empty_groups = TRUE,
    #                          name = "Groups",
    #                          base_annotations = list("Intersection size" = ComplexUpset::intersection_size(counts = FALSE, fill = pal) +
    #                                                    themeRestauraR(baseSize = 15) +
    #                                                    ggplot2::theme(panel.grid.major = ggplot2::element_blank(), 
    #                                                                   panel.grid.minor = ggplot2::element_blank(),
    #                                                                   axis.text.x = ggplot2::element_blank())),
    #                          set_sizes = ComplexUpset::upset_set_size(geom = ggplot2::geom_bar(width = 0.6, fill = pal)) +
    #                            themeRestauraR(baseSize = 15) +
    #                            ggplot2::theme(panel.grid.major = ggplot2::element_blank(), 
    #                                           panel.grid.minor = ggplot2::element_blank(),
    #                                           axis.text.y = ggplot2::element_blank()),
    #                          sort_intersections_by = "degree",
    #                          matrix = ComplexUpset::intersection_matrix(geom = ggplot2::geom_point(size = 5)),
    #                          stripes = ComplexUpset::upset_stripes(colors = c(paletteRestauraR()[["White"]], paletteRestauraR()[["White"]])),
    #                          width_ratio = 0.2,
    #                          height_ratio = 0.8) +
    #   themeRestauraR(baseSize = 15) +
    #   ggplot2::theme(panel.grid.major = ggplot2::element_blank(), 
    #                  panel.grid.minor = ggplot2::element_blank(),
    #                  axis.text.x = ggplot2::element_blank())
  } else{
    p <- ggplot2::ggplot() +
      themeRestauraR(baseSize = 15)
  }
  return(p)
}