#' Plots habitat suitability index curves
#'
#' \code{HSIplotter} plots all suitability curves. Note that U.S. Army Corps 
#' of Engineers users must have approval from the National Ecosystem Planning 
#' Center of Expertise (Eco-PCX) prior to application of a new model.
#'
#' @import graphics
#' @import grDevices
#'
#' @param SI list, matrix, or data frame of suitability curves ordered as parameter breakpoints and
#'   associated suitability indices for each parameter with appropriate column names.
#'   Models containing both categorical and continuous parameters must be entered as a data frame.
#' @param figure.name output figure file name structured as "filename.jpeg".
#' @param xlabs named vector of character strings used to label the x-axes of plots. 
#' Names should be identical to the column name to be replaced, and character strings 
#' should be the axes label you wish to print.
#' @param pointsize numeric value specifying the text size in the figure. By default, pointsize = 20.
#' @param width numeric value specifying the width of the jpeg figure in inches. By default, width = 16.
#' @param remove_NA boolean TRUE or FALSE specifying whether missing variables 
#' (i.e., variables found in other models for the same species, represented by NA 
#' columns in HSImodels) should be excluded from printed plots
#' @param show_main boolean value determining whether each plot should have a title. 
#' By default, plots are titled.
#'
#' @return A multi-panel *.jpeg figure showing all suitability curves.
#'
#' @references
#' US Fish and Wildlife Service. (1980). Habitat as a basis for environmental assessment.
#' Ecological Services Manual, 101.
#'
#' US Fish and Wildlife Service. (1980). Habitat Evaluation Procedures (HEP).
#' Ecological Services Manual, 102.
#'
#' US Fish and Wildlife Service. (1981). Standards for the Development of
#' Habitat Suitability Index Models. Ecological Services Manual, 103.
#'
#' @examples
#' #Build and define a matrix of the Barred Owl suitability curves
#' #Allen A.W. 1982. Habitat Suitability Index Models: Barred owl. FWS/OBS 82/10.143.
#' #U.S. Fish and Wildlife Service. https://pubs.er.usgs.gov/publication/fwsobs82_10_143.
#' var1 <- cbind(c(0,2,4,NA), c(0.1,1,1,NA)) #Number of trees > 51cm diameter per 0.4 ha plot
#' var2 <- cbind(c(0,5,20,NA), c(0,0,1,NA)) #Mean diameter of overstory trees
#' var3 <- cbind(c(0,20,60,100), c(0,0,1,1)) #Percent canopy cover of overstory trees
#' barredowl <- cbind(var1, var2, var3)
#' colnames(barredowl)<- c("tree.num", "tree.num.SIV",
#'   "avg.dbh.in", "avg.dbh.SIV", "can.cov", "can.cov.SIV")
#'
#' #Create suitability curve summary plot
#' HSIplotter(barredowl, tempfile("BarredOwl",fileext=".jpeg"))
#' 
#' 
#' #Build and define a matrix of the alewifeSAEL curves
#' #Pardue, GB. 1983. Habitat suitability index models: alewife and blueback herring. 
#' #U.S. Dept. Int. Fish Wildl. Serv. FWS/OBS-82/10.58. 22pp.
#' var1 = data.frame(subs.type.class = c("a", "b", "c", NA, NA, NA), 
#'                   subs.type.class.SIV = c(1, 0.5, 0.1, NA, NA, NA))
#' var2 = data.frame("avg.daily.wtr.temp.spwn.C" = c(5, 10, 15, 20, 27, 30), 
#'                 "avg.daily.wtr.temp.spwn.C.SIV" = c(0, 0, 1, 1, 0, 0))
#' alewifeSAEL = data.frame(var1, var2)
#' 
#' #Create suitability curve summary plot
#' HSIplotter(alewifeSAEL, tempfile("AlewifeSAEL",fileext=".jpeg"))
#' 
#' #Use HSIplotter with inputs from HSImodels
#' HSIplotter(HSImodels$barredowl, tempfile("BarredOwl",fileext=".jpeg"))
#'
#' @export
HSIplotter <- function(SI, figure.name, xlabs = NULL, pointsize = 20, width = 16, remove_NA = TRUE, show_main = TRUE){
  
  # Test if model is not a blue book model - warn users if not
  if (any(vapply(HSImodels, identical, logical(1), y = SI))) {
    # If true, pull SIV names based on column names in SI
    model = names(which(vapply(HSImodels, identical, logical(1), y = SI))) # Pull name of target model
    model_info = HSImetadata[which(HSImetadata$model == model[1]),9:40, drop = FALSE] # Store the model's SIV metadata
    SI_names = names(SI)[seq(2, ncol(SI), by = 2)] # Pull column names from SI
    idx = match(SI_names, model_info) # Match position of names to SI
    SIV_names = names(model_info)[idx] # Store names in correct position
  } else {
    warning("U.S. Army Corps of Engineers users must have approval from the National Ecosystem 
  Planning Center of Expertise (Eco-PCX) prior to application of a new model.")
    SIV_names = NULL
  }
  
  # If remove_NA is TRUE and SI contains NA columns, remove them
  if (isTRUE(remove_NA)) {
    x_cols <- seq.int(1L, ncol(SI), by = 2L)
    si_cols <- x_cols + 1L
    
    has_data <- colSums(!is.na(SI)) > 0L
    keep <- has_data[x_cols] & has_data[si_cols]
    
    SI <- SI[, rep(keep, each = 2L), drop = FALSE]
    SIV_names <- SIV_names[keep]
  }
  
  if (ncol(SI) == 0L) {
    stop("No suitability curves to plot.", call. = FALSE)
  }
  
  # Save old par and restore upon exiting function
    oldpar <- par("mfrow", "mgp", "mar")
    on.exit(par(oldpar))

  # Number of variables in the suitability index model
  nSI <- length(colnames(SI)) / 2
  
  # Assign axes names based on original column names or user-supplied names
  x_cols <- colnames(SI)[seq.int(1L, ncol(SI), by = 2L)]
  x_labels <- x_cols
  
  if (!is.null(xlabs)) {
    keys <- names(xlabs)
    
    if (!is.character(xlabs) || is.null(keys) ||
        anyNA(keys) || any(!nzchar(keys)) || anyDuplicated(keys) > 0L) {
      stop("`xlabs` must be a character vector named with unique x-column names.",
           call. = FALSE)
    }
    
    idx <- match(keys, x_cols)
    if (anyNA(idx)) {
      stop("No plotted x column named: ",
           paste(keys[is.na(idx)], collapse = ", "), call. = FALSE)
    }
    
    x_labels[idx] <- unname(xlabs)
  }
  
  # Check that no columns contain invalid values
  if (any(unlist(lapply(SI, function(x) {
    if (is.numeric(x)) is.infinite(x) else FALSE
  })))) {
    stop("Suitability Index values cannot be infinite", call. = FALSE)
  }
  
  # Check that all suitability indices are between 0 and 1
  even_cols <- seq(2, ncol(SI), by = 2)
  
  if(any(SI[, even_cols] < 0 | SI[, even_cols] > 1, na.rm = TRUE)){
    stop("Suitability Index values must be between 0 and 1.", call. = FALSE)
  }

  #Identify continuous and categorical variables based on first entry of each suitability curve
  SI.cont <- c()
  for(i in 1:nSI){SI.cont[i] <- is.numeric(SI[1,2*i-1])}

  # Create plot and set formatting
  jpeg(filename=figure.name, units="in", width=width, height=4*ceiling(nSI/3), pointsize = pointsize, res=400)
  par(mfrow=c(ceiling(nSI/3),3), mgp=c(2,0.5,0), mar=c(3.5,3.5,3,1))

  # Loop to add suitability curves as separate plots
  for(i in 1:nSI){
    
    # Define plot titles
    main_title <- if (isTRUE(show_main)) SIV_names[i] else NULL
    
    # Continuous variables
    if(SI.cont[i] == TRUE){
      plot(SI[,2*i-1], SI[,2*i], pch=19, col="black",
           xlab=x_labels[i], ylab="Suitability Index",
           main = main_title,
           ylim=c(0,1))
      lines(SI[,2*i-1], SI[,2*i], lwd=2, col="black")
      box()
      mtext(sprintf("(%s)", LETTERS[i]),
            side = 3, line = 0.3, adj = 0, font = 2)

    # Categorical variables
    } else {
      barplot(SI[,2*i], names.arg=SI[,2*i-1], col="black",
              xlab=x_labels[i], ylab="Suitability Index",
              main = main_title,
              ylim=c(0,1))
      box()
      mtext(sprintf("(%s)", LETTERS[i]),
            side = 3, line = 0.3, adj = 0, font = 2)
    }
  }
  invisible(dev.off())
}
