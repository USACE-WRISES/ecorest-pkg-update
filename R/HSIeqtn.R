#' Computes Habitat Suitability Index based on Model-Specified Equation
#'
#' \code{HSIeqtn} computes a habitat suitability index based on equations specified
#'  in U.S. Fish and Wildlife Service habitat suitability models contained within ecorest
#'  via HSImodels and HSImetadata. Habitat suitability indices represent an overall assessment
#'  of habitat quality from combining individual suitability indices for multiple independent
#'  variables. The function computes an overall habitat suitability index. Note that models 
#'  compatible with HSIeqtn are certified for use by the U.S. Army Corps of Engineers
#'  by the National Ecosystem Planning Center of Expertise (Eco-PCX).
#'
#' @param HSImodelname a character string in quotations that must match an existing model
#'  name in HSImetadata.
#' @param SIV a named vector, dataframe, or matrix of suitability index values ranging 
#' from 0 to 1 used in the model specified in HSImodelname. Names must correspond 
#' exactly with SIV names (e.g., "SIV1", "SIV1B", "SIV2", etc.)
#' @param HSImetadata a data frame of HSI model metadata within the ecorest package.
#' @param report_comps a boolean variable determining whether the results of component 
#' equation calculations should be reported alongside the overall HSI score. By default, 
#' component values are not reported.
#' @param exclude a vector of character strings specifying components to be excluded 
#' from calculations. Non-NULL 'exclude' inputs are only applicable to models that explicitly
#' provide instructions for use in the note column of HSImetadata.
#'
#' @return if report_comps is FALSE, returns a numeric value between zero and one 
#' representing the composite habitat suitability index score. If report_comps is TRUE, 
#' returns a list containing the final HSI score and the component scores.
#' Outputs are displayed with two decimal places, but returned numeric values retain full precision for 
#' subsequent calculations. Users should consider the appropriate number of significant digits to retain 
#' when reporting results.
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
#'
#' #Compute patch quality for the Barred Owl model (no components)
#' #Allen A.W. 1982. Habitat Suitability Index Models: Barred owl. FWS/OBS 82/10.143.
#' #U.S. Fish and Wildlife Service. https://pubs.er.usgs.gov/publication/fwsobs82_10_143.
#' #Suitability indices relate to density of large trees (SIV1), mean diameter of overstory trees (SIV2),
#' #and percent canopy cover of overstory (SIV3).
#' HSIeqtn("barredowl", c("SIV1" = 1, "SIV2" = 1, "SIV3" = 1), HSImetadata) #c(1,1,1) should result in 1.00
#' HSIeqtn("barredowl", c("SIV1" = 0.5, "SIV2" = 1, "SIV3" = 1), HSImetadata) #c(0.5,1,1) should result in 0.707
#' HSIeqtn("barredowl", c("SIV1" = 0, "SIV2" = 1, "SIV3" = 1), HSImetadata) #c(0,1,1) should result in 0.00
#'
#' #Compute patch quality for the Juvenile Alewife model (two components)
#' #Pardue, G.B. 1983. Habitat Suitability index models: alewife and blueback herring.
#' #U.S. Dept. Int. Fish Wildl. Serv. FWS/OBS-82/10.58. 22pp.
#' #Suitability indices relate to zooplankton density, salinity, and water temperature
#' HSIeqtn("alewifeJuv", c("SIV1" = NA, "SIV2" = NA, "SIV3" = 1, "SIV4" = 1, "SIV5" = 1), HSImetadata) #should result in 1.00
#' HSIeqtn("alewifeJuv", c("SIV1" = NA, "SIV2" = NA, "SIV3" = 0.5, "SIV4" = 1, "SIV5" = 1), HSImetadata) # should result in 0.50
#' HSIeqtn("alewifeJuv", c("SIV1" = NA, "SIV2" = NA, "SIV3" = 0, "SIV4" = 1, "SIV5" = 1), HSImetadata) # should result in 0.00
#'
#' #Compute patch quality for Cutthroat trout model for lacustrine habitats (7 components)
#' #with spawning and lacustrine habitat and with only lacustrine habitat (i.e., 
#' #embryo component is excluded).
#' #Hickman, T., and R.F. Raleigh. 1982. Habitat suitability index models: 
#' #Cutthroat trout. U.S.D.I. Fish and Wildlife Service. FWS/OBS-82/10.5. 38 pp.
#' #Suitability indices relate to temperature during the warmest period of the year,
#' #maximum temperature during embryo development, minimum dissolved oxygen during
#' #the late growing season, average velocity over spawning areas, average size 
#' #of substrate in spawning areas, annual maximal or minimal pH, and percent fines
#' #in the spawning area.
#' #should result in 1
#' HSIeqtn("cutthroatLacGenLtoe15C", c("SIV1" = 1, "SIV2" = 1, "SIV3" = 1, 
#'                                     "SIV5" = 1, "SIV7" = 1, "SIV13" = 1, 
#'                                     "SIV16" = 1), HSImetadata) 
#'                                     
#' #should result in 0
#' HSIeqtn("cutthroatLacGenLtoe15C", c("SIV1" = 0.5, "SIV2" = 1, "SIV3" = 0.5, 
#'                                     "SIV5" = 0, "SIV7" = 1, "SIV13" = 1, 
#'                                     "SIV16" = 1), HSImetadata) 
#'                                     
#' #should result in 0.63
#' HSIeqtn("cutthroatLacGenLtoe15C", c("SIV1" = 1, "SIV2" = NA, "SIV3" = 0.5, 
#'                                     "SIV5" = NA, "SIV7" = NA, "SIV13" = 0.5, 
#'                                     "SIV16" = NA), HSImetadata, exclude=c("CE")) 
#'
#' @export
HSIeqtn <- function(HSImodelname, SIV, HSImetadata, report_comps = FALSE, exclude=NULL){
  
  # Convert SIV to a simple named vector
  SIV <- unlist(SIV, use.names = TRUE)
  
  # Find the location of the model in HSImetadata
  model.loc <- which(HSImetadata$model == HSImodelname)
  
  if(length(model.loc) == 0){
    stop("HSImodelname was not found in HSImetadata.", call. = FALSE)
  }
  
  # Test whether the user inputted a named vector
  if (is.null(names(SIV))) {
    stop("SIV must be a named vector, matrix, or data frame (e.g., c('SIV1' = 1, 'SIV2' = 1, 'SIV3' = 1))")
  }
  
  # Independently identify which input variables occur in the model
  SIV.name.gen <- names(which(colSums(!is.na(HSImetadata[model.loc,9:40])) > 0))
  
  # If user inputs don't exactly match model inputs, remove unused vars and report warning
  if (!identical(names(SIV), SIV.name.gen)) {
    removed = names(SIV)[!(names(SIV) %in% SIV.name.gen)]
    SIV = SIV[SIV.name.gen]
    warning(paste0(
      "The following variables were removed from the HSI calculation: ",
      paste(removed, collapse = ", ")
    ), call. = FALSE)
  }
  
  # Test whether SIV inputs are numeric and finite
  SIV.num <- suppressWarnings(as.numeric(SIV))
  
  if(any(is.na(SIV.num) & !is.na(SIV))){
    stop("Non-NA SIV inputs must be numeric values.", call. = FALSE)
  }
  
  if(any(is.infinite(SIV.num[!is.na(SIV.num)]))){
    stop("Non-NA SIV inputs must be finite numeric values.", call. = FALSE)
  }
  
  SIV <- SIV.num
  
  # Test whether SIV inputs are between zero and one
  if(any(SIV < 0 | SIV > 1, na.rm = TRUE)){
    stop("Suitability index values (SIVs) must be between 0 and 1.", call. = FALSE)
  }

  
  # Set names for outputs
  var.name <- c(SIV.name.gen, "CF", "CRF", "CRN","CC","CCRO","CCRF","CCF",
                "CCSF","CCHF","CWF","CSF","CFF","CW","CCB","CB","CN","CNBC",
                "CCN","CP","CWQ", "CWWQ","CR","CCR","CD","COT", "CWOT","CL","CEL","CE",
                "CJ","CFr","CS","CA","CI","CIN","CNI","CWFC","CFBS","CFSWF",
                "CSPF","CWC","CCFS","CSS","CT","CTe","CJA","Eqtn")
  
  # Create an empty list with entries named from var.name
  HSI <- vector("list", length = length(var.name))
  names(HSI) <- var.name
  
  # Insert equation text into each list location
  HSI$CF <- parse(text=paste(HSImetadata$CF[model.loc]))
  HSI$CRF <- parse(text=paste(HSImetadata$CRF[model.loc]))
  HSI$CRN <- parse(text=paste(HSImetadata$CRN[model.loc]))
  HSI$CC <- parse(text=paste(HSImetadata$CC[model.loc]))
  HSI$CCRO <- parse(text=paste(HSImetadata$CCRO[model.loc]))
  HSI$CCRF <- parse(text=paste(HSImetadata$CCRF[model.loc]))
  HSI$CCF <- parse(text=paste(HSImetadata$CCF[model.loc]))
  HSI$CCSF <- parse(text=paste(HSImetadata$CCSF[model.loc]))
  HSI$CCHF <- parse(text=paste(HSImetadata$CCHF[model.loc]))
  HSI$CWF <- parse(text=paste(HSImetadata$CWF[model.loc]))
  HSI$CSF <- parse(text=paste(HSImetadata$CSF[model.loc]))
  HSI$CFF <- parse(text=paste(HSImetadata$CFF[model.loc]))
  HSI$CW <- parse(text=paste(HSImetadata$CW[model.loc]))
  HSI$CCB <- parse(text=paste(HSImetadata$CCB[model.loc]))
  HSI$CB <- parse(text=paste(HSImetadata$CB[model.loc]))
  HSI$CN <- parse(text=paste(HSImetadata$CN[model.loc]))
  HSI$CNBC <- parse(text=paste(HSImetadata$CNBC[model.loc]))
  HSI$CCN <- parse(text=paste(HSImetadata$CCN[model.loc]))
  HSI$CP <- parse(text=paste(HSImetadata$CP[model.loc]))
  HSI$CWQ <- parse(text=paste(HSImetadata$CWQ[model.loc]))
  HSI$CWWQ <- parse(text=paste(HSImetadata$CWWQ[model.loc]))
  HSI$CR <- parse(text=paste(HSImetadata$CR[model.loc]))
  HSI$CCR <- parse(text=paste(HSImetadata$CCR[model.loc]))
  HSI$CD <- parse(text=paste(HSImetadata$CD[model.loc]))
  HSI$COT <- parse(text=paste(HSImetadata$COT[model.loc]))
  HSI$CWOT <- parse(text=paste(HSImetadata$CWOT[model.loc]))
  HSI$CL <- parse(text=paste(HSImetadata$CL[model.loc]))
  HSI$CEL <- parse(text=paste(HSImetadata$CEL[model.loc]))
  HSI$CE <- parse(text=paste(HSImetadata$CE[model.loc]))
  HSI$CJ <- parse(text=paste(HSImetadata$CJ[model.loc]))
  HSI$CFr <- parse(text=paste(HSImetadata$CFr[model.loc]))
  HSI$CS <- parse(text=paste(HSImetadata$CS[model.loc]))
  HSI$CA <- parse(text=paste(HSImetadata$CA[model.loc]))
  HSI$CI <- parse(text=paste(HSImetadata$CI[model.loc]))
  HSI$CIN <- parse(text=paste(HSImetadata$CIN[model.loc]))
  HSI$CNI <- parse(text=paste(HSImetadata$CNI[model.loc]))
  HSI$CWFC <- parse(text=paste(HSImetadata$CWFC[model.loc]))
  HSI$CFBS <- parse(text=paste(HSImetadata$CFBS[model.loc]))
  HSI$CFSWF <- parse(text=paste(HSImetadata$CFSWF[model.loc]))
  HSI$CSPF <- parse(text=paste(HSImetadata$CSPF[model.loc]))
  HSI$CWC <- parse(text=paste(HSImetadata$CWC[model.loc]))
  HSI$CCFS <- parse(text=paste(HSImetadata$CCFS[model.loc]))
  HSI$CSS <- parse(text=paste(HSImetadata$CSS[model.loc]))
  HSI$CT <- parse(text=paste(HSImetadata$CT[model.loc]))
  HSI$CTe <- parse(text=paste(HSImetadata$CTe[model.loc]))
  HSI$CJA <- parse(text=paste(HSImetadata$CJA[model.loc]))
  HSI$Eqtn <- parse(text=paste(HSImetadata$Eqtn[model.loc]))
  
  # If exclude is not NULL, assign each component listed in exclude to NA
  if (is.null(exclude) == FALSE) {
    for (c in 1:length(exclude)) {
      HSI[[which(names(HSI)==exclude[c])]]<-parse(text=paste(NA))
    }
  }
  
  # Match SIV name to column in HSI and add SIV value
  HSI[SIV.name.gen] <- as.list(SIV)
  
  # Create a list for outputs with the same structure and headings
  HSI.out <- HSI
  
  # Evaluate the HSI components and store in the new list
  j <- length(SIV.name.gen)###PREVIOUSLY SIV.model
  HSI.out[[j+1]] <- with(HSI,eval(HSI$CF))
  HSI.out[[j+2]] <- with(HSI,eval(HSI$CRF))
  HSI.out[[j+3]] <- with(HSI,eval(HSI$CRN))
  HSI.out[[j+4]] <- with(HSI,eval(HSI$CC))
  HSI.out[[j+5]] <- with(HSI,eval(HSI$CCRO))
  HSI.out[[j+6]] <- with(HSI,eval(HSI$CCRF))
  HSI.out[[j+7]] <- with(HSI,eval(HSI$CCF))
  HSI.out[[j+8]] <- with(HSI,eval(HSI$CCSF))
  HSI.out[[j+9]] <- with(HSI,eval(HSI$CCHF))
  HSI.out[[j+10]] <- with(HSI,eval(HSI$CWF))
  HSI.out[[j+11]] <- with(HSI,eval(HSI$CSF))
  HSI.out[[j+12]] <- with(HSI,eval(HSI$CFF))
  HSI.out[[j+13]] <- with(HSI,eval(HSI$CW))
  HSI.out[[j+14]] <- with(HSI,eval(HSI$CCB))
  HSI.out[[j+15]] <- with(HSI,eval(HSI$CB))
  HSI.out[[j+16]] <- with(HSI,eval(HSI$CN))
  HSI.out[[j+17]] <- with(HSI,eval(HSI$CNBC))
  HSI.out[[j+18]] <- with(HSI,eval(HSI$CCN))
  HSI.out[[j+19]] <- with(HSI,eval(HSI$CP))
  HSI.out[[j+20]] <- with(HSI,eval(HSI$CWQ))
  HSI.out[[j+21]] <- with(HSI,eval(HSI$CWWQ))
  HSI.out[[j+22]] <- with(HSI,eval(HSI$CR))
  HSI.out[[j+23]] <- with(HSI,eval(HSI$CCR))
  HSI.out[[j+24]] <- with(HSI,eval(HSI$CD))
  HSI.out[[j+25]] <- with(HSI,eval(HSI$COT))
  HSI.out[[j+26]] <- with(HSI,eval(HSI$CWOT))
  HSI.out[[j+27]] <- with(HSI,eval(HSI$CL))
  HSI.out[[j+28]] <- with(HSI,eval(HSI$CEL))
  HSI.out[[j+29]] <- with(HSI,eval(HSI$CE))
  HSI.out[[j+30]] <- with(HSI,eval(HSI$CJ))
  HSI.out[[j+31]] <- with(HSI,eval(HSI$CFr))
  HSI.out[[j+32]] <- with(HSI,eval(HSI$CS))
  HSI.out[[j+33]] <- with(HSI,eval(HSI$CA))
  HSI.out[[j+34]] <- with(HSI,eval(HSI$CI))
  HSI.out[[j+35]] <- with(HSI,eval(HSI$CIN))
  HSI.out[[j+36]] <- with(HSI,eval(HSI$CNI))
  HSI.out[[j+37]] <- with(HSI,eval(HSI$CWFC))
  HSI.out[[j+38]] <- with(HSI,eval(HSI$CFBS))
  HSI.out[[j+39]] <- with(HSI,eval(HSI$CFSWF))
  HSI.out[[j+40]] <- with(HSI,eval(HSI$CSPF))
  HSI.out[[j+41]] <- with(HSI,eval(HSI$CWC))
  HSI.out[[j+42]] <- with(HSI,eval(HSI$CCFS))
  HSI.out[[j+43]] <- with(HSI,eval(HSI$CSS))
  HSI.out[[j+44]] <- with(HSI,eval(HSI$CT))
  HSI.out[[j+45]] <- with(HSI,eval(HSI$CTe))
  HSI.out[[j+46]] <- with(HSI,eval(HSI$CJA))
  
  # Evaluate the overall HSI equation
  HSI.out[[j+47]] <- with(HSI.out,eval(HSI.out$Eqtn))
  
  # Remove unused components and reclassify as a data frame
  HSI.out2 <- HSI.out[which(!is.na(HSI.out))]
  HSI.out3 <- data.frame(HSI.out2)
  
  # Set error message for incorrect SIV length or NA input
  # Changed length(SIV.model) to length(SIV.name.gen)
  if(length(SIV.name.gen) != length(SIV)){
    stop("SIV length does not match expected number of inputs.", call. = FALSE)
  } else if (!is.numeric(HSI.out3$Eqtn)) {
    stop("Invalid HSI score. Please check SIV inputs.", call. = FALSE)
  } else {
    HSI.out4 <- HSI.out3$Eqtn
  }
  
  # Store final HSI score
  out <- HSI.out4
  
  # If report_comps is true, return component values
  if (isTRUE(report_comps)) {
    Comp.out <- HSI.out3[, startsWith(names(HSI.out3), "C"), drop = FALSE]
    
    for (nm in names(Comp.out)) {
      cat(sprintf("%s: %.2f\n", nm, Comp.out[[nm]]))
    }
    
    out <- list(HSI.out4 = HSI.out4, Comp.out = Comp.out)
  }
  
  cat(sprintf("HSI: %.2f\n", HSI.out4))
  return(invisible(out))
}
