##############################################################################################
#' @title Get the full list of data products for a full sample tree.

#' @author
#' Claire Lunch \email{clunch@battelleecology.org}

#' @description
#' Get the full list of data products containing data related to a given sample tree.
#' 
#' @param sampleNode A NEON sample identifier. [character]
#' @param idType Is sampleNode a tag, barcode, or guid? Defaults to tag. [character]
#' @param sampleClass The NEON sampleClass of sampleNode. Required if sampleNode is a tag and there are multiple valid classes. [character]
#' @param token User specific API token (generated within data.neonscience.org user accounts). [character]

#' @return A data frame listing data products where the sample in question, and all samples in its sample tree, appear.
#' 
#' @examples	
#' # Find data for a tagged plant.
#' \dontrun{
#' plantsamp <- getSampleTreeProducts(sampleNode="B00000123538", 
#'                                idType="tag", sampleClass="taggedPlant",
#'                                token=token)
#' }

#' @export

#' @references
#' License: GNU AFFERO GENERAL PUBLIC LICENSE Version 3, 19 November 2007

# Changelog and author contributions / copyrights
#   Claire K. Lunch (2026-12-11): Original creation

##############################################################################################

getSampleTreeProducts <- function(sampleNode, 
                              idType="tag", 
                              sampleClass=NA_character_, 
                              token=NA_character_) {
  
  # this function simply combines the functionality of getSampleTree() and getSampleProducts()
  # first get the sample tree, then send each sample through getSampleProducts(), and join
  
  tree <- getSampleTree(sampleNode=sampleNode, 
                        idType=idType,
                        sampleClass=sampleClass,
                        token=token)
  if(is.null(tree)) {
    return(invisible())
  }
  
  prod <- character()
  for(i in unique(tree$sampleUuid)) {
    prodi <- suppressMessages(getSampleProducts(sampleNode=i,
                               idType="uuid",
                               token=token))
    prod <- rbind(prod, prodi)
  }
  
  sampProd <- base::merge(prod, tree, by.x="sampleNode", by.y="sampleUuid", all=TRUE)
  names(sampProd)[which(names(sampProd)=="sampleNode")] <- "sampleUuid"
  
  # reorder columns
  sampProd <- sampProd[,c("DPID","DPName","tableName","idFieldName",
                          "sampleTag","barcode","archiveGuid","sampleUuid",
                          "sampleClass","observationStartDate","observationEndDate",
                          "parentSampleTag","parentSampleBarcode","parentSampleArchiveGuid",
                          "parentSampleUuid","parentSampleClass")]
  # reorder rows
  # root of the tree first, then children of the root
  # sort by data product within hierarchy
  rootsamp <- unique(sampProd$sampleUuid[which(is.na(sampProd$parentSampleUuid))])
  sampProd <- sampProd[base::order(!is.na(sampProd$parentSampleUuid),
                                   !sampProd$parentSampleUuid %in% rootsamp,
                                   sampProd$DPName),]

  if(any(is.na(sampProd$observationEndDate) & !is.na(sampProd$tableName))) {
    message(paste("Dates of observations could not be determined for these tables:\n", 
                  paste(unique(sampProd$tableName[which(is.na(sampProd$observationEndDate) & 
                                                          !is.na(sampProd$tableName))]), 
                        collapse="\n"), "\n", sep=""))
  }
  
  if(any(is.na(sampProd$tableName))) {
    message(paste("No data are published for sample(s):\n", 
                  paste(unique(sampProd$sampleUuid[which(is.na(sampProd$tableName))]), 
                        collapse="\n"), "\nSample(s) used for internal purposes only.", sep=""))
  }
  
  return(sampProd)

}
