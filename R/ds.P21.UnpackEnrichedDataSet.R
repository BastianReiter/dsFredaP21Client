
#' ds.P21.UnpackEnrichedDataSet
#'
#' Make tables within Enriched Data Set (\code{list} object) directly addressable in R server sessions.
#'
#' Linked to server-side \code{ASSIGN} method \code{ExtractFromListDS()}
#'
#' @param EnrichedDataSetName \code{string} - Name of Enriched Data Set object (\code{list}) on server - Default: 'P21.EnrichedDataSet'
#' @param DSConnections \code{list} of \code{DSConnection} objects. This argument may be omitted if such an object is already uniquely specified in the global environment.
#' @param DS.async \code{logical} - Value of argument 'async' in \code{DSI::datashield.assign()} / \code{DSI::datashield.aggregate()} - Default: \code{dsFredaClient::Set.DSSettings$DS.async}
#'
#' @return A \code{list} of messages about object assignment for monitoring purposes
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
ds.P21.UnpackEnrichedDataSet <- function(EnrichedDataSetName = "P21.EnrichedDataSet",
                                          DSConnections = NULL,
                                          DS.async = dsFredaClient::Set.DSSettings$DS.async)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # EnrichedDataSetName <- "P21.EnrichedDataSet"
  # DSConnections <- CCPConnections
  # DS.async <- FALSE

  # --- Argument Validation ---
  assert_that(is.string(EnrichedDataSetName),
              is.flag(DS.async))

  # Check validity of 'DSConnections' or find them programmatically if none are passed
  DSConnections <- CheckDSConnections(DSConnections)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  # Initiate output messaging objects
  Messages <- list()
  Messages$Assignment <- list()

  # Define EDS table names
  P21TableNames.EDS <- c("Case",
                         "Diagnosis",
                         "Events",
                         "Patient",
                         "PatientCancer",
                         "PatientHIVCancer",
                         "Procedures")

  for(i in 1:length(P21TableNames.EDS))
  {
      # Execute server-side assign function
      DSI::datashield.assign(conns = DSConnections,
                             symbol = paste0("P21.EDS.", P21TableNames.EDS[i]),      # E.g. 'EDS.Events'
                             value = call("ExtractFromListDS",
                                          ListName.S = EnrichedDataSetName,
                                          ObjectName.S = P21TableNames.EDS[i]),
                             async = DS.async)

      # Call helper function to check if object assignment succeeded
      Messages$Assignment <- c(Messages$Assignment,
                               ds.GetObjectStatus(ObjectName = paste0("P21.EDS.", P21TableNames.EDS[i]),
                                                  DSConnections = DSConnections,
                                                  DS.async = DS.async))
  }

  # Turn list into (named) vector
  Messages$Assignment <- purrr::list_c(Messages$Assignment)

  # Add topic element to start of vector
  Messages$Assignment <- c(Topic = "Object assignment on sites' servers",
                           Messages$Assignment)


  # Print messages and return Messages object
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  # Print messages on console
  PrintMessages(Messages)

  # Return Messages invisibly
  invisible(Messages)
}
