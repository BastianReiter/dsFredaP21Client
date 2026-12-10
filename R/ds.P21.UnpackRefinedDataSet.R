
#' ds.P21.UnpackRefinedDataSet
#'
#' Make tables within Refined Data Set (\code{list} object) directly addressable in sites' R server sessions
#'
#' Linked to server-side \code{ASSIGN} function \code{ExtractFromListDS()}
#'
#' @param RefinedDataSetName \code{string} - Name of Refined Data Set object (list) on sites servers - Default: 'RefinedDataSet'
#' @param DSConnections \code{list} of \code{DSConnection} objects. This argument may be omitted if such an object is already uniquely specified in the global environment.
#' @param DS.async \code{logical} - Value of argument 'async' in \code{DSI::datashield.assign()} / \code{DSI::datashield.aggregate()} - Default: \code{dsFredaClient::Set.DSSettings$DS.async}
#'
#' @return A \code{list} of messages about object assignment for monitoring purposes
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
ds.P21.UnpackRefinedDataSet <- function(RefinedDataSetName = "P21.RefinedDataSet",
                                        DSConnections = NULL,
                                        DS.async = dsFredaClient::Set.DSSettings$DS.async)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- Argument Validation ---
  assert_that(is.string(RefinedDataSetName),
              is.flag(DS.async))

  # Check validity of 'DSConnections' or find them programmatically if none are passed
  DSConnections <- dsFredaClient::CheckDSConnections(DSConnections)

#-------------------------------------------------------------------------------

  # Initiate output messaging objects
  Messages <- list()
  Messages$Assignment <- list()

  # Get Refined P21 table names
  P21TableNames.RDS <- dsFredaP21Client::Meta.Tables$TableName.Refined

  for(i in 1:length(P21TableNames.RDS))
  {
      # Execute server-side assign function
      DSI::datashield.assign(conns = DSConnections,
                             symbol = paste0("P21.RDS.", P21TableNames.RDS[i]),      # E.g. 'RDS.Metastasis'
                             value = call("ExtractFromListDS",
                                          ListName.S = RefinedDataSetName,
                                          ObjectName.S = P21TableNames.RDS[i]),
                             async = DS.async)

      # Call helper function to check if object assignment succeeded
      Messages$Assignment <- c(Messages$Assignment,
                               ds.GetObjectStatus(ObjectName = paste0("P21.RDS.", P21TableNames.RDS[i]),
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
  dsFredaClient::PrintMessages(Messages)

  # Return Messages invisibly
  invisible(Messages)
}
