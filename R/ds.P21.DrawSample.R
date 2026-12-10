
#' ds.P21.DrawSample
#'
#' `r lifecycle::badge("experimental")` \cr\cr
#' Draw a random sample from Source Data Set
#'
#' Linked to server-side ASSIGN method \code{DrawSampleDS()}
#'
#' @param SourceDataSetName \code{string} - Name of a \code{list} object on sites' servers
#' @param SampleSize \code{integer} - Number of patients per Site
#' @param SampleName \code{string} - Option to assign subset of 'SourceDataSet' a different object name on sites' servers
#' @param DSConnections \code{list} of \code{DSConnection} objects. This argument may be omitted if such an object is already uniquely specified in the global environment.
#' @param DS.async \code{logical} - Value of argument 'async' in \code{DSI::datashield.assign()} / \code{DSI::datashield.aggregate()} - Default: \code{dsFredaClient::Set.DSSettings$DS.async}
#'
#' @return A \code{list} of messages about object assignment for monitoring purposes
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
ds.P21.DrawSample <- function(SourceDataSetName = "P21.SourceDataSet",
                              SampleSize = 100,
                              SampleName = "P21.SDSSample",
                              DSConnections = NULL,
                              DS.async = dsFredaClient::Set.DSSettings$DS.async)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- Argument Validation ---
  assert_that(is.string(SourceDataSetName),
              is.count(SampleSize),
              is.string(SampleName),
              is.flag(DS.async))

  # Check validity of 'DSConnections' or find them programmatically if none are passed
  DSConnections <- CheckDSConnections(DSConnections)

#-------------------------------------------------------------------------------

  # Execute server-side assign function
  DSI::datashield.assign(conns = DSConnections,
                         symbol = SampleName,
                         value = call("P21.DrawSampleDS",
                                      SourceDataSetName.S = SourceDataSetName,
                                      SampleSize.S = SampleSize),
                         async = DS.async)

  # Call helper function to check if object assignment succeeded
  AssignmentInfo <- ds.GetObjectStatus(SampleName,
                                       DSConnections = DSConnections,
                                       DS.async = DS.async)

#--- Print and invisibly return Messages ---------------------------------------

  # Print messages on console
  dsFredaClient::PrintMessages(AssignmentInfo)

  # Return Messages invisibly
  invisible(AssignmentInfo)
}
