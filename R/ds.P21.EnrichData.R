
#' ds.P21.EnrichData
#'
#' `r lifecycle::badge("experimental")` \cr\cr
#' Transforms Refined P21 data set (RDS) into Enriched data set (EDS)
#'
#' Linked to server-side ASSIGN method \code{EnrichDataDS()}
#'
#' @param RefinedDataSetName \code{string} - Name of the Refined Data Set object on server - Default: 'P21.RefinedDataSet'
#' @param OutputName \code{string} - Name of output object to be assigned on server - Default: 'EnrichmentOutput'
#' @param RunAssignmentChecks \code{logical} Indicating whether assignment checks should be performed or omitted for reduced execution time - Default: \code{TRUE}
#' @param UnpackEnrichedDataSet \code{logical} indicating whether the Enriched Data Set \code{list} should be unpacked so that tables \code{data.frames} are directly accessible - Default: \code{TRUE}
#' @param DSConnections \code{list} of \code{DSConnection} objects. This argument may be omitted if such an object is already uniquely specified in the global environment.
#' @param DS.async \code{logical} - Value of argument 'async' in \code{DSI::datashield.assign()} / \code{DSI::datashield.aggregate()} - Default: \code{dsFredaClient::Set.DSSettings$DS.async}
#'
#' @return A \code{list} of variables containing messages about object assignment for monitoring purposes.
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
ds.P21.EnrichData <- function(RefinedDataSetName = "P21.RefinedDataSet",
                               OutputName = "P21.EnrichmentOutput",
                               RunAssignmentChecks = TRUE,
                               UnpackEnrichedDataSet = TRUE,
                               DSConnections = NULL,
                               DS.async = dsFredaClient::Set.DSSettings$DS.async)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # RefinedDataSetName <- "RefinedDataSet"
  # OutputName <- "EnrichmentOutput"
  # RunAssignmentChecks <- TRUE
  # UnpackEnrichedDataSet <- TRUE
  # DSConnections <- CCPConnections
  # DS.async <- FALSE

  # --- Argument Validation ---
  assert_that(is.string(RefinedDataSetName),
              is.string(OutputName),
              is.flag(RunAssignmentChecks),
              is.flag(UnpackEnrichedDataSet),
              is.flag(DS.async))

  # Check validity of 'DSConnections' or find them programmatically if none are passed
  DSConnections <- CheckDSConnections(DSConnections)

#-------------------------------------------------------------------------------

  # Initiate output messaging objects
  Messages <- list()
  if (RunAssignmentChecks == TRUE) { Messages$Assignment <- list() }
  Messages$EnrichmentCompletion <- list()


# Trigger dsFredaP21::P21.EnrichDataDS()
#-------------------------------------------------------------------------------

  # Execute the server-side function call
  DSI::datashield.assign(conns = DSConnections,
                         symbol = OutputName,
                         value = call("P21.EnrichDataDS",
                                      RefinedDataSetName.S = RefinedDataSetName),
                         async = DS.async)

  if (RunAssignmentChecks == TRUE)
  {
      # Call helper function to check if assignment of EnrichmentOutput succeeded
      Messages$Assignment <- c(Messages$Assignment,
                               ds.GetObjectStatus(ObjectName = OutputName,
                                                  DSConnections = DSConnections,
                                                  DS.async = DS.async))
  }



# Extract objects from list returned by EnrichDataDS() and assign them to R server sessions
#-------------------------------------------------------------------------------

  EnrichmentOutputObjects <- c("P21.EnrichedDataSet",
                                 "P21.EnrichmentReport",
                                 "Messages")

  for(i in 1:length(EnrichmentOutputObjects))
  {
      # Execute server-side assign function
      DSI::datashield.assign(conns = DSConnections,
                             symbol = unname(EnrichmentOutputObjects[i]),
                             value = call("ExtractFromListDS",
                                          ListName.S = OutputName,
                                          ObjectName.S = EnrichmentOutputObjects[i]),
                             async = DS.async)

      if (RunAssignmentChecks == TRUE)
      {
          # Call helper function to check if object assignment succeeded
          Messages$Assignment <- c(Messages$Assignment,
                                   ds.GetObjectStatus(ObjectName = unname(EnrichmentOutputObjects[i]),
                                                      DSConnections = DSConnections,
                                                      DS.async = DS.async))
      }
  }

# Optionally unpack (unlist) EnrichedDataSet
#-------------------------------------------------------------------------------
  if (UnpackEnrichedDataSet == TRUE)
  {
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
                                              ListName.S = "P21.EnrichedDataSet",
                                              ObjectName.S = P21TableNames.EDS[i]),
                                 async = DS.async)

          if (RunAssignmentChecks == TRUE)
          {
              # Call helper function to check if object assignment succeeded
              Messages$Assignment <- c(Messages$Assignment,
                                       ds.GetObjectStatus(ObjectName = paste0("P21.EDS.", P21TableNames.EDS[i]),
                                                          DSConnections = DSConnections,
                                                          DS.async = DS.async))
          }
      }
  }

  if (RunAssignmentChecks == TRUE)
  {
      # Turn list into (named) vector
      Messages$Assignment <- purrr::list_c(Messages$Assignment)

      # Add topic element to start of vector
      Messages$Assignment <- c(Topic = "Object assignment on servers",
                               Messages$Assignment)
  }


# Get Messages object from servers (as a list of lists) and create completion check object
#-------------------------------------------------------------------------------

  Messages <- DSI::datashield.aggregate(conns = DSConnections,
                                        expr = call("GetReportingObjectDS",
                                                    ObjectName.S = "Messages"),
                                        async = DS.async)

  # Create table object for output
  EnrichmentCompletionCheck <- Messages %>%
                                      map(\(ServerMessages) tibble(CheckEnrichmentCompletion = ServerMessages$CheckEnrichmentCompletion) ) %>%
                                      list_rbind(names_to = "ServerName")

  # Create vector of messages informing about Enrichment completion
  Messages$EnrichmentCompletion <- Messages %>%
                                          imap(function(ServerMessages, servername)
                                               {
                                                  case_when(ServerMessages$CheckEnrichmentCompletion == "green" ~ MakeFunctionMessage(Text = paste0("Enrichment on server '", servername, "' performed successfully!"),
                                                                                                                                 IsClassSuccess = TRUE),
                                                            ServerMessages$CheckEnrichmentCompletion == "yellow" ~ MakeFunctionMessage(Text = paste0("Enrichment on server '", servername, "' performed with warnings!"),
                                                                                                                                  IsClassWarning = TRUE),
                                                            ServerMessages$CheckEnrichmentCompletion == "red" ~ MakeFunctionMessage(Text = paste0("Enrichment on server '", servername, "' could not be performed!"),
                                                                                                                               IsClassFailure = TRUE),
                                                            TRUE ~ MakeFunctionMessage(Text = paste0("Enrichment on server '", servername, "' could not be assessed."),
                                                                                       IsClassFailure = TRUE))
                                               }) %>%
                                          list_c()

  # Add topic element to start of vector
  Messages$EnrichmentCompletion <- c(Topic = "Enrichment process completion",
                                       Messages$EnrichmentCompletion)



# Print messages and return output
#-------------------------------------------------------------------------------

  # Print messages on console
  PrintMessages(Messages)

  # Invisibly return Messages and Enrichment completion check object
  invisible(list(Messages = Messages,
                 EnrichmentCompletionCheck = EnrichmentCompletionCheck))
}
