
#' P21.LoadSourceDataSet
#'
#' `r lifecycle::badge("experimental")` \cr\cr
#' Load data from resources into R sessions on sites' servers.
#'
#' @param SiteSpecifications \code{data.frame} - Same \code{data.frame} used for login. Used here only for acquisition of Site-specific project names (in case they are differing) - Default: \code{NULL} for virtual project
#' @param FREDAModule \code{list} - A FREDA module containing meta data and processing settings
#' @param ResourceNames.Mapping \code{character vector} - Usually the expected/required (generic) \code{resource} names. Can optionally be a named vector, with the names being expected names of \code{resources} and the vector values being the names of the assigned R \code{data.frames}.
#' @param ResourceNames.Dictionary Optional \code{list} of named \code{character vectors} - To enable Site-specific mapping of deviating to required resource names. Names of list elements must match Site names. For rules that should be applied at all sites, choose form \code{list(All = c('LookupName' = 'RequiredName'))}.
#' @param RunAssignmentChecks \code{logical} Indicating whether assignment checks should be performed or omitted for reduced execution time - Default: \code{TRUE}
#' @param DSConnections \code{list} of \code{DSConnection} objects. This argument may be omitted if such an object is already uniquely specified in the global environment.
#' @param DS.async \code{logical} - Value of argument 'async' in \code{DSI::datashield.assign()} / \code{DSI::datashield.aggregate()} - Default: \code{dsFredaClient::Set.DSSettings$DS.async}
#'
#' @return A \code{list} of messages
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
P21.LoadSourceDataSet <- function(SiteSpecifications = NULL,
                                  FREDAModule = dsFredaP21Client::FREDAModule.P21,
                                  ResourceNames.Mapping = NULL,
                                  ResourceNames.Dictionary = NULL,
                                  RunAssignmentChecks = TRUE,
                                  DSConnections = NULL,
                                  DS.async = dsFredaClient::Set.DSSettings$DS.async)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # SiteSpecifications <- NULL
  # ResourceNames.Mapping <- setNames(dsFredaP21Client::Meta.Tables$TableName.Refined,
  #                                   nm = dsFredaP21Client::Meta.Tables$TableName.Source)
  # ResourceNames.Dictionary <- list(SiteA = c(FALL = "Fall"),
  #                             SiteB = c(opsc = "OPS"))
  # RunAssignmentChecks <- TRUE
  # DSConnections <- CCPConnections
  # DS.async <- FALSE

  # --- Argument Validation ---
  assert_that(is.list(FREDAModule),
              is.flag(RunAssignmentChecks),
              is.flag(DS.async))
  if (!is.null(SiteSpecifications)) { assert_that(is.data.frame(SiteSpecifications)) }
  if (!is.null(ResourceNames.Mapping)) { assert_that(is.character(ResourceNames.Mapping)) }
  if (!is.null(ResourceNames.Dictionary)) { assert_that(is.list(ResourceNames.Dictionary)) }

  # Check validity of 'DSConnections' or find them programmatically if none are passed
  DSConnections <- CheckDSConnections(DSConnections)

#-------------------------------------------------------------------------------

  if (is.null(ResourceNames.Mapping)) { ResourceNames.Mapping <- setNames(FREDAModule$MetaData$Tables$TableName.Refined,
                                                                          nm = FREDAModule$MetaData$Tables$TableName.Source) }

#-------------------------------------------------------------------------------

  # Initiate output messaging objects
  Messages <- list()
  if (RunAssignmentChecks == TRUE) { Messages$Assignment <- c(Topic = "Object assignment on sites' servers") }

  # Get Site names
  SiteNames <- names(DSConnections)

  # If argument 'ResourceNames.Mapping' is an unnamed vector, set vector values as names
  if (is.null(names(ResourceNames.Mapping))) { names(ResourceNames.Mapping) <- ResourceNames.Mapping }

  # Get data on resource availability from separate function
  ResourceAvailability <- dsFredaClient::GetSiteResourcesInfo(SiteSpecifications = SiteSpecifications,
                                                              ResourceNames.Required = names(ResourceNames.Mapping),
                                                              ResourceNames.Dictionary = ResourceNames.Dictionary,
                                                              DSConnections = DSConnections)

#-------------------------------------------------------------------------------
# Import resource data into sites' R server sessions
#-------------------------------------------------------------------------------

  # Loop through all participating Sites
  for (i in 1:length(SiteNames))
  {
      # Create data.frame containing mapping from resource names to R object names
      ResourcesToR <- ResourceAvailability$Resources.Required %>%
                          filter(Site == SiteNames[i],
                                 IsAvailable == TRUE,
                                 IsRequired == TRUE) %>%
                          mutate(RTableName = case_when(ResourceName.Generic %in% names(ResourceNames.Mapping) ~ paste0("P21.SDS.", ResourceNames.Mapping[ResourceName.Generic]),
                                                        .default = paste0("P21.SDS.", ResourceName.Generic)))

      # Loop through available and required resources and assign their content to data.frames in R session
      for (j in 1:nrow(ResourcesToR))
      {
          # We know that there is a resource (class 'resource') on the sites' servers pointing to a local csv-file
          # Note: Currently, if unknown, there is no way to find out from client-side what exactly a specific resource points at (CSV, DB, Computational resource...)
          # First step is to create a 'ResourceClient' on the sites' servers to handle the resource

          # Assign the resource client name to a symbol first
          ResourceClientName <- paste0("ResourceClient.", ResourcesToR$ResourceName.Generic[j])

          # Assign RessourceClient object on site's server
          DSI::datashield.assign.resource(conns = DSConnections[[i]],
                                          symbol = ResourceClientName,
                                          resource = ResourcesToR$ResourceName[j],
                                          async = DS.async)

          # The first step requires a suitable 'ResourceResolver' to be registered on the sites' servers. For csv-files this is already given by loading the 'resourcer' package on the sites' servers.
          # Then we can actually load the data of the resource into the site's server R session by calling 'as.resource.data.frame' on it
          DSI::datashield.assign.expr(conns = DSConnections[[i]],
                                      symbol = ResourcesToR$RTableName[j],
                                      expr = bquote(as.resource.data.frame(x = .(as.name(ResourceClientName)),      # Everything in '.(...)' gets evaluated before complete expression is created and passed
                                                                           strict = 'TRUE')),
                                      async = DS.async)

          # Add message about resource to R session mapping
          Messages$Assignment <- c(Messages$Assignment,
                                   Info = paste0("Site '", names(DSConnections)[i], "': Mapped resource '", ResourcesToR$ResourceName[j], "' to data.frame '", ResourcesToR$RTableName[j], "'."))
      }
  }


#-------------------------------------------------------------------------------
# Check if assignment on servers succeeded
#-------------------------------------------------------------------------------

  if (RunAssignmentChecks == TRUE)
  {
      BundledMessages <- list()

      # Loop through all tables to get info about assignment on servers
      for(tablename in ResourceNames.Mapping)
      {
          # Make sure assignment was successful on all servers
          ObjectStatus_Table <- ds.GetObjectStatus(ObjectName = paste0("P21.SDS.", tablename),
                                                   DSConnections = DSConnections,
                                                   DS.async = DS.async)

          # Add info about table assignment to Messages
          BundledMessages <- c(BundledMessages,
                               ObjectStatus_Table["ObjectValidity"])   # Must select list element 'ObjectValidity' this way to keep naming of vector and thus class 'Success', 'Warning' and so forth
      }

      # Turn list into (named) vector and add it to Messages
      Messages$Assignment <- c(Messages$Assignment,
                               purrr::list_c(BundledMessages))
  }


#-------------------------------------------------------------------------------
# Assign list 'P21.SourceDataSet' on all servers
#-------------------------------------------------------------------------------

  # Create list of vectors (one for each Site) containing names of actually existing data.frames
  ExistingSDSTables <- paste0("P21.SDS.", ResourceNames.Mapping) %>%
                            map(function(tablename)
                                {
                                    if (!is.na(tablename))
                                    {
                                        unlist(ds.exists(x = tablename, datasources = DSConnections))
                                    } else {
                                        return(NULL)
                                    }
                                }) %>%
                            set_names(paste0("P21.SDS.", ResourceNames.Mapping)) %>%
                            list_transpose() %>%
                            map(\(TableNames) names(TableNames[TableNames == TRUE]))

  # For every Site, consolidate all existing Source Data Set tables in one list object called "P21.SourceDataSet"
  ExistingSDSTables %>%
      purrr::iwalk(function(SDSTableNames, sitename)
                   {
                      # Note: Tables within list 'P21.SourceDataSet' are named WITHOUT prefix 'P21.SDS.'
                      dsFredaClient::ds.MakeList(ObjectNames = setNames(object = SDSTableNames,
                                                                        nm = str_remove(SDSTableNames, "P21.SDS.")),
                                                 OutputName = "P21.SourceDataSet",
                                                 DSConnections = DSConnections[sitename],
                                                 DS.async = DS.async)
                   })

  if (RunAssignmentChecks == TRUE)
  {
      # Make sure assignment of SourceDataSet was successful at all sites
      ObjectStatus_SourceDataSet <- ds.GetObjectStatus(ObjectName = "P21.SourceDataSet",
                                                    DSConnections = DSConnections,
                                                    DS.async = DS.async)

      # Add info about SourceDataSet assignment to Messages
      Messages$Assignment <- c(Messages$Assignment,
                               ObjectStatus_SourceDataSet$ObjectValidity)
  }


#-------------------------------------------------------------------------------
# Print and invisibly return Messages object
#-------------------------------------------------------------------------------

  # Print messages on console
  PrintMessages(Messages)

  # Return Messages invisibly
  invisible(Messages)
}
