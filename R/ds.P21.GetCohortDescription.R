
#' ds.P21.GetCohortDescription
#'
#' `r lifecycle::badge("stable")` \cr\cr
#' Obtain Site-specific and aggregated descriptive characteristics about the patient cohort to be analyzed.
#'
#' Linked to server-side \code{AGGREGATE} function \code{GetCohortDescriptionDS()}.
#'
#' @param DataSetName \code{string} - Name of Data Set object (list) on sites' servers, usually "SourceDataSet", "RefinedDataSet" or "EnrichedDataSet" - Default: "EnrichedDataSet"
#' @param Stage \code{string} - Indicating the transformation stage of the described data set, one of "Source" / "Refined" / "Enriched" - Default: "Enriched"
#' @param DSConnections \code{list} of \code{DSConnection} objects. This argument may be omitted if such an object is already uniquely specified in the global environment.
#' @param DS.async \code{logical} - Value of argument 'async' in \code{DSI::datashield.assign()} / \code{DSI::datashield.aggregate()} - Default: \code{dsFredaClient::Set.DSSettings$DS.async}
#'
#' @return A \code{list} containing descriptive statistics characterizing patient cohort:
#'         \itemize{\item CohortSize
#'                  \item CohortSizeOverTime
#'                  \item AgeDistribution
#'                  \item SexDistribution}
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
ds.P21.GetCohortDescription <- function(DataSetName = "P21.EnrichedDataSet",
                                        Stage = "Enriched",
                                        DSConnections = NULL,
                                        DS.async = dsFredaClient::Set.DSSettings$DS.async)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # DataSetName <- "EnrichedDataSet"
  # Stage <- "EDS"
  # DSConnections <- CCPConnections
  # DS.async <- FALSE

  # --- Argument Validation ---
  assert_that(is.string(DataSetName),
              is.string(Stage),
              is.flag(DS.async))

  # Check validity of 'DSConnections' or find them programmatically if none are passed
  DSConnections <- CheckDSConnections(DSConnections)

#-------------------------------------------------------------------------------


#-------------------------------------------------------------------------------
# Site returns
#-------------------------------------------------------------------------------

  # SiteReturns: Obtain descriptive data for each Site calling dsCCPhos::GetCohortDescriptionDS()
  SiteReturns <- DSI::datashield.aggregate(conns = DSConnections,
                                             expr = call("P21.GetCohortDescriptionDS",
                                                         DataSetName.S = DataSetName,
                                                         Stage.S = Stage),
                                             async = DS.async)

  # Transpose list (turning 'inside-out') for easier processing
  SiteReturns <- SiteReturns %>% list_transpose(simplify = FALSE)


#-------------------------------------------------------------------------------
# Cohort Size
#-------------------------------------------------------------------------------

# Cohort Size Summary (Cumulated Patient and Diagnosis Count)
#-------------------------------------------------------------------------------
  CohortSize.Sites <- SiteReturns$CohortSize %>%
                            list_rbind(names_to = "Site")

  CohortSize.All <- CohortSize.Sites %>%
                        summarize(PatientCount = sum(PatientCount),
                                  DiagnosisCount = sum(DiagnosisCount)) %>%
                        mutate(Site = "All",
                               DiagnosesPerPatient = DiagnosisCount / PatientCount)

  CohortSize <- CohortSize.Sites %>%
                    bind_rows(CohortSize.All)


# Cohort Size Time Series
#-------------------------------------------------------------------------------

  # Create coherent data.frame with Site-specific data
  CohortSize.OverTime.Sites <- SiteReturns$CohortSize.OverTime %>%
                                    list_rbind(names_to = "Site")

  # Get cumulated values
  CohortSize.OverTime.All <- CohortSize.OverTime.Sites %>%
                                  group_by(DiagnosisYear) %>%
                                      summarize(across(c(PatientCount, DiagnosisCount), ~ sum(.x, na.rm = TRUE))) %>%
                                  ungroup() %>%
                                  mutate(DiagnosesPerPatient = DiagnosisCount / PatientCount,
                                         Site = "All")

  # # Get time-point-specific median values across Sites
  # CohortSize.OverTime.Mean <- CohortSize.OverTime.Sites %>%
  #                                   group_by(DiagnosisYear) %>%
  #                                       summarize(across(c(PatientCount, DiagnosisCount), ~ mean(.x, na.rm = TRUE))) %>%
  #                                   ungroup() %>%
  #                                   mutate(DiagnosesPerPatient = DiagnosisCount / PatientCount,
  #                                          Site = "Mean")
  #
  # # Get time-point-specific median values across Sites
  # CohortSize.OverTime.Median <- CohortSize.OverTime.Sites %>%
  #                                   group_by(DiagnosisYear) %>%
  #                                       summarize(across(c(PatientCount, DiagnosisCount), ~ round(median(.x, na.rm = TRUE)))) %>%
  #                                   ungroup() %>%
  #                                   mutate(DiagnosesPerPatient = DiagnosisCount / PatientCount,
  #                                          Site = "Median")

  # Row-bind Site-specific and cumulated data
  CohortSize.OverTime <- CohortSize.OverTime.Sites %>%
                              bind_rows(CohortSize.OverTime.All)
                              # bind_rows(CohortSize.OverTime.Mean) %>%
                              # bind_rows(CohortSize.OverTime.Median)


#-------------------------------------------------------------------------------
# Age
#-------------------------------------------------------------------------------

  AgeDistribution.Sites <- SiteReturns$Age %>%
                                list_rbind(names_to = "Site")

  AgeDistribution.All <- AgeDistribution.Sites %>%
                              group_by(AgeGroup) %>%
                                  summarize(N = sum(N)) %>%
                              ungroup() %>%
                              mutate(Site = "All",
                                     Proportion = N / sum(N))

  AgeDistribution <- AgeDistribution.Sites %>%
                          bind_rows(AgeDistribution_All)


#-------------------------------------------------------------------------------
# Sex
#-------------------------------------------------------------------------------

  SexDistribution.Sites <- SiteReturns$Sex %>%
                                  list_rbind(names_to = "Site")

  SexDistribution.All <- SexDistribution.Sites %>%
                              group_by(Sex) %>%
                                  summarize(N = sum(N)) %>%
                              ungroup() %>%
                              mutate(Site = "All",
                                     Proportion = N / sum(N))

  SexDistribution <- SexDistribution.Sites %>%
                          bind_rows(SexDistribution_All)


#-------------------------------------------------------------------------------
  return(list(CohortSize = CohortSize,
              CohortSize.OverTime = CohortSize.OverTime,
              AgeDistribution = AgeDistribution,
              SexDistribution = SexDistribution))
}
