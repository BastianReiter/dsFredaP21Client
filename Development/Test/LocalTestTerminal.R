
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#   - Virtual DataSHIELD infrastructure for testing purposes -
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Install newest base DataSHIELD packages
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# devtools::install_github(repo = "datashield/dsBase")
# devtools::install_github(repo = "datashield/dsBaseClient")

# Install own DataSHIELD packages
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# devtools::install_github(repo = "BastianReiter/dsFreda")
# devtools::install_github(repo = "BastianReiter/dsFredaClient")
# devtools::install_github(repo = "BastianReiter/dsCCPhos")
# devtools::install_github(repo = "BastianReiter/dsCCPhosClient")
# devtools::install_github(repo = "BastianReiter/CCPhosApp")

# Install additional Datashield-packages
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# install.packages("dsTidyverse")
# install.packages("dsTidyverseClient")
#
# devtools::install_github("tombisho/dsSynthetic", dependencies = TRUE)
# devtools::install_github("tombisho/dsSyntheticClient", dependencies = TRUE)
#
# devtools::install_github("neelsoumya/dsSurvival")
# devtools::install_github("neelsoumya/dsSurvivalClient")



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Load required packages
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

library(dplyr)
library(dsBaseClient)
library(dsFredaP21Client)
library(dsFredaClient)
# library(dsTidyverseClient)
library(purrr)
library(resourcer)
library(stringr)
library(tibble)
library(tidyr)

# Print DataSHIELD errors right away
options(datashield.errors.print = TRUE)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Establish Connections to virtual Sites using dsCCPhosClient::ConnectToVirtualCCP()
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#TestData <- readRDS("../dsCCPhos/Development/Data/RealData/CCPRealData_Frankfurt.rds")
TestData <- readRDS("../Data/CCP/CCPTestData2026.rds")

# Definition of resources pointing to csv-files containing P21 data
Resource.FAB.csv <- resourcer::newResource(name = "Resource.FAB.csv",
                                           #url = "file://./Development/Test/DummyData.csv",
                                           url = "file://localhost/C:/ARBEIT Lokal/Data/P21/FAB.csv",
                                           format = "csv")
Resource.Fall.csv <- resourcer::newResource(name = "Resource.Fall.csv",
                                           #url = "file://./Development/Test/DummyData.csv",
                                           url = "file://localhost/C:/ARBEIT Lokal/Data/P21/Fall.csv",
                                           format = "csv")
Resource.ICD.csv <- resourcer::newResource(name = "Resource.ICD.csv",
                                           #url = "file://./Development/Test/DummyData.csv",
                                           url = "file://localhost/C:/ARBEIT Lokal/Data/P21/ICD.csv",
                                           format = "csv")
Resource.OPS.csv <- resourcer::newResource(name = "Resource.OPS.csv",
                                           #url = "file://./Development/Test/DummyData.csv",
                                           url = "file://localhost/C:/ARBEIT Lokal/Data/P21/OPS.csv",
                                           format = "csv")


CCPConnections <- dsCCPhosClient::ConnectToVirtualCCP(CCPData = TestData,
                                                      NumberOfSites = 3,
                                                      NumberOfPatientsPerSite = 1000,
                                                      AddedDsPackages = c("dsTidyverse",
                                                                          "dsFredaP21"),
                                                      Resources = list(FAB = Resource.FAB.csv,
                                                                       Fall = Resource.Fall.csv,
                                                                       ICD = Resource.ICD.csv,
                                                                       OPS = Resource.OPS.csv))

CCPProcessing <- dsCCPhosClient::CCP.PreprocessingQuickRun(MetaDataKey = "26e007815c68f4b3dbb5f9c0c218eb505a3ea1c485e96659")


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Check Site requirements using dsCCPhosClient::CheckSiteRequirements()
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#dsCCPhosClient::CheckSiteRequirements()


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Load P21 Source Data Set (SDS) from resources to R sessions on sites' servers
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

P21.LoadSourceDataSet(SiteSpecifications = NULL)


dsFredaClient::ds.PrepareSourceData(SourceDataSetName = "P21.SourceDataSet",
                                    FREDAModulePointer = "dsFredaP21::FREDAModule.P21",
                                    SDSTableNames = dsFredaP21Client::FREDAModule.P21$MetaData$Tables$TableName.Refined,
                                    FeatureNames.Dictionary = list(Case = c("Aufnahmegrund" = NA,      # Fix termini that could otherwise be falsely classified by Fuzzy String Matching
                                                                            "Geburtsmonat" = NA),
                                                                   DiagnosisICD = c("icd_lokalisation" = "Lokalisation",
                                                                                    "diagnosensicherheit" = NA),
                                                                   Department = c(FAB = "Fachabteilung")),
                                    FeatureNames.FuzzyStringMatching.Run = TRUE,
                                    FeatureNames.FuzzyStringMatching.PreferredMethod = "jw",
                                    FeatureNames.FuzzyStringMatching.Tolerance = 0.2,
                                    AddIDFeature.Do = TRUE,
                                    AddIDFeature.IDFeatureName = "ID",
                                    AddIDFeature.OverwriteExistingIDFeature = FALSE,
                                    Conversion.IntoCharacter = "All",
                                    Conversion.IntoDate = list(.All = c("%Y%m%d", "%Y-%m-%d", "%Y%m%d%H%M")),
                                    Conversion.IntoPOSIXct = list(.All = c("%Y%m%d%H%M")),
                                    RecodeFeatureNames = TRUE)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Check SDS tables for existence and completeness
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

P21.SDSTableCheck <- ds.GetDataSetCheck(DataSetName = "P21.SourceDataSet",
                                        FREDAModulePointer = "dsFredaP21::FREDAModule.P21",
                                        Stage = "Source")

dsFredaGUI::ds.Widget.DataSetCheck(SDSCheckData = P21.SDSTableCheck)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Optionally: Draw random sample from Source Data Set on sites' servers
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# ds.P21.DrawSample(SourceDataSetName = "P21.SourceDataSet",
#                   SampleSize = 5000,
#                   SampleName = "P21.SourceDataSet")


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Transform Source Data Set (SDS) into Refined Data Set (RDS)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Transform Source Data Set (SDS) into Refined Data Set (RDS) (using default settings)
dsFredaClient::ds.RefineData(SourceDataSetName = "P21.SourceDataSet",
                             FREDAModulePointer = "dsFredaP21::FREDAModule.P21")

P21.RDSTableCheck <- ds.GetDataSetCheck(DataSetName = "P21.RefinedDataSet",
                                        FREDAModulePointer = "dsFredaP21::FREDAModule.P21",
                                        Stage = "Refined")

dsFredaGUI::ds.Widget.RefinementReport(FREDAModulePointer = "dsFredaP21::FREDAModule.P21")

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Further Processing of P21 data
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Trigger server-side ASSIGN function 'P21.LinkToCCPDS'
# This creates a data.frame on sites' servers that maps all CCP DiagnosisIDs to a reference P21 CaseID if possible
DSI::datashield.assign(conns = CCPConnections,
                       symbol = "CCP.P21.Link",
                       value = call("P21.LinkToCCPDS",
                                     P21RDSName.S = "P21.RefinedDataSet",
                                     CCPEDSName.S = "CCP.EnrichedDataSet",
                                     Tolerance.DischargeToDiagnosis.S = 30,
                                     Tolerance.DiagnosisToAdmission.S = 30))


# Create data.frame on sites' servers containing info on (Co)morbidity Assessment
ds.P21.AssessComorbidity(DiagnosisData = "P21.RDS.DiagnosisICD",
                         DiagnosticCodeFeature = "ICD10Code",
                         IDFeature = "CaseID",
                         Arg.map = "elixhauser_icd10_quan",
                         Arg.weights = "vw",
                         OutputName = "P21.Comorbidity")
                         #IgnoredCategories = c("canc", "metacanc"))


# Attach 'PatientID' from 'P21.RDS.Case' to 'P21.Comorbidity'
ds.JoinTables(TableNameA = "P21.Comorbidity",
              TableNameB = "P21.RDS.Case",
              ByStatement = "CaseID",
              OutputName = "P21.Comorbidity")

# Link CCP Diagnosis ID with P21 case-specific comorbidity assessment
ds.JoinTables(TableNameA = "CCP.P21.Link",
              TableNameB = "P21.Comorbidity",
              ByStatement = "PatientID, ReferenceP21CaseID == CaseID",
              OutputName = "CCP.Comorbidity")

# Add comorbidity assessment to 'CCP.EDS.Diagnosis'
ds.JoinTables(TableNameA = "CCP.EDS.Diagnosis",
              TableNameB = "CCP.Comorbidity",
              ByStatement = "PatientID, DiagnosisID",
              OutputName = "CCP.EDS.Diagnosis")




ds.GetSampleStatistics(TableName = "CCP.EDS.Diagnosis",
                       FeatureName = "ComorbidityScore")


FredaGUI::Widget.SiteExplorer()

# Run ds.EnrichData
# ds.P21.EnrichData(RefinedDataSetName = "P21.RefinedDataSet",
#                    OutputName = "P21.EnrichmentOutput")
#
# EDSTableCheck <- ds.GetDataSetCheck(DataSetName = "EnrichedDataSet")




#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Get overview of objects in sites' workspaces
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# - Using dsCCPhosClient::GetSiteWorkspaceInfo() and dsCCPhosClient::ds.GetObjectMetaData()
#-------------------------------------------------------------------------------

# Collect comprehensive information about all workspace objects
SiteWorkspaceInfo <- GetSiteWorkspaceInfo(DSConnections = CCPConnectionsW)

# Overview of all objects in sites' R server sessions
View(SiteWorkspaceInfo$Overview)

# Detailed meta data of a particular object (also part of SiteWorkspaceInfo)
ObjectMetaData <- ds.GetObjectMetaData(ObjectName = "RDS_Patient")

# Explore Object meta data: Structural overview
View(ObjectMetaData$SiteA$Structure)

# Get type of feature 'PatientID'
ObjectMetaData$FirstEligible$DataTypes["PatientID"]


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Process EDS tables
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


# dsTidyverse
# ds.filter(df.name = "EDS_Patient",
#           tidy_expr = list(CountDiagnoses == 1),
#           newobj = "EDS_Patient_OneDiagnosis")
#
#
# ds.filter(df.name = "EDS_Patient",
#           tidy_expr = list(Gender == "Female"),
#           newobj = "EDS_Patient_OneDiagnosis")






Messages <- ds.JoinTables(TableNameA = "EDS_Patient_OneDiagnosis",
                          TableNameB = "EDS_Diagnosis",
                          ByStatement = "PatientID",
                          OutputName = "AnalysisDataSet")



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Data Exploration
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

CohortDescription <- dsCCPhosClient::ds.CCP.GetCohortDescription(DataSetName = "CCP.EnrichedDataSet",
                                                                 Stage = "Enriched")



# Transform data into display-friendly time series tables using auxiliary function 'DisplayTimeSeries()'
PatientCount.TimeSeries <- DisplayTimeSeries(TimeSeriesData = CohortDescription$CohortSize.OverTime,
                                             TimePointFeature = "DiagnosisYear",
                                             ValueFeature = "PatientCount",
                                             GroupingFeature = "Site",
                                             IncludeMissingTimePoints = TRUE)

Plot <- CohortDescription$CohortSize_OverTime %>%
            filter(Site != "All") %>%
            MakeColumnPlot(XFeature = DiagnosisYear,
                           YFeature = PatientCount,
                           GroupingFeature = Site)


Plot <- CohortDescription$SexDistribution %>%
            filter(Site != "All") %>%
            MakeColumnPlot(XFeature = Sex,
                           YFeature = N,
                           GroupingFeature = Site)

Plot <- CohortDescription$AgeDistribution %>%
            filter(Site != "All") %>%
            MakeColumnPlot(XFeature = AgeGroup,
                           YFeature = N,
                           GroupingFeature = Site)



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Perform exemplary analyses
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


Test <- ds.GetCrossTab(TableName = "EDS.Patient",
                       FeatureNames = c("Sex", "LastVitalStatus", "CountDiagnoses"),
                       RemoveNA = TRUE)

ds.MutateTable(TableName = "EDS_Diagnosis",
               MutateExpression = "UICCStageClassification = case_when(str_starts(TNM_T, '3') ~ 'III', .default = '<NA>')",
               OutputName = "TestUICC")


ds.names("TestUICC")


Test <- dsBaseClient::ds.corTest(x = "AnalysisDataSet$PatientAgeAtDiagnosis",
                                 y = "AnalysisDataSet$TimeDiagnosisToDeath")


Test <- dsBaseClient::ds.glm()





Test <- ds.GetTTEModel(TableName = "AnalysisDataSet",
                       TimeFeature = "TimeFollowUp",
                       EventFeature = "IsDocumentedDeceased",
                       ModelType = "survfit",
                       CovariateA = "UICCStageCategory",
                       #CovariateB = "UICCStageCategory",
                       MinFollowUpTime = 20)

library(ggplot2)
library(ggsurvfit)

Test$SiteC %>%
    ggsurvfit()


Test <- ds.GetFeatureInfo(TableName = "AnalysisDataSet",
                          FeatureName = "TNM_T")

Test <- ds.GetSampleStatistics(TableName = "AnalysisDataSet",
                               MetricFeatureName = "PatientAgeAtDiagnosis")

Test <- ds.GetFrequencyTable(TableName = "EDS_Diagnosis",
                             FeatureName = "TNM_T",
                             MaxNumberCategories = 20)

RelativeFrequencies <- Test$RelativeFrequencies %>%
                            mutate(across(-Site, ~ paste0("(", round(.x * 100, 0), "%)")))

TableData <- Test$AbsoluteFrequencies %>%
                  mutate(across(everything(), as.character)) %>%
                  bind_rows(RelativeFrequencies) %>%
                  group_by(Site) %>%
                      summarize(across(everything(), ~ paste0(.x, collapse = "  ")))


library(ggplot2)

PlotData <- Test$AbsoluteFrequencies %>%
                pivot_longer(cols = -Site,
                             names_to = "Value",
                             values_to = "AbsoluteFrequency") %>%
                filter(Site != "All")

Plot <- ggplot(data = as.data.frame(PlotData),
               mapping = aes(fill = Site,
                             x = Value,
                             y = AbsoluteFrequency)) +
            geom_bar(position = "stack",
                     stat = "identity")

Plot <- MakeColumnPlot(DataFrame = PlotData,
                       XFeature = Value,
                       YFeature = AbsoluteFrequency,
                       GroupingFeature = Site)



Test <- ExploreFeature(TableName = "AnalysisDataSet",
                       FeatureName = "TimeDiagnosisToDeath")




ds.GetObjectMetaData(ObjectName = "EnrichmentOutput")


ds.mean(x = "EDS_Patients$PatientAgeAtDiagnosis",
        datasources = CCPConnections)


MetaData_EDS_Patients <- ds.GetObjectMetaData(ObjectName = "EDS_Patients")

View(MetaData_EDS_Patients$SiteA$ContentOverview)


SampleStatistics <- ds.GetSampleStatistics(TableName = "EDS_Patients",
                                           MetricFeatureName = "PatientAgeAtDiagnosis")


TestPlot <- MakeBoxPlot(SampleStatistics = SampleStatistics,
                        AxisTitle_y = "Patient age at diagnosis",
                        FillPalette = c("All" = CCPhosColors$MediumGrey,
                                        "SiteA" = CCPhosColors$Primary,
                                        "SiteB" = CCPhosColors$Secondary,
                                        "SiteC" = CCPhosColors$Tertiary))

TestPlot


# dsSurvivalClient::ds.Surv(time = "EDS_Patients$TimeFollowUp",
#                           event = "EDS_Patients$IsDocumentedDeceased",
#                           objectname = "TestSurv",
#                           datasources = CCPConnections)
#
# dsSurvivalClient::ds.survfit(formula = 'TestSurv',
#                              object = "TestSurvfit")



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Log out from all Sites
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

DSI::datashield.logout(CCPConnections)






# Generate synthetic data using package dsSynthetic (which in turn makes use of packages synthpop and simstudy)

# library(dsSyntheticClient)
#
# SyntheticData <- ds.syn(data = "Diagnosis")
#
#                         method = "cart",
#                         m = 1,
#                         seed = 123)
#
# SyntheticData <- SyntheticData$SiteTotal$Warning
#
#
# SyntheticData



#OpalDB_A <- dsCCPhos::MakeTestDB(CCPTestData_A)
#res_CCPTestData_A <- resourcer::newResource(name = "CCPTest")
#resourcer::PostgresResourceConnector$new()

# res_CCPTestData_A <- resourcer::newResource(name = "CCPTestData",
#                                             url = "file://./Development/Data/RealData/CCPTestData_A.RData",
#                                             format = "list")

#Test <- resourcer::FileResourceGetter$new()
