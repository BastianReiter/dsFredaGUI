
#' ds.Widget.DataSetCheck
#'
#' Launch a Shiny app that facilitates interpretation of data set check reports
#'
#' @param DSConnections \code{list} of \code{DSConnection} objects
#' @param RunAutonomously \code{logical} indicating whether the Shiny app is hosted by a background process (default) available as a URL via web browsers or - if set to \code{FALSE} - is hosted by the current running R session.
#' @param RunInViewer \code{logical} indicating whether the Shiny app should be run in the RStudio Viewer pane (Default: \code{FALSE})
#' @param EndProcessWhenClosingApp \code{logical} indicating whether the background process that runs the Shiny app (if it runs autonomously) should end when the app is closed (default) or should be preserved, in which case the process should be ended manually.
#'
#' @return When 'RunAutonomously' is set to \code{TRUE} this function can return the background process to make it assignable to an R symbol. Otherwise it will run/return a \code{shinyApp} object.
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
ds.Widget.DataSetCheck <- function(#--- Arguments for app itself ---
                                   SDSCheckData = NULL,
                                   RDSCheckData = NULL,
                                   EDSCheckData = NULL,
                                   DSConnections = NULL,
                                   #--- Arguments for app wrapper ---
                                   EndProcessWhenClosingApp = TRUE,
                                   RunAutonomously = FALSE,
                                   RunInViewer = FALSE,
                                   ...)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # DSConnections <- CCPConnections
  # ServerWorkspaceInfo <- dsFredaClient::GetServerWorkspaceInfo(DSConnections = DSConnections)

  # --- Argument Validation ---
  assert_that(is.flag(EndProcessWhenClosingApp),
              is.flag(RunAutonomously),
              is.flag(RunInViewer))

  if (!is.null(SDSCheckData)) assert_that(is.list(SDSCheckData))
  if (!is.null(RDSCheckData)) assert_that(is.list(RDSCheckData))
  if (!is.null(EDSCheckData)) assert_that(is.list(EDSCheckData))

#-------------------------------------------------------------------------------

  # If no report data is passed, get it programmatically
  if (is.null(SDSCheckData) & is.null(RDSCheckData) & is.null(EDSCheckData))
  {
      # Check validity of 'DSConnections' or find them programmatically if none are passed
      DSConnections <- CheckDSConnections(DSConnections)

      SDSCheckData <- dsFredaClient::ds.GetDataSetCheck(DataSetName = "CCP.SourceDataSet",
                                                        Module = "CCP",
                                                        Stage = "Source",
                                                        DSConnections = DSConnections)

      RDSCheckData <- dsFredaClient::ds.GetDataSetCheck(DataSetName = "CCP.RefinedDataSet",
                                                        Module = "CCP",
                                                        Stage = "Refined",
                                                        DSConnections = DSConnections)

      EDSCheckData <- dsFredaClient::ds.GetDataSetCheck(DataSetName = "CCP.EnrichedDataSet",
                                                        Module = "CCP",
                                                        Stage = "Enriched",
                                                        DSConnections = DSConnections)
  }

#-------------------------------------------------------------------------------

  # Call FREDA GUI widget
  FredaGUI::Widget.DataSetCheck(SDSCheckData = SDSCheckData,
                                RDSCheckData = RDSCheckData,
                                EDSCheckData = EDSCheckData,
                                RunAutonomously = RunAutonomously,
                                RunInViewer = RunInViewer,
                                EndProcessWhenClosingApp = EndProcessWhenClosingApp)

}
