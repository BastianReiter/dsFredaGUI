
#' ds.Widget.RefinementReport
#'
#' Launch a Shiny app that serves as GUI for Refinement Report data.
#'
#' @param RefinementReport \code{list}
#' @param FREDAModulePointer Optional \code{string} - Expression pointing to a FREDA Module object, which contains meta data and processing settings (Examples: 'dsCCPhos::FREDAModule.CCP' / 'dsFredaP21::FREDAModule.P21')
#' @param DSConnections \code{list} of \code{DSConnection} objects
#' @param DS.async \code{logical} - Value of argument 'async' in \code{DSI::datashield.assign()} / \code{DSI::datashield.aggregate()} - Default: \code{FALSE}
#' @param RunAutonomously \code{logical} indicating whether the Shiny app is hosted by a background process (default) available as a URL via web browsers or - if set to \code{FALSE} - is hosted by the current running R session.
#' @param RunInViewer \code{logical} indicating whether the Shiny app should be run in the RStudio Viewer pane (Default: \code{FALSE})
#' @param EndProcessWhenClosingApp \code{logical} indicating whether the background process that runs the Shiny app (if it runs autonomously) should end when the app is closed (default) or should be preserved, in which case the process should be ended manually.
#'
#' @return If 'RunAutonomously' is set to \code{TRUE} this function can return the background process to make it assignable to an R symbol. Otherwise it will run/return a \code{shinyApp} object.
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
ds.Widget.RefinementReport <- function(#--- Arguments for app itself ---
                                       RefinementReport = NULL,
                                       FREDAModulePointer = NULL,
                                       DSConnections = NULL,
                                       DS.async = FALSE,
                                       #--- Arguments for app wrapper ---
                                       EndProcessWhenClosingApp = TRUE,
                                       RunAutonomously = FALSE,
                                       RunInViewer = FALSE,
                                       ...)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # RefinementReport <- RefinementReport
  # DSConnections <- CCPConnections
  # DS.async <- FALSE
  # EndProcessWhenClosingApp <- TRUE
  # RunAutonomously <- FALSE
  # RunInViewer <- FALSE

  # --- Argument Validation ---
  assert_that(is.flag(DS.async),
              is.flag(EndProcessWhenClosingApp),
              is.flag(RunAutonomously),
              is.flag(RunInViewer))

  if (!is.null(RefinementReport)) assert_that(is.list(RefinementReport))

#-------------------------------------------------------------------------------

  # If no RefinementReport data is passed, get it programmatically
  if (is.null(RefinementReport))
  {
      # Check if a 'FREDAModulePointer' string has been passed
      assert_that(is.string(FREDAModulePointer))

      # Check validity of 'DSConnections' or find them programmatically if none are passed
      DSConnections <- CheckDSConnections(DSConnections)

      RefinementReport <- dsFredaClient::ds.GetRefinementReport(FREDAModulePointer = FREDAModulePointer,
                                                                DSConnections = DSConnections,
                                                                DS.async = DS.async)
  }

#-------------------------------------------------------------------------------

  # Call FREDA GUI widget
  FredaGUI::Widget.RefinementReport(RefinementReport = RefinementReport,
                                    RunAutonomously = RunAutonomously,
                                    RunInViewer = RunInViewer,
                                    EndProcessWhenClosingApp = EndProcessWhenClosingApp)

}
