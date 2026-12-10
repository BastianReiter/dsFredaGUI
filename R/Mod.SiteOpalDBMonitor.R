

# --- MODULE: SiteOpalDBMonitor ---

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Module UI component
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @noRd
#-------------------------------------------------------------------------------
Mod.SiteOpalDBMonitor.UI <- function(id)
#-------------------------------------------------------------------------------
{
  ns <- NS(id)

  div(id = ns("SiteOpalDBMonitorContainer"),
      #class = "ui scrollable segment",
      style = "height: 100%;
               overflow: auto;",

      uiOutput(outputId = ns("SiteOpalDBMonitor")))
}



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Module server component
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @noRd
#-------------------------------------------------------------------------------
Mod.SiteOpalDBMonitor.Server <- function(id)
#-------------------------------------------------------------------------------
{
  moduleServer(id,
               function(input, output, session)
               {
                  output$SiteOpalDBMonitor <- renderUI({  req(session$userData$SiteOpalDBInfo())

                                                            # Modify table data
                                                            TableData <- session$userData$SiteOpalDBInfo() %>%
                                                                              select(-CheckOpalTableAvailability)

                                                            if (!is.null(TableData))
                                                            {
                                                               DataFrameToHtmlTable(DataFrame = TableData,
                                                                                    ColContentHorizontalAlign = "center",
                                                                                    ColumnLabels = c(SiteName = "Site"),
                                                                                    SemanticTableCSSClass = "ui small compact celled structured table",
                                                                                    TurnLogicalsIntoIcons = TRUE)
                                                            }
                                                          })
               })
}

