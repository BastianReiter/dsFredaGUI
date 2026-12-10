
#' MainServerComponent
#'
#' Main server component of FredaApp
#'
#' @return Returns the main server function for the Shiny app
#'
#' @noRd
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
MainServerComponent <- function(TestData = NULL,
                                SDSCheckData = NULL,
                                RDSCheckData = NULL,
                                EDSCheckData = NULL,
                                RefinementReport = NULL,
                                DSConnections = NULL,
                                SiteSpecifications = NULL,
                                SiteWorkspaceInfo = NULL)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # Main server function
  function(input, output, session)
  {
    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # General settings
    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    # Initiate router to enable multi-page appearance
    shiny.router::router_server()

    # Hide waiter loading screen after initial app load has finished
    waiter::waiter_hide()

    # Initialize global objects
    session$userData$EDSCheckData <- reactiveVal(NULL)
    session$userData$RDSCheckData <- reactiveVal(NULL)
    session$userData$Checkpoints <- reactiveVal(NULL)
    session$userData$RefinementReport <- reactiveVal(NULL)
    session$userData$DSConnections <- reactiveVal(NULL)
    session$userData$SDSCheckData <- reactiveVal(NULL)
    session$userData$SiteOpalDBInfo <- reactiveVal(NULL)
    session$userData$SiteSpecifications <- reactiveVal(NULL)
    session$userData$SiteWorkspaceInfo <- reactiveVal(NULL)

    session$userData$TestData <- NULL


    # --- Call module: Initialize ---
    # Assigns content to session$userData objects at app start
    Mod.Initialize(id = "Initialize",
                   EDSCheckData = EDSCheckData,
                   TestData = TestData,
                   RDSCheckData = RDSCheckData,
                   RefinementReport = RefinementReport,
                   DSConnections = DSConnections,
                   SDSCheckData = SDSCheckData,
                   SiteSpecifications = SiteSpecifications,
                   SiteWorkspaceInfo = SiteWorkspaceInfo)


    # Initialize menu behavior
    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    SelectedMainMenuItem <- reactiveVal("Start")

    shinyjs::onclick(id = "MenuItem_Start", expr = SelectedMainMenuItem("Start"))
    shinyjs::onclick(id = "MenuItem_Settings", expr = SelectedMainMenuItem("Settings"))
    shinyjs::onclick(id = "MenuItem_Prepare", expr = SelectedMainMenuItem("Prepare"))
    shinyjs::onclick(id = "MenuItem_Explore", expr = SelectedMainMenuItem("Explore"))
    shinyjs::onclick(id = "MenuItem_Analyze", expr = SelectedMainMenuItem("Analyze"))
    shinyjs::onclick(id = "MenuItem_Export", expr = SelectedMainMenuItem("Export"))


    # Observers: Main menu item selected
    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # - Change main menu item appearance when selected

    observe({ shinyjs::toggleCssClass(class = "active",
                                      id = "MenuItem_Start",
                                      condition = (SelectedMainMenuItem() == "Start")) })

    observe({ shinyjs::toggleCssClass(class = "active",
                                      id = "MenuItem_Settings",
                                      condition = (SelectedMainMenuItem() == "Settings")) })

    observe({ shinyjs::toggleCssClass(class = "active",
                                      id = "MenuItem_Prepare",
                                      condition = (SelectedMainMenuItem() == "Prepare")) })

    observe({ shinyjs::toggleCssClass(class = "active",
                                      id = "MenuItem_Explore",
                                      condition = (SelectedMainMenuItem() == "Explore")) })

    observe({ shinyjs::toggleCssClass(class = "active",
                                      id = "MenuItem_Analyze",
                                      condition = (SelectedMainMenuItem() == "Analzye")) })

    observe({ shinyjs::toggleCssClass(class = "active",
                                      id = "MenuItem_Export",
                                      condition = (SelectedMainMenuItem() == "Export")) })



    # --- Call module: Connection Status ---
    Mod.ConnectionStatus.Server(id = "ConnectionStatus")


    output$ProjectNameOutput <- renderUI({ "" })
                                            # h3(style = "color: white;",
                                            #   paste0("Project: ", session$userData$ProjectName())) })

    # For testing purposes: Arbitrary text monitor element
    output$TestMonitor <- renderText({
                                        #req(session$userData$SiteSpecifications())
                                        #paste(names(session$userData$SiteSpecifications()), collapse = ", ")

                                     })



    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # Page 'Start'
    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    # --- Call module: Login ---
    Mod.Login.Server(id = "Login")



    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # Page 'Prepare'
    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    # --- Set up processing steps feedback ---

    StatusConnected <- reactiveVal(FALSE)
    StatusSiteRequirementsChecked <- Mod.ProcessingTerminal.Server(id = "CheckSiteRequirements")
    StatusDataLoaded <- Mod.ProcessingTerminal.Server(id = "LoadData")
    StatusDataRefined <- Mod.ProcessingTerminal.Server(id = "RefineData")
    StatusDataEnriched <- Mod.ProcessingTerminal.Server(id = "EnrichData")

    SelectedProcessingStep <- reactiveVal("None")

    observe({ if (is.list(session$userData$DSConnections())) { StatusConnected(TRUE) }
              else { StatusConnected(FALSE) } })


    # --- Call module: Site Checkpoints ---
    Mod.Checkpoints.Server("Checkpoints")

    # --- Call module: Site Opal DB Monitor ---
    Mod.SiteOpalDBMonitor.Server("ServerOpalDBMonitor")

    # --- Call module: Site Explorer ---
    Mod.SiteExplorer.Server("Prepare-SiteExplorer")

    # --- Call modules: DataSet Monitors ---
    Mod.DataSetCheck.Server("SDSCheck", DataSetCheckData = session$userData$SDSCheckData)
    Mod.DataSetCheck.Server("RDSCheck", DataSetCheckData = session$userData$RDSCheckData)
    Mod.DataSetCheck.Server("EDSCheck", DataSetCheckData = session$userData$EDSCheckData)

    # --- Call module: Report.Counter ---
    Mod.Report.Counter.Server("Report.Counter")

    # --- Call module: Report.DataHarmonization ---
    Mod.Report.DataHarmonization.Server("Report.DataHarmonization")


    MakeStep <- function(IconClass = "",
                         HeaderText = "",
                         DescriptionText = "")
    {
        div(class = "ui segment StepInaccessible",
            shiny.semantic::split_layout(style = "background: none;
                                                  justify-content: start;
                                                  align-items: center;
                                                  grid-template-columns: auto auto;",
                                         shiny.semantic::icon(class = paste0("big ", IconClass),
                                                              style = "margin: 10px;"),
                                         div(h4(HeaderText),
                                             DescriptionText)))
    }


    InitiateStepJS <- function(StepID)
    {
        # Disable mouse hover behavior
        shinyjs::removeEvent(event = "hover",
                             id = StepID)

        # Disable click event
        shinyjs::removeEvent(event = "click",
                             id = StepID)


        # shinyjs::onevent("hover",
        #                  id = StepID,
        #                  expr = { shinyjs::toggleCssClass(selector = paste0("#", StepID, " > div"), class = "StepHover") })
        #
        # shinyjs::onclick(id = StepID,
        #                  expr = { if (StepID == "Step_CheckSiteRequirements") { SelectedProcessingStep("CheckSiteRequirements") }
        #                           if (StepID == "Step_LoadData") { SelectedProcessingStep("LoadData") }
        #                           if (StepID == "Step_RefineData") { SelectedProcessingStep("RefineData") }
        #                           if (StepID == "Step_EnrichData") { SelectedProcessingStep("EnrichData") } })
    }





    ToggleStepState <- function(StepID,
                                StepState = "Inaccessible")
    {
        if (StepState == "Inaccessible")
        {
            shinyjs::addCssClass(selector = paste0("#", StepID, " > div"), class = "StepInaccessible")
            shinyjs::removeCssClass(selector = paste0("#", StepID, " > div"), class = "StepAccessible")
            shinyjs::removeCssClass(selector = paste0("#", StepID, " > div"), class = "StepSelected")
            shinyjs::removeCssClass(selector = paste0("#", StepID, " > div"), class = "StepCompleted")

            # Disable mouse hover behavior
            shinyjs::removeEvent(event = "hover",
                                 id = StepID)

            # Disable click event
            shinyjs::removeEvent(event = "click",
                                 id = StepID)
        }

        if (StepState == "Accessible")
        {
            shinyjs::removeCssClass(selector = paste0("#", StepID, " > div"), class = "StepInaccessible")
            shinyjs::addCssClass(selector = paste0("#", StepID, " > div"), class = "StepAccessible")

            # Enable mouse hover behavior
            shinyjs::onevent("hover",
                         id = StepID,
                         expr = { shinyjs::toggleCssClass(selector = paste0("#", StepID, " > div"), class = "StepHover") })

            # Enable click event
            shinyjs::onclick(id = StepID,
                             expr = { if (StepID == "Step_CheckSiteRequirements") { SelectedProcessingStep("CheckSiteRequirements") }
                                      if (StepID == "Step_LoadData") { SelectedProcessingStep("LoadData") }
                                      if (StepID == "Step_RefineData") { SelectedProcessingStep("RefineData") }
                                      if (StepID == "Step_EnrichData") { SelectedProcessingStep("EnrichData") } })
        }

        if (StepState == "Selected")
        {
            shinyjs::removeCssClass(selector = paste0("#", StepID, " > div"), class = "StepInaccessible")
            shinyjs::removeCssClass(selector = paste0("#", StepID, " > div"), class = "StepAccessible")
            shinyjs::addCssClass(selector = paste0("#", StepID, " > div"), class = "StepSelected")
        }
    }



    ToggleStepCompletion <- function(StepID,
                                     StepCompleted = FALSE,
                                     IconClass = "question")
    {
        if (StepCompleted == TRUE)
        {
            # Add class "StepCompleted" to div
            shinyjs::removeCssClass(selector = paste0("#", StepID, " > div"), class = "StepInaccessible")
            shinyjs::removeCssClass(selector = paste0("#", StepID, " > div"), class = "StepAccessible")
            shinyjs::addCssClass(selector = paste0("#", StepID, " > div"), class = "StepCompleted")
            # Set icon to green check
            shinyjs::removeCssClass(selector = paste0("#", StepID, " i"), class = IconClass)
            shinyjs::addCssClass(selector = paste0("#", StepID, " i"), class = "green check")
        }
        else
        {
            # Remove class "StepCompleted" from div
            shinyjs::removeCssClass(selector = paste0("#", StepID, " > div"), class = "StepCompleted")
            # (Re-)Set icon according to passed IconClass
            shinyjs::addCssClass(selector = paste0("#", StepID, " i"), class = IconClass)
            shinyjs::removeCssClass(selector = paste0("#", StepID, " i"), class = "green check")
        }
    }



    ToggleTerminal <- function(TerminalID)
    {
        shinyjs::hideElement(selector = "#TerminalContainer > div")      # Hide every <div> in TerminalContainer (see UIPagePrepare())
        shinyjs::showElement(id = TerminalID,
                             anim = TRUE,
                             animType = "fade",
                             time = 0.2)
    }



    output$Step_Connect <- renderUI({ MakeStep(IconClass = "door open",
                                               HeaderText = "Connect to CCP") })

    output$Step_CheckSiteRequirements <- renderUI({ MakeStep(IconClass = "glasses",
                                                               HeaderText = "Check Site requirements") })

    output$Step_LoadData <- renderUI({ MakeStep(IconClass = "database",
                                                HeaderText = "Load source data",
                                                DescriptionText = "From Opal DB into R session") })

    output$Step_RefineData <- renderUI({ MakeStep(IconClass = "wrench",
                                                  HeaderText = "Data Refinement",
                                                  DescriptionText = "Transform source into refined data") })

    output$Step_EnrichData <- renderUI({ MakeStep(IconClass = "magic",
                                                   HeaderText = "Data Enrichment",
                                                   DescriptionText = "Transform into enriched data") })



    # Observers: Procession step selected
    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # - Change Step appearance when selected

    observe({ shinyjs::toggleCssClass(class = "StepSelected",
                                      selector = "#Step_CheckSiteRequirements > div",
                                      condition = (SelectedProcessingStep() == "CheckSiteRequirements")) })

    observe({ shinyjs::toggleCssClass(class = "StepSelected",
                                      selector = "#Step_LoadData > div",
                                      condition = (SelectedProcessingStep() == "LoadData")) })

    observe({ shinyjs::toggleCssClass(class = "StepSelected",
                                      selector = "#Step_RefineData > div",
                                      condition = (SelectedProcessingStep() == "RefineData")) })

    observe({ shinyjs::toggleCssClass(class = "StepSelected",
                                      selector = "#Step_EnrichData > div",
                                      condition = (SelectedProcessingStep() == "EnrichData")) })


    # Toggle visibility of terminals when selection of processing step occurs
    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    observe({ if (SelectedProcessingStep() == "CheckSiteRequirements") { ToggleTerminal("Terminal_CheckSiteRequirements") }
              if (SelectedProcessingStep() == "LoadData") { ToggleTerminal("Terminal_LoadData") }
              if (SelectedProcessingStep() == "RefineData") { ToggleTerminal("Terminal_RefineData") }
              if (SelectedProcessingStep() == "EnrichData") { ToggleTerminal("Terminal_EnrichData") } }) %>% bindEvent(SelectedProcessingStep())



    # Observers: Procession step completed
    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    observe({ ToggleStepCompletion(StepID = "Step_Connect",
                                   StepCompleted = StatusConnected(),
                                   IconClass = "door open")
              ToggleStepState(StepID = "Step_CheckSiteRequirements",
                              StepState = "Accessible") }) %>% bindEvent(StatusConnected())


    observe({ ToggleStepCompletion(StepID = "Step_CheckSiteRequirements",
                                   StepCompleted = StatusSiteRequirementsChecked(),
                                   IconClass = "glasses")
              ToggleStepState(StepID = "Step_LoadData",
                              StepState = "Accessible") }) %>% bindEvent(StatusSiteRequirementsChecked())


    observe({ ToggleStepCompletion(StepID = "Step_LoadData",
                                   StepCompleted = StatusDataLoaded(),
                                   IconClass = "database")
              ToggleStepState(StepID = "Step_RefineData",
                              StepState = "Accessible") }) %>% bindEvent(StatusDataLoaded())


    observe({ ToggleStepCompletion(StepID = "Step_RefineData",
                                   StepCompleted = StatusDataRefined(),
                                   IconClass = "wrench")
              ToggleStepState(StepID = "Step_EnrichData",
                              StepState = "Accessible") }) %>% bindEvent(StatusDataRefined())


    observe({ ToggleStepCompletion(StepID = "Step_EnrichData",
                                   StepCompleted = StatusDataEnriched(),
                                   IconClass = "magic") }) %>% bindEvent(StatusDataEnriched())



    InitiateStepJS(StepID = "Step_Connect")
    InitiateStepJS(StepID = "Step_CheckSiteRequirements")
    InitiateStepJS(StepID = "Step_LoadData")
    InitiateStepJS(StepID = "Step_RefineData")
    InitiateStepJS(StepID = "Step_EnrichData")



    #output$TabContentValidationReports <- renderUI({ "Test A" })
    #output$TabContentTransformationMonitors <- renderUI({ "Test B" })



    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # Page 'Explore'
    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


    # --- Call module: Site Workspace Monitor ---
    Selection <- Mod.SiteExplorer.Server("Explore-SiteExplorer")
    # SelectedObject <- Selection$Object
    # SelectedElement <- Selection$Element

    # --- Call module: Univariate Exploration ---
    Mod.UnivariateExploration.Server("UnivariateExploration",
                                     Selection)


    # This stops the Shiny server in the current R process (specifically ends the background R process when hosting browser is closed)
    session$onSessionEnded(function() { stopApp() })


    # onStart = function() {
    #   cat("Doing application setup\n")
    #
    #   onStop(function() {
    #     cat("Doing application cleanup\n")
    #       if(session$userData$DSConnections != "None") {DSI::datashield.logout(session$userData$DSConnections) }
    #   })
    # }

  }
}

