###############################################################################
### CAISHAU - a standardised interface for DMT Analysis                     ###
###                                                                         ###
### AUTHOR : Eugenie Capdepon                                               ###
###                                                                         ###
### LICENSE: GPL v3                                                         ###
### GPL-3.0-or-later                                                        ###
###############################################################################

#' Things to add/change:
#' 1) Reference sheets: refs part of the app + possibility to add own
#' 2) Merge calc median + biplot panel
#' 3) Still on biplots: possibility to switch median/mean
#' 4) Also for included ref, verbatimTextOutput info for mean or median values
#' 5) PCA panel = can"t compare signals with most published dataset, but can be 
#' compared with modern reindeer
#' = need to test it again but using modern reindeer: if we can see a difference
#' between forest & mountain with basic biplot, might be visible in pca
#' = there's also some merceron et al dataset somewhere with everything, not
#' just summary, might also be some things for more recent papers aka bison 2025

# UI ----

ui <- function() {
  # JavaScript functions
  jsCode <- "
shinyjs.expandBox = function(boxid) {
if (document.getElementById(boxid).parentElement.className.includes('collapsed-box')) {
$('#' + boxid).closest('.box').find('[data-widget=collapse]').click();
}};
shinyjs.collapseBox = function(boxid) {
if (!document.getElementById(boxid).parentElement.className.includes('collapsed-box')) {
$('#' + boxid).closest('.box').find('[data-widget=collapse]').click();
}}"

  # UI: Home ----

  ui_tab_home <- fluidPage(
    h1("Welcome to ", strong("caishau"), "!"), br(),
    p(strong("caishau"), " is an interface for dental microwear texture analysis
      (DMTA), aiming at exploring and generating data following a fixed
      protocol."), br(),
    img(
      src = "photo_teeth.png", height = "200px", align = "center",
      title = "Bison teeth, &copy; EC 2024"
    ),
  ) # end fluidPage

  ## UI: Import data ----

  ui_tab_import <- fluidPage(
    ### Dataset ----
    box(
      id = "selectDataset", title = strong("Select dataset"), status = "success",
      width = 12, collapsible = TRUE,
      p("First import your dataset. Files supported are .csv, .xlsx and .xls."),
      fluidRow(
        column(
          6,
          fileInput("file1", "Load dataset",
            accept = c(
              "text/csv", "text/comma-separated-values",
              ".csv", ".xlsx", ".xls"
            ),
            buttonLabel = icon("open", lib = "glyphicon")
          )
        ),
        column(
          6,
          pickerInput(
            inputId = "worksheet", label = "Worksheet name",
            choices = ""
          )
        )
      ), # end fluidRow
      p("If you would like to just explore the app, you can load
        some test data:"),
      checkboxInput(
        inputId = "test.data", label = "Demo dataset"
      ),
      hr(),
      actionButton(
        inputId = "get.data", label = "Confirm to go to the next step",
        style = "bordered", color = "primary",
        icon = icon("ok-sign", lib = "glyphicon")
      )
    ), # end box

    ### SSFA ----
    box(
      id = "selectSSFA", title = strong("Select SSFA parameters"), width = 12,
      collapsible = TRUE, collapsed = TRUE,
      p("Check below if the right columns are selected for SSFA parameters."),
      fluidRow(
        column(
          6,
          pickerInput(
            inputId = "setasfc", "Asfc: Complexity", choices = ""
          ),
          pickerInput(
            inputId = "setsmc", "Smc: Max. complexity", choices = ""
          ),
          pickerInput(
            inputId = "seteplsar", choices = "",
            HTML("epLsar x10<sup>-3</sup>: Anisotropy")
          ),
          br(),
          em("If you forgot to multiply your raw epLsar values by 1000, switch
             this! Only switch it once."),
          br(),
          prettySwitch("transfoeplsar", code("epLsar*1000"), status = "danger")
        ), # end column
        column(
          6,
          strong("HAsfc: Heterogeneity"),
          br(),
          prettySwitch("checkha9", strong("HAsfc9"), FALSE),
          conditionalPanel(
            condition = "input.checkha9 == true",
            pickerInput(inputId = "setha9", NULL, choices = "")
          ),
          prettySwitch("checkha36", strong("HAsfc36"), FALSE),
          conditionalPanel(
            condition = "input.checkha36 == true",
            pickerInput(inputId = "setha36", NULL, choices = "")
          ),
          prettySwitch("checkha81", strong("HAsfc81"), FALSE),
          conditionalPanel(
            condition = "input.checkha81 == true",
            pickerInput(inputId = "setha81", NULL, choices = "")
          ),
        ) # end column
      ), # end fluidRow
      hr(),
      actionButton("okssfa",
        label = "Confirm to go to the next step",
        style = "bordered", color = "primary",
        icon = icon("ok-sign", lib = "glyphicon")
      )
    ), # end box

    ### Filter ----
    box(
      id = "selectAdd", title = strong("Filter & view data"), width = 12,
      collapsible = TRUE, collapsed = TRUE,
      p("If your dataset is too large, you can remove some columns here. You
        can come back to this step at any time!"),
      pickerInput("checkaddit",
        label = NULL, choices = "", multiple = TRUE,
        options = list(`actions-box` = TRUE)
      ),
      p("Optionally, you can also filter your dataset to only use
        specific groups:"),
      fluidRow(
        column(
          6,
          prettySwitch("setfilt1", "Filter by... (1)", FALSE),
          conditionalPanel(
            condition = "input.setfilt1 == true",
            pickerInput(
              inputId = "filtaddit1", label = NULL,
              choices = "", options = list(title = "Nothing selected")
            ),
            pickerInput(
              inputId = "selfilt1", label = NULL, multiple = TRUE,
              choices = "", options = list(title = "Nothing selected")
            )
          ),
          prettySwitch("setfilt3", "Filter by... (3)", FALSE),
          conditionalPanel(
            condition = "input.setfilt3 == true",
            pickerInput(
              inputId = "filtaddit3", label = NULL,
              choices = "", options = list(title = "Nothing selected")
            ),
            pickerInput(
              inputId = "selfilt3", label = NULL, multiple = TRUE,
              choices = "", options = list(title = "Nothing selected")
            )
          )
        ), # end column
        column(
          6,
          prettySwitch("setfilt2", "Filter by... (2)", FALSE),
          conditionalPanel(
            condition = "input.setfilt2 == true",
            pickerInput(
              inputId = "filtaddit2", label = NULL,
              choices = "", options = list(title = "Nothing selected")
            ),
            pickerInput(
              inputId = "selfilt2", label = NULL, multiple = TRUE,
              choices = "", options = list(title = "Nothing selected")
            )
          ),
          prettySwitch("setfilt4", "Filter by... (4)", FALSE),
          conditionalPanel(
            condition = "input.setfilt4 == true",
            pickerInput(
              inputId = "filtaddit4", label = NULL,
              choices = "", options = list(title = "Nothing selected")
            ),
            pickerInput(
              inputId = "selfilt4", label = NULL, multiple = TRUE,
              choices = "", options = list(title = "Nothing selected")
            )
          )
        ) # end column
      ), # end fluidRow
      hr(),
      uiOutput(outputId = "confds", label = ""),
      hr(),
      DT::DTOutput("dtov")
    ) # end box
  ) # end fluidPage

  ## UI: Data exploration: Boxplots ----

  ui_tab_explo_bxp <- fluidPage(
    ### Arguments ----
    box(
      title = "Select arguments", status = "success", width = 12,
      collapsible = TRUE, collapsed = FALSE,
      HTML("Boxplots are generated using <code>ggplot2::geom_boxplot()</code>.
           We recommand plotting each SSFA parameters against your groups (ie.
           chronological, geographical, etc."),
      fluidRow(
        br(),
        column(
          3,
          pickerInput(
            inputId = "setXbp", "Select x", choices = "",
            options = list(title = "Ex.: Asfc")
          ),
          actionButton("genbp",
            label = "Generate plot",
            style = "bordered", color = "primary", width = "100%",
            icon = icon("play", lib = "glyphicon")
          )
        ), # end column
        column(
          3,
          pickerInput(
            inputId = "setYbp", "Select y", choices = "",
            options = list(title = "Ex.: Layer")
          ),
          downloadButton("dlbp", label = "Download plot")
        ), # end column
        column(
          3,
          pickerInput(
            inputId = "setColbp", "Select colour", choices = "",
            options = list(title = "Ex.: Species")
          )
        ), # end column
        column(
          3,
          checkboxInput(inputId = "chNbp", "Add n observations", value = FALSE),
          checkboxInput(inputId = "chPt", "Add points", value = FALSE)
        ), # end column
      ) # end fluidrow
    ), # end box
    ### Output ----
    box(
      title = "Box plot",
      width = 12,
      plotOutput("dxbp", height = 700)
    ) # end box
  ) # end fluidPage

  ## UI: Data exploration: Correlations ----

  ui_tab_explo_corr <- fluidPage(
    box(
      title = "Correlations",
      status = "warning",
      width = 12,
      actionButton("gencor", "Compute correlation matrix"),
      fluidRow(
        column(
          6,
          plotOutput("dxcor")
        ),
        column(
          6,
          HTML(
            "<p>Correlation matrix computated using <code>stats::cor(..., use = 'complete.obs')</code>.</p>"
          ),
          downloadButton("dlcor", "Download current plot")
        )
      ),
      DT::DTOutput("dxcords")
    ) # end Box
  ) # end fluidPage

  ## UI: Data visualisation: Median ----

  ui_tab_visu_md <- fluidPage(
    box(
      title = HTML("<b>Data visualisation: medians</b>"),
      status = "success",
      width = 12,
      collapsible = TRUE,
      collapsed = FALSE,
      HTML(
        "<div>For understanding the differences between populations,",
        " we advise using medians values for better comparison.</div>",
        "\n",
        "<br>",
        "<div>Choose order for grouping data, to calculate median",
        " values, standard deviation and standard error:</div>",
        "<br>"
      ),
      fluidRow(
        column(
          2,
          pickerInput(
            inputId = "dvgroup1", NULL, choices = "",
            options = list(title = "Ex.: Region")
          ),
          HTML("<br>")
        ),
        column(
          2,
          pickerInput(
            inputId = "dvgroup2", NULL, choices = "",
            options = list(title = "Ex: Culture")
          ),
        ),
        column(
          2,
          pickerInput(
            inputId = "dvgroup3", NULL, choices = "",
            options = list(title = "Ex.: Site")
          )
        ),
        column(
          2,
          pickerInput(
            inputId = "dvgroup4", NULL, choices = "",
            options = list(title = "Ex: Layer")
          ),
        ),
        column(
          2,
          pickerInput(
            inputId = "dvgroup5", NULL, choices = "",
            options = list(title = "Ex: Species")
          )
        )
      ), # end fluidRow
      actionButton(
        inputId = "get.mdm", label = "Generate dataset",
        style = "bordered", color = "primary"
      ),
      verbatimTextOutput("valeurs")
    ), # end box
    box(
      title = HTML("<b>New dataset</b>"),
      status = "warning",
      width = 12,
      DTOutput("trdtmm")
    ) # end box
  ) # end fluidPage

  ## UI: Data visualisation: Biplots ----

  ui_tab_visu_distrib <- fluidPage(
    box(
      title = HTML("<b>Select arguments</b>"),
      status = "success",
      width = 12,
      collapsible = TRUE,
      collapsed = FALSE,
      fluidRow(
        column(
          2,
          pickerInput(
            inputId = "setXdv", "Select x", choices = "",
            options = list(title = "Ex.: Asfc")
          )
        ),
        column(
          2,
          pickerInput(
            inputId = "setYdv", "Select y", choices = "",
            options = list(title = "Ex.: epLsar")
          )
        ),
        column(
          2,
          pickerInput(
            inputId = "setColdv", "Select colour",
            choices = "",
            options = list(title = "Ex.: Species")
          )
        ),
        column(
          2,
          pickerInput(
            inputId = "setShapedv", "(Optional) Select shape",
            choices = "",
            options = list(title = "Ex.: Site")
          )
        ),
        column(2)
      ),
      fluidRow(
        column(
          3,
          checkboxInput(
            inputId = "chError",
            "Add error bars",
            value = FALSE
          ),
          actionButton(
            "gendv",
            label = "Generate plot",
            style = "bordered", color = "primary"
          )
        ),
        column(
          3,
          checkboxInput(
            inputId = "chAll",
            "Add all specimens",
            value = FALSE
          ),
          downloadButton(
            "dldv",
            label = "Download current plot"
          )
        ),
        column(
          3,
          checkboxInput(
            inputId = "chHull",
            "Add convex hull",
            value = FALSE
          )
        # Adding ref: WIP
        # ),
        # column(
        #   3,
        #   pickerInput(
        #     inputId = "chRef", "Select reference data (Optional)",
        #     choices = "",
        #     multiple = TRUE
        #   )
          # checkboxInput(
          #   inputId = "chRef",
          #   "Add referentials: African bovids (Scott, 2012)",
          #   value = FALSE
          # )
        )
      ),
    ),
    box(
      title = "Distribution",
      status = "warning",
      width = 12,
      plotOutput("dvplot", height = 700)
    ) # end Box
  ) # end fluidPage
  
  ## UI: Data visu, PCA ----
  ui_tab_multivariate <- fluidPage(
    p("Work in progress")
  ) # end fluidpage

  ## UI: Statistical tests: Variance ----

  ui_tab_stats <- fluidPage(
    ### Arguments ----
    box(
      id = "selectArguments", title = strong("Statistical analysis : arguments"),
      status = "success", width = 12,
      collapsible = TRUE, collapsed = FALSE,
      p("First, please select at least one argument below:"),
      fluidRow(
        column(
          6,
          pickerInput(
            inputId = "arg1", label = "Argument 1",
            choices = "", options = list(title = "Ex.: Species")
          )
        ), # end column
        column(
          6,
          pickerInput(
            inputId = "arg2", label = "Argument 2 (Optional)",
            choices = "", options = list(title = "Ex.: Period")
          )
        ) # end column
      ), # end fluidRow
      hr(),
      fluidRow(
        column(
          6,
          actionButton(
            inputId = "runVarAn",
            label = "Run analysis and scroll!",
            style = "bordered", width = "100%",
            icon = icon("play", lib = "glyphicon")
          )
        ), # end column
        column(
          6,
          p("Each step will be detailed below, but you can access the whole
          protocol by clicking here (but not yet)")
        ) # end column
      ) # end fluidRow
    ), # end box


    verbatimTextOutput("head.arg"),

    ### Statistics ----
    tabBox(
      title = NULL, width = 12, id = "ssfabox",
      tabPanel(
        strong("Asfc"),
        # p("For now, you'll have to manually copy and paste results.
        #   A html report will be added later."),
        modStatsUI("statsAsfc")
      ), # end tabPanel
      tabPanel(
        strong("epLsar"),
        modStatsUI("statsepLsar")
      ), # end tabPanel
      tabPanel(
        strong("Smc"),
        modStatsUI("statsSmc")
      ) # end tabPanel
    ) # end tabBox
  ) # end fluidPage

  ## UI: Main body ----

  ui <- dashboardPage(
    skin = "yellow",
    title = "caishau",

    ### Layout ----
    header = dashboardHeader(title = "caishau"), # Header

    sidebar = dashboardSidebar(
      sidebarMenu(
        menuItem("Home", tabName = "tab_home", icon = icon("home")),
        menuItem("Import Data",
          tabName = "tab_import",
          icon = icon("file-import")
        ),
        menuItem("Data Exploration",
          tabName = "tab_explo", icon = icon("compass-drafting"),
          startExpanded = TRUE,
          menuSubItem("Boxplots", tabName = "tab_explo_bxp"),
          menuSubItem("Correlations", tabName = "tab_explo_corr")
        ),
        menuItem("Data Visualisation",
          tabName = "tab_visu", icon = icon("chart-simple"),
          startExpanded = TRUE,
          menuSubItem("Median values", tabName = "tab_visu_md"),
          menuSubItem("Distribution", tabName = "tab_visu_distrib")
        ),
        #menuItem("Multivariate - WIP", tabName = "tab_multivariate",
        #         icon = icon("wrench")),
        menuItem("Statistical tests", tabName = "tab_stats", 
                 icon = icon("compact-disc")),
        hr(),
        actionButton(
          inputId = "resetAll",
          "Reset caishau",
          style = "bordered",
          icon = icon("repeat", lib = "glyphicon")
        ),
        HTML(paste0(
          "<script>",
          "var today=new Date();",
          "var yyyy=today.getFullYear();",
          "</script>",
          "<div class='sticky_footer'>",
          "<p style='text-align: center;'>",
          "<small>&copy;",
          " <a href='https://github.com/eugnie' target='_blank'>",
          "Eugenie Capdepon</a> <a>v0.0</a> ",
          "<script>document.write(yyyy);",
          "</script></small></p>",
          "</div>"
        ))
      ) # end sidebarMenu
    ), # end sidebar

    ### Sections ----
    body = dashboardBody(
      # Custom css
      includeCSS("www/style.css"),

      # Use javascript
      useShinyjs(),
      extendShinyjs(text = jsCode, functions = c("expandBox", "collapseBox")),
      introjsUI(),

      # Icons
      tags$script(src = "https://kit.fontawesome.com/3ed352b7cd.js"),

      # Add favicon
      tags$head(tags$link(
        rel = "icon", type = "image/svg+xml",
        href = "favicon.svg"
      )),

      # Add scroll bar for sidebar
      tags$head(tags$style(HTML(".sidebar {
                      height: 90vh; overflow-y: auto;
                    }"))),

      # Adding content
      tabItems(
        tabItem("tab_home", ui_tab_home),
        tabItem("tab_import", ui_tab_import),
        tabItem("tab_explo_bxp", ui_tab_explo_bxp),
        tabItem("tab_explo_corr", ui_tab_explo_corr),
        tabItem("tab_visu_md", ui_tab_visu_md),
        tabItem("tab_visu_distrib", ui_tab_visu_distrib),
        # tabItem("tab_stats_arg", ui_tab_stats_arg),
        # tabItem("tab_stats_var", ui_tab_stats_var),
        tabItem("tab_multivariate", ui_tab_multivariate),
        tabItem("tab_stats", ui_tab_stats)
      ) # end tabItems
    ) # end Body
  ) # end dashboard
} # end function
