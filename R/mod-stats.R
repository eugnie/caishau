###############################################################################
### CAISHAU - a standardised interface for DMT Analysis                     ###
###                                                                         ###
### AUTHOR : Eugenie Capdepon                                               ###
###                                                                         ###
### LICENSE: GPL v3                                                         ###
### GPL-3.0-or-later                                                        ###
###############################################################################

# Module ----

modStatsUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      ## Normality/Asymetry/Homogeneity ----
      box(
        id = ns("normaBox"), title = span(
          tagList(
            icon("cog"),
            "Normality, asymetry and homoscedasticity of data"
          )
        ),
        width = 12, collapsible = TRUE, collapsed = TRUE,
        solidHeader = TRUE, status = "warning",
        HTML("<p><b>Normality</b> is assessed using the Shapiro-Wilk's method,
            using <code>stats::shapiro.test()</code>. If p-value > 0.05,
            we can assume normality. We are also plotting a Q-Q plot for visual
            inspection, using <code>car::qqPlot()</code>."),
        fluidRow(
          column(
            6,
            plotOutput(ns("qqplot"))
          ),
          column(
            6,
            br(),
            br(),
            verbatimTextOutput(ns("shw"))
          )
        ), # end fluidRow
        hr(),
        HTML("<p><b>Asymetry</b> is assessed with a skewness ratio, using
               <code>e1071::skewness()</code>. If ratio < 2, we can assume
               the data is close to normality.</p>"),
        verbatimTextOutput(ns("skw")),
        hr(),
        HTML("<p><b>Homoscedasticity</b> is assessed using Levene's test,
               using <code>car::leveneTest()</code>. If p-value > 0.05,
               we can assume homogeneity of variance.</p>"),
        verbatimTextOutput(ns("lvn"))
      ), # end box
      ## Variance/Pairwise ----
      box(
        id = ns("varBox"),
        title = span(
          tagList(
            icon("cog"),
            "Analysis of variance"
          )
        ),
        width = 12, collapsible = TRUE, collapsed = TRUE,
        solidHeader = TRUE, status = "warning",
        HTML("<p>Depending on our data, we should favour either
             <b>parametric tests</b> or <b>non-parametric tests</b>.
             Regarding the tests, we will test differences between groups
             with analysis of variance and, if differences are
             statistically different, use pairwise comparisons tests to
             identify groups.</p>"),
        hr(),
        tabBox(
          title = NULL, width = 12,
          tabPanel(
            strong("Parametric tests"),
            HTML("<p><b>Parametric tests</b> should be used on data whose
             normality is to be assumed. We will use ANOVA
             (<code>stats::aov()</code>) and Tukey's HSD test
             (<code>stats::TukeyHSD(..., ordered = TRUE)</code>). Pairs
             with p-value < 0.05 are statistically different.</p>"),
            verbatimTextOutput(ns("aovd")),
            DT::DTOutput(ns("hsddt"))
          ), # end tab param
          tabPanel(
            strong("Non-parametric tests"),
            HTML("<p><b>Non-parametric tests</b> should be used on data whose
             normality is not to be assumed. We will use Kruskal-Wallis
             test (<code>stats::kruskal.test()</code> and Dunn's test
             (<code>dunn.test::dunn.test(..., method = 'bonferroni')</code>).
             Pairs with p-value < 0.05 are statistically different.</p>"),
            verbatimTextOutput(ns("kwd")),
            DT::DTOutput(ns("dsdt"))
          ), # end tab non param
          tabPanel(
            strong("Parametric tests with power transform"),
            HTML("<p><b>Parametric tests</b> can also be used on data whose
             normality is not to be assumed, but a power transform of the
             data is necessary. We will first use a Box-Cox transformation
             (<code>MASS::boxcox()</code>), then an ANOVA
             (<code>stats::aov()</code>) and Tukey's HSD test
             (<code>stats::TukeyHSD(..., ordered = TRUE)</code>). Pairs
             with p-value < 0.05 are statistically different.</p>"),
            verbatimTextOutput(ns("aovdbc")),
            DT::DTOutput(ns("hsddtbc"))
          ) # end tab param w boxcox
        ) # end tabbox
      ) # end box
    ) # end fluidrow
  ) # end tagList
}

modStatsServer <- function(id, data, prm, nem, inp1, inp2) {
  moduleServer(
    id,
    function(input, output, session) {
      js$expandBox(session$ns("normaBox"))
      js$expandBox(session$ns("varBox"))
      
      # Problems with data
      sample_size <- length(unique(data[[prm]]))
      if (sample_size < 3) {
        smol <- c(
          "Sample size too small:",
          "Less than 3 individuals."
        )
      }
      
      if (any(is.na(data[[prm]]))) {
        miss <- "Error: Missing values in the input columns"
      }
      
      ### Normality ----
      
      if (sample_size > 3) {
        st <- shapiro.test(data[[prm]])
        normality_msg <- ifelse(
          st$p.value > 0.05,
          c(
            "\nThe normality can be assumed."
          ),
          c(
            "\nThe normality cannot be assumed."
          )
        )
      }
      
      output$shw <- renderPrint({
        if (sample_size > 3) {
          cat(
            "Shapiro-Wilk test:",
            "\nW statistic:", st$statistic, "\nP-value:", st$p.value,
            normality_msg
          )
        } else {
          cat(smol)
        }
      })
      
      output$qqplot <- renderPlot({
        qq_plot <- car::qqPlot(data[[prm]], ylab = nem)
        print(qq_plot)
      })
      
      ### Asymetry ----
      
      sk <- skewness(data[[prm]])
      
      skewness_msg <- ifelse(sk < 2,
                             c("\nData is close to normality."),
                             c("\nData is not close to normality.")
      )
      
      output$skw <- renderPrint({
        cat("Skewness ratio: ", sk, skewness_msg)
      })
      
      ### Homoscedasticity ----
      
      if (sample_size > 3) {
        lv <- leveneTest(
          data[[prm]] ~ data[[inp1]] * data[[inp2]]
        )
        homo_msg <- ifelse(lv$`Pr(>F)` > 0.05,
                           c(
                             "\nThe variance is homogeneous."
                           ),
                           c(
                             "\nThe variance is not homogeneous."
                           )
        )
      }
      
      output$lvn <- renderPrint({
        if (sample_size > 3) {
          cat(
            "Levene's test: P-value:", lv$`Pr(>F)`[1],
            homo_msg
          )
        } else {
          cat(smol)
        }
      })
      
      ### Parametric ----
      
      paraT = list()
      
      if (sample_size > 3) {
        
        paraT = paramTests(data, inp1, inp2, prm)
        
        output$hsddt <- DT::renderDT({
          DT::datatable(paraT$pw,
                        extensions = "Buttons",
                        options = list(
                          scrollX = TRUE,
                          dom = "lftipB",
                          buttons = list(
                            list(extend = "csv", filename = paraT$dl.file),
                            list(extend = "excel", filename = paraT$dl.file)
                          )
                        ),
                        caption = "Pairs with a p-value < 0.05 are highlighted in green.",
                        class = "display",
                        style = "bootstrap4"
          ) %>%
            formatStyle(
              "p adj",
              target = "row",
              backgroundColor = styleInterval(0.05, c("#00a65a", "white"))
            ) %>%
            DT::formatRound(which(sapply(paraT$pw, is.numeric)),
                            dec.mark = ".", digits = 2
            )
        })
      }
      
      output$aovd <- renderPrint({
        if (any(is.na(data[[prm]]))) {
          cat(miss)
        } else {
          if (sample_size > 3) {
            cat("P-value:", paraT$p.value, paraT$msg)
          } else if (sample_size < 3) {
            cat(smol)
          }
        }
      })
      
      
      ### Non-parametric ----
      
      nparaT = list()
      
      if (sample_size > 3) {
        nparaT = paramTests(data, inp1, inp2, prm, 
                            paramT = FALSE)
        
        
        output$dsdt <- DT::renderDT({
          DT::datatable(nparaT$pw,
                        extensions = "Buttons",
                        options = list(
                          scrollX = TRUE,
                          dom = "lftipB",
                          buttons = list(
                            list(extend = "csv", filename = nparaT$dl.file),
                            list(extend = "excel", filename = nparaT$dl.file)
                          )
                        ),
                        caption = "Pairs with a p-value < 0.05 are highlighted in green.",
                        class = "display",
                        style = "bootstrap4"
          ) %>%
            formatStyle(
              "P.adj",
              target = "row",
              backgroundColor = styleInterval(0.05, c("#00a65a", "white"))
            ) %>%
            DT::formatRound(which(sapply(nparaT$pw, is.numeric)),
                            dec.mark = ".", digits = 2
            )
        })
      }
      
      output$kwd <- renderPrint({
        if (any(is.na(data[[prm]]))) {
          cat(miss)
        } else {
          if (sample_size > 3) {
            cat(
              "P-value:", nparaT$p.value, nparaT$msg)
          } else if (sample_size < 3) {
            cat(smol)
          }
        }
      })
      
      ### Parametric with power transform ----
      
      paraTb = list()
      
      if (sample_size > 3) {
        
        paraTb = paramTests(data, inp1, inp2, prm, 
                            bcx = TRUE)
        
        output$hsddtbc <- DT::renderDT({
          DT::datatable(paraTb$pw,
                        extensions = "Buttons",
                        options = list(
                          scrollX = TRUE,
                          dom = "lftipB",
                          buttons = list(
                            list(extend = "csv", filename = paraTb$dl.file),
                            list(extend = "excel", filename = paraTb$dl.file)
                          )
                        ),
                        caption = "Pairs with a p-value < 0.05 are highlighted in green.",
                        class = "display",
                        style = "bootstrap4"
          ) %>%
            formatStyle(
              "p adj",
              target = "row",
              backgroundColor = styleInterval(0.05, c("#00a65a", "white"))
            ) %>%
            DT::formatRound(which(sapply(paraTb$pw, is.numeric)),
                            dec.mark = ".", digits = 2
            )
        })
      }
      
      output$aovdbc <- renderPrint({
        if (any(is.na(data[[prm]]))) {
          cat(miss)
        } else {
          if (sample_size > 3) {
            cat(
              "Log-likehood: ", paraTb$best.lam,
              "\nP-value:", paraTb$p.value, paraTb$msg)
          } else if (sample_size < 3) {
            cat(smol)
          }
        }
      })
      
      
      
    }
  )
}
