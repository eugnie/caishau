###############################################################################
### CAISHAU - a standardised interface for DMT Analysis                     ###
###                                                                         ###
### AUTHOR : Eugenie Capdepon                                               ###
###                                                                         ###
### LICENSE: GPL v3                                                         ###
### GPL-3.0-or-later                                                        ###
###############################################################################

# Server ----

server <- function(input, output, session) {
  # Settings ----

  # Reactive val: manipulate data
  uploadstatus <- reactiveVal(NULL) # check to see if a file has been uploaded
  nnrow.df.df <- reactiveVal(0) # nrow df$clean
  valssfa <- reactiveVal(NULL) # validates ssfa param choices
  valconf <- reactiveVal(NULL) # confirms dataset
  valarg <- reactiveVal(NULL) # confirms arguments

  # SSFA input
  selParam <- list(
    Asfc = reactiveVal(NULL), Smc = reactiveVal(NULL),
    epLsar = reactiveVal(NULL), HAsfc9 = reactiveVal(NULL),
    HAsfc36 = reactiveVal(NULL), HAsfc81 = reactiveVal(NULL)
  )

  # Data frame needed
  df <- reactiveValues(clean = NULL)

  ## Functions needing to stay in server ----
  
  # Load data set function
  loaddata <- function(data) {
    df$raw <- data
    uploadstatus(1)
    valssfa(NULL)
    js$collapseBox("selectDataset")
    js$expandBox("selectSSFA")
  }

  # Load file function
  loadfile <- function(file, worksheet) {
    extension <- tools::file_ext(file$name)
    print(paste("Detected file extension:", extension))

    switch(extension,
      csv = {
        sepCSV <- guess_separator(file$datapath)
        utils::read.csv2(file$datapath,
          header = TRUE,
          sep = sepCSV, stringsAsFactors = FALSE,
          fileEncoding = "latin1",
          dec = "."
        )
      },
      xls = readxl::read_xls(file$datapath, sheet = worksheet),
      xlsx = readxl::read_xlsx(file$datapath, sheet = worksheet)
    )
  }

  # Picker input function
  pickprm <- function(id, choix, liste, opt) {
    intr <- intersect(liste, choix)
    if (length(intr) == 0) intr <- NULL
    updatePickerInput(session,
      inputId = id,
      choices = choix,
      selected = intr,
      options = opt
    )
  }

  # Transform data frame based on pick input
  pickft <- function(id) {
    observe({
      x <- input[[id]]
      req(!is.null(df$clean), !is.null(x), x != "", x %in% names(df$clean))
      df$clean[[x]] <- as.numeric(df$clean[[x]])
    })
  }

  # Picker input: filter data
  addvl <- function(input, active, data, id) {
    if (!active || is.null(input) || input == "" ||
      is.null(data) || nrow(data) == 0) {
      return()
    }
    if (!input %in% names(data)) {
      return()
    }
    vals <- data %>%
      dplyr::select(!!sym(input)) %>%
      dplyr::distinct() %>%
      dplyr::pull()
    updatePickerInput(session, id, choices = vals)
  }

  # Reactive tabs for variance analysis
  reactabVA <- function(input, titl, modname) {
    if (isTRUE(input)) {
      appendTab(
        inputId = "ssfabox",
        tabPanel(
          strong(titl),
          modStatsUI(modname)
        )
      )
    } else if (isFALSE(input)) {
      removeTab(inputId = "ssfabox", target = titl)
    }
  }

  ## Reset ----

  observeEvent(input$resetAll, {
    ask_confirmation(
      inputId = "confirmReset",
      title = "Reset Caishau?",
      text = "This will remove plots and datasets. Remember to save everything
      before"
    )
  })

  observeEvent(input$confirmReset,
    {
      if (isTRUE(input$confirmReset)) {
        print("Caishau: reset")
        uploadstatus(NULL)
        valssfa(NULL)
        js$expandBox("selectDataset")
        js$collapseBox("selectSSFA")
        js$collapseBox("selectAdd")
        updatePrettySwitch(session, "header", value = TRUE)

        switch_ids <- c(
          "checkha9", "checkha36", "checkha81", "set.dec",
          "setfilt1", "setfilt2", "setfilt3", "setfilt4",
          "colval1", "colval2", "transfoeplsar"
        )

        for (ii in switch_ids) {
          updatePrettySwitch(session, ii, value = FALSE)
        }

        output$dtov <- DT::renderDT({})
        output$trdtmm <- DT::renderDT({})
        output$dxcords <- DT::renderDT({})
        output$argov <- DT::renderDT({})

        output$dxbp <- renderPlot({})
        output$dvplot <- renderPlot({})
        output$dxcor <- renderPlot({})
      } else {}
    },
    ignoreNULL = TRUE
  )

  # Load data section ----

  observeEvent(
    input$help.load.data,
    introjs(session)
  )

  ## Load data ----

  # PickerInput: select dataset
  observe({
    req(!is.null(input$file1))
    extension <- tools::file_ext(input$file1$name)
    switch(extension,
      csv = {
        updatePickerInput(session, "worksheet", choices = input$file1$name)
      },
      xls = {
        selectionWorksheet <- excel_sheets(path = input$file1$datapath)
        updatePickerInput(session, "worksheet", choices = selectionWorksheet)
      },
      xlsx = {
        selectionWorksheet <- excel_sheets(path = input$file1$datapath)
        updatePickerInput(session, "worksheet", choices = selectionWorksheet)
      }
    )
  })

  # Get dataset
  observeEvent(input$get.data, {
    if (input$test.data) {
      load("data/FakePolishBipeds.rda")
      loaddata(as.data.frame(FakePolishBipeds))
    } else {
      req(!is.null(input$file1))
      data <- loadfile(input$file1, input$worksheet)
      loaddata(data)
    }
  })

  observeEvent(uploadstatus(), {
    req(!is.null(uploadstatus()))
    null <- "0"
    df$clean <- df$raw[, !sapply(df$raw, function(x) is.logical(x))]
    text <- ""
    df$clean <- cbind(text, null, df$clean)
    nnrow.df.df(nrow(df$clean))
  })

  ## Select columns: SSFA ----

  ssfa.params <- list(
    Asfc = list(
      param = "Asfc", id = "setasfc", possible =
        c("Asfc", "asfc", "ASFC", "null"), ha = FALSE
    ),
    Smc = list(
      param = "Smc", id = "setsmc", possible =
        c("Smc", "smc", "SMC", "Smfc", "smfc", "SMFC", "null"), ha = FALSE
    ),
    epLsar = list(
      param = "epLsar", id = "seteplsar", possible =
        c("epLsar10_3", "eplsar", "eplsar10_3", "epLsar", "epLsar10", "null"),
      ha = FALSE
    ),
    HAsfc9 = list(
      param = "HAsfc9", id = "setha9", possible =
        c("HA9", "HAsfc9", "hasfc9", "ha9", "null"),
      ha = TRUE, check = "checkha9"
    ),
    HAsfc36 = list(
      param = "HAsfc36", id = "setha36", possible =
        c("HA36", "HAsfc36", "hasfc36", "ha36", "null"),
      ha = TRUE, check = "checkha36"
    ),
    HAsfc81 = list(
      param = "HAsfc81", id = "setha81", possible =
        c("HA81", "HAsfc81", "hasfc81", "ha81", "null"),
      ha = TRUE, check = "checkha81"
    )
  )

  # Update picker input

  observeEvent(!is.null(uploadstatus()), {
    req(!is.null(df$clean))
    columns <- names(df$clean)[3:ncol(df$clean)]
    for (i in ssfa.params) {
      pickprm(i$id, columns, i$possible, NULL)
    }
    for (i in Filter(function(x) x$ha, ssfa.params)) {
      reactabVA(input[[i$check]], i$param, paste0("stats", i$param))
    }
  })

  # Transform data frame based on pickerinput

  for (i in ssfa.params) {
    pickft(i$id)
  }

  ha.no <- Filter(function(x) !x$ha, ssfa.params)

  observeEvent(c(input$setasfc, input$setsmc, input$seteplsar), {
    for (param in names(ha.no)) {
      selParam[[param]](input[[ha.no[[param]]$id]])
    }
  })

  ha.yes <- Filter(function(x) x$ha, ssfa.params)

  observeEvent(c(input$checkha9, input$checkha36, input$checkha81), {
    for (param in names(ha.yes)) {
      if (isTRUE(input[[ha.yes[[param]]$check]])) {
        selParam[[param]](input[[ha.yes[[param]]$id]])
      }
    }
  })

  # epLsar special case: if not 10-3
  observeEvent(input$transfoeplsar, {
    req(isTRUE(input$transfoeplsar))
    df$clean[, input$seteplsar] <- df$clean[, input$seteplsar] %>% as.numeric()
    df$clean[, input$seteplsar] <- df$clean[, input$seteplsar] * 1000
    selParam$epLsar(input$seteplsar)
  })

  observeEvent(input$okssfa, {
    req(!is.null(uploadstatus()))
    df$ssfacol <- df$clean %>%
      dplyr::select(
        c(
          selParam$Asfc(), selParam$Smc(), selParam$epLsar(),
          selParam$HAsfc9(), selParam$HAsfc36(), selParam$HAsfc81()
        )
      )
    df$xtracol <- df$clean %>%
      dplyr::select(
        -c(
          selParam$Asfc(), selParam$Smc(), selParam$epLsar(),
          selParam$HAsfc9(), selParam$HAsfc36(), selParam$HAsfc81()
        )
      )
    uploadstatus(NULL)
    valssfa(1)
    js$collapseBox("selectSSFA")
    js$expandBox("selectAdd")
  })

  ## Select columns: additional infos ----
  observeEvent(input$okssfa, {
    req(!is.null(valssfa()))
    updatePickerInput(session,
      inputId = "checkaddit",
      choices = names(df$xtracol[c(3:ncol(df$xtracol))])
    )
  })

  observeEvent(input$checkaddit, {
    req(!is.null(input$checkaddit))
    pickprm(
      "filtaddit1", names(df$xtracol[, input$checkaddit]), NULL,
      list(title = "Nothing selected")
    )
    pickprm(
      "filtaddit2", names(df$xtracol[, input$checkaddit]), NULL,
      list(title = "Nothing selected")
    )
    pickprm(
      "filtaddit3", names(df$xtracol[, input$checkaddit]), NULL,
      list(title = "Nothing selected")
    )
    pickprm(
      "filtaddit4", names(df$xtracol[, input$checkaddit]), NULL,
      list(title = "Nothing selected")
    )
  })

  observe({
    addvl(input$filtaddit1, input$setfilt1, df$xtracol, "selfilt1")
  })

  observe({
    addvl(input$filtaddit2, input$setfilt2, df$xtracol, "selfilt2")
  })

  observe({
    addvl(input$filtaddit3, input$setfilt3, df$xtracol, "selfilt3")
  })

  observe({
    addvl(input$filtaddit4, input$setfilt4, df$xtracol, "selfilt4")
  })

  output$confds <- renderUI({
    req(!is.null(input$checkaddit))
    actionButton("confds",
      label = "Confirm and update your dataset!",
      style = "bordered", color = "primary",
      icon = icon("ok-sign", lib = "glyphicon")
    )
  })

  observeEvent(input$confds, {
    selected_columns <- input$checkaddit
    df$final <- cbind(df$ssfacol, df$xtracol[, selected_columns])

    if (input$setfilt1) {
      df$final <- df$final %>%
        filter(df$final[, input$filtaddit1] %in% input$selfilt1)
    }

    if (input$setfilt2) {
      df$final <- df$final %>%
        filter(df$final[, input$filtaddit2] %in% input$selfilt2)
    }

    if (input$setfilt3) {
      df$final <- df$final %>%
        filter(df$final[, input$filtaddit3] %in% input$selfilt3)
    }

    if (input$setfilt4) {
      df$final <- df$final %>%
        filter(df$final[, input$filtaddit4] %in% input$selfilt4)
    }

    sendSweetAlert(session,
      title = "Dataset updated!",
      text = "Additional information has been added",
      type = "success",
      btn_labels = NA,
      timer = 1500
    )
    valconf(1)
  })

  ## Data table ----

  observeEvent(input$confds, {
    output$dtov <- DT::renderDT({
      dtt(df$final, "Dataset", "")
    })
  })

  # Data exploration ----

  ## Boxplots ----

  lapply(c("setXbp", "setYbp", "setColbp"), function(i) {
    observe({
      updatePickerInput(session,
        inputId = i,
        label = NULL,
        choices = names(
          df$final
        )
      )
    })
  })

  # Debounced inputs
  setXbp_d <- debounce(reactive(input$setXbp), 500)
  setYbp_d <- debounce(reactive(input$setYbp), 500)
  setColbp_d <- debounce(reactive(input$setColbp), 500)

  output$dxbp <- renderPlot({
    req(!is.null(df$final))
    req(setXbp_d() != "" && setYbp_d() != "" && setColbp_d() != "")
    req(setXbp_d() %in% names(df$final))
    req(setYbp_d() %in% names(df$final))
    req(setColbp_d() %in% names(df$final))

    bp <- ggplot(
      df$final,
      aes(
        x    = .data[[setXbp_d()]],
        y    = .data[[setYbp_d()]],
        fill = .data[[setColbp_d()]]
      )
    ) +
      geom_boxplot(alpha = 0.3, position = position_dodge(0.9)) +
      labs(x = setXbp_d(), y = setYbp_d(), fill = setColbp_d()) +
      theme_light()

    if (input$chNbp) {
      bp <- bp + stat_summary(
        fun.data = give.n, geom = "text", fun = median,
        position = position_dodge(0.9)
      )
    }

    if (input$chPt) {
      if (is.numeric(df$final[, setXbp_d()])) {
        bp <- bp + geom_dotplot(
          binaxis = "x", stackdir = "center",
          position = position_dodge(0.9), dotsize = 0.2
        )
      } else if (is.numeric(df$final[, setYbp_d()])) {
        bp <- bp + geom_dotplot(
          binaxis = "y", stackdir = "center",
          position = position_dodge(0.9), dotsize = 0.2
        )
      }
    }

    bp
  })

  output$dlbp <- downloadHandler(
    filename = function() {
      paste0("Boxplot_", setXbp_d(), "_", setYbp_d(), ".pdf")
    },
    content = function(file) {
      req(!is.null(df$final))
      req(setXbp_d() != "" && setYbp_d() != "" && setColbp_d() != "")
      bp <- ggplot(
        df$final,
        aes(
          x    = .data[[setXbp_d()]],
          y    = .data[[setYbp_d()]],
          fill = .data[[setColbp_d()]]
        )
      ) +
        geom_boxplot(alpha = 0.3, position = position_dodge(0.9)) +
        labs(x = setXbp_d(), y = setYbp_d(), fill = setColbp_d()) +
        theme_light()
      ggsave(file, plot = bp, width = 16, height = 7, device = "pdf")
    }
  )


  ## Correlations ----

  output_cor <- reactiveVal(NULL)

  observeEvent(input$gencor, {
    cor_data <- df$final %>%
      dplyr::select(
        c(
          selParam$Asfc(), selParam$Smc(), selParam$epLsar(),
          selParam$HAsfc9(), selParam$HAsfc36(), selParam$HAsfc81()
        )
      )

    cor_data <- cor(cor_data, use = "complete.obs")
    cor_p.mat <- cor_pmat(cor_data)

    corp <- ggcorrplot(cor_data,
      p.mat = cor_p.mat,
      type = "lower",
      legend.title = "Correlation coefficients"
    )

    output_cor(corp)

    output$dlcor <- downloadHandler(
      filename = function() {
        "CorrelationsMatrix.pdf"
      },
      content = function(file) {
        ggsave(file,
          plot = output_cor(), width = 16, height = 7,
          device = "pdf"
        )
      }
    )

    output$dxcords <- renderDT({
      DT::datatable(
        cor_data,
        extensions = "Buttons",
        options = list(
          scrollX = TRUE, dom = "lftipB",
          buttons = list(
            list(extend = "csv", filename = "CorMatrix"),
            list(extend = "excel", filename = "CorMatrix")
          )
        ),
        class = "display", style = "bootstrap4"
      ) %>% formatStyle(colnames(cor_data), target = "cell")
    })
  })

  output$dxcor <- renderPlot({
    req(output_cor())
    output_cor()
  })

  # Data visualisation ----

  ## Means and medians ----

  lapply(1:5, function(j) {
    observe({
      updatePickerInput(session,
        inputId = paste0("dvgroup", j),
        label = NULL,
        choices =
          c("", names(
            df$final[, setdiff(names(
              df$final
            ), c(
              selParam$Asfc(), selParam$Smc(), selParam$epLsar(),
              selParam$HAsfc9(), selParam$HAsfc36(), selParam$HAsfc81()
            ))]
          ))
      )
    })
  })

  # Means and median values for dataset

  groupValues <- reactiveVal(NULL)

  observeEvent(input$get.mdm, {
    valMdm <- c(
      selParam$Asfc(), selParam$Smc(), selParam$epLsar(),
      selParam$HAsfc9(), selParam$HAsfc36(), selParam$HAsfc81()
    )
    valMdm <- valMdm[!is.null(valMdm) & valMdm != ""]

    # Check which columns exist in df$final
    existMdm <- valMdm[valMdm %in% colnames(df$final)]

    df$medians <- NULL

    groupsMdm <- c(
      input$dvgroup1, input$dvgroup2, input$dvgroup3,
      input$dvgroup4, input$dvgroup5
    )
    groupsMdm <- groupsMdm[groupsMdm != ""]
    groupValues(groupsMdm)

    for (i in existMdm)
    {
      temp <- df$final %>%
        dplyr::group_by(across(all_of(groupValues()))) %>%
        dplyr::summarise(
          n = n(),
          # !!paste0(i, "_me") := mean(.data[[i]], na.rm = TRUE),
          !!paste0(i, "_md") := median(.data[[i]], na.rm = TRUE),
          !!paste0(i, "_sd") := sd(.data[[i]], na.rm = TRUE),
          !!paste0(i, "_se") := sd(.data[[i]], na.rm = TRUE) / sqrt(n),
          .groups = "drop"
        )

      if (is.null(df$medians)) {
        df$medians <- temp
      } else {
        temp <- temp %>% dplyr::select(-n)
        df$medians <- dplyr::full_join(df$medians, temp, by = groupValues())
      }
    }
  })

  observeEvent(input$get.mdm, {
    output$trdtmm <- renderDT({
      dtt(
        df$medians, "MedianValues",
        HTML("<i>(number of specimens: n; median: *_md,
           standard deviation: *_sd; standard error: *_se)</i>")
      )
    })
  })

  output$valeurs <- renderText({
    req(!is.null(groupValues()))
    paste("Groups selected:", paste(groupValues(), collapse = ", "))
  })

  ## Distribution ----

  observe({
    req(!is.null(df$medians))
    ssfa_cols <- c(
      selParam$Asfc(), selParam$Smc(), selParam$epLsar(),
      selParam$HAsfc9(), selParam$HAsfc36(), selParam$HAsfc81()
    )
    ssfa_cols <- ssfa_cols[!is.null(ssfa_cols) & ssfa_cols != ""]

    pickprm("setXdv", ssfa_cols, NULL, NULL)
    pickprm("setYdv", ssfa_cols, NULL, NULL)
    pickprm("setColdv", groupValues(), NULL, NULL)
    pickprm("setShapedv", c("", groupValues()), NULL, NULL)
  })

  output_dv <- reactiveVal(NULL)
  inputDv <- reactiveVal(NULL)

  observeEvent(input$gendv, {
    validate(
      need(
        input$setXdv != input$setYdv,
        "X and Y axes must be different variables."
      )
    )

    inputsDv <- c(
      paste0(input$setXdv, "_md"),
      paste0(input$setYdv, "_md"),
      paste0(input$setXdv, "_sd"),
      paste0(input$setYdv, "_sd"),
      input$setColdv,
      input$setShapedv
    )

    inputsDv <- inputsDv[inputsDv != ""]
    inputDv(inputsDv)

    plotdv <- df$medians %>%
      dplyr::select(all_of(inputDv())) %>%
      dplyr::rename(
        !!input$setXdv := paste0(input$setXdv, "_md"),
        !!input$setYdv := paste0(input$setYdv, "_md"),
        xsd := paste0(input$setXdv, "_sd"),
        ysd := paste0(input$setYdv, "_sd")
      )

    if (!is.null(input$setShapedv) && input$setShapedv != "" &&
      !(input$setShapedv %in% names(plotdv))) {
      plotdv[[input$setShapedv]] <- NA
    }

    dv <- ggplot() +
      geom_vline(xintercept = 0, linetype = 3) +
      geom_hline(yintercept = 0, linetype = 3)

    finCol <- c(input$setXdv, input$setYdv, input$setColdv) %in%
      names(df$final)

    if (input$chHull && all(finCol)) {
      dv <- dv +
        stat_chull(
          data = df$final,
          aes(
            x = .data[[input$setXdv]],
            y = .data[[input$setYdv]],
            colour = .data[[input$setColdv]],
            fill = .data[[input$setColdv]]
          ), alpha = 0.1
        )
    } else if (input$chHull && !all(finCol)) {
      showNotification(
        "Convex hull unavailable: selected columns not found in raw data.",
        type = "warning"
      )
    }

    if (input$chAll && all(finCol)) {
      dv <- dv +
        geom_point(
          data = df$final,
          aes(
            x = .data[[input$setXdv]],
            y = .data[[input$setYdv]],
            colour = .data[[input$setColdv]],
            shape = if (!is.null(input$setShapedv) && input$setShapedv != "" &&
              input$setShapedv %in% names(plotdv)) {
              .data[[input$setShapedv]]
            } else {
              NULL
            }
          ),
          size = 3, alpha = 0.3
        )
    } else if (input$chAll && !all(finCol)) {
      showNotification(
        "Individual points unavailable: selected columns
        not found in raw data.",
        type = "warning"
      )
    }

    if (input$chError) {
      dv <- dv +
        geom_errorbar(
          data = plotdv,
          aes(
            x = .data[[input$setXdv]],
            y = .data[[input$setYdv]],
            colour = .data[[input$setColdv]],
            xmin = .data[[input$setXdv]] - xsd,
            xmax = .data[[input$setXdv]] + xsd
          ),
          linewidth = 1
        ) +
        geom_errorbar(
          data = plotdv,
          aes(
            x = .data[[input$setXdv]],
            y = .data[[input$setYdv]],
            colour = .data[[input$setColdv]],
            ymin = .data[[input$setYdv]] - ysd,
            ymax = .data[[input$setYdv]] + ysd
          ),
          linewidth = 1
        )
    }

    dv <- dv +
      geom_point(
        data = plotdv,
        aes(
          x = .data[[input$setXdv]],
          y = .data[[input$setYdv]],
          colour = .data[[input$setColdv]],
          shape = if (!is.null(input$setShapedv) && input$setShapedv != "" &&
            input$setShapedv %in% names(plotdv)) {
            .data[[input$setShapedv]]
          } else {
            NULL
          }
        ), size = 4
      ) +
      labs(
        x = input$setXdv,
        y = input$setYdv,
        colour = input$setColdv,
        shape = if (!is.null(input$setShapedv) && input$setShapedv != "" &&
          input$setShapedv %in% names(plotdv)) {
          input$setShapedv
        } else {
          NULL
        }
      ) +
      theme_light()
    
    # Adding ref: WIP

    # if (input$chRef) {
    #   ref <- AfricanBovids %>% as.data.frame()
    # 
    #   # Renaming
    #   renamp <- list(
    #     Asfc_md = selParam$Asfc(),
    #     epLsar10_md = selParam$epLsar(),
    #     Smc_md = selParam$Smc(),
    #     HAsfc9_md = selParam$HAsfc9(),
    #     HAsfc81_md = selParam$HAsfc81()
    #   )
    # 
    #   for (oldnam in names(renamp)) {
    #     newnam <- renamp[[oldnam]]
    #     if (!is.null(newnam) && newnam != "" && oldnam %in% names(ref)) {
    #       ref <- ref %>% dplyr::rename(!!newnam := !!oldnam)
    #     }
    #   }
    # 
    #   # HAsfc36
    #   if (!is.null(selParam$HAsfc36()) && selParam$HAsfc36() != "") {
    #     if ("HAsfc36_md" %in% names(ref)) {
    #       ref <- ref %>% dplyr::rename(!!selParam$HAsfc36() := HAsfc36_md)
    #     } else {
    #       ref <- ref %>% mutate(!!selParam$HAsfc36() := NA_real_)
    #     }
    #   }
    # 
    #   # Only if x and y are in Ref
    #   if (input$setXdv %in% names(ref) && input$setYdv %in% names(ref)) {
    #     dv <- dv +
    #       geom_point(
    #         data = ref,
    #         aes(
    #           x = .data[[input$setXdv]],
    #           y = .data[[input$setYdv]]
    #         )
    #       ) +
    #       geom_text(
    #         data = ref,
    #         aes(
    #           x = .data[[input$setXdv]],
    #           y = .data[[input$setYdv]],
    #           label = Diet
    #         ),
    #         nudge_y = 0.2
    #       )
    #   } else {
    #     showNotification(
    #       paste0(
    #         "Referentials: '", input$setXdv, "' or '",
    #         input$setYdv, "' not available in AfricanBovids."
    #       ),
    #       type = "warning"
    #     )
    #   }
    # }
    output_dv(dv)

    output$dldv <- downloadHandler(
      filename = function() {
        paste0("Distribution_", input$setXdv, "_", input$setYdv, ".pdf")
      },
      content = function(file) {
        ggsave(file,
          plot = output_dv(), width = 16, height = 13,
          device = "pdf"
        )
      }
    )

    options(warn = -1)
  })

  output$dvplot <- renderPlot({
    req(output_dv())
    withProgress(
      message = "Creating plot",
      output_dv()
    )
  })

  # Stat tests ----

  ## Define arguments ----

  lapply(1:2, function(i) {
    observe({
      updatePickerInput(session,
        inputId = paste0("arg", i), label = NULL,
        choices = c("", names(df$final[, setdiff(
          names(df$final),
          c(
            selParam$Asfc(), selParam$Smc(), selParam$epLsar(),
            selParam$HAsfc9(), selParam$HAsfc36(), selParam$HAsfc81()
          )
        )]))
      )
    })
  })

  Arg1 <- reactiveVal(NULL)
  Arg2 <- reactiveVal(NULL)

  observeEvent(input$runVarAn, {
    valArg1 <- !isFALSE(input$arg1) && input$arg1 != ""
    valArg2 <- !isFALSE(input$arg2) && input$arg2 != ""

    if (isFALSE(valArg1) && isFALSE(valArg2)) {
      output$head.arg <- renderPrint({
        cat("Your selected arguments are incorrect.")
      })
    } else {
      if (isTRUE(valArg1) && isTRUE(valArg2)) {
        df$statdata <- df$final %>%
          dplyr::select(c(
            input$arg1, input$arg2,
            c(
              selParam$Asfc(), selParam$Smc(), selParam$epLsar(),
              selParam$HAsfc9(), selParam$HAsfc36(), selParam$HAsfc81()
            )
          ))

        Arg1(input$arg1)
        Arg2(input$arg2)
      } else if (isTRUE(valArg1) && isFALSE(valArg2)) {
        df$statdata <- df$final %>%
          dplyr::select(c(
            input$arg1,
            c(
              selParam$Asfc(), selParam$Smc(), selParam$epLsar(),
              selParam$HAsfc9(), selParam$HAsfc36(), selParam$HAsfc81()
            )
          ))

        Arg1(input$arg1)
        Arg2(input$arg1)
      } else if (isFALSE(valArg1) && isTRUE(valArg2)) {
        df$statdata <- df$final %>%
          dplyr::select(c(
            input$arg2,
            c(
              selParam$Asfc(), selParam$Smc(), selParam$epLsar(),
              selParam$HAsfc9(), selParam$HAsfc36(), selParam$HAsfc81()
            )
          ))

        Arg1(input$arg2)
        Arg2(input$arg2)
      }

      output$head.arg <- renderPrint({
        head(df$statdata, n = 3)
      })

      valarg(1)
      js$collapseBox("selectArguments")
    }
  })

  ## Run analysis ----
  
  observeEvent(input$runVarAn, {
    req(!is.null(valarg()))
    
    modStatsServer("statsAsfc", data = df$statdata, prm = selParam$Asfc(), 
                   nem = "Asfc", inp1 = Arg1(), inp2 = Arg2())
    modStatsServer("statsepLsar", data = df$statdata, prm = selParam$epLsar(), 
                   nem = "epLsar", inp1 = Arg1(), inp2 = Arg2())
    modStatsServer("statsSmc", data = df$statdata, prm = selParam$Smc(), 
                   nem = "Smc", inp1 = Arg1(), inp2 = Arg2())
    
    if(isTRUE(input$checkha9)){
    modStatsServer("statsHAsfc9", data = df$statdata, prm = selParam$HAsfc9(), 
                   nem = "HAsfc9", inp1 = Arg1(), inp2 = Arg2())}
    if(isTRUE(input$checkha36)){
    modStatsServer("statsHAsfc36", data = df$statdata, prm = selParam$HAsfc36(), 
                   nem = "HAsfc36", inp1 = Arg1(), inp2 = Arg2())}
    if(isTRUE(input$checkha81)){
    modStatsServer("statsHAsfc81", data = df$statdata, prm = selParam$HAsfc81(), 
                   nem = "HAsfc81", inp1 = Arg1(), inp2 = Arg2())}
    
  })
} # end Server
