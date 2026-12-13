###############################################################################
### CAISHAU - a standardised interface for DMT Analysis                     ###
###                                                                         ###
### AUTHOR : Eugenie Capdepon                                               ###
###                                                                         ###
### LICENSE: GPL v3                                                         ###
### GPL-3.0-or-later                                                        ###
###############################################################################

# Functions ----

# Importing data: guessing separator
guess_separator <- function(filepath) {
  line <- readLines(filepath, n = 1)[1]
  if (grepl(";", line)) {
    ";"
  } else if (grepl(",", line)) {
    ","
  } else if (grepl("\t", line)) {
    "\t"
  } else {
    stop("Unknown separator in the file.")
  }
}

# Basic data table
dtt <- function(data, file, caption) {
  DT::datatable(data,
                extensions = "Buttons",
                options = list(
                  scrollX = TRUE,
                  dom = "lftipB",
                  buttons = list(
                    list(extend = "csv", filename = file),
                    list(extend = "excel", filename = file)
                  )
                ),
                class = "display",
                style = "bootstrap4",
                caption = caption
  ) %>%
    DT::formatRound(which(sapply(data, is.numeric)),
                    dec.mark = ".", digits = 2
    )
}

# Convex hull
# (https://ggplot2-book.org/extensions#creating-stats)
StatChull <- ggproto("StatChull", Stat,
                     compute_group = function(data, scales) {
                       data[chull(data$x, data$y), , drop = FALSE]
                     },
                     required_aes = c("x", "y")
)

stat_chull <- function(mapping = NULL, data = NULL, geom = "polygon",
                       position = "identity", na.rm = FALSE, show.legend = NA,
                       inherit.aes = TRUE, ...) {
  layer(
    stat = StatChull, data = data, mapping = mapping, geom = geom,
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(na.rm = na.rm, ...)
  )
}

# Number of observations, for a ggplot object
# (https://stackoverflow.com/questions/28846348/add-number-of-observations-per-group-in-boxplot)
give.n <- function(x) {
  return(c(y = median(x) * 1.05, label = length(x)))
}

# Get legend from a ggplot
# (https://stackoverflow.com/questions/11883844/inserting-a-table-under-the-legend-in-a-ggplot2-histogram)
g_legend <- function(a.gplot) {
  tmp <- ggplot_gtable(ggplot_build(a.gplot))
  leg <- which(sapply(tmp$grobs, function(x) x$name) == "guide-box")
  legend <- tmp$grobs[[leg]]
  legend
}

# Stats
paramTests = function(data, arg1, arg2, param, bcx = FALSE, paramT = TRUE) {
  
  strat = data %>%
    mutate(arg.comb = paste0(
      .data[[arg1]], "_", .data[[arg2]]
    )) %>% dplyr::select(arg.comb)
  strat = as.factor(strat$arg.comb)
  param = data[[param]]
  
  if(isTRUE(bcx)) {
    o = "Log"
    glm.global <- glm(formula = param ~ strat, family = gaussian)
    bc <- boxcox(glm.global, lambda = seq(-3, 3))
    best.lam <- bc$x[which(bc$y == max(bc$y))]
    
    formula <- lm((param)^best.lam ~ strat)
  } else {
    best.lam = NULL
    o = ""
    formula = param~strat
  }
  
  if (isTRUE(paramT)){
    anova.model = aov(formula)
    p.value = summary(aov(formula))[[1]][["Pr(>F)"]][1]
    msg = ifelse(p.value < 0.05,
                 "\nThe difference is statistically significant.",
                 "\nThe difference is not statistically significant."
    )
    
    HSD = TukeyHSD(anova.model, ordered = TRUE)
    
    pw = as.data.frame(HSD$strat)
    dl.file = paste0("caishauHSD", o, "_", param)
    
  } else {
    kw.model <- kruskal.test(param ~ strat)
    
    p.value <- kw.model[["p.value"]]
    
    msg <- ifelse(p.value < 0.05,
                  "\nThe difference is statistically significant.",
                  "\nThe difference is not statistically significant."
    )
    
    DuT <- FSA::dunnTest(param ~ strat, method = "bonferroni")
    pw <- data.frame(DuT$res)
    
    dl.file <- paste0("caishauDuT_", param)
  }
  
  return(list(p.value = p.value, msg = msg, 
              best.lam = best.lam,
              pw = pw, dl.file = dl.file))
}