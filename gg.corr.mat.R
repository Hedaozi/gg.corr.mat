"%~%" <- function(a, b) paste0(a, b)
gg.corr.mat <- function(
    data.corr, 
    lbls = NULL, 
    smooth_method = 'loess', 
    smooth_formula = y ~ x
) {
  require(tidyverse)
  require(GGally)
  require(cdata)
  
  windowsFonts(
    TNR = windowsFont("Times New Roman"),
    ST = windowsFont("宋体")
  )
  myplot_theme_corr <- theme_bw() +
    theme(
      panel.grid = element_line(size = 0.1),
      axis.line = element_blank(),
      axis.text = element_blank(),
      axis.title = element_blank(),
      axis.ticks = element_blank()
    )
  
  vars <- colnames(data.corr)
  if (is.null(lbls)) lbls <- vars
  len.vars <- length(vars)
  
  vars.corr <- data.frame(
    var = vars,
    lbl = lbls
  )
  controlTable.named <- merge(
    vars.corr, 
    vars.corr, 
    all = T, 
    by = NULL
  ) %>% 
    rename(
      xvar = var.x, 
      yvar = var.y, 
      xlbl = lbl.x, 
      ylbl = lbl.y
    ) %>%
    mutate(
      pair_key = paste(xvar, yvar)
    )
  controlTable <- controlTable.named %>%
    select(
      pair_key, 
      xvar, 
      yvar
    )
  data.corr.long <- rowrecs_to_blocks(
    data.corr, 
    controlTable
  ) %>%
    inner_join(
      select(
        controlTable.named,
        -xvar, 
        -yvar
      ),
      by = "pair_key"
    )
  
  plots <- list()
  for (i in 1:len.vars) {
    for (j in 1:len.vars){
      vx <- vars.corr[i, "var"]
      vy <- vars.corr[j, "var"]
      data.tmp <- data.corr[c(vx, vy)]
      colnames(data.tmp) <- c("x", "y")
      data.tmp$x <- as.numeric(data.tmp$x)
      data.tmp$y <- as.numeric(data.tmp$y)
      
      if (i == j){
        plot.tmp <- ggplot(data.tmp, aes(x = x)) +
          geom_density(size = 0.2) +
          myplot_theme_corr
      }
      if (i < j) {
        plot.tmp <- ggplot(data.tmp, aes(x = x, y = y)) +
          geom_point(size = 0.01) +
          geom_smooth(
            method = smooth_method, 
            formula = smooth_formula
          ) +
          myplot_theme_corr
      }
      if (i > j) {
        corr.result <- cor.test(data.tmp$x, data.tmp$y)
        corr.coef <- corr.result[["estimate"]][["cor"]] %>% 
          formatC(digits = 3, format = "f")
        corr.p <- corr.result[["p.value"]]
        corr.sig <- ""
        if (corr.p < 0.1) corr.sig <- corr.sig %~% "*"
        if (corr.p < 0.05) corr.sig <- corr.sig %~% "*"
        if (corr.p < 0.01) corr.sig <- corr.sig %~% "*"
        corr.text <- "Corr:\n" %~% corr.coef %~% corr.sig
        corr.df <- data.frame(x = 5, y = 5, t = corr.text)
        plot.tmp <- ggplot(corr.df,  aes(x = x, y = y, label= t)) + 
          geom_text(family = "TNR", size = 3) +
          myplot_theme_corr +
          theme(panel.grid = element_blank())
      }
      plots <- append(plots, list(plot.tmp))
    }
  }
  ggmatrix(
    plots, 
    ncol = len.vars, 
    nrow = len.vars, 
    xAxisLabels = lbls, 
    yAxisLabels = lbls,
    byrow = FALSE
  ) +
    theme(
      text = element_text(size = 8, family = "ST")
    )
}
