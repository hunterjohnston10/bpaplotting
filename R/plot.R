#' Create a CDF plot of a Basic Probability Assignment or Probability Box
#'
#' This function takes a Basic Probability Assignment or Probability Box
#' created by ipptoolbox and plots it using ggplot. Optional params can be
#' used to customize the appearance.
#'
#' @importFrom ggplot2 ggplot geom_step labs scale_color_manual theme aes element_rect
#' @importFrom ipptoolbox dspl dsbel
#' @import data.table
#' @param bpa BasicProbabilityAssignment or PBox from ipptoolbox
#' @param plot A plot to add the generated CDFs to. (Default: `NULL`)
#' @param col_pl The color of the plausibility CDF (Default: `'blue'`)
#' @param col_bel The color of the belief CDF (Decault: `'red'`)
#' @param transparency Turn transparency of the plot ON/OFF (Default: `TRUE`)
#' @param y_axis_title The title of the y axis (Default: `Probability`)
#' @return A ggplot object that can be saved or displayed
#' @export
create_plot <- function(bpa, plot = NULL,
                             col_pl = 'blue', col_bel = 'red',
                             transparency = TRUE,
                             y_axis_title = 'Probability') {
  x <- y <- NULL

  if (is.null(plot)) {
    plot = ggplot2::ggplot()
  }

  pl <- ipptoolbox::dspl(bpa)
  bel <- ipptoolbox::dsbel(bpa)

  # get x and y of plausability for plotting
  x_pl <- c(as.vector(pl[1,1]), as.vector(pl[,1]), as.vector(bel[dim(bel)[1],1]))
  y_pl <- c(as.vector(0), as.vector(pl[,2]), as.vector(1))

  # get x and y of belief for plotting
  x_bel <- c(as.vector(pl[1,1]), as.vector(bel[,1]))
  y_bel <- c(as.vector(0), as.vector(bel[,2]))

  # create a combined dataframe of the data
  data = data.frame(
    type = c(rep('Pl', length(x_pl)), rep('Bel', length(x_bel))),
    x = c(x_pl, x_bel),
    y = c(y_pl, y_bel)
  )

  data_pl = data.frame(
    type = rep('Pl', length(x_pl)),
    x = x_pl,
    y = y_pl
  )

  data_bel = data.frame(
    type = rep('Bel', length(x_bel)),
    x = x_bel,
    y = y_bel
  )

  # create the plot
  new_plot = plot +
    ggplot2::geom_step(data = data_pl, ggplot2::aes(x=x, y=y, color='Pl')) +
    ggplot2::geom_step(data = data_bel, ggplot2::aes(x=x, y=y, color='Bel')) +
    ggplot2::labs(
      y = y_axis_title,
      x = 'X',
      color = NULL
    ) +
    ggplot2::scale_color_manual(values=c("Pl" = col_pl, "Bel" = col_bel))

  if (transparency) {
    new_plot = new_plot +
      ggplot2::theme(
        panel.background = ggplot2::element_rect(fill='transparent'), #transparent panel bg
        plot.background = ggplot2::element_rect(fill='transparent', color=NA), #transparent plot bg
        panel.grid.major = ggplot2::element_blank(), #remove major gridlines
        panel.grid.minor = ggplot2::element_blank(), #remove minor gridlines
        legend.background = ggplot2::element_rect(fill='transparent'), #transparent legend bg
        legend.box.background = ggplot2::element_rect(fill='transparent') #transparent legend panel
      )
  }

  create_plot <- new_plot
}
