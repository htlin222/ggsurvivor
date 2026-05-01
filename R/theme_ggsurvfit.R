#' Survfit Plot Themes
#'
#' @description
#' Returns ggplot list of calls defining a theme.
#' - `theme_ggsurvfit_default()`: Builds on `theme_bw()` with increased text sizes.
#' - `theme_ggsurvfit_KMunicate()`: Theme to create KMunicate-styled figures. \doi{10.1136/bmjopen-2019-030215}
#' - `theme_ggsurvfit_nejm()`: Theme to create New England Journal of Medicine-styled figures.
#' Builds on `theme_classic()`, applies the NEJM color palette, removes panel grids,
#' and pins both axes so they begin exactly at the origin (0, 0). Pair with
#' [add_nejm_stats()] for the upper-right summary block and [add_risktable()]
#' for the at-risk table.
#'
#' @return a ggplot2 theme
#' @name theme_ggsurvfit
#' @examples
#' survfit2(Surv(time, status) ~ sex, data = df_lung) %>%
#'   ggsurvfit(theme = theme_ggsurvfit_default()) +
#'   scale_ggsurvfit()
#'
#' survfit2(Surv(time, status) ~ surg, data = df_colon) %>%
#'   ggsurvfit() +
#'   add_censor_mark(shape = 1, size = 2) +
#'   add_risktable(risktable_stats = "n.risk") +
#'   theme_ggsurvfit_nejm() +
#'   add_nejm_stats()
NULL

#' @export
#' @rdname theme_ggsurvfit
theme_ggsurvfit_default <- function() {
  list(
    ggplot2::theme_bw(),
    ggplot2::theme(legend.position = "bottom"),
    ggplot2::theme(strip.background = ggplot2::element_blank()),
    ggplot2::theme(axis.text = ggplot2::element_text(size = 10)),
    ggplot2::theme(axis.title = ggplot2::element_text(size = 12)),
    ggplot2::theme(legend.text = ggplot2::element_text(size = 10))
  )
}

#' @export
#' @rdname theme_ggsurvfit
theme_ggsurvfit_KMunicate <- function() {
  list(
    theme_ggsurvfit_default(),
    ggplot2::theme_minimal(),
    ggplot2::theme(
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor.x = ggplot2::element_blank(),
      panel.grid.minor.y = ggplot2::element_blank()
    ),
    ggplot2::labs(color = NULL, fill = NULL, linetype = NULL)
  )
}

# NEJM-style colour palette (Lancet/NEJM hybrid favoured in oncology figures)
nejm_palette <- c(
  "#0072B5", # NEJM blue
  "#BC3C29", # NEJM red
  "#E18727", # NEJM orange
  "#20854E", # NEJM green
  "#7876B1", # NEJM purple
  "#6F99AD", # NEJM teal
  "#FFDC91", # NEJM yellow
  "#EE4C97"  # NEJM pink
)

#' @export
#' @rdname theme_ggsurvfit
theme_ggsurvfit_nejm <- function() {
  list(
    ggplot2::theme_classic(base_size = 12),
    ggplot2::theme(
      legend.position = "none",
      axis.line   = ggplot2::element_line(linewidth = 0.5, colour = "black"),
      axis.ticks  = ggplot2::element_line(linewidth = 0.4, colour = "black"),
      axis.text   = ggplot2::element_text(size = 10,  colour = "black"),
      axis.title  = ggplot2::element_text(size = 12,  colour = "black"),
      panel.grid  = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(15, 25, 5, 10)
    ),
    ggplot2::scale_x_continuous(expand = c(0, 0)),
    ggplot2::scale_y_continuous(
      expand = c(0, 0),
      limits = c(0, 1 + sqrt(.Machine$double.eps)),
      labels =
        switch(rlang::is_installed("scales", version = "1.1.0"),
               scales::label_percent()) %||%
        label_percent_imposter
    ),
    ggplot2::scale_colour_manual(values = nejm_palette, aesthetics = c("colour", "fill"))
  )
}
