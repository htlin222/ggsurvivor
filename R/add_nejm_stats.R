#' Add NEJM-style statistics annotation
#'
#' Adds a New England Journal of Medicine-styled statistics annotation block in
#' the upper-right of a survival figure. The block includes the number of events
#' over the number of patients per stratum, the median survival time with 95%
#' confidence interval per stratum, and (when there are at least two strata) the
#' overall hazard ratio (with 95% CI) and the log-rank p-value.
#'
#' Hazard ratios are calculated with `survival::coxph()` using the same formula
#' and data found in the `survfit2` object; the reference level is the first
#' factor level. P-values are calculated with `survfit2_p()` (log-rank test).
#'
#' Use this function _after_ any `scale_*` calls so that the annotation
#' coordinates match the final axis ranges.
#'
#' @param show_n_deaths logical. Show the "No. of Deaths/No. of Patients"
#' column. Default `TRUE`.
#' @param show_median_survival logical. Show the median survival column with
#' 95% CI. Default `TRUE`.
#' @param show_hr logical. Show the hazard ratio (95% CI) line. Default `TRUE`.
#' @param show_pvalue logical. Show the p-value line. Default `TRUE`.
#' @param outcome_label string used in the hazard ratio label, e.g. `"death"`
#' producing `"Hazard ratio for death"`. Default `"death"`.
#' @param hr_label optional override for the full hazard ratio label. When
#' `NULL` (default), the label `"Hazard ratio for {outcome_label}"` is used.
#' @param pvalue_label string label preceding the p-value. Default
#' `"2 sided P"`.
#' @param median_label string used as the median column header. Default
#' `"Median Overall\nSurvival (95% CI)"`.
#' @param deaths_label string used as the deaths column header. Default
#' `"No. of Deaths/\nNo. of Patients"`.
#' @param strata_labels optional named character vector to relabel strata in
#' the table. Names should match the strata levels (without the variable
#' prefix). Default `NULL`.
#' @param digits_median integer; decimal places for median survival. Default 1.
#' @param digits_hr integer; decimal places for hazard ratio. Default 2.
#' @param pvalue_fun function used to format the p-value. Default
#' [format_p()].
#' @param size numeric size for the annotation text passed to
#' `ggplot2::annotate("text")`. Default `3.5`.
#' @param x,y optional numeric coordinates of the upper-right corner of the
#' annotation, in data units. When `NULL` (default), placement is inferred
#' from the panel ranges so the table sits in the upper-right.
#' @param hjust horizontal justification of the rightmost column. Default `1`.
#' @param ... additional arguments passed to `ggplot2::annotate("text", ...)`,
#' e.g. `family = "serif"`.
#'
#' @return a ggplot2 figure
#' @export
#'
#' @seealso [theme_ggsurvfit_nejm()], [add_pvalue()], [survfit2_p()]
#' @examples
#' library(ggplot2)
#'
#' survfit2(Surv(time, status) ~ surg, data = df_colon) %>%
#'   ggsurvfit() +
#'   add_censor_mark(shape = 1, size = 2) +
#'   add_risktable(risktable_stats = "n.risk") +
#'   theme_ggsurvfit_nejm() +
#'   scale_ggsurvfit(
#'     x_scales = list(expand = c(0, 0)),
#'     y_scales = list(expand = c(0, 0))
#'   ) +
#'   add_nejm_stats()
add_nejm_stats <- function(show_n_deaths = TRUE,
                           show_median_survival = TRUE,
                           show_hr = TRUE,
                           show_pvalue = TRUE,
                           outcome_label = "death",
                           hr_label = NULL,
                           pvalue_label = "2 sided P",
                           median_label = "Median Overall\nSurvival (95% CI)",
                           deaths_label = "No. of Deaths/\nNo. of Patients",
                           strata_labels = NULL,
                           digits_median = 1,
                           digits_hr = 2,
                           pvalue_fun = format_p,
                           size = 3.5,
                           x = NULL,
                           y = NULL,
                           hjust = 1,
                           ...) {
  empty <- list()
  structure(
    empty,
    class = "add_nejm_stats",
    args = list(
      show_n_deaths = show_n_deaths,
      show_median_survival = show_median_survival,
      show_hr = show_hr,
      show_pvalue = show_pvalue,
      outcome_label = outcome_label,
      hr_label = hr_label,
      pvalue_label = pvalue_label,
      median_label = median_label,
      deaths_label = deaths_label,
      strata_labels = strata_labels,
      digits_median = digits_median,
      digits_hr = digits_hr,
      pvalue_fun = pvalue_fun,
      size = size,
      x = x,
      y = y,
      hjust = hjust,
      dots = rlang::dots_list(...)
    )
  )
}

#' @export
ggplot_add.add_nejm_stats <- function(object, plot, ...) {
  update_add_nejm_stats(plot, object)
}

update_add_nejm_stats <- function(p, object) {
  .is_ggsurvfit(p, fun_name = "add_nejm_stats()")
  args <- attr(object, "args")

  build <- suppressWarnings(ggplot2::ggplot_build(p))
  survfit <- build$plot[["data"]][["survfit"]][[1]]

  if (!inherits(survfit, "survfit2")) {
    cli_inform(c(
      "!" = "{.code add_nejm_stats()} works with objects created with {.code survfit2()}.",
      "i" = "{.code add_nejm_stats()} has been ignored."
    ))
    return(p)
  }

  # extract per-stratum summary table -----------------------------------------
  s_table <- summary(survfit)$table
  if (is.null(dim(s_table))) {
    s_table <- t(as.matrix(s_table))
    rownames(s_table) <- "Overall"
  }

  strata_raw <- rownames(s_table)
  strata_clean <- sub("^[^=]+=", "", strata_raw)
  if (!is.null(args$strata_labels)) {
    map <- args$strata_labels
    hit <- strata_clean %in% names(map)
    strata_clean[hit] <- unname(map[strata_clean[hit]])
  }

  pick <- function(cols, mat = s_table) {
    out <- rep(NA_real_, nrow(mat))
    hit <- intersect(cols, colnames(mat))[1]
    if (!is.na(hit)) out <- as.numeric(mat[, hit])
    out
  }

  n      <- pick(c("records", "n"))
  events <- pick("events")
  med    <- pick("median")
  lcl    <- pick(c("0.95LCL", ".95LCL", "lower 0.95"))
  ucl    <- pick(c("0.95UCL", ".95UCL", "upper 0.95"))

  fmt_num <- function(z, d = 1) {
    ifelse(is.na(z), "NE", formatC(z, format = "f", digits = d))
  }

  deaths_text <- sprintf("%d/%d", as.integer(events), as.integer(n))
  median_text <- paste0(
    fmt_num(med, args$digits_median), " (",
    fmt_num(lcl, args$digits_median), "–",
    fmt_num(ucl, args$digits_median), ")"
  )

  # hazard ratio --------------------------------------------------------------
  hr_text <- NULL
  if (isTRUE(args$show_hr) && length(strata_clean) >= 2L &&
      !inherits(survfit, "survfitcox")) {
    formula <- .extract_formula_from_survfit(survfit)
    data    <- .extract_data_from_survfit(survfit)
    cox_fit <- tryCatch(
      survival::coxph(formula = formula, data = data),
      error = function(e) NULL,
      warning = function(w) NULL
    )
    if (!is.null(cox_fit)) {
      ci <- summary(cox_fit)$conf.int
      if (!is.null(ci) && nrow(ci) >= 1L) {
        hr     <- ci[1L, "exp(coef)"]
        hr_lcl <- ci[1L, "lower .95"]
        hr_ucl <- ci[1L, "upper .95"]
        label  <- args$hr_label %||% paste0("Hazard ratio for ", args$outcome_label)
        hr_text <- sprintf(
          "%s, %s (95%% CI, %s–%s)",
          label,
          formatC(hr,     format = "f", digits = args$digits_hr),
          formatC(hr_lcl, format = "f", digits = args$digits_hr),
          formatC(hr_ucl, format = "f", digits = args$digits_hr)
        )
      }
    }
  }

  # p-value -------------------------------------------------------------------
  pvalue_text <- NULL
  if (isTRUE(args$show_pvalue) && length(strata_clean) >= 2L) {
    p_str <- tryCatch(
      survfit2_p(survfit, pvalue_fun = args$pvalue_fun, prepend_p = FALSE),
      error = function(e) NULL
    )
    if (!is.null(p_str)) {
      sep <- if (grepl("^<|^>", p_str)) "" else "="
      pvalue_text <- paste0(args$pvalue_label, sep, p_str)
    }
  }

  # placement -----------------------------------------------------------------
  x_range <- build$layout$panel_params[[1]]$x.range
  y_range <- build$layout$panel_params[[1]]$y.range

  pad_x <- diff(x_range) * 0.02
  pad_y <- diff(y_range) * 0.02
  x_right <- args$x %||% (x_range[2] - pad_x)
  y_top   <- args$y %||% (y_range[2] - pad_y)

  show_deaths <- isTRUE(args$show_n_deaths)
  show_median <- isTRUE(args$show_median_survival)

  col_gap <- diff(x_range) * 0.05
  median_w <- diff(x_range) * 0.22
  deaths_w <- diff(x_range) * 0.18

  col_median_x <- x_right
  col_deaths_x <- x_right - if (show_median) (median_w + col_gap) else 0
  col_label_x  <- if (show_deaths) col_deaths_x - deaths_w
                  else if (show_median) col_median_x - median_w
                  else x_right

  line_h <- diff(y_range) * 0.045
  size <- args$size

  base_text <- function(x, y, label, hjust = 1, fontface = "plain", vjust = 1) {
    rlang::inject(ggplot2::annotate(
      "text", x = x, y = y, label = label,
      size = size, hjust = hjust, vjust = vjust, fontface = fontface,
      !!!(args$dots %||% list())
    ))
  }

  ann <- list()

  # header row (2 lines tall)
  if (show_deaths) {
    ann[[length(ann) + 1L]] <- base_text(
      col_deaths_x, y_top, args$deaths_label, hjust = 1, vjust = 1
    )
  }
  if (show_median) {
    ann[[length(ann) + 1L]] <- base_text(
      col_median_x, y_top, args$median_label, hjust = 1, vjust = 1
    )
  }

  # data rows
  y_data_start <- y_top - line_h * 2.4
  for (i in seq_along(strata_clean)) {
    yr <- y_data_start - line_h * (i - 1L)
    ann[[length(ann) + 1L]] <- base_text(
      col_label_x, yr, strata_clean[i], hjust = 0, vjust = 0.5,
      fontface = "bold"
    )
    if (show_deaths) {
      ann[[length(ann) + 1L]] <- base_text(
        col_deaths_x, yr, deaths_text[i], hjust = 1, vjust = 0.5
      )
    }
    if (show_median) {
      ann[[length(ann) + 1L]] <- base_text(
        col_median_x, yr, median_text[i], hjust = 1, vjust = 0.5
      )
    }
  }

  y_after_rows <- y_data_start - line_h * length(strata_clean)

  if (!is.null(hr_text)) {
    y_after_rows <- y_after_rows - line_h * 1.2
    ann[[length(ann) + 1L]] <- base_text(
      col_median_x, y_after_rows, hr_text, hjust = 1, vjust = 0.5
    )
  }
  if (!is.null(pvalue_text)) {
    y_after_rows <- y_after_rows - line_h
    ann[[length(ann) + 1L]] <- base_text(
      col_median_x, y_after_rows, pvalue_text, hjust = 1, vjust = 0.5
    )
  }

  p + ann
}
