#' Two-way sensitivity analysis using linear regression metamodeling from PSA results
#'
#' This function displays a two-way sensitivity analysis (TWSA) graph
#' by estimating a linear regression metamodel of a PSA for a given
#' decision-analytic model
#'
#' @param psa_obj probabilistic sensitivity analysis object, from
#' \code{\link{make_psa_obj}}. For a deterministic analysis, use
#' \code{\link{run_twsa_det}}, which returns \code{twsa} objects directly.
#' @param param1 String with the name of the first parameter of interest
#' @param param2 String with the name of the second parameter of interest

#' @inheritParams metamodel
#' @inheritParams predict.metamodel
#'
#' @return An object of class \code{data.frame} and \code{twsa} with the results
#' of the sensitivity analysis. Can be visualized with \code{\link{plot.twsa}}
#'
#' @export
twsa_from_psa <- function(psa_obj, param1 = NULL, param2 = NULL, ranges = NULL,
                          nsamp = 100,
                          outcome = c("eff", "cost", "nhb", "nmb", "nhb_loss", "nmb_loss"),
                          wtp = NULL,
                          strategies = NULL,
                          poly.order = 2) {
  outcome <- match.arg(outcome)
  if (inherits(psa_obj, "psa")) {
    if (is.null(param1) || is.null(param2)) {
      stop("both param1 and param2 must be provided")
    }

    v_params <- c(param1, param2)

    # Use other_outcome when there is no effectiveness, as in the psa objects from run_psa()
    if (is.null(psa_obj$effectiveness) && !is.null(psa_obj$other_outcome)) {
      psa_obj$effectiveness <- psa_obj$other_outcome
    }

    # run metamodel
    mm <- metamodel("twoway", psa_obj, v_params, strategies, outcome, wtp,
                    "poly", poly.order)
    # predict outcomes
    df_tw <- predict(mm, ranges, nsamp)

  } else {
    stop("A psa object must be provided")
  }

  # define classes
  class(df_tw) <- c("twsa", "data.frame")
  df_tw
}

#' Two-way sensitivity analysis (deprecated)
#'
#' @description
#' `twsa()` is deprecated: use [twsa_from_psa()] for a PSA. A deterministic
#' two-way analysis is run with [run_twsa_det()], which returns `twsa` objects
#' directly. `twsa()` still works and passes its arguments on, with a
#' deprecation warning.
#'
#' @param sa_obj a `psa` object, or a `dsa_twoway` object.
#' @inheritParams twsa_from_psa
#' @return A `twsa` object, as returned by [twsa_from_psa()].
#' @keywords internal
#' @export
twsa <- function(sa_obj, param1 = NULL, param2 = NULL, ranges = NULL,
                 nsamp = 100,
                 outcome = c("eff", "cost", "nhb", "nmb", "nhb_loss", "nmb_loss"),
                 wtp = NULL,
                 strategies = NULL,
                 poly.order = 2) {
  deprecate_soft("1.1.0", "twsa()", "twsa_from_psa()")
  outcome <- match.arg(outcome)
  if (inherits(sa_obj, "dsa_twoway")) {
    create_dsa_twoway_obj(sa_obj, outcome = outcome, wtp = wtp)
  } else {
    twsa_from_psa(sa_obj, param1 = param1, param2 = param2, ranges = ranges,
                  nsamp = nsamp, outcome = outcome, wtp = wtp,
                  strategies = strategies, poly.order = poly.order)
  }
}


#' Convert the results of a twoway DSA into an twsa object
#'
#' This function uses the DSA results directly to show how the selected outcome
#' varies as a function of the input parameter of interest. It is called
#' internally by \code{\link{run_twsa_det}} and should not be called by the user.
#'
#' @param dsa_twoway_obj a dsa_twoway object
#' @param outcome called internally, usually "eff"
#' @param wtp default NULL, but needed to be supplied to calculate_outcome
#' function
#'
#' @return An object of class \code{data.frame} and \code{twsa} with the results
#' of the sensitivity analysis. Can be visualized with \code{\link{plot.twsa}}
#' @keywords internal
create_dsa_twoway_obj <- function(dsa_twoway_obj,
                                  outcome = c("eff", "cost", "nhb", "nmb",
                                              "nhb_loss", "nmb_loss"),
                                  wtp = NULL) {
  outcome <- match.arg(outcome)
  if (inherits(dsa_twoway_obj, "dsa_twoway")) {
    df_params <- dsa_twoway_obj$parameters
    if (is.null(dsa_twoway_obj$effectiveness) && !is.null(dsa_twoway_obj$other_outcome)) {
      df_eff <- dsa_twoway_obj$other_outcome
    } else {
      df_eff <- dsa_twoway_obj$effectiveness
    }
    df_cost      <- dsa_twoway_obj$cost
    v_strategies <- dsa_twoway_obj$strategies
    v_parnames   <- dsa_twoway_obj$parnames

    # calculate outcomes
    # calculate outcome of interest
    df_y        <- calculate_outcome(outcome, df_cost, df_eff, wtp)
    names(df_y) <- v_strategies

    # loop over dsa's and create df_tw
    df_tw <- NULL
    for (s in v_strategies) {
      # maybe extract this out later - shared with predict.metamodel
      df_new <- data.frame("p1" = df_params[, v_parnames[1]],
                           "p2" = df_params[, v_parnames[2]],
                           "strategy" = s, "outcome_val" = df_y[, s])
      df_tw <- rbind(df_tw, df_new, stringsAsFactors = FALSE)
    }
    names(df_tw)[1:2] <- v_parnames
    # make strategies in twsa object into ordered factors
    df_tw$strategy <- factor(df_tw$strategy, levels = v_strategies, ordered = TRUE)
  }

  # define classes
  class(df_tw) <- c("twsa", "data.frame")
  df_tw
}


#' Two-way sensitivity analysis plot
#'
#' @param x a twsa object
#' @inheritParams add_common_aes
#' @param maximize If \code{TRUE}, plot of strategy with maximum expected outcome
#' (default); if \code{FALSE}, plot of strategy with minimum expected outcome
#' @param basecase named list of specific combination of param1 and param2 values to highlight
#' on the returned plot. Each list element must have the same name as the corresponding
#' parameter in the \code{twsa} object.
#'
#' @import ggplot2
#' @import dplyr
#' @importFrom rlang !!
#' @importFrom rlang sym
#' @return A \code{ggplot2} plot of the two-way sensitivity analysis.
#' @export
plot.twsa <- function(x, maximize = TRUE,
                      col = c("access", "full", "bw"),
                      n_x_ticks = 6,
                      n_y_ticks = 6,
                      txtsize = 12,
                      basecase = NULL,
                      xlim = NULL,
                      ylim = NULL,
                      ...) {

  outcome_val <- strategy <- NULL
  # parameter names
  v_params <- names(x)[c(1, 2)]
  param1 <- v_params[1]
  param2 <- v_params[2]

  # get optimal strategy
  # thanks to
  # https://stackoverflow.com/questions/24237399/how-to-select-the-rows-with-maximum-values-in-each-group-with-dplyr
  if (maximize) {
    obj_fn <- which.max
  } else {
    obj_fn <- which.min
  }
  df_opt <- x %>%
    group_by(.data[[param1]], .data[[param2]]) %>%
    slice(obj_fn(outcome_val))
  g <- ggplot(df_opt, aes(x = !!sym(param1), y = !!sym(param2))) +
    geom_tile(aes(fill = strategy)) +
    theme_bw() +
    xlab(param1) +
    ylab(param2)

  if (!is.null(basecase)) {
    if (!all(names(basecase) %in% names(x)[1:2])) {
      stop("Some parameter names in the basecase argument do not match param1 or param2 of twsa")
    }
    # create data.frame for "basecase" values
    df_basecase <- as.data.frame(basecase)

    g <- g +
      geom_point(mapping = aes(x = !!sym(param1), y = !!sym(param2)),
                 data = df_basecase,
                 shape = 8)
  }

  col <- match.arg(col)
  add_common_aes(g, txtsize, col = col, col_aes = "fill",
                 scale_name = "Strategy",
                 continuous = c("x", "y"),
                 n_x_ticks = n_x_ticks,
                 n_y_ticks = n_y_ticks,
                 xlim = xlim, ylim = ylim,
                 xexpand = c(0, 0),
                 yexpand = c(0, 0))
}
