#' Two-way sensitivity analysis using linear regression metamodeling from PSA results
#'
#' This function displays a two-way sensitivity analysis (TWSA) graph
#' by estimating a linear regression metamodel of a PSA for a given
#' decision-analytic model
#'
#' @param psa_obj probabilistic sensitivity analysis object, from
#' \code{\link{make_psa_obj}}. For a deterministic analysis, use
#' \code{\link{run_twsa_det}}, which returns \code{twsa} objects directly, or
#' \code{\link{twsa_from_dsa}} for a \code{dsa_twoway} object.
#' @param param1 String with the name of the first parameter of interest
#' @param param2 String with the name of the second parameter of interest

#' @inheritParams metamodel
#' @inheritParams predict.metamodel
#'
#' @return A \code{data.frame} of class \code{twsa} with the outcome of each strategy over a grid of
#' values of \code{param1} and \code{param2}. It can be visualized with \code{\link{plot.twsa}}.
#'
#' @seealso \code{\link{plot.twsa}}, \code{\link{run_twsa_det}}
#'
#' @examples
#' data("cancer_psa_data")
#' l_psa <- make_psa_obj(cost = cancer_psa_data$cost,
#'                       effectiveness = cancer_psa_data$effectiveness,
#'                       parameters = cancer_psa_data$parameters,
#'                       strategies = cancer_psa_data$strategies)
#'
#' # strategy with the highest predicted net monetary benefit as two parameters vary
#' df_twsa <- twsa_from_psa(l_psa, param1 = "pFailChemo", param2 = "muDieCancer",
#'                          outcome = "nmb", wtp = 100000)
#' head(df_twsa)
#' plot(df_twsa)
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
#' `twsa()` is deprecated: use [twsa_from_psa()] for a PSA object and
#' [twsa_from_dsa()] for a `dsa_twoway` object. [run_twsa_det()] returns `twsa`
#' objects directly. `twsa()` still works and passes its arguments on, with a
#' deprecation warning.
#'
#' @param sa_obj a `psa` object, or a `dsa_twoway` object.
#' @inheritParams twsa_from_psa
#' @return A `twsa` object, as returned by [twsa_from_psa()] or
#' [twsa_from_dsa()].
#' @md
#' @keywords internal
#' @export
twsa <- function(sa_obj, param1 = NULL, param2 = NULL, ranges = NULL,
                 nsamp = 100,
                 outcome = c("eff", "cost", "nhb", "nmb", "nhb_loss", "nmb_loss"),
                 wtp = NULL,
                 strategies = NULL,
                 poly.order = 2) {
  outcome <- match.arg(outcome)
  if (inherits(sa_obj, "dsa_twoway")) {
    deprecate_soft("1.1.0", "twsa()", "twsa_from_dsa()")
    twsa_from_dsa(sa_obj, outcome = outcome, wtp = wtp)
  } else {
    deprecate_soft("1.1.0", "twsa()", "twsa_from_psa()")
    twsa_from_psa(sa_obj, param1 = param1, param2 = param2, ranges = ranges,
                  nsamp = nsamp, outcome = outcome, wtp = wtp,
                  strategies = strategies, poly.order = poly.order)
  }
}


#' Two-way sensitivity analysis from a deterministic analysis
#'
#' Turns the results of a two-way deterministic sensitivity analysis, stored in
#' a \code{dsa_twoway} object, into a \code{twsa} object. The outcome is
#' computed directly from the model results at each combination of parameter
#' values, with no metamodel. Use it when you ran the model yourself and built
#' the object with \code{\link{create_dsa_twoway}}; \code{\link{run_twsa_det}}
#' already returns \code{twsa} objects.
#'
#' @param dsa_twoway_obj a \code{dsa_twoway} object, from
#' \code{\link{create_dsa_twoway}}.
#' @inheritParams twsa_from_psa
#'
#' @return An object of class \code{data.frame} and \code{twsa} with the results
#' of the sensitivity analysis. Can be visualized with \code{\link{plot.twsa}}
#' @examples
#' df_params <- expand.grid(p_cure = seq(0, 1, by = 0.25),
#'                          c_new = c(2000, 4000, 6000))
#' df_eff <- data.frame(Standard = 10 + 0 * df_params$p_cure,
#'                      New = 9 + 2 * df_params$p_cure)
#' df_cost <- data.frame(Standard = 1000 + 0 * df_params$c_new,
#'                       New = df_params$c_new)
#' dsa <- create_dsa_twoway(df_params, df_eff, c("Standard", "New"), df_cost)
#' tw <- twsa_from_dsa(dsa, outcome = "nmb", wtp = 5000)
#' plot(tw)
#' @export
twsa_from_dsa <- function(dsa_twoway_obj,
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
  } else {
    stop("dsa_twoway_obj must have class 'dsa_twoway'")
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
#' @examples
#' data("cancer_psa_data")
#' l_psa <- make_psa_obj(cost = cancer_psa_data$cost,
#'                       effectiveness = cancer_psa_data$effectiveness,
#'                       parameters = cancer_psa_data$parameters,
#'                       strategies = cancer_psa_data$strategies)
#' df_twsa <- twsa_from_psa(l_psa, param1 = "pFailChemo", param2 = "muDieCancer",
#'                          outcome = "nmb", wtp = 100000)
#' plot(df_twsa)
#'
#' # mark a base case (here, close to the PSA means), in black and white
#' plot(df_twsa, basecase = list(pFailChemo = 0.45, muDieCancer = 0.2), col = "bw")
#'
#' # the strategy with the lowest expected cost
#' df_twsa_cost <- twsa_from_psa(l_psa, param1 = "pFailChemo", param2 = "muDieCancer",
#'                               outcome = "cost")
#' plot(df_twsa_cost, maximize = FALSE)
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
