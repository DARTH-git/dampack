#' A function that is used to calculate all outcomes
#'
#' @param outcome choice of outcome
#' @param cost data frame with costs
#' @param effect data frame with effects
#' @param wtp willingness-to-pay threshold
#' @return a data.frame of the desired outcome values for each strategy
#' @keywords internal
calculate_outcome <- function(outcome = c("nhb", "nmb", "eff", "cost", "nhb_loss",
                                          "nmb_loss", "nhb_loss_voi", "nmb_loss_voi"),
                              cost, effect, wtp = 50000) {
  outcome <- match.arg(outcome)
  n_sim <- nrow(cost)

  if (outcome == "eff") {
    return(effect)
  }
  if (outcome == "cost") {
    return(cost)
  }

  if (is.null(wtp)) {
    # the call. = FALSE makes the error message more clear
    stop("wtp must be provided for NHB and NMB",  call. = FALSE)
  }
  if (is.null(cost)) {
    stop("must provide cost for NHB and NMB.",  call. = FALSE)
  }

  # Net benefit is the base quantity for every remaining outcome
  net_outcome <- if (grepl("^nhb", outcome)) "nhb" else "nmb"
  df_netben <- if (net_outcome == "nhb") {
    if (any(!(wtp > 0))) {
      stop("The net health benefit (NHB) is not defined at a willingness-to-pay ",
           "threshold of 0 or less. Use positive thresholds, or the net monetary ",
           "benefit (\"nmb\").", call. = FALSE)
    }
    effect - cost / wtp
  } else {
    effect * wtp - cost
  }

  if (outcome %in% c("nhb", "nmb")) {
    return(df_netben)
  }
  if (endsWith(outcome, "_loss_voi")) {
    return(calculate_loss_voi(df_netben))
  } else {
    # Only "_loss" outcomes remain
    return(calculate_loss(df_netben, n_sim))
  }
}

#' A function that is used to calculate NHB and NMB loss outcomes
#'
#' @param df_netben data frame with the net benefit calculations
#' @param n_strat the number of strategies
#' @return a data.frame of the desired outcome values for each strategy
#' @keywords internal
calculate_loss <- function(df_netben, n_strat) {
  # exact comparison; ties go to the first strategy (see ceac())
  v_max_str_rowwise <- max.col(df_netben, ties.method = "first")
  df_netben[cbind(seq_len(n_strat), v_max_str_rowwise)] - df_netben
}

#' A function that is used to calculate NHB and NMB loss VOI outcomes
#'
#' @param df_netben data frame with the net benefit calculations
#' @return a data.frame of the desired outcome values for each strategy
#' @keywords internal
calculate_loss_voi <- function(df_netben) {
  max_str <- which.max(colMeans(df_netben))
  df_netben - df_netben[, max_str]
}
