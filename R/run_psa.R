#' Calculate outcomes for a PSA using a user-defined function.
#'
#' @description \code{run_psa} calculates outcomes using a user-defined function and creates PSA objects
#' corresponding to the specified outcomes.
#'
#' @param psa_samp A data frame with samples of parameters for a probabilistic sensitivity analysis (PSA)
#' @param params_basecase a named list of base case values for input parameters needed by \code{FUN},
#' the user-defined function.
#' @param FUN Function that takes the parameter values in \code{psa_samp} and \code{...} to
#' produce the \code{outcome} of interest. The \code{FUN} must return a data frame
#' where the first column are the strategy names and the rest of the columns must be outcomes.
#' @param outcomes String vector with the outcomes of interest from \code{FUN}.
#' @param strategies vector of strategy names. The default \code{NULL} will use
#' strategy names in \code{FUN}
#' @param currency symbol for the currency being used (ex. "$", "£")
#' @param progress \code{TRUE} or \code{FALSE} for whether or not function progress
#'  should be displayed in console.
#' @param ... Additional arguments to user-defined \code{FUN}
#'
#'
#' @return
#' A list containing PSA objects for each outcome in \code{outcomes}.
#'
#' @seealso
#' \code{\link{run_psa}},
#' \code{\link{make_psa_obj}},
#' \code{\link{gen_psa_samp}}
#'
#' @examples
#' # A tiny decision model. Treatment fails with probability p_fail under standard care
#' # and with half that probability under the new treatment, which costs c_trt. A failure
#' # costs 20,000 and loses 2 QALYs. FUN takes a named list of parameters and returns a data
#' # frame with the strategy names in its first column and one column per outcome.
#' f_model <- function(l_params, wtp = 50000) {
#'   v_p_fail <- l_params$p_fail * c(1, 0.5)
#'   v_cost <- c(0, l_params$c_trt) + 20000 * v_p_fail
#'   v_qaly <- 10 - 2 * v_p_fail
#'   data.frame(Strategy = c("Standard", "New"),
#'              Cost = v_cost,
#'              QALY = v_qaly,
#'              NMB = wtp * v_qaly - v_cost)
#' }
#' l_params_basecase <- list(p_fail = 0.3, c_trt = 15000)
#' f_model(l_params_basecase)
#'
#' # 100 PSA samples of the two parameters
#' set.seed(2026)
#' df_psa_samp <- gen_psa_samp(params = c("p_fail", "c_trt"),
#'                             dists = c("beta", "gamma"),
#'                             parameterization_types = c("mean, sd", "mean, sd"),
#'                             dists_params = list(c(0.3, 0.05), c(15000, 3000)),
#'                             nsamp = 100)
#'
#' # run the model on every sample: a list with one psa object per outcome
#' l_psa_out <- run_psa(psa_samp = df_psa_samp,
#'                      params_basecase = l_params_basecase,
#'                      FUN = f_model,
#'                      outcomes = c("Cost", "QALY"),
#'                      strategies = c("Standard", "New"),
#'                      progress = FALSE)
#' names(l_psa_out)
#'
#' # combine the cost and QALY outcomes into one psa object for cost-effectiveness analysis
#' l_psa <- make_psa_obj(cost = l_psa_out$Cost$other_outcome,
#'                       effectiveness = l_psa_out$QALY$other_outcome,
#'                       parameters = l_psa_out$Cost$parameters,
#'                       strategies = l_psa_out$Cost$strategies)
#' plot(l_psa)
#' calculate_icers_psa(l_psa)
#' @export
run_psa <- function(psa_samp, params_basecase = NULL, FUN, outcomes = NULL,
                    strategies = NULL, currency = "$", progress = TRUE, ...) {
  l_opt_arg_val <- list(...)

  if (!is.null(params_basecase)) {
    v_replace_var <- names(psa_samp)[names(psa_samp) %in% names(params_basecase)]
    l_new_params <- params_basecase
    # replace values in new_params
    l_new_params[v_replace_var] <- psa_samp[1, v_replace_var]
    l_fun_input_test <- c(list(l_new_params), l_opt_arg_val)
  } else {
    l_fun_input_test <- c(list(psa_samp[1, ]), l_opt_arg_val)
  }

  # run FUN once on the first PSA sample to check it, and report its error if it fails
  userfun <- tryCatch(do.call(FUN, l_fun_input_test),
                      error = function(e) {
                        stop("FUN is not well defined by the parameter values and ...: ",
                             conditionMessage(e), call. = FALSE)
                      })

  if (is.null(strategies)) {
    strategies <- paste0("st_", userfun[, 1])
  }

  if (!is.data.frame(userfun)) {
    stop("FUN should return a data.frame with >= 2 columns. 1st column is strategy name; the rest are outcomes")
  }

  if (length(strategies) != length(userfun[, 1])) {
    stop("number of strategies is not the same as the number of strategies in user defined FUN")
  }

  v_outcomes <- colnames(userfun)[-1]

  if (!all(outcomes %in% v_outcomes)) {
    stop("at least one outcome is not in FUN outcomes")
  }
  if (is.null(outcomes)) outcomes <- v_outcomes

  l_sim_out <- vector(mode = "list", length = nrow(psa_samp))



  if (!is.null(params_basecase)) {
    v_replace_var <- names(psa_samp)[names(psa_samp) %in% names(params_basecase)]
    l_new_params <- params_basecase
    for (i in seq_len(nrow(psa_samp))) {
      # replace values in new_params
      l_new_params[v_replace_var] <- psa_samp[i, v_replace_var]
      l_fun_input <- c(list(l_new_params), l_opt_arg_val)
      l_sim_out[[i]] <- do.call(FUN, l_fun_input)
      # display progress every 10%
      if (progress == TRUE) {
        if (i / (nrow(psa_samp) / 10) == round(i / (nrow(psa_samp) / 10), 0) && progress == TRUE) {
          cat("\r", paste(i / nrow(psa_samp) * 100, "% done", sep = " "))
        }
      }
    }
  } else {
    for (i in seq_len(nrow(psa_samp))) {
      l_fun_input <- c(list(psa_samp[i, ]), l_opt_arg_val)
      l_sim_out[[i]] <- do.call(FUN, l_fun_input)
      # display progress every 10%
      if (progress == TRUE) {
        if (i / (nrow(psa_samp) / 10) == round(i / (nrow(psa_samp) / 10), 0) && progress == TRUE) {
          cat("\r", paste(i / nrow(psa_samp) * 100, "% done", sep = " "))
        }
      }
    }
  }

  n_outcomes <- length(outcomes)
  l_outcomes <- vector(mode = "list", length = n_outcomes)
  names(l_outcomes) <- outcomes
  for (j in seq_len(n_outcomes)) {
    l_outcomes[[j]] <- lapply(l_sim_out,
                              function(x, tmp_out = outcomes[j]) {
                                t(x[[outcomes[j]]])
                              })
    l_outcomes[[j]] <- as.data.frame(do.call(rbind, l_outcomes[[j]]))
    colnames(l_outcomes[[j]]) <- strategies
  }



  # drop the sample-number column that gen_psa_samp() adds first, but no real parameter
  df_parameters <- psa_samp
  if (names(df_parameters)[1] == "nsamp") {
    df_parameters <- df_parameters[, -1, drop = FALSE]
  }

  l_psa_out <- vector(mode = "list", length = n_outcomes)
  for (j in seq_len(n_outcomes)) {
    l_psa_out[[j]] <- make_psa_obj(cost = NULL, effectiveness = NULL,
                                   other_outcome = l_outcomes[[j]],
                                   parameters = df_parameters, strategies = strategies,
                                   currency = currency)
  }


  names(l_psa_out) <- outcomes

  l_psa_out
}
