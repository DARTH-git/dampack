#' Run deterministic one-way sensitivity analysis (OWSA)
#'
#' @description This function runs a deterministic one-way sensitivity analysis (OWSA) on a
#' given function that produces outcomes.
#'
#' @param params_range data.frame with 3 columns in the following order: "pars",
#' "min", and "max". The number of samples from this range is
#' determined by \code{nsamp}. "pars" are the parameters of interest and must be a subset of
#' the parameters from \code{params_basecase}.
#' @param params_basecase a named list of basecase values for input parameters needed by \code{FUN},
#' the user-defined function.
#' @param nsamp number of sets of parameter values to be generated. If \code{NULL}, 100 parameter
#' values are used
#' @param FUN function that takes the basecase in \code{params_basecase} and \code{...} to
#' produce the \code{outcome} of interest. The \code{FUN} must return a dataframe
#' where the first column are the strategy names and the rest of the columns must be outcomes.
#' @param outcomes string vector with the outcomes of interest from \code{FUN}
#'  produced by \code{nsamp}
#' @param strategies vector of strategy names. The default \code{NULL} will use
#' strategy names in \code{FUN}
#' @param progress \code{TRUE} or \code{FALSE} for whether or not function progress
#'  should be displayed in console.
#' @param ... Additional arguments to user-defined \code{FUN}
#'
#' @return A list containing dataframes with the results of the sensitivity analyses.
#' The list will contain a dataframe for each outcome specified.
#' List elements can be visualized with \code{plot.owsa},
#' \code{owsa_opt_strat} and
#' \code{owsa_tornado} from \code{dampack}
#'
#' @section Details:
#' \itemize{
#' \item \code{params_range}
#' \itemize{
#' \item "pars" are the names of the input parameters of interest. These are the parameters that will
#'  be varied in the deterministic sensitivity analysis. variables in "pars" column
#'  must be a subset of variables in \code{params_basecase}
#' \item "min" and "max" are the minimum and maximum values of the parameters of interest.}
#' }
#'
#' @seealso \code{\link{plot.owsa}}, \code{\link{owsa_tornado}}, \code{\link{owsa_opt_strat}},
#' \code{\link{run_twsa_det}}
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
#' # vary each parameter over its range, one at a time
#' df_params_range <- data.frame(pars = c("p_fail", "c_trt"),
#'                               min = c(0.1, 5000),
#'                               max = c(0.5, 25000))
#' df_owsa_nmb <- run_owsa_det(params_range = df_params_range,
#'                             params_basecase = l_params_basecase,
#'                             nsamp = 20,
#'                             FUN = f_model,
#'                             outcomes = "NMB",
#'                             strategies = c("Standard", "New"),
#'                             progress = FALSE)
#' plot(df_owsa_nmb)
#' owsa_tornado(df_owsa_nmb, select_str = c("Standard", "New"), outcome_name = "NMB")
#' owsa_opt_strat(df_owsa_nmb)
#'
#' # with more than one outcome, a list with one owsa object per outcome is returned,
#' # and arguments of FUN other than l_params are passed through ...
#' l_owsa <- run_owsa_det(params_range = df_params_range,
#'                        params_basecase = l_params_basecase,
#'                        nsamp = 20,
#'                        FUN = f_model,
#'                        outcomes = c("Cost", "NMB"),
#'                        strategies = c("Standard", "New"),
#'                        progress = FALSE,
#'                        wtp = 100000)
#' names(l_owsa)
#' owsa_opt_strat(l_owsa$owsa_NMB)
#'
#' @importFrom  utils txtProgressBar
#' @export
run_owsa_det <- function(params_range, params_basecase, nsamp = 100, FUN,
                         outcomes = NULL, strategies = NULL, progress = TRUE,
                         ...) {
  v_params <- as.character(params_range[, 1])

  if (!is.data.frame(params_range)) stop("params_range must be a data.frame")

  if (ncol(params_range) != 3) stop("params_all must have 3 columns: 'pars', 'min', and 'max'")

  if (!is.list(params_basecase) || is.null(names(params_basecase))) {
    stop("params_basecase must be a named list")
  }

  l_opt_arg_val <- list(...)
  l_fun_input <- c(list(params_basecase), l_opt_arg_val)

  if (!all(v_params %in% names(params_basecase))) {
    stop("the first column of params_range should consist only of parameter names from params_basecase")
  }

  if (!all(is.numeric(params_range[, 2]), is.numeric(params_range[, 3]),
           sapply(params_basecase[params_range[, "pars"]], is.numeric))) {
    stop("min and max in params_range and elements of params_basecase in pars must be numeric")
  }

  if (!all((params_basecase[v_params] >= params_range[, 2]) &
             (params_basecase[v_params] <= params_range[, 3]))) {
    stop("basecase has to be in between min and max")
  }

  # run FUN once on the base case to check it, and report its error if it fails
  userfun <- tryCatch(do.call(FUN, l_fun_input),
                      error = function(e) {
                        stop("FUN is not well defined by 'params_basecase' and ...: ",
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

  param_table_all <- NULL
  l_outcomes <- NULL
  n_params <- nrow(params_range)
  n_outcomes <- length(outcomes)
  l_outcomes_all <- vector(mode = "list", length = n_outcomes)

  for (i in seq_len(n_params)) {
    # Generate matrix of inputs
    pars_i <- v_params[i]
    df_pars_range <- params_range[i, c("min", "max")]
    m_owsa_input <- t(t(seq(df_pars_range[[1]],
                            df_pars_range[[2]],
                            length.out = nsamp)))
    colnames(m_owsa_input) <- pars_i

    # Define progress bar
    if (progress == TRUE) {
      pb <- txtProgressBar(min = 0, max = nsamp * n_params, style = 3)
    } else {
      pb <- NULL
    }

    # Run model and capture outcome(s)
    l_sim_out <- lapply(c(1:nsamp),
                        wrapper_of_user_model,
                        user_fun = FUN,
                        param_name = pars_i,
                        tmp_input = l_fun_input,
                        tmp_replace = m_owsa_input,
                        progress_bar = pb,
                        param_counter = i,
                        nsamp = nsamp)

    for (j in seq_len(n_outcomes)) {
      l_outcomes[[j]] <- lapply(l_sim_out,
                                function(x, tmp_out = outcomes[j]) {
                                  t(x[outcomes[j]])
                                })
      l_outcomes[[j]] <- as.data.frame(do.call(rbind, l_outcomes[[j]]))
      colnames(l_outcomes[[j]]) <- strategies
      l_outcomes_all[[j]] <- rbind(l_outcomes_all[[j]], l_outcomes[[j]])
    }

    df_param_table <- data.frame(parameter = rep(pars_i, nsamp),
                                 paramval = unname(m_owsa_input))

    param_table_all <- rbind(param_table_all, df_param_table)

    # Close this parameter's progress bar
    if (!is.null(pb)) close(pb)
  }

  param_table_all$parameter <- as.character(param_table_all$parameter)

  l_dsa_oneway <- vector(mode = "list", length = n_outcomes)
  owsa_out <- vector(mode = "list", length = n_outcomes)
  for (k in seq_len(n_outcomes)) {
    l_dsa_oneway[[k]] <- create_dsa_oneway(parameters = param_table_all,
                                           other_outcome = l_outcomes_all[[k]],
                                           strategies = strategies)
    owsa_out[[k]] <- owsa_from_dsa(l_dsa_oneway[[k]], outcome = "eff")
  }

  names(owsa_out) <- paste0("owsa_", outcomes)

  if (n_outcomes == 1) {
    owsa_out <- owsa_out[[1]]
  }

  owsa_out
}

#' Run deterministic two-way sensitivity analysis (TWSA)
#'
#' @description This function runs a deterministic two-way sensitivity analysis (TWSA) on a
#' given function that produces outcomes.
#'
#' @param params_range data.frame with 2 rows and 3 columns in the following order: "pars",
#' "min", and "max". The number of samples from this range is
#' determined by \code{nsamp}. "pars" are the 2 parameters of interest, which must be a subset of
#' the parameters from \code{params_basecase}.
#' @param params_basecase a named list of base case values for input parameters needed by \code{FUN},
#' the user-defined function.
#' @param nsamp number of parameter values. If \code{NULL}, 40 parameter values are
#' used
#' @param FUN Function that takes the base case in \code{params_all} and \code{...} to
#' produce the \code{outcome} of interest. The \code{FUN} must return a dataframe
#' where the first column are the strategy names and the rest of the columns must be outcomes.
#' @param outcomes String vector with the outcomes of interest from \code{FUN}
#'  produced by \code{nsamp}
#' @param strategies vector of strategy names. The default (NULL) will use
#' strategy names in FUN
#' @param progress \code{TRUE} or \code{FALSE} for whether or not function progress
#'  should be displayed in console.
#' @param ... Additional arguments to user-defined \code{FUN}
#'
#' @return A list containing dataframes with the results of the sensitivity analyses.
#' The list will contain a dataframe for each outcome specified.
#'
#' @section Details:
#' \itemize{
#' \item \code{params_range}
#' \itemize{
#' \item "pars" are the names of the two input parameters of interest. The two variables in "pars" column
#'  must be a subset of variables in \code{params_basecase}
#' \item "min" and "max" are the minimum and maximum values of the parameters of interest.}
#' }
#'
#' @seealso \code{\link{plot.twsa}}, \code{\link{run_owsa_det}}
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
#' # vary both parameters together over a 20 x 20 grid
#' df_params_range <- data.frame(pars = c("p_fail", "c_trt"),
#'                               min = c(0.1, 5000),
#'                               max = c(0.5, 25000))
#' df_twsa_nmb <- run_twsa_det(params_range = df_params_range,
#'                             params_basecase = l_params_basecase,
#'                             nsamp = 20,
#'                             FUN = f_model,
#'                             outcomes = "NMB",
#'                             strategies = c("Standard", "New"),
#'                             progress = FALSE)
#' head(df_twsa_nmb)
#' plot(df_twsa_nmb, basecase = l_params_basecase)
#'
#' @importFrom  utils txtProgressBar
#' @export
run_twsa_det <- function(params_range, params_basecase, nsamp = 40, FUN, outcomes = NULL,
                         strategies = NULL, progress = TRUE, ...) {
  if (!is.data.frame(params_range)) stop("params_range must be a data.frame")

  if (ncol(params_range) != 3) stop("params_all must have 3 columns: 'pars', 'min', and 'max'")

  if (!is.list(params_basecase) || is.null(names(params_basecase)))
    stop("params_basecase must be a named list")

  v_poi <- unique(as.character(params_range[, 1]))

  l_opt_arg_val <- list(...)
  l_fun_input <- c(list(params_basecase), l_opt_arg_val)

  if (length(v_poi) != 2) {
    stop("two-way sensitivity analysis only allows for and requires 2 different paramters of interest at a time")
  }

  if (!all(v_poi %in% names(params_basecase))) {
    stop("the first column of params_range should consist only of parameter names from params_basecase")
  }

  if (!all(is.numeric(params_range[, 2]), is.numeric(params_range[, 3]),
           sapply(params_basecase[params_range[, "pars"]], is.numeric))) {
    stop("min and max in params_range and elements of params_basecase in pars must be numeric")
  }

  if (!all((params_basecase[v_poi] >= params_range[, 2]) &
             (params_basecase[v_poi] <= params_range[, 3]))) {
    stop("base case has to be in between min and max")
  }

  names(params_range) <- c("pars", "min", "max")

  # run FUN once on the base case to check it, and report its error if it fails
  userfun <- tryCatch(do.call(FUN, l_fun_input),
                      error = function(e) {
                        stop("FUN is not well defined by the base case parameter values and ...: ",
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

  n_outcomes <- length(outcomes)
  df_sim_out <- NULL

  ### Generate matrix of inputs
  df_range <- params_range[, c("min", "max")]
  df_param_table <- expand.grid(param1 = seq(df_range[1, "min"],
                                             df_range[1, "max"],
                                             length.out = nsamp),
                                param2 = seq(df_range[2, "min"],
                                             df_range[2, "max"],
                                             length.out = nsamp))
  colnames(df_param_table) <- v_poi

  # Run model and capture outcome
  n_run <- nrow(df_param_table)

  # Define progress bar
  if (progress == TRUE) {
    pb <- txtProgressBar(min = 0, max = n_run, style = 3)
    on.exit(close(pb))
  } else {
    pb <- NULL
  }


  l_sim_out <- lapply(c(1:n_run),
                      wrapper_of_user_model,
                      user_fun = FUN,
                      param_name = v_poi,
                      tmp_input = l_fun_input,
                      tmp_replace = df_param_table,
                      progress_bar = pb,
                      param_counter = 1,
                      nsamp = n_run)

  for (j in seq_len(n_outcomes)) {
    df_sim_out[[j]] <- lapply(l_sim_out,
                              function(x, tmp_out = outcomes[j]) {
                                t(x[outcomes[j]])
                              })
    df_sim_out[[j]] <- as.data.frame(do.call(rbind, df_sim_out[[j]]))
    colnames(df_sim_out[[j]]) <- strategies
  }


  l_dsa_twoway <- vector(mode = "list", length = n_outcomes)
  twsa_out <- vector(mode = "list", length = n_outcomes)

  for (k in seq_len(n_outcomes)) {
    l_dsa_twoway[[k]] <- create_dsa_twoway(parameters = df_param_table,
                                           other_outcome = df_sim_out[[k]],
                                           strategies = strategies)
    twsa_out[[k]] <- twsa_from_dsa(l_dsa_twoway[[k]], outcome = "eff")
  }

  names(twsa_out) <- paste0("twsa_", outcomes)

  if (n_outcomes == 1) {
    twsa_out <- twsa_out[[1]]
  }

  twsa_out
}


#' Wrapper function for owsa_det and twsa_det
#'
#' @param x iteration
#' @param user_fun \code{FUN} input from users
#' @param param_name user-defined list of parameters of interest
#' @param tmp_input basecase values
#' @param tmp_replace values from predetermined DSA samples that will replace some values in \code{tmp_input}
#'
#' @importFrom  utils setTxtProgressBar
#' @return output of function defined by \code{user_fun}
#' @keywords internal
wrapper_of_user_model <- function(x, user_fun, param_name,
                                  tmp_input, tmp_replace,
                                  progress_bar = NULL, param_counter = NULL, nsamp = NULL) {
  tmp_input[[1]][param_name] <- tmp_replace[x, param_name]
  if (!is.null(progress_bar)) {
    setTxtProgressBar(progress_bar, x + (param_counter - 1) * nsamp)
  }
  do.call(user_fun, tmp_input)
}
