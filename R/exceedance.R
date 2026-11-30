#' Exceedance Probability
#'
#' Calculate exceedance probability for a flow time series
#'
#' Exceedance probability is the probability that a flow will be equaled or
#' exceeded, calculated as `M / (n + 1)`, where `M` is the number of flows
#' greater than or equal to a given flow (i.e., rank with the largest flow = 1)
#' and `n` is the number of non-missing flows. Tied flows share the same
#' probability. Missing flows are excluded from the calculation and return `NA`.
#'
#' @md
#' @param flow     Flow time series
#'
#' @export
#' @examples
#' exceedance_prob(runif(30, 0, 10000))
#'

exceedance_prob <- function(flow) {
  # follows https://streamflow.engr.oregonstate.edu/analysis/flow/index.htm
  out = rep(NA_real_, length(flow))
  ok = !is.na(flow)
  n = sum(ok)
  # rank function ranks smallest to biggest; need to reverse that via subtraction
  # ties.method = "min" makes M the count of flows >= each flow (equaled or exceeded)
  M = n + 1 - rank(flow[ok], ties.method = "min")
  out[ok] = M / (n + 1)
  out
}


#' Exceedance Flow
#'
#' Calculate flow value that meet a vector of exceedance probabilities
#'
#' Flows are linearly interpolated between the exceedance probabilities
#' returned by [exceedance_prob()]. Probabilities smaller than the smallest
#' observed exceedance probability return the maximum flow, and probabilities
#' larger than the largest observed exceedance probability return the minimum
#' flow. Missing flows are ignored.
#'
#' @md
#' @param flow     Flow time series
#' @param probs    Exceedance probabilities
#'
#' @export
#' @examples
#' exceedance_flow(runif(30, 0, 10000), seq(0.1, 0.9, 0.1))
#'

exceedance_flow <- function(flow, probs) {
  flow = flow[!is.na(flow)]
  if (length(flow) == 0) {
    return(rep(NA_real_, length(probs)))
  }
  p = exceedance_prob(flow)
  df = unique(data.frame(flow = flow, prob = p))
  if (nrow(df) == 1) {
    return(ifelse(is.na(probs), NA_real_, df$flow))
  }
  fn = approxfun(x = df$prob, y = df$flow, rule = 2)
  fn(probs)
}
