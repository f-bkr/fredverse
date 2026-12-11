#' A function to calculate the second-order information criterion, also known as the corrected AIC (AICc). A rule of thumb for application is given by Burnham & Anderson (2002): \eqn{\frac{n}{K} \approx 40}.
#'
#'
#' @param model The model whose AICc is to be computed. So far only models of the lm class are supported.
#'
#' @returns A single number. The AICc value of the model.
#' @export
#'
#' @examples
#' X1 = rnorm(10)
#' X2 = rnorm(10)
#' Y = 2*X1 + 1.7*X2 + rnorm(10)
#'
#' model = lm(Y ~ X1 + X2)
#'
#' AICc(model)
AICc = function(model){
  # Stops execution with a clear error if is not an lm
  stopifnot(inherits(model, "lm"))
  if (n <= k + 1) {
    stop("Sample size (n) must be greater than k + 1 to compute AICc.")
  }

  # log-Likelihood evaluated at maximum likelihood estimate
  ll = as.numeric(logLik(model))
  # Number of parameters = rank of designmatrix + 1 (for variance)
  k = model$rank +1
  n = nobs(model)

  AICc = -2 * ll + ( (2*n) / (n-k-1) ) * k

  return(AICc)
}
