#' lsa_weights() computes effective sample size and normalized (cluster size) scaled weights for pseudo maximum likelihood mixed models, with large scale assessment data
#'
#' @param data data frame object which contains the rest of the arguments
#' @param id_i name of the observation id variable (i.e. students). Not used in the computation; kept for compatibility.
#' @param id_j name of the cluster id variable (i.e. schools). Schools are identified within `id_k`.
#' @param id_k name of the country or sample id variable. Scaling is done separately within each.
#' @param wt observations final weight; used for the level 1 scaling
#' @param wi observations weight within the primary sampling unit (i.e. students weight within the school). Not used in the computation: scaling `wt` within schools gives the same result when `wt = wi * wj`. Kept for compatibility.
#' @param wj cluster weights (i.e. school weights)
#'
#' @return the original data frame with four new weights at the end:
#' \itemize{
#'   \item `wa1`, `wa2`: level 1 and level 2 effective sample size weights. `wa1` sums to the effective sample size of each school. Pfeffermann et al. (1998) method 1; Asparouhov (2006) method B; Mplus `WTSCALE = ECLUSTER`; Stata `pwscale(effective)`.
#'   \item `wb1`, `wb2`: level 1 and level 2 normalized weights. `wb1` sums to the number of observations of each school. Pfeffermann et al. (1998) method 2; Asparouhov (2006) method A; Mplus `WTSCALE = CLUSTER`; Stata `pwscale(size)`.
#' }
#' Level 2 weights are scaled so the product of level 1 and level 2 weights sums to the sample size within `id_k` (as Mplus `BWTSCALE = SAMPLE`). Countries therefore contribute in proportion to their sample size.
#'
#' @details a collection of dplyr::mutate sequences to create effective sample size and normalized weights (see Pfeffermann et al., 1998; Asparouhov, 2006; Rabe-Hesketh & Skrondal, 2006; Snijders & Bosker, 2012; Stapleton, 2013). Weights are scaled on the rows of `data` as supplied: filter to the analytic sample before calling the function if cases will be dropped. Missing values in `id_j`, `id_k`, `wt` or `wj` stop the function.
#'
#' @examples
#' library(dplyr)
#' data_frame_with_weights <- data_frame %>%
#'                            r4sda::lsa_weights(.,
#'                              id_i = 'id_i',
#'                              id_j = 'id_j',
#'                              id_k = 'id_k',
#'                              wt = 'wt',
#'                              wi = 'wi',
#'                              wj = 'wj' )
#' @export
lsa_weights <- function(data, id_i, id_j, id_k, wt, wi, wj){

`%>%` <- dplyr::`%>%`

# create data frame to produce weights
data_frame  <- data.frame(
            id_j = data[[id_j]],
            id_k = data[[id_k]],
            wt = as.numeric(data[[wt]]),
            wj = as.numeric(data[[wj]])
            )

# missing ids or weights would silently produce missing scaled weights
if (anyNA(data_frame)) {
  stop('lsa_weights: missing values in id_j, id_k, wt or wj; remove these cases first.')
}

data_weights  <- data_frame %>%
## method 1 (Pfeffermann) / method B (Asparouhov): effective sample size
            dplyr::mutate(w   = wt)                                   %>% # [01]
            dplyr::mutate(w_sq  = wt^2)                               %>% # [02]
            dplyr::mutate(sum_w = ave(w, id_k, id_j, FUN = sum))      %>% # [03]
            dplyr::mutate(sum_wsq = ave(w_sq, id_k, id_j, FUN = sum)) %>% # [04]
            dplyr::mutate(wa1 = (w*sum_w)/sum_wsq)                    %>% # [05]
            dplyr::mutate(wwa1   = wa1*wj)                            %>% # [06]
            dplyr::mutate(awww1  = ave(wwa1, id_k))                   %>% # [07] see notes
            dplyr::mutate(wa2 = wj/awww1)                             %>% # [08]
## method 2 (Pfeffermann) / method A (Asparouhov): normalized weights
            dplyr::mutate(nj = ave(w, id_k, id_j, FUN = length))      %>% # [09]
            dplyr::mutate(wb1 = w*nj/sum_w)                           %>% # [10]
            dplyr::mutate(wwb1 = wb1*wj)                              %>% # [11]
            dplyr::mutate(awww2  = ave(wwb1, id_k))                   %>% # [12] see notes
            dplyr::mutate(wb2 = wj/awww2)                             %>% # [13]
# keep only weights
            dplyr::select(wa1, wa2, wb1, wb2) %>%
            tibble::as_tibble()

# add to original data
data_output <- dplyr::bind_cols(data, data_weights)

# code steps

## method 1 (Pfeffermann) / method B (Asparouhov): effective sample size
## Mplus WTSCALE = ECLUSTER

# [01] a copy of the total weight
# [02] a square of the total weight
# [03] sum of total weights by schools (within country)
# [04] sum of square of total weights by schools (within country)
# [05] effective sample size within weights
# [06] effective sample size within weights by between raw weight
# [07] fixed mean of previous term (adapted for multiple country and single country datasets)
# [08] effective sample size between weights

## method 2 (Pfeffermann) / method A (Asparouhov): normalized weights
## Mplus WTSCALE = CLUSTER

# [09] count of cases per cluster (within country)
# [10] normalized within weight
# [11] normalized within weight by between raw weight
# [12] fixed mean of previous term (adapted for multiple country and single country datasets)
# [13] normalized between weight

# Sources:
#
# Asparouhov, T. (2006).
#   General Multi-Level Modeling with Sampling Weights.
#   Communications in Statistics - Theory and Methods, 35(3), 439–460.
#   https://doi.org/10.1080/03610920500476598

# Pfeffermann, D., Skinner, C. J., Holmes, D. J., Goldstein, H., & Rasbash, J. (1998).
#   Weighting for unequal selection probabilities in multilevel models.
#   Journal of the Royal Statistical Society.
#   Series B: Statistical Methodology, 60(1), 23–40.

# Rabe-Hesketh, S., & Skrondal, A. (2006).
#   Multilevel modelling of complex survey data.
#   Journal of the Royal Statistical Society.
#   Series A: Statistics in Society, 169(4), 805–827.
#   https://doi.org/10.1111/j.1467-985X.2006.00426.x

# Snijders, T. A. B., & Bosker, R. J. (2012).
#   Multilevel analysis: an introduction to
#   basic and advanced multilevel modeling (2nd ed.).
#   London: SAGE Publications Ltd.

#        Specially equations 14.19, page 232

# Notes: [07] and [08] are used to create the the w_j of the PISA 2009 report vol. IV, p. 143.
#        This has mean 1 over the whole data set.

return(data_output)
}
