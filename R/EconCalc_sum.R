
#' Calculate economic outcomes (2/3)
#'
#' Uses the output of [stapmr::EconCalc_read()] to construct individual expenditures, break down expenditure
#' into tax and revenue components and produce population level estimates for consumption, prices,
#' expenditures, and revenues.
#'
#'
#' See https://www.gov.uk/government/publications/excise-notice-476-tobacco-products-duty/excise-notice-476-tobacco-products-duty#liability-topayment-of-duty
#'
#' @template read-sim
#' @param simdata List of data tables containing (1) price and consumption data and (2) tax time series.
#' Output of [stapmr::EconCalc_read()].
#' @param pop_prop Scaling factor to scale back up to actual population size
#' @param strat_vars Character vector - the variables by which to stratify the summary statistics.
#' @param upshift Numeric. Select a vector of upshift factors to upshift consumption to reflect
#' under-reporting in the survey data. When set to 0 there is no upshift and all elements in the
#' vector are set equal to 1. Set equal to 5 (default) to upshift expenditure and duties such that expenditures by 10 alcohol product
#' will match expenditures for England in MESAS (Nielsen/CGA) data AND duties match HMRC duty receipts, both for 2017.
#'
#' @importFrom data.table := fifelse copy .N rbindlist
#'
#' @seealso [stapmr::EconCalc()]
#'
#' @return
#' @export
#'
#' @examples
#'
#' \dontrun{
#'
#' }
EconCalc_sum <- function(root = NULL,
                          iter = NULL,
                          label = NULL,
                          label2 = NULL,
                          two_arms = TRUE,
                          simdata,
                          pop_prop,
                          strat_vars = NULL,
                          upshift = 5) {

  cat(crayon::magenta("\tApplying upshift and calculating economic outcomes\n"))

  if("smk_bin_char" %in% strat_vars) {

    simdata[smoker_cat == "non_smoker", smk_bin_char := "non-smoker"]
    simdata[smoker_cat != "non_smoker", smk_bin_char := "smoker"]

  }

  if("drnk_bin_char" %in% strat_vars) {

    simdata[drinker_cat == "abstainer", drnk_bin_char := "non-drinker"]
    simdata[drinker_cat != "abstainer", drnk_bin_char := "drinker"]

  }

  ##############################################################################
  # upshift consumption here by the upshift factors calculated from modelled
  # vs reported duties by HMRC. Use the calculated factors for 2019

  # select upshift vector
  if (!(upshift %in% 1:5)) {
    upshift_vec <- rep(1,12)
    upshift_vec_duty <- rep(1,12)

  }
  if (upshift == 1) {
    upshift_vec <- c(1.879, 1.183, 1.549, 2.758, 2.758,
                     1.879, 1.183, 1.549, 2.758, 2.758,
                     1.139, 0.699)
    upshift_vec_duty <- rep(1,12)

  }
  if (upshift == 2) {
    upshift_vec <- c(1.888, 1.207, 1.601, 2.510, 2.510,
                     1.888, 1.207, 1.601, 2.510, 2.510,
                     1.139, 0.699)
    upshift_vec_duty <- rep(1,12)

  }
  if (upshift == 3) {
    upshift_vec <- c(1.764, 1.259, 1.505, 3.107, 3.107,
                     1.764, 1.259, 1.505, 3.107, 3.107,
                     1.369, 0.732)
    upshift_vec_duty <- rep(1,12)

  }
  if (upshift == 4) {
    upshift_vec <- c(1.425, 1.295, 1.319, 3.159, 2.514,
                     2.185, 2.626, 1.029, 1.808, 1.960,
                     1, 1)
    upshift_vec_duty <- rep(1,12)

  }
  if (upshift == 5) {
    upshift_vec <- c(1.425, 1.295, 1.319, 3.159, 2.514,
                     2.185, 2.626, 1.029, 1.808, 1.96,
                     1, 1)
    upshift_vec_duty <- c(1.028, 0.806, 1.191, 1.140, 1.140,
                          1.028, 0.806, 1.191, 1.140, 1.140,
                          1, 1)
  }

  product <- c("off_beer","off_cider","off_wine","off_spirits","off_rtds",
               "on_beer","on_cider","on_wine","on_spirits","on_rtds",
               "FM_cigs","RYO_tob")

  upshifts <- data.table(product, upshift_vec, upshift_vec_duty)

  #######################################################################
  ### Apply Upshift (1) - this upshift is designed to align total excise
  ### duties in the model with those from HMRC

  simdata <- merge(simdata, upshifts, by = "product")

  simdata[, quantity_up := quantity * upshift_vec]

  ##############################################
  ### Collapse by desired stratification level #

  # Create vector of stratification variables

  if(is.null(strat_vars)) {

    by_vars = c("arm", "year","product")

  } else {

    by_vars = union(c("arm","year","product"), strat_vars)

  }

  #############################################################################
  ## collapse by stratification, here apply the population upshift factor to
  ## scale calculations by the size of the total population

  ##################################
  # Loop through years #############

  years <- min(simdata$year):max(simdata$year)

  for(yi in years) {

    ## Show progress through years
    cat("\t\tyear", yi, "of", max(years), "               \r")
    utils::flush.console()
    if(yi == max(years)) { cat("\n") }

    data_y <- copy(simdata[year == yi,])

    ## collapse data by subgroup

    data_p_c <- data_y[, list(mean_units = weighted.mean(quantity_up, w = N_pop, na.rm = TRUE),
                              mean_price = weighted.mean(price,   w = N_pop * quantity_up, na.rm = TRUE),
                              avt     = weighted.mean(avt,     w = N_pop * quantity_up, na.rm = TRUE),
                              met     = weighted.mean(met,     w = N_pop * quantity_up, na.rm = TRUE),
                              duty    = weighted.mean(duty,    w = N_pop * quantity_up, na.rm = TRUE),
                              vat     = weighted.mean(vat,     w = N_pop * quantity_up, na.rm = TRUE),
                              n_consumers = sum(n_consumers*pop_prop),
                              n_people = sum(N_pop*pop_prop) ), by = by_vars]

    # Multiply price and tax components by units consumed to get total expenditure/tax paid/revenue received
    # from each individual by product.

    # total units of weekly consumption within subgroup

    data_p_c[ , tot_units  := mean_units * n_people]

    # mean and total expenditure

    data_p_c[ , mean_exp := mean_units * mean_price]
    data_p_c[ , tot_exp  := tot_units * mean_price]

    # total tax receipts and industry revenue

    data_p_c[ , tot_duty := tot_units * duty]
    data_p_c[ , tot_vat  := tot_units * vat]
    data_p_c[ , tot_avt  := tot_units * avt]
    data_p_c[ , tot_met  := tot_units * met]

    data_p_c[ , tot_tr   := tot_duty + tot_vat + tot_avt + tot_met]
    data_p_c[ , tot_nr   := tot_exp - tot_tr]

    # basic price (price after tax - the net revenue to industry per unit)

    data_p_c[ , tax_perc := tot_tr/tot_exp]
    data_p_c[ , mean_basic_price := mean_price*(1 - tax_perc)]

    ################################################
    #### Create weekly and annual total figures ####

    # Mean weekly consumption/expenditures
    data_p_c[ , mean_cons_wk := mean_units]
    data_p_c[ , mean_exp_wk := mean_exp]

    # Total weekly consumption/expenditures
    data_p_c[ , tot_cons_wk  := tot_units]
    data_p_c[ , tot_exp_wk   := tot_exp ]

    # Total annual consumption/expenditures
    data_p_c[ , tot_cons_annual  := tot_cons_wk * 52]
    data_p_c[ , tot_exp_annual   := tot_exp_wk * 52]
    data_p_c[ , tot_duty_annual  := tot_duty * 52 ]
    data_p_c[ , tot_vat_annual   := tot_vat  * 52 ]
    data_p_c[ , tot_avt_annual   := tot_avt  * 52 ]
    data_p_c[ , tot_met_annual   := tot_met  * 52 ]
    data_p_c[ , tot_tr_annual    := tot_tr   * 52 ]
    data_p_c[ , tot_nr_annual    := tot_nr   * 52 ]

    # Prevalence
    data_p_c[ , prev := n_consumers / n_people]

    ################################################

    keep_vars <- union(by_vars, c("n_people","n_consumers","prev","mean_price", "mean_basic_price",
                                  "mean_cons_wk","mean_exp_wk","tot_cons_wk","tot_exp_wk",
                                  "tot_cons_annual","tot_exp_annual","tot_duty_annual","tot_vat_annual",
                                  "tot_avt_annual","tot_met_annual","tot_tr_annual","tot_nr_annual"))

    econ_data <- data_p_c[, ..keep_vars]

    #############################################################################
    #### Apply Upshift (2) - adjust the total duties for alcohol so consistent with MESAS

    econ_data <- merge(econ_data, upshifts, by = "product")

    # calculate amount duty has to change
    econ_data[, ch_duty := tot_duty_annual * (upshift_vec_duty - 1)]

    # add the change duty to tot_duty_annual and tot_tr_annual, subtract from tot_nr_annual

    econ_data[, tot_duty_annual := tot_duty_annual + ch_duty]
    econ_data[, tot_tr_annual := tot_tr_annual + ch_duty]
    econ_data[, tot_nr_annual := tot_nr_annual - ch_duty]

    econ_data[, c("ch_duty","upshift_vec","upshift_vec_duty") := NULL]

    if(yi == min(years)) {

      data_out <- copy(econ_data)

    } else {

      data_out <- rbindlist(list(data_out, copy(econ_data)), use.names = T, fill = F)

    }

  } # close loop over years
  cat("\tdone\n")

  return(data_out)
}
