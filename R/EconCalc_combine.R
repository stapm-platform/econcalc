#' Calculate economic outcomes (3/3)
#'
#' Aggregates economic outcomes across product types and produces per capita variables
#'
#'
#' @param data Data table. Output of [stapmr::EconCalc_sum2()]
#' @param n_tob_prods Integer - set level of tobacco product stratification.
#' Select 1 (default) for all tobacco, or 2 (default) to split between factory-made and hand-rolling tobacco.
#' @param n_alc_prods Integer - set level of alcohol product stratification.
#' Select 1 (default) for all alcohol, 2 for all alcohol by on/off trade, 5 for all beer, cider, wine, spirits, and rtds,
#' or 10 for all products split by on/off-trade.
#' @param two_arms Logical - is there a control and treatment arm. Defaults to TRUE.
#' @param strat_vars  Character vector - the variables by which to stratify the summary statistics.
#'
#' @importFrom data.table :=
#'
#' @return
#'
#' A data table of economic outcomes. In addition to identifier variables
#' for the year, simulation arm, and population subgroups the
#' economic outcome variables returned by the functions are:
#'
#' \item{mean_price}{average price per unit paid by consumers.}
#' \item{mean_basic_price}{average basic price per unit (market price per unit minus tax components) paid by consumers.}
#' \item{n_people}{number of individuals in the population.}
#' \item{tot_cons_wk}{total weekly consumption of alcohol units/cigarette sticks (millions)}
#' \item{tot_exp_wk}{total weekly expenditure (£m)}
#' \item{tot_cons_annual}{total annual consumption (million units)}
#' \item{tot_exp_annual}{total annual expenditure (£m)}
#' \item{tot_duty_annual}{total annual specific duty receipts (£m)}
#' \item{tot_vat_annual}{total annual VAT receipts (£m)}
#' \item{tot_avt_annual}{total annual ad-valorem tax receipts (£m)}
#' \item{tot_met_annual}{total annual duty receipts from making up the minimum excise tax (£m)}
#' \item{tot_tr_annual}{total annual tax revenue (£m)}
#' \item{tot_nr_annual}{total annual net retail revenue (£m)}
#' \item{mean_cons_wk}{weekly consumption per capita (units)}
#' \item{mean_exp_wk}{weekly expenditure per capita (£)}
#'
#' @export
#'
#' @seealso [stapmr::EconCalc()]
#'
#' @examples
#'
#' \dontrun{
#'
#' }
EconCalc_combine <- function(data,
                              n_tob_prods = 2,
                              n_alc_prods = 10,
                              two_arms = TRUE,
                              strat_vars) {

  testthat::expect_true(n_tob_prods %in% c(1, 2), info = "argument n_tob_prods must equal 1 or 2")
  testthat::expect_true(n_alc_prods %in% c(1, 2, 5, 10), info = "argument n_alc_prods must equal 1, 2, 5, or 10")

  ### recode the product variable according to specified level of product aggregation

  data_c <- copy(data)

  # tobacco
  if (n_tob_prods == 1) {
    data_c[product %in% c("FM_cigs","RYO_tob"), product := "tob_all"]
  }

  # alcohol
  if (n_alc_prods == 1) {
    data_c[!(product %in% c("FM_cigs","RYO_tob","tob_all")), product := "alc_all"]
  }

  if (n_alc_prods == 2) {
    data_c[product %in% c("off_beer", "off_cider", "off_wine", "off_spirits", "off_rtds"), product := "alc_off"]
    data_c[product %in% c("on_beer", "on_cider", "on_wine", "on_spirits", "on_rtds"), product := "alc_on"]
  }

  if (n_alc_prods == 5) {
    data_c[product %in% c("off_beer", "on_beer"), product := "beer"]
    data_c[product %in% c("off_cider", "on_cider"), product := "cider"]
    data_c[product %in% c("off_wine", "on_wine"), product := "wine"]
    data_c[product %in% c("off_spirits", "on_spirits"), product := "spirits"]
    data_c[product %in% c("off_rtds", "on_rtds"), product := "rtds"]
  }

  ### collapse by year, arm, and stratification variables

  if(two_arms) {
    stratify <- union(strat_vars, c("arm", "product", "year"))
  } else {
    stratify <- union(strat_vars, c("product", "year"))
  }

  # sum up total expenditure/consumption within product. Take a units-weighted mean of the price
  # variables to aggregate price

  econ_data <- data_c[ , list(

    # Number of consumers
    n_consumers = sum(n_consumers, na.rm = T),

    # Mean prices
    mean_price = weighted.mean(mean_price, w = tot_cons_annual, na.rm = T),
    mean_basic_price = weighted.mean(mean_basic_price, w = tot_cons_annual, na.rm = T),

    # Population size
    n_people = n_people,

    # prevalence
    prev = mean(prev), # note this is at 12 product level. if aggregating products this will be dropped

    # Total annual consumption/expenditures in units
    tot_cons_wk  = sum(tot_cons_wk, na.rm = T) / 1e6,
    tot_exp_wk   = sum(tot_exp_wk, na.rm = T) / 1e6,

    # Total annual consumption/expenditures in units
    tot_cons_annual  = sum(tot_cons_annual, na.rm = T) / 1e6,
    tot_exp_annual   = sum(tot_exp_annual, na.rm = T) / 1e6,
    tot_duty_annual  = sum(tot_duty_annual, na.rm = T) / 1e6,
    tot_vat_annual   = sum(tot_vat_annual, na.rm = T) / 1e6,
    tot_avt_annual   = sum(tot_avt_annual, na.rm = T) / 1e6,
    tot_met_annual   = sum(tot_met_annual, na.rm = T) / 1e6,
    tot_tr_annual    = sum(tot_tr_annual, na.rm = T) / 1e6,
    tot_nr_annual    = sum(tot_nr_annual, na.rm = T) / 1e6

  ), by = stratify]

  ## generate prevalence figures from n_people and n_consumers

  if (!(n_tob_prods + n_alc_prods == 12)) {
    econ_data[, prev := NA]
  }

  econ_data <- unique(econ_data[])

  ### Calculate figures per person

  econ_data[, mean_cons_wk := (tot_cons_wk / n_people) * 1e6]
  econ_data[, mean_exp_wk := (tot_exp_wk / n_people) * 1e6]


  return(econ_data)
}


