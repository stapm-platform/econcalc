#' Calculate economic outcomes
#'
#' Wrapper function for calculating economic outcomes. Translates the simulated trends in behaviour to outcomes for
#' consumption, prices, expenditures, and revenues.
#'
#'
#' @template read-sim
#' @param data data table. Simulation data from the model outputs read in using stapmr::ReadSim. If NULL (default) the
#' function calls stapmr::ReadSim.
#' @param pop_prop Scaling factor to scale back up to actual population size
#' @param n_tob_prods Integer - set level of tobacco product stratification.
#' Select 1 (default) for all tobacco, or 2 (default) to split between factory-made and hand-rolling tobacco.
#' @param n_alc_prods Integer - set level of alcohol product stratification.
#' Select 1 (default) for all alcohol, 2 for all alcohol by on/off trade, 5 for all beer, cider, wine, spirits, and rtds,
#' or 10 for all products split by on/off-trade.
#' @param strat_vars  Character vector - the variables by which to stratify the summary statistics.
#' @param upshift Numeric vector. Vector of upshift factors to consumption for beer, cider, wine, and spirits, used to
#' account for under-reporting of consumption in survey data to calibrate total modelled duty receipts consistent with
#' HMRC receipts. Set equal to c(1,1,1,1) for no upshifting. Vectors calculated by the `CalcDutyUpshift` function.
#'
#' @author The R code for this function was written originally by Damon Morris
#' and reviewed/edited by Duncan Gillespie.
#' The calculations in this function are based on work by and discussions with
#' Alan Brennan, Rob Pryce and Luke Wilson.
#'
#' @importFrom data.table := copy rbindlist
#'
#' @seealso [EconCalc_read()] Sub-function 1 which reads in the simulation output needed to calculate economic outcomes.
#' @seealso [EconCalc_sum()] Sub-function 2 which constructs population level economic outcome totals.
#' @seealso [EconCalc_combine()] Sub-function 3 which aggregates outcomes across products and constructs per capita variables.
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
#'
EconCalc <- function(
  root = NULL,
  iter = NULL,
  label = NULL,
  label2 = NULL,
  two_arms = TRUE,
  data = NULL,
  pop_prop,
  n_tob_prods = 1,
  n_alc_prods = 1,
  strat_vars = NULL,
  upshift = c(1.028, 0.806, 1.191, 1.140)
) {

  ## read in and clean the consumption, price, and tax data from the model run

  simdata <- EconCalc_read(root = root,
                           iter = iter,
                           label = label,
                           label2 = label2,
                           two_arms = two_arms,
                           data = data)

  ## generate expenditures, decompose prices into tax components, generate summary
  ## measures of economic outcomes.

  data <- EconCalc_sum(root,
                       iter,
                       label,
                       label2,
                       two_arms,
                       simdata = simdata,
                       pop_prop = pop_prop,
                       strat_vars = strat_vars,
                       upshift = upshift)

  ## aggregate across products, generate per capita variables

  econ_data <- EconCalc_combine(data,
                                n_tob_prods = n_tob_prods,
                                n_alc_prods = n_alc_prods,
                                two_arms = two_arms,
                                strat_vars = strat_vars)


  return(econ_data)
}

