#' Calculate economic outcomes (1/3)
#'
#' Reads in and cleans the consumption, price, and tax data produced from the
#' price policy simulation to prepare to calculate economic outcomes. Sub-function
#' for EconCalc (1/3).
#'
#'
#' @template read-sim
#' @param data data table. Simulation data from the model outputs read in using stapmr::ReadSim. If NULL (default) the
#' function calls stapmr::ReadSim.
#'
#' @importFrom data.table :=
#'
#'
#'
#'
#' @seealso [EconCalc()], [EconCalc_sum()], [EconCalc_combine()]
#' @export
#'
#' @examples
#'
#' \dontrun{
#'
#' }
EconCalc_read <- function(root = NULL,
                          iter = NULL,
                          label = NULL,
                          label2 = NULL,
                          two_arms = TRUE,
                          data = NULL) {

  cat(crayon::magenta("\tEconCalc_read2: Reading price, revenue, and consumption data\n"))

  ##########################################################
  #### READ IN SIMULATION OUTPUT FOR CONSUMPTION DATA ######

  cat("\t\tReading consumption data\n")

  ### read in sim data from the model outputs if no input data for consumption
  ### is provided

  if (is.null(data)){
  # Consumption data
  data <- stapmr::ReadSim(root = root,
                          iter = iter,
                          label = label,
                          label2 = label2,
                          two_arms = two_arms,
                          keep_vars = c("ran_id", "year", "age", "ageband", "sex", "income5cat", "imd_quintile",
                                        "smoker_cat", "drinker_cat",
                                        "units_off_beer", "units_off_cider", "units_off_wine", "units_off_spirits", "units_off_rtds",
                                        "units_on_beer", "units_on_cider", "units_on_wine", "units_on_spirits", "units_on_rtds",
                                        "units_FM_cigs", "units_RYO_tob"))
  } else {

  data <- data[,c("ran_id", "year", "age", "ageband", "sex", "income5cat", "imd_quintile",
                  "smoker_cat", "drinker_cat",
                  "units_off_beer", "units_off_cider", "units_off_wine", "units_off_spirits", "units_off_rtds",
                  "units_on_beer", "units_on_cider", "units_on_wine", "units_on_spirits", "units_on_rtds",
                  "units_FM_cigs", "units_RYO_tob")]
  }

  # convert tobacco units from daily to weekly
  data[, units_FM_cigs := units_FM_cigs * 7]
  data[, units_RYO_tob := units_RYO_tob * 7]

  # collapse to subgroup levels, calculate the mean units consumed (including zeroes) and
  # the number of consumers per subgroup.

  cat("\t\tCollapsing consumption data to subgroups\n")

  quantity_data <- data[,
                        list(units_off_beer    = mean(units_off_beer, na.rm = T),   n_cons_off_beer    = sum(units_off_beer/units_off_beer, na.rm = TRUE),
                             units_off_cider   = mean(units_off_cider, na.rm = T),  n_cons_off_cider   = sum(units_off_cider/units_off_cider, na.rm = TRUE),
                             units_off_wine    = mean(units_off_wine, na.rm = T),   n_cons_off_wine    = sum(units_off_wine/units_off_wine, na.rm = TRUE),
                             units_off_spirits = mean(units_off_spirits, na.rm = T),n_cons_off_spirits = sum(units_off_spirits/units_off_spirits, na.rm = TRUE),
                             units_off_rtds    = mean(units_off_rtds, na.rm = T),   n_cons_off_rtds    = sum(units_off_rtds/units_off_rtds, na.rm = TRUE),
                             units_on_beer     = mean(units_on_beer, na.rm = T),    n_cons_on_beer     = sum(units_on_beer/units_on_beer, na.rm = TRUE),
                             units_on_cider    = mean(units_on_cider, na.rm = T),   n_cons_on_cider    = sum(units_on_cider/units_on_cider, na.rm = TRUE),
                             units_on_wine     = mean(units_on_wine, na.rm = T),    n_cons_on_wine     = sum(units_on_wine/units_on_wine, na.rm = TRUE),
                             units_on_spirits  = mean(units_on_spirits, na.rm = T), n_cons_on_spirits  = sum(units_on_spirits/units_on_spirits, na.rm = TRUE),
                             units_on_rtds     = mean(units_on_rtds, na.rm = T),    n_cons_on_rtds     = sum(units_on_rtds/units_on_rtds, na.rm = TRUE),
                             units_FM_cigs     = mean(units_FM_cigs, na.rm = T),    n_cons_FM_cigs     = sum(units_FM_cigs/units_FM_cigs, na.rm = TRUE),
                             units_RYO_tob     = mean(units_RYO_tob, na.rm = T),    n_cons_RYO_tob     = sum(units_RYO_tob/units_RYO_tob, na.rm = TRUE),
                             N_pop = .N
                        ), by = c("arm","year", "age", "ageband", "sex", "income5cat", "imd_quintile",
                                  "smoker_cat", "drinker_cat", "alcsmk_cat")]
  rm(data) ; gc()

  # reshape long by product

  quantity_data <- melt(quantity_data,
                        id.vars = c("arm","year", "age", "ageband", "sex", "income5cat", "imd_quintile",
                                    "smoker_cat", "drinker_cat", "alcsmk_cat","N_pop"),
                        measure.vars = list(c("units_off_beer", "units_off_cider", "units_off_wine", "units_off_spirits", "units_off_rtds",
                                              "units_on_beer", "units_on_cider", "units_on_wine", "units_on_spirits", "units_on_rtds",
                                              "units_FM_cigs", "units_RYO_tob"),
                                            c("n_cons_off_beer", "n_cons_off_cider", "n_cons_off_wine", "n_cons_off_spirits", "n_cons_off_rtds",
                                              "n_cons_on_beer", "n_cons_on_cider", "n_cons_on_wine", "n_cons_on_spirits", "n_cons_on_rtds",
                                              "n_cons_FM_cigs", "n_cons_RYO_tob")),
                        value.name = c("quantity","n_consumers"),
                        variable.name = "product")

  # Label products
  quantity_data[ , product := factor(product,
                                     levels = 1:12,
                                     labels = c("off_beer", "off_cider", "off_wine", "off_spirits", "off_rtds",
                                                "on_beer", "on_cider", "on_wine", "on_spirits", "on_rtds",
                                                "FM_cigs", "RYO_tob"))]

  quantity_data[ , product := as.character(product)]

  ###########################################################
  #### READ IN THE PRICES AND REVENUE DATA ##################

  cat("\t\tReading prices and revenues data\n")

  # Price and revenue data
  price_data <- stapmr::ReadSim(root = paste0(root, "revenues_"),
                                iter = iter,
                                label = label,
                                label2 = label2,
                                two_arms = two_arms)

  # set all NA tax figures (for non-consuming groups) to 0. Keep prices
  # for these groups as NA

  price_data[is.na(avt)   , avt    := 0]
  price_data[is.na(duty)  , duty   := 0]
  price_data[is.na(met)   , met    := 0]
  price_data[is.na(vat)   , vat    := 0]

  # convert all figures from £ to p

  price_data[, avt    := avt/100]
  price_data[, duty   := duty/100]
  price_data[, met    := met/100]
  price_data[, vat    := vat/100]
  price_data[, price  := price/100]

  price_data[, excise  := avt + duty + met ]
  price_data[, tax_rev := avt + duty + met + vat]
  price_data[, ind_rev := price - tax_rev]
  price_data[is.na(ind_rev), ind_rev := 0] # no industry revenue if price is missing


  #### MERGE PRICE AND CONSUMPTION DATA TOGETHER

  # Merge mean prices paid into the consumption data
  # this creates NAs for product prices when someone is not a consumer

  # note that the min age in the current version of the model is 16
  # price data is only defined for ages 18+
  # we assume that 16-17 year olds follow same price distribution as 18-24 year olds
  # in the merge below create a temp ageband that includes 16-17 year olds in the 18-24 age category
  # otherwise these individuals will get NA for price

  cat("\t\tMerge consumption with prices and revenues\n")

  quantity_data[ , ageband := c("18-24", "25-34", "35-49", "50+")[findInterval(age, c(-1, 25, 35, 50))]]

  if (two_arms == TRUE){

  merge_p_c <- merge(quantity_data, price_data,
                     by = c("arm", "year", "product",
                            "ageband", "sex", "imd_quintile", "drinker_cat", "smoker_cat", "alcsmk_cat"),
                     all.x = T, all.y = F)
  } else {

    merge_p_c <- merge(quantity_data, price_data,
                       by = c("year", "product",
                              "ageband", "sex", "imd_quintile", "drinker_cat", "smoker_cat", "alcsmk_cat"),
                       all.x = T, all.y = F)
  }


  rm(quantity_data, price_data)

  # re-instate proper ageband variable
  merge_p_c[ , ageband := c("16-17", "18-24", "25-34", "35-49", "50+")[findInterval(age, c(-1, 18, 25, 35, 50))]]


  return(merge_p_c)

  cat(crayon::magenta("\tdone\n"))

}
