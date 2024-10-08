#' Construct price distributions
#'
#' Reads in the raw price distribution data generated in the price policy simulation to
#' produce distributions for different levels of subgroup and product stratification. All distributions
#' are based on prices rounded to the nearest 1p.
#'
#' @param root Character - the file path.
#' @param iter Integer - the index of the simulation iteration being read.
#' @param label Character - the label used to identify the set of model runs.
#' @param label2 Character - the label used to identify the specific scenario associated with each version of the treatment arm.
#' @param type Character - one of c("observed","reference")
#' @param strat_vars Character vector - the variables by which to stratify the price distributions. Can be any of
#' c("ageband", "sex", "income5cat", "drinker_cat", "smoker_cat"). Default is NULL (no stratification, population distributions).
#' @param n_tob_prods Integer - set level of tobacco product stratification. Select 1 (default)
#' for all tobacco, or 2 (default) to split between factory-made and hand-rolling tobacco.
#' @param n_alc_prods Integer - set level of alcohol product stratification.
#' Select 1 (default) for all alcohol, 2 for all alcohol by on/off trade, 5 for all beer, cider, wine, spirits, and rtds,
#' or 10 for all products split by on/off-trade.
#' @param control_only Logical - calculate control arm price distributions only. Default = FALSE
#' @param smooth Logical - smooth distributions by collapsing to 1p price bands. Default = FALSE
#'
#'
#' @importFrom data.table :=
#'
#' @return
#'
#' A data table of price distributions by year, arm, product, and population subgroup:
#'
#' \item{product}{product identifier.}
#' \item{arm}{"treatment" or "control".}
#' \item{year}{simulation year.}
#' \item{price}{price per unit of alcohol/stick (0.5g of hand-rolled tobacco = 1 stick)}
#' \item{prob}{proportion of total consumption consumed at the respective price within arm, product, year and subgroup}
#' \item{cu_prob}{cumulative distribution - proportion of total consumption consumed at or below the respective price within arm, product, year and subgroup}
#' \item{ageband}{age band identifier (if "ageband" is specified in strat_vars )}
#' \item{sex}{sex identifier (if "sex" is specified in strat_vars )}
#' \item{income5cat}{income quintile identifier (if "income5cat" is specified in strat_vars )}
#' \item{drinker_cat}{drinker category identifier (if "drinker_cat" is specified in strat_vars )}
#' \item{smoker_cat}{smoker category identifier (if "smoker_cat" is specified in strat_vars )}
#'
#' @export
#'
#' @examples
#'
#' \dontrun{
#'
#'
#' dists <- PriceDistsCalc(root = "30_outputs/",
#'                         iter = NULL,
#'                         label = "CONSJAN22",
#'                         label2 = "_policy3",
#'                         strat_vars = NULL,
#'                         n_tob_prods = 2,
#'                         n_alc_prods = 10,
#'                         control_only = FALSE)
#'
#' }
#'
PriceDistsCalc <- function(root = NULL,
                           iter = NULL,
                           label = NULL,
                           label2 = NULL,
                           type = "observed",
                           strat_vars = NULL,
                           n_tob_prods = 1,
                           n_alc_prods = 1,
                           control_only = FALSE,
                           smooth = FALSE) {

  cat(crayon::magenta("\tGenerating Price Distributions\n"))

  testthat::expect_true(n_tob_prods %in% c(1, 2), info = "argument n_tob_prods must equal 1 or 2")
  testthat::expect_true(n_alc_prods %in% c(1, 2, 5, 10), info = "argument n_alc_prods must equal 1, 2, 5, or 10")

  #####################################################################################################
  #### read in simdata and get the population counts for each of the price distribution subgroups

  data_control <- fread(paste0(root, "control_", label, iter, ".txt"), showProgress = FALSE)
  data_control[ , arm := "control"]

  if (control_only == FALSE) {

    data_treatment <- fread(paste0(root, "treatment_", label, label2, iter, ".txt"), showProgress = FALSE)
    data_treatment[ , arm := "treatment"]

    data <- rbindlist(list(data_control, data_treatment), use.names = T, fill = T)

  } else {

    data <- data_control

  }

  data <- data[, c("arm","year","ageband","sex","income5cat","drinker_cat","smoker_cat","imd_quintile",
                   "units_off_beer","units_off_cider","units_off_wine","units_off_spirits","units_off_rtds",
                   "units_on_beer","units_on_cider","units_on_wine","units_on_spirits","units_on_rtds",
                   "units_FM_cigs","units_RYO_tob")]

  #### Sum total consumption of each product within subgroup, year, and arm

  data <- data[, .(units_off_beer    = sum(units_off_beer),
                   units_off_cider   = sum(units_off_cider),
                   units_off_wine    = sum(units_off_wine),
                   units_off_spirits = sum(units_off_spirits),
                   units_off_rtds    = sum(units_off_rtds),
                   units_on_beer     = sum(units_on_beer),
                   units_on_cider    = sum(units_on_cider),
                   units_on_wine     = sum(units_on_wine),
                   units_on_spirits  = sum(units_on_spirits),
                   units_on_rtds     = sum(units_on_rtds),
                   units_FM_cigs     = sum(units_FM_cigs),
                   units_RYO_tob     = sum(units_RYO_tob),
                   N = .N), by = c("ageband","sex","drinker_cat","smoker_cat","income5cat","imd_quintile","year","arm")]

  #### read in price distribution data

  if (type == "observed"){
    t <- "obs_"
  } else if (type == "reference") {
    t <- "ref_"
  }


  price_dists_control <- fread(paste0(root, t, "price_dists_control_", label, iter, ".txt"), showProgress = FALSE)

  price_dists_control[ , arm := "control"]

  if (control_only == FALSE) {

    price_dists_treatment <- fread(paste0(root, t, "price_dists_treatment_", label, label2, iter, ".txt"), showProgress = FALSE)
    price_dists_treatment[ , arm := "treatment"]

    price_dists <- rbindlist(list(price_dists_control, price_dists_treatment), use.names = T)

  } else {

    price_dists <- price_dists_control

  }

  ### Loop through years

  years <- min(data$year):max(data$year)

  for(yi in years) {


    # Show progress through years
    cat("\tyear", yi, "of", max(years), "               \r")
    utils::flush.console()
    if(yi == max(years)) { cat("\n") }

    ## extract current year

    data_y <- copy(data[year == yi,])
    price_dists_y <- copy(price_dists[year == yi,])

    ####################################################################
    ### Reshape the price distributions data to long form by product ###

    price_dists_y_long <- melt(price_dists_y,
                               id.vars = c("price_point","arm","year","ageband","sex","income5cat","drinker_cat","smoker_cat"),
                               measure.vars = list(c("off_beer", "off_cider", "off_wine", "off_spirits", "off_rtds",
                                                     "on_beer", "on_cider", "on_wine", "on_spirits","on_rtds",
                                                     "FM_cigs", "RYO_tob"),
                                                   c("cm_off_beer", "cm_off_cider", "cm_off_wine","cm_off_spirits", "cm_off_rtds",
                                                     "cm_on_beer", "cm_on_cider", "cm_on_wine", "cm_on_spirits", "cm_on_rtds",
                                                     "cm_FM_cigs", "cm_RYO_tob"),
                                                   c("price_off_beer", "price_off_cider", "price_off_wine","price_off_spirits", "price_off_rtds",
                                                     "price_on_beer", "price_on_cider", "price_on_wine", "price_on_spirits", "price_on_rtds",
                                                     "price_FM_cigs", "price_RYO_tob")
                               ),
                               variable.name = "product",
                               value.name = c("prob","cu_prob","price"))

    price_dists_y_long[ , product := factor(product,
                                            levels = 1:12,
                                            labels = c("off_beer", "off_cider", "off_wine", "off_spirits", "off_rtds",
                                                       "on_beer", "on_cider", "on_wine", "on_spirits", "on_rtds",
                                                       "FM_cigs", "RYO_tob"))]

    price_dists_y_long[ , product := as.character(product)]

    ############################################################
    ### Reshape the consumption data to long form by product ###

    data_y_long <- melt(data_y,
                        id.vars = c("arm","year","ageband","sex","income5cat","imd_quintile","drinker_cat","smoker_cat"),
                        measure.vars = c("units_off_beer", "units_off_cider", "units_off_wine", "units_off_spirits", "units_off_rtds",
                                         "units_on_beer", "units_on_cider", "units_on_wine", "units_on_spirits","units_on_rtds",
                                         "units_FM_cigs", "units_RYO_tob"),
                        variable.name = "product",
                        value.name = "units")

    data_y_long[ , product := factor(product,
                                     levels = c("units_off_beer", "units_off_cider", "units_off_wine", "units_off_spirits", "units_off_rtds",
                                                "units_on_beer", "units_on_cider", "units_on_wine", "units_on_spirits","units_on_rtds",
                                                "units_FM_cigs", "units_RYO_tob"),
                                     labels = c("off_beer", "off_cider", "off_wine", "off_spirits", "off_rtds",
                                                "on_beer", "on_cider", "on_wine", "on_spirits", "on_rtds",
                                                "FM_cigs", "RYO_tob"))]

    data_y_long[ , product := as.character(product)]


    ############################################
    ### Merge consumption to the price distributions
    ### NOTE: price distributions exist for all subgroups but all subgroups don't exist in the HSE
    ### so price distributions for non-existent subgroups are dropped. Produces a data table with
    ### n(rows) = data_y_long rows * 50

    merge_p_c <- merge(data_y_long,
                       price_dists_y_long,
                       by = c("product","arm","year","ageband","sex","income5cat","drinker_cat","smoker_cat"),
                       all.x = T, all.y = F, sort = F, allow.cartesian = TRUE)

    ## generate units generated at each price point of the distribution as
    ## units * prob (proportion of consumption at that price point)

    merge_p_c[, units_pp := units * prob]

    #######################################################################################
    #### select stratification variables and the level of product stratification  #########
    #### to use                                                                   #########

    if (is.null(strat_vars)) {

      by_vars <- c("product","arm","year")

    } else {

      by_vars <- union(c("product","arm","year"), strat_vars)

    }

    ### recode the product variable according to specified level of product aggregation

    # tobacco
    if (n_tob_prods == 1) {
      merge_p_c[product %in% c("FM_cigs","RYO_tob"), product := "tob_all"]
    }

    # alcohol
    if (n_alc_prods == 1) {
      merge_p_c[!(product %in% c("FM_cigs","RYO_tob","tob_all")), product := "alc_all"]
    }

    if (n_alc_prods == 2) {
      merge_p_c[product %in% c("off_beer", "off_cider", "off_wine", "off_spirits", "off_rtds"), product := "alc_off"]
      merge_p_c[product %in% c("on_beer", "on_cider", "on_wine", "on_spirits", "on_rtds"), product := "alc_on"]
    }

    if (n_alc_prods == 5) {
      merge_p_c[product %in% c("off_beer", "on_beer"), product := "beer"]
      merge_p_c[product %in% c("off_cider", "on_cider"), product := "cider"]
      merge_p_c[product %in% c("off_wine", "on_wine"), product := "wine"]
      merge_p_c[product %in% c("off_spirits", "on_spirits"), product := "spirits"]
      merge_p_c[product %in% c("off_rtds", "on_rtds"), product := "rtds"]
    }

    #### construct aggregate price distribution - total consumption of each product at each price
    #### by arm and selected subgroup stratification
    #### NOTE: TO ALLOW STRATIFICATION BY PRODUCT NEED TO BE ABLE TO SPECIFY THE SUBGROUP VARIABLES
    #### IN THE order FUNCTION BELOW (line 190) NOT SURE HOW TO DO THIS ATM SO HARD CODED TO DO THE
    #### AGGREGATE PRICE DISTRIBUTION

    by = union(by_vars, "price")

    new_price_dist <- merge_p_c[, .(tot_units = sum(units_pp)), by = by]
    new_price_dist <- new_price_dist[order(product, arm, year, price), ]

    ###############################################
    ### construct empirical density function ######

    new_price_dist[, prob := tot_units/sum(tot_units), by = by_vars]

    ### smooth by rounding each price to the nearest p and collapse

    if (smooth == TRUE) {

    new_price_dist[, new_price := round(price)]

    by = union(by_vars, "new_price")

    new_price_dist2 <- new_price_dist[, .(prob = sum(prob)), by = by]

    setnames(new_price_dist2, "new_price", "price")

    } else if (smooth == FALSE) {

    new_price_dist2 <- copy(new_price_dist)

    }

    ### construct empirical cumulative density function

    new_price_dist2[, cu_prob := round(cumsum(prob),5), by = by_vars]

    #################################
    ### Save out this year of data

    if(yi == min(years)) {

      data_out <- copy(new_price_dist2)

    } else {

      data_out <- rbindlist(list(data_out, copy(new_price_dist2)), use.names = T, fill = F)

    }

  } ### end loop over years

  #data_out[, tot_units := NULL]

  return(data_out)

  cat("\tdone\n")


}
