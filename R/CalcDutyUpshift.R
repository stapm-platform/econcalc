#' Calculate duty upshifts
#'
#' Calculates upshift factors to apply to consumption of alcohol to adjust estimates of aggregate
#' duty receipts for under-reporting of consumption in the survey data. Factors are calculated by comparing
#' total duty receipts estimated by the model for beer, cider, wine, and spirits to the total receipts reported
#' by HMRC for a reference year.
#'
#' @param econ_calc_read_data Data table - The data produced by the EconCalc_read function.
#' @param ref_year Integer - The year used to compare modelled duties with HMRC duty receipts.
#' @param pop_prop Character - the label used to identify the set of model runs.
#' @param country Character. One of "England" or "Scotland"
#'
#' @importFrom data.table :=
#'
#'
#' @export
#'
#' @examples
#'
#' \dontrun{
#'
#'
#'
#' }
CalcDutyUpshift <- function(econ_calc_read_data,
                            ref_year,
                            pop_prop,
                            country = "England") {

  cat(crayon::magenta("\tCalculating duty upshift factors for alcohol\n"))

  if ("arm" %in% colnames(econ_calc_read_data)){

    econ_calc_read_data <- econ_calc_read_data[arm == "control",]
    econ_calc_read_data[, "arm" := NULL]
  }

  ############################
  ##### MODELLED DUTIES ######

  ## Read in the data and restrict to the reference year
  econ_calc_read_data <- econ_calc_read_data[year == ref_year,]


  ## Calculate total duties
  econ_calc_sum_data <- econcalc::EconCalc_sum(root = root,
                                               label = label,
                                               label2 = NULL,
                                               two_arms = FALSE,
                                               simdata = econ_calc_read_data,
                                               pop_prop = pop_prop,
                                               strat_vars = NULL,
                                               upshift = rep(1,4))

  econ_calc_sum_data[product %in% c("off_beer","on_beer"), prod := "beer"]
  econ_calc_sum_data[product %in% c("off_cider","on_cider"), prod := "cider"]
  econ_calc_sum_data[product %in% c("off_wine","on_wine"), prod := "wine"]
  econ_calc_sum_data[product %in% c("off_spirits","on_spirits","off_rtds","on_rtds"), prod := "spirits"]


  total_duties <- econ_calc_sum_data[, .(duty_modelled = sum(tot_duty_annual, na.rm = TRUE)), by = "prod"]
  total_duties <- total_duties[!is.na(prod),]

  ##############################
  ##### HMRC Duties ############

  #ref_year <- 2017

  hmrc_duty_data <- econcalc::hmrc_duty_receipts[year == ref_year,]

  ## merge proportionate duty splits by nation

  hmrc_duty_prop <- econcalc::duty_disaggregation[prod %in% c("beer","cider","wine","spirits")]

  hmrc <- merge(hmrc_duty_data, hmrc_duty_prop, by = c("prod"))

  if (country == "England") {

    hmrc[, duty_hmrc := total_duty * england]

  } else if (country == "Scotland"){

    hmrc[, duty_hmrc := total_duty * scotland]

  } else if (country == "Wales"){

    hmrc[, duty_hmrc := total_duty * wales]
  }

  hmrc <- hmrc[, c("prod","duty_hmrc")]

  #####################################
  ##### Merge and calculate upshifts

  upshift <- merge(hmrc, total_duties, by = "prod")

  upshift[, upshift := duty_hmrc / duty_modelled]
  upshift[, id := 1]

  upshift <- dcast(upshift, id ~ prod, value.var = "upshift")
  upshift[, "id" := NULL]

  upshift <- as.matrix(upshift)

  duty_upshift <- c(as.numeric(upshift[1,"beer"]),
                    as.numeric(upshift[1,"cider"]),
                    as.numeric(upshift[1,"wine"]),
                    as.numeric(upshift[1,"spirits"]))


  return(duty_upshift)


  cat("\tdone\n")

}
