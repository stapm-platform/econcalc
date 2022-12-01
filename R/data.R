#' Disaggregation of duty by nation
#'
#' Proportion of total alcohol and tobacco duty receipts collected from England, Wales, Scotland,
#' and Northern Ireland. Proportions based on the most recent tax year for which disaggregation data are
#' available - currently 2018-19
#'
#' @source \href{https://www.gov.uk/government/statistics/disaggregation-of-hmrc-tax-receipts}{Disaggregation of HMRC tax receipts}
#'
#'
"duty_disaggregation"

#' HMRC duty receipts for tobacco and alcohol
#'
#' Time series of duty receipts to HMRC from alcohol and tobacco products and proportionate splits of the duty receipts
#' across the four UK nations.
#'
#' @docType data
#'
#' @format A data table.
#' \describe{
#'   \item{year}{}
#'   \item{total_duty}{Total duty receipts for the UK (£million)}
#'   \item{prod}{Product identifier.}
#'   \item{eng_prop}{Proportion of total UK duty receipts from England.}
#'   \item{scot_prop}{Proportion of total UK duty receipts from Scotland.}
#'   \item{wales_prop}{Proportion of total UK duty receipts from Wales.}
#'   \item{ni_prop}{Proportion of total UK duty receipts from Northern Ireland.}
#' }
#' @source
#' \itemize{
#' \item Kantar Alcovision, 2017-2019
#' }
#'
#'
"hmrc_duty_receipts"

#' MESAS Price and Consumption Data
#'
#' Price paid per unit and average units consumed per person by year, beverage category, and channel of sale
#' (on-trade vs off-trade) separately for Scotland and for England and Wales. Obtained from the MESAS monitoring
#' report 2022 alcohol sales file
#'
#' @source \href{https://www.publichealthscotland.scot/media/13691/mesas-monitoring-report-2022-alcohol-sales.xlsx}{MESAS monitoring report 2022 - alcohol sales}
#'
#'
"mesas"
