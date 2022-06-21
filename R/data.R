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
