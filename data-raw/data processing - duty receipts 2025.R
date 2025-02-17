library(curl)
library(readxl)
library(data.table)
library(lubridate)
library(magrittr)
library(readODS)

#########################################
## Read in duty receipts raw data
##
## https://www.statista.com/statistics/284336/united-kingdom-hmrc-tax-receipts-alcohol-duties-by-type/

hmrc_duty_receipts <- readxl::read_excel("data-raw/statistic_id284336_alcohol-duty-tax-receipts-in-the-uk-2000-2024.xlsx",
                                         sheet = "Data",
                                         range = "B5:F29")
setDT(hmrc_duty_receipts)

setnames(hmrc_duty_receipts, names(hmrc_duty_receipts), c("year","spirits","beer","wine","cider"))

hmrc_duty_receipts[, year := substr(year,1,4)]
hmrc_duty_receipts[, year := as.numeric(year)]

hmrc_duty_receipts <- melt(hmrc_duty_receipts,
                           id.vars = "year",
                           variable.name = "prod",
                           value.name = "total_duty")

hmrc_duty_receipts[, total_duty := total_duty*1000000]

usethis::use_data(hmrc_duty_receipts, overwrite = TRUE)

