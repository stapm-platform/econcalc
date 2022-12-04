library(curl)
library(readxl)
library(data.table)
library(lubridate)
library(magrittr)
library(readODS)

#########################################
## Read in duty receipts from gov.uk ####

temp <- tempfile()
url <- "https://assets.publishing.service.gov.uk/government/uploads/system/uploads/attachment_data/file/1120540/Alc_Tabs_Oct_22.ods"
temp <- curl_download(url=url, destfile=temp, quiet=FALSE, mode="wb")

spirits   <- readODS::read_ods(temp, sheet = "Spirits_Duty_tables", range = "A31:J54") %>% setDT
beer      <- readODS::read_ods(temp, sheet = "Beer_Duty_and_Cider_Duty_tables", range = "A32:K55") %>% setDT
cider     <- readODS::read_ods(temp, sheet = "Beer_Duty_and_Cider_Duty_tables", range = "A32:K55") %>% setDT
wine      <- readODS::read_ods(temp, sheet = "Wine_Duty_(wine)_tables", range = "A31:J54") %>% setDT

spirits <- spirits[, c(1,9)]
setnames(spirits, names(spirits), c("year","total_duty"))
spirits[, prod := "spirits"]

beer <- beer[, c(1,9)]
setnames(beer, names(beer), c("year","total_duty"))
beer[, prod := "beer"]

cider <- cider[, c(1,10)]
setnames(cider, names(cider), c("year","total_duty"))
cider[, prod := "cider"]

wine <- wine[, c(1,9)]
setnames(wine, names(wine), c("year","total_duty"))
wine[, prod := "wine"]


hmrc_duty_receipts <- rbindlist(list(beer, cider, wine, spirits))
hmrc_duty_receipts[, total_duty := total_duty*1000000]

usethis::use_data(hmrc_duty_receipts, overwrite = TRUE)

